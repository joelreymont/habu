\ http-request.f - one HTTP/1.1 request read off a connection into its
\ record. Every span the parser records addresses the record's own input buffer
\ and lives until the connection's next request starts.
\ The head is read before the handler runs; the body when the handler asks for
\ it, whole (BODY$) or in pieces (READ). What it leaves unread is read after it
\ and before its answer; a body whose head declares a length past the cap is
\ read before the 413, with no handler.
\ Limits are answered, not thrown: a head past HEAD-CAP is 431, a body past the
\ route or server cap is 413, a transfer coding other than chunked is 501, and
\ anything the grammar rejects is 400; a handler's body read that its deadline
\ ends is 408; a body read after the handler or before a 413 that does not
\ complete has that answer, which closes.
\ DEADLINES. HTTP's START deadline, IDLE-MS from the wait for a request, bounds
\ its head however its bytes come. A body's deadline is one on silence: its
\ window from where its read begins, renewed to its window from then by each
\ read that brings bytes, a chunked body's framing lines and trailers among
\ them (BODY-FILL), but for the drain before a 413, which the cap does not
\ bound in bytes. The window is BODY-TIMEOUT-MS once set, else IDLE-MS; a
\ negative one is none, and 0 is never renewed. Before its deadline a fill
\ reads what the socket holds, serving a pending TASK:HALT, and waits in AIO
\ only when it holds nothing. Past it WAIT-READABLE-WAKE asks once without
\ waiting, and the first fill to find it passed takes the bytes then queued as
\ the late budget against that deadline: every later fill reads at most what is
\ left of it, however late it comes, until a renewal sets a deadline with none
\ taken. The request is late once nothing is readable or the budget is spent.
\ A send's deadline is one on a peer that reads nothing: IDLE-MS, whatever
\ BODY-TIMEOUT-MS is, from the first slice that leaves bytes, renewed by each
\ send that moves a byte. Past it the bytes the peer has yet to acknowledge are
\ counted, as the kernel may hold megabytes a slow peer is still reading: the
\ first count since a byte moved renews the deadline and so does each lower
\ one; any other ends the send as a failed one ends. A peer that reads nothing
\ is thus dropped once two IDLE-MS have passed since the last byte moved.
\ STOP. A fill reads on through a stop: STOP's wake ends a wait, which then
\ waits again, so a request begun is read to its deadlines, and one still
\ unread at STOP's bound is killed with its task.
require src/lib/fsm.f
require src/lib/net/http-arena.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/aio.f
require src/lib/net/tcp4.f
require src/lib/number/types.f
require src/lib/span.f
require src/lib/task.f
require src/lib/uri.f
require src/lib/vector.f
require src/lib/time.f
require src/lib/reason.f

package HTTP

private

: COMPLETE? ( parse-result -- bool )
   MATCH parse-result
      complete OF true ENDOF
      malformed OF false ENDOF
      head-too-large OF false ENDOF
      body-too-large OF false ENDOF
      unsupported OF false ENDOF
      late OF false ENDOF
      broken OF false ENDOF
   ;MATCH ;


: LATE? ( parse-result -- bool )
   MATCH parse-result
      complete OF false ENDOF
      malformed OF false ENDOF
      head-too-large OF false ENDOF
      body-too-large OF false ENDOF
      unsupported OF false ENDOF
      late OF true ENDOF
      broken OF false ENDOF
   ;MATCH ;


\ The status a rejected request is answered with; a result nothing answers (the
\ deadline passed, or the connection failed) has no status.
: REJECTION-STATUS ( parse-result -- n )
   MATCH parse-result
      complete OF 0 ENDOF
      malformed OF 400 ENDOF
      head-too-large OF 431 ENDOF
      body-too-large OF 413 ENDOF
      unsupported OF 501 ENDOF
      late OF 0 ENDOF
      broken OF 0 ENDOF
   ;MATCH ;


\ The status a handler's body read that did not complete is answered with: 408
\ when its deadline passed, else its rejection's.
: BODY-STATUS ( parse-result -- n ) {: result:parse-result :}
   result LATE? if 408 exit then
   result REJECTION-STATUS ;


ENUM fill-outcome filled ended late broken ;ENUM

CAST: BLEN>N ( NUMBER:byte-len -- n )

13 constant CR
10 constant LF
32 constant SP
9 constant TAB
58 constant COLON
37 constant PERCENT
47 constant SLASH
63 constant QUESTION
44 constant CH-COMMA
59 constant SEMICOLON
61 constant EQUALS
38 constant AMPERSAND
16 constant HEX-BASE


: OK ( -- parse-result )          construct parse-result complete ;
: BAD ( -- parse-result )         construct parse-result malformed ;
: TOO-MUCH-HEAD ( -- parse-result ) construct parse-result head-too-large ;
: TOO-MUCH-BODY ( -- parse-result ) construct parse-result body-too-large ;
: NOT-SUPPORTED ( -- parse-result ) construct parse-result unsupported ;
: TOO-LATE ( -- parse-result )    construct parse-result late ;
: FAULTED ( -- parse-result )     construct parse-result broken ;


: FLAG>N ( bool -- n )
   if 1 else 0 then ;


: AT-BYTE ( ^conn n -- n ) {: rec:^conn at:n :}
   rec IN-BUF at SPAN:U8@ ;


: SPAN$ ( ^conn n n -- str ) {: rec:^conn at:n len:n :}
   rec IN-BUF at len SPAN:SUB SPAN:$ ;


\ The server's run: BIND and START claim it from idle (START from bound too) as
\ starting, STOP as stopping, by CAS; only the claimer moves it on.
ENUM run DERIVE eq DERIVE tag DERIVE name idle bound starting running stopping ;ENUM
SCRATCH-VARIABLE RUN                \ the run's tag, read and written atomically

: RUN@ ( -- run )
   RUN atomic@ RUN-TAG> ;


: RUN! ( run -- )
   RUN-TAG RUN atomic! ;


\ Moves the run to the second when it is the first; the run it found, which
\ is the first when it moved.
: RUN-MOVE ( run run -- run ) {: from:run to:run :}
   from RUN-TAG to RUN-TAG RUN atomic-cas RUN-TAG> ;

: SERVES? ( run -- bool ) {: now:run :}
   now construct run idle RUN-EQ  now construct run bound RUN-EQ  or 0= ;

public

\ True once a stop has been asked for, which is when a handler that took its
\ connection over is to end the protocol it speaks there and return.
: STOPPING? ( -- bool )
   RUN@ construct run stopping RUN-EQ ;


\ False while idle or bound: a socket BIND holds serves nothing until START.
: RUNNING? ( -- bool )
   RUN@ SERVES? ;

private

\ What is set before START is E-STATE, for the call named, from then until STOP
\ returns: a connection's task reads it unordered.
: NOT-RUNNING ( str -- ) {: call:str :}
   RUNNING? 0= if exit then
   call s" while HTTP serves; call it before HTTP:START or after HTTP:STOP"
   OUT-OF-TURN ;


-1 constant UNTAKEN                 \ the late budget before a read finds the deadline passed

\ A record's next deadline, ms from now, with no late budget taken against it.
: READ-DEADLINE ( ^conn n -- n ) {: rec:^conn ms:n :}
   UNTAKEN rec LATE-LEFT!
   ms >MS TIME:DEADLINE ;


\ Waits in the task's own AIO queue until the peer speaks; false when the
\ deadline passes or STOP's wake ends the wait.
: WAIT-READABLE-WAKE ( TCP4:connection n -- bool )
   {: conn:TCP4:connection deadline:n :}
   conn TCP4:CONNECTION-FD AIO:READABLE deadline TIME:LEFT
   AIO:WAIT-READY-WAKE drop
   MATCH AIO:readiness
      ready OF drop true ENDOF
      timed-out OF false ENDOF
      rejected OF drop true ENDOF
   ;MATCH ;


\ Counts a transfer into the window, and off the late budget once one is taken.
: TOOK ( n ^conn -- ) {: got:n rec:^conn :}
   rec IN-U@ got + rec IN-U!
   rec LATE-LEFT@ {: left:n :}
   left UNTAKEN = if exit then
   left got - rec LATE-LEFT! ;


\ The bytes read and not yet consumed.
: AVAIL ( ^conn -- n ) {: rec:^conn :}
   rec IN-U@ rec IN-AT@ - ;


\ Consumed bytes are dropped, but the head the handler still reads is not: the
\ stream window starts where the current head ends.
: COMPACT ( ^conn -- ) {: rec:^conn :}
   rec BODY-AT@ {: base:n :}
   rec IN-AT@ base <= if exit then
   rec AVAIL {: left:n :}
   rec IN-BUF rec IN-AT@ left SPAN:SUB SPAN:$ rec IN-BUF base SPAN:SKIP SPAN:COPY
   base rec IN-AT!
   base left + rec IN-U! ;


\ After SLOT-RESET: gives the next request HEAD-ROOM from its first byte on. A
\ move takes less than HEAD-ROOM and follows more than that consumed.
: FRONT ( ^conn -- ) {: rec:^conn :}
   rec AVAIL 0= rec IN-AT@ HEAD-ROOM > or if rec COMPACT then ;


\ The free tail of the record's input buffer, at most what is left of a late
\ budget once one is taken.
: READ-SPAN ( ^conn -- ^u8 NUMBER:byte-len ) {: rec:^conn :}
   IN-CAP rec IN-U@ - {: room:n :}
   rec LATE-LEFT@ {: left:n :}
   left UNTAKEN = if room else room left min then {: want:n :}
   rec IN-BUF rec IN-U@ want SPAN:SUB SPAN:$ str>
   TCP4:TRANSFER-BYTES ;


: READ-INTO ( TCP4:connection ^conn -- fill-outcome ) {: conn:TCP4:connection rec:^conn :}
   conn rec READ-SPAN TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N rec TOOK construct fill-outcome filled ENDOF
      closed OF drop construct fill-outcome ended ENDOF
      failed OF drop construct fill-outcome broken ENDOF
   ;MATCH ;


\ The late budget against the deadline the record's reads run to: the bytes the
\ socket holds (FIONREAD) when a read first finds that deadline passed, taken
\ once. False when the socket cannot say.
: TAKE-BUDGET ( TCP4:connection ^conn -- bool ) {: conn:TCP4:connection rec:^conn :}
   rec LATE-LEFT@ UNTAKEN <> if true exit then
   conn TCP4:UNREAD
   MATCH TCP4:queue-result
      queued OF BLEN>N rec LATE-LEFT! true ENDOF
      failed OF drop false ENDOF
   ;MATCH ;

\ Waits until the peer speaks or the deadline passes; a wait STOP's wake ends
\ waits again. A wait that lapses takes the late budget a fill past the
\ deadline takes: AIO answers timed out when the deadline passed before the
\ task saw bytes that came in time.
: WAIT-FILL ( TCP4:connection ^conn n -- fill-outcome ) {: conn:TCP4:connection rec:^conn deadline:n :}
   begin
      conn deadline WAIT-READABLE-WAKE
      mono-ns deadline >= or
   until
   mono-ns deadline >= if
      conn rec TAKE-BUDGET 0= if construct fill-outcome broken exit then
      rec LATE-LEFT@ 0= if construct fill-outcome late exit then
   then
   conn rec READ-INTO ;


\ The read did not wait, so no AIO wait has served a pending TASK:HALT.
: COUNT-READ ( NUMBER:byte-len ^conn -- ) {: got:NUMBER:byte-len rec:^conn :}
   got BLEN>N rec TOOK TASK:HALT-DUE? if TASK:PAUSE then ;


\ One transfer into the record's window; the caller proves there is room for it.
\ Its deadlines and late budget: the file's header.
: FILL ( TCP4:connection ^conn n -- fill-outcome ) {: conn:TCP4:connection rec:^conn deadline:n :}
   rec IN-U@ IN-CAP >= if E-CAPACITY throw then
   mono-ns deadline >= if conn rec deadline WAIT-FILL exit then
   conn rec READ-SPAN TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF
         rec COUNT-READ
         construct fill-outcome filled
      ENDOF
      closed OF drop construct fill-outcome ended ENDOF
      empty OF conn rec deadline WAIT-FILL ENDOF
      failed OF drop construct fill-outcome broken ENDOF
   ;MATCH ;


ENUM first-read taken empty closed failed ;ENUM

\ One read into a window the caller proves empty.
: READ-FIRST ( TCP4:connection ^conn n -- first-read ) {: conn:TCP4:connection rec:^conn deadline:n :}
   mono-ns deadline >= if construct first-read empty exit then
   conn rec READ-SPAN TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF rec COUNT-READ construct first-read taken ENDOF
      closed OF drop construct first-read closed ENDOF
      empty OF construct first-read empty ENDOF
      failed OF drop construct first-read failed ENDOF
   ;MATCH ;


: CRLF-AT? ( ^conn n -- bool ) {: rec:^conn at:n :}
   at 1+ rec IN-U@ >= if false exit then
   rec at AT-BYTE CR <> if false exit then
   rec at 1+ AT-BYTE LF = ;


\ The offset just past the blank line that ends the head, or -1 while it is
\ absent, scanning from the given offset. READ-HEAD resumes three bytes before
\ the end of the window it last scanned, where a blank line a fill completes can
\ begin, so a head that arrives a byte at a time is scanned in linear time.
: HEAD-END ( ^conn n -- n )
   {: rec:^conn start:n :}
   rec IN-U@ 3 - {: limit:n :}
   limit 1+ start ?do
      rec i CRLF-AT? if
         rec i 2 + CRLF-AT? if i 4 + unloop exit then
      then
   loop
   -1 ;


: TOKEN-BYTE? ( n -- bool ) {: c:n :}
   c $41 >= c $5A <= and if true exit then
   c $61 >= c $7A <= and if true exit then
   c $30 >= c $39 <= and if true exit then
   c $21 = c $23 = or c $24 = or c $25 = or c $26 = or if true exit then
   c $27 = c $2A = or c $2B = or c $2D = or c $2E = or if true exit then
   c $5E = c $5F = or c $60 = or c $7C = or c $7E = or ;


\ The offset of the first byte the test rejects, or -1.
: REJECTED-AT ( str [ n -- bool ] -- n )
   {: s:str test :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ test execute 0= if i unloop exit then
   loop
   -1 ;


\ RFC 9110 5.6.2: a token is one byte or more.
: TOKEN? ( str -- bool ) {: s:str :}
   s STR:LEN 0 > s [: TOKEN-BYTE? ;] REJECTED-AT 0 < and ;


\ Percent escapes are validated once, here, so a route that decodes a bound
\ segment later can trust every escape it meets.
: ESCAPES-OK? ( ^conn n n -- bool ) {: rec:^conn at:n len:n :}
   len 0 ?do
      rec at i + AT-BYTE PERCENT = if
         i 2 + len >= if false unloop exit then
         rec at i + 1+ AT-BYTE STR:HEX-DIGIT? 0= if false unloop exit then
         rec at i + 2 + AT-BYTE STR:HEX-DIGIT? 0= if false unloop exit then
      then
   loop
   true ;


: BYTE-INDEX ( ^conn n n n -- n ) {: rec:^conn at:n len:n c:n :}
   len 0 ?do
      rec at i + AT-BYTE c = if i unloop exit then
   loop
   -1 ;


: BLANK-AT? ( ^conn n -- bool )
   AT-BYTE {: c:n :}
   c SP = c TAB = or ;


: TRIM-LEFT ( ^conn n n -- n n ) {: rec:^conn at:n len:n :}
   at len
   begin dup 0 > while
      over rec swap BLANK-AT? 0= if exit then
      1- swap 1+ swap
   repeat ;


: TRIM-RIGHT ( ^conn n n -- n n ) {: rec:^conn at:n len:n :}
   at len
   begin dup 0 > while
      rec over at + 1- BLANK-AT? 0= if exit then
      1-
   repeat ;


: TRIM-OWS ( ^conn n n -- n n ) {: rec:^conn at:n len:n :}
   rec at len TRIM-LEFT {: la:n ll:n :}
   rec la ll TRIM-RIGHT ;


: LINE-END ( ^conn n -- n ) {: rec:^conn at:n :}
   rec BODY-AT@ 1- {: limit:n :}
   limit at ?do
      rec i CRLF-AT? if i unloop exit then
   loop
   -1 ;


: VERSION-OK? ( ^conn n n -- bool ) {: rec:^conn at:n len:n :}
   rec at len SPAN$ s" HTTP/1.1" STR:= if true exit then
   rec at len SPAN$ s" HTTP/1.0" STR:= ;


: SPLIT-TARGET ( ^conn n n -- ) {: rec:^conn at:n len:n :}
   rec at len QUESTION BYTE-INDEX {: mark:n :}
   mark 0 < if
      at len rec PATH!
      at len + 0 rec QUERY!
      exit
   then
   at mark rec PATH!
   at mark + 1+ len mark - 1- rec QUERY! ;


\ RFC 9112 3.2 and RFC 3986 2: a request target holds visible ASCII only.
: URI-BYTE? ( n -- bool ) {: c:n :}
   c $21 >= c $7E <= and ;


: TARGET-OK? ( ^conn n n -- bool ) {: rec:^conn at:n len:n :}
   len 0 <= if false exit then
   rec at AT-BYTE SLASH <> if false exit then
   rec at len SPAN$ [: URI-BYTE? ;] REJECTED-AT 0 >= if false exit then
   rec at len ESCAPES-OK? ;


\ METHOD SP TARGET SP VERSION: two spaces exactly, and a version this server
\ speaks. A third space leaves the version unequal to either spelling.
: PARSE-REQUEST-LINE ( ^conn n n -- bool ) {: rec:^conn at:n end:n :}
   rec at end at - SP BYTE-INDEX {: len:n :}
   len 1 < if false exit then
   at len + {: first:n :}
   rec first 1+ end first - 1- SP BYTE-INDEX {: gap:n :}
   gap 1 < if false exit then
   first 1+ gap + {: second:n :}
   rec at len SPAN$ TOKEN? 0= if false exit then
   rec first 1+ second first - 1- TARGET-OK? 0= if false exit then
   rec second 1+ end second - 1- VERSION-OK? 0= if false exit then
   at len rec METHOD!
   rec first 1+ second first - 1- SPLIT-TARGET
   second 1+ end second - 1- rec VERSION!
   true ;


\ RFC 9110 5.5: a field value never holds a CR, an LF or a NUL, since a peer
\ that ends a line at a bare LF reads a different message.
: VALUE-BYTE? ( n -- bool ) {: c:n :}
   c CR <> c LF <> and c 0<> and ;


: FIELD-VALUE? ( str -- bool )
   [: VALUE-BYTE? ;] REJECTED-AT 0 < ;


\ name ":" OWS value OWS, with no space before the colon, no obsolete fold, and
\ no CR, LF or NUL in the value.
: PARSE-HEADER ( ^conn n n -- bool ) {: rec:^conn at:n end:n :}
   rec at AT-BYTE SP = rec at AT-BYTE TAB = or if false exit then
   rec at end at - COLON BYTE-INDEX {: mark:n :}
   mark 1 < if false exit then
   rec at mark SPAN$ TOKEN? 0= if false exit then
   rec at mark + 1+ end at - mark - 1- TRIM-OWS {: va:n vl:n :}
   rec va vl SPAN$ FIELD-VALUE? 0= if false exit then
   at mark va vl rec HEADER+
   true ;


: PARSE-HEADERS-FROM ( ^conn n -- parse-result ) {: rec:^conn at:n :}
   rec at LINE-END {: end:n :}
   end 0 < if BAD exit then
   end at = if OK exit then
   rec HEADER-N@ MAX-HEADERS >= if TOO-MUCH-HEAD exit then
   rec at end PARSE-HEADER 0= if BAD exit then
   rec end 2 + RECURSE ;


: PARSE-HEAD ( ^conn n -- parse-result ) {: rec:^conn at:n :}
   rec at LINE-END {: end:n :}
   end 0 < if BAD exit then
   rec at end PARSE-REQUEST-LINE 0= if BAD exit then
   rec end 2 + PARSE-HEADERS-FROM ;


: HEADER-MATCH ( ^conn n str -- n ) {: rec:^conn at:n name:str :}
   at rec HEADER-N@ >= if -1 exit then
   rec at HEADER-NAME$ name STR:=CI if at exit then
   rec at 1+ name RECURSE ;


: FIND-HEADER ( ^conn str -- n ) {: rec:^conn name:str :}
   rec 0 name HEADER-MATCH ;


: COUNT-FROM ( ^conn n str -- n ) {: rec:^conn at:n name:str :}
   at rec HEADER-N@ >= if 0 exit then
   rec at 1+ name RECURSE {: rest:n :}
   rec at HEADER-NAME$ name STR:=CI if rest 1+ exit then
   rest ;


: COUNT-HEADER ( ^conn str -- n ) {: rec:^conn name:str :}
   rec 0 name COUNT-FROM ;


: HEADER$ ( ^conn str -- str bool ) {: rec:^conn name:str :}
   rec name FIND-HEADER {: at:n :}
   at 0 < if rec 0 0 SPAN$ false exit then
   rec at HEADER-VALUE$ true ;


$2E constant DOT
$5D constant CLOSE-BRACKET
8 constant H16-GROUPS              \ the 16-bit groups of an IPv6 address


\ How many bytes come before the first c: all of them when none is c.
: BEFORE ( str n -- n )
   {: s:str c:n :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ c = if i unloop exit then
   loop
   s STR:LEN ;


\ True when every byte passes the test; an empty run passes.
: EVERY? ( str [ n -- bool ] -- bool )
   REJECTED-AT 0 < ;


\ unreserved and sub-delims (RFC 3986 2.2, 2.3): what a host name holds as is.
: HOST-BYTE? ( n -- bool )
   {: c:n :}
   c $41 >= c $5A <= and if true exit then
   c $61 >= c $7A <= and if true exit then
   c STR:DIGIT? if true exit then
   s" -._~!$&'()*+,;=" c STR:COUNT-CHAR 0 > ;


\ The "%" at that offset begins an escape: two hex digits follow it.
: ESCAPE? ( str n -- bool )
   {: s:str at:n :}
   at 2 + s STR:LEN >= if false exit then
   s STR:DATA at + 1+ 2 >str [: STR:HEX-DIGIT? ;] EVERY? ;


\ reg-name (RFC 3986 3.2.2), which an IPv4address is too, never empty (RFC
\ 9110 4.2.1).
: REG-NAME? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do
      s STR:DATA i + c@ PERCENT = if
         s i ESCAPE? 0= if false unloop exit then
      else
         s STR:DATA i + c@ HOST-BYTE? 0= if false unloop exit then
      then
   loop
   true ;


\ What follows the host: nothing, or ":" and a port, whose digits may be none
\ (RFC 3986 3.2.3).
: PORT-PART? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if true exit then
   s STR:DATA c@ COLON <> if false exit then
   s STR:DATA 1+ s STR:LEN 1- >str [: STR:DIGIT? ;] EVERY? ;


\ h16: one to four hex digits.
: HEX16? ( str -- bool )
   {: s:str :}
   s STR:LEN 1 < s STR:LEN 4 > or if false exit then
   s [: STR:HEX-DIGIT? ;] EVERY? ;


\ dec-octet: 0 to 255, with no leading zero.
: DEC-OCTET? ( str -- bool )
   {: s:str :}
   s STR:LEN 1 < s STR:LEN 3 > or if false exit then
   s STR:DIGITS? 0= if false exit then
   s STR:LEN 1 > s STR:DATA c@ STR:ZERO = and if false exit then
   s s" 255" STR:DIGITS<= ;


\ IPv4address: four dec-octets split by ".".
: IPV4? ( str -- bool )
   {: s:str :}
   s DOT STR:COUNT-CHAR 3 <> if false exit then
   0
   4 0 ?do
      {: at:n :}
      s STR:DATA at + s STR:LEN at - >str DOT BEFORE {: k:n :}
      s STR:DATA at + k >str DEC-OCTET? 0= if false unloop exit then
      at k + 1+
   loop
   drop true ;


\ The total with a run's last group added: an h16 counts one and a dotted quad
\ two; -1 when it is neither.
: LAST-GROUP ( n str -- n )
   {: total:n s:str :}
   s HEX16? if total 1+ exit then
   s IPV4? if total 2 + exit then
   -1 ;


\ The 16-bit groups a run split by single ":" stands for, or -1 when a group
\ is malformed; only the last may be a dotted quad, and an empty run has none.
: GROUPS ( str -- n )
   {: s:str :}
   s STR:LEN 0= if 0 exit then
   0 0
   begin
      {: total:n at:n :}
      s STR:DATA at + s STR:LEN at - >str COLON BEFORE {: k:n :}
      s STR:DATA at + k >str {: group:str :}
      at k + s STR:LEN = if total group LAST-GROUP exit then
      group HEX16? 0= if -1 exit then
      total 1+ at k + 1+
   again ;


\ The groups on each side of the "::" at that offset: fewer than eight in all,
\ since it stands for one at least, and no dotted quad before it.
: ELIDED? ( str n -- bool )
   {: s:str at:n :}
   s STR:DATA at >str {: head:str :}
   s STR:DATA at + 2 + s STR:LEN at - 2 - >str {: tail:str :}
   head DOT STR:COUNT-CHAR 0 <> if false exit then
   head GROUPS {: left:n :}
   tail GROUPS {: right:n :}
   left 0 < right 0 < or if false exit then
   left right + H16-GROUPS < ;


\ IPv6address (RFC 3986 3.2.2): eight 16-bit groups, or fewer around the one
\ "::" that stands for the rest.
: IPV6? ( str -- bool )
   {: s:str :}
   s s" ::" STR:FIND-SUB
   MATCH option
      none OF s GROUPS H16-GROUPS = ENDOF
      some OF IDX>N {: at:n :} s at ELIDED? ENDOF
   ;MATCH ;


: FUTURE-BYTE? ( n -- bool )
   {: c:n :}
   c COLON = if true exit then
   c HOST-BYTE? ;


\ IPvFuture past its "v": a hex version, ".", then at least one unreserved,
\ sub-delims or ":" byte.
: FUTURE? ( str -- bool )
   {: s:str :}
   s DOT BEFORE {: k:n :}
   k 0= k 1+ s STR:LEN >= or if false exit then
   s STR:DATA k >str [: STR:HEX-DIGIT? ;] EVERY? 0= if false exit then
   s STR:DATA k + 1+ s STR:LEN k - 1- >str
   [: FUTURE-BYTE? ;] EVERY? ;


\ What an IP-literal's brackets hold: IPvFuture after a "v", else IPv6.
: IP-LITERAL? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:DATA 1 >str s" v" STR:=CI if
      s STR:DATA 1+ s STR:LEN 1- >str FUTURE? exit
   then
   s IPV6? ;


\ An IP-literal past its "[": the literal up to the "]", then the port part.
: LITERAL-HOST? ( str -- bool )
   {: s:str :}
   s CLOSE-BRACKET BEFORE {: k:n :}
   k s STR:LEN = if false exit then
   s STR:DATA k >str IP-LITERAL? 0= if false exit then
   s STR:DATA k + 1+ s STR:LEN k - 1- >str PORT-PART? ;


\ Host = uri-host [ ":" port ] (RFC 9110 7.2): an IP-literal in brackets, else
\ a reg-name up to the first ":".
: HOST-VALUE? ( str -- bool )
   {: s:str :}
   s s" [" STR:STARTS-WITH? if
      s STR:DATA 1+ s STR:LEN 1- >str LITERAL-HOST? exit
   then
   s COLON BEFORE {: k:n :}
   s STR:DATA k >str REG-NAME? 0= if false exit then
   s STR:DATA k + s STR:LEN k - >str PORT-PART? ;


\ RFC 9112 3.2: an HTTP/1.1 request carries one Host and an HTTP/1.0 request
\ one at most, and a Host that arrives is valid.
: HOST-OK? ( ^conn -- bool )
   {: rec:^conn :}
   rec s" host" COUNT-HEADER {: count:n :}
   count 1 > if false exit then
   count 0= if rec SLOT-VERSION$ s" HTTP/1.0" STR:= exit then
   rec s" host" HEADER$ drop HOST-VALUE? ;


public

\ True when a comma-separated header value (RFC 9110 5.6.1) holds the token,
\ each element trimmed and compared case-insensitively.
: LIST-HAS? ( str str -- bool )
   {: list:str token:str :}
   0 begin {: start:n :}
      list CH-COMMA start STR:SPLIT-NEXT {: part:str next:n found:bool :}
      found 0= if false exit then
      part STR:TRIM token STR:=CI if true exit then
      next start <= if false exit then
      next
   again ;


private

: KEEP-ALIVE-DEFAULT ( ^conn -- bool ) {: rec:^conn :}
   rec SLOT-VERSION$ s" HTTP/1.1" STR:= ;


: DECIDE-KEEP-ALIVE ( ^conn -- ) {: rec:^conn :}
   rec KEEP-ALIVE-DEFAULT {: alive:bool :}
   rec s" connection" HEADER$ {: v:str found:bool :}
   found 0= if alive FLAG>N rec KEEP-ALIVE! exit then
   v s" close" LIST-HAS? if 0 rec KEEP-ALIVE! exit then
   v s" keep-alive" LIST-HAS? if 1 rec KEEP-ALIVE! exit then
   alive FLAG>N rec KEEP-ALIVE! ;


: FILLED? ( fill-outcome -- bool )
   MATCH fill-outcome
      filled OF true ENDOF
      ended OF false ENDOF
      late OF false ENDOF
      broken OF false ENDOF
   ;MATCH ;


\ What a transfer that did not deliver bytes means inside a request: a peer that
\ ends the stream partway has sent a request the grammar cannot complete.
: OUTCOME>RESULT ( fill-outcome -- parse-result )
   MATCH fill-outcome
      filled OF OK ENDOF
      ended OF BAD ENDOF
      late OF TOO-LATE ENDOF
      broken OF FAULTED ENDOF
   ;MATCH ;


\ Whether the body stands at the phase.
: BODY-PHASE? ( ^conn body-phase -- bool ) {: rec:^conn phase:body-phase :}
   rec CONN-BODY-STATE @ phase BODY-PHASE-EQ ;


: BODY-REJECTED? ( ^conn -- bool )
   CONN-READ-RESULT @ COMPLETE? 0= ;


: BODY-GOT ( ^conn -- n )
   CONN-BODY-GOT @ ;


\ A body read's window of silence, in ms.
: BODY-WINDOW ( -- n )
   BODY-TIMEOUT-MS @ MATCH option
      some OF ENDOF
      none OF IDLE-MS @ ENDOF
   ;MATCH ;


\ Sets a body read's deadline to its window from now, with no late budget taken.
: RENEW-BODY ( ^conn -- ) {: rec:^conn :}
   rec BODY-WINDOW READ-DEADLINE rec CONN-BODY-DEADLINE ! ;


\ One transfer into the window for a body read, to its deadline.
: BODY-FILL ( ^conn -- fill-outcome ) {: rec:^conn :}
   rec CONN-SERVING @ rec rec CONN-BODY-DEADLINE @ FILL {: outcome:fill-outcome :}
   outcome FILLED? BODY-WINDOW 0<> and rec BODY-REJECTED? 0= and if rec RENEW-BODY then
   outcome ;


\ What a step of the body's framing met: bytes or a line with more of its kind
\ to come, the last of them, or the read's failure.
ENUM body-step more last cut ;ENUM


\ The failure a step met, kept in READ-RESULT.
: STEP-CUT ( parse-result ^conn -- body-step )
   CONN-READ-RESULT !
   construct body-step cut ;


\ Takes what the window holds of the length or chunk, BODY-MOST bytes at most;
\ how many are left of it.
: TAKE-WINDOW ( ^conn -- n ) {: rec:^conn :}
   rec CONN-BODY-LEFT @ {: left:n :}
   left rec AVAIL min rec CONN-BODY-MOST @ min {: take:n :}
   take rec CONN-IN-AT +!
   take rec CONN-BODY-GOT +!
   left take - dup rec CONN-BODY-LEFT ! ;


\ Both framings take the body through the input window; its surplus stays
\ there for a pipelined request.
: TAKE-BODY ( ^conn -- body-step ) {: rec:^conn :}
   rec AVAIL 0= if
      rec COMPACT
      rec BODY-FILL {: outcome:fill-outcome :}
      outcome FILLED? 0= if outcome OUTCOME>RESULT rec STEP-CUT exit then
   then
   rec TAKE-WINDOW 0= if construct body-step last exit then
   construct body-step more ;


: WINDOW-LINE ( ^conn n -- n ) {: rec:^conn start:n :}
   rec IN-U@ 1- {: limit:n :}
   limit start ?do
      rec i CRLF-AT? if i unloop exit then
   loop
   -1 ;


\ What a framing line may take: the request's HEAD-ROOM past its head.
: LINE-ROOM ( ^conn -- n ) {: rec:^conn :}
   rec CONN-METHOD-AT @ HEAD-ROOM + rec BODY-AT@ - ;


\ The offset of the CRLF that ends the next framing line, the window refilled
\ until it holds one. A line longer than LINE-ROOM is malformed.
: ENSURE-LINE ( ^conn -- parse-result n ) {: rec:^conn :}
   0
   begin {: scanned:n :}
      rec rec IN-AT@ scanned + WINDOW-LINE {: at:n :}
      at 0 >= if
         at 2 + rec IN-AT@ - rec LINE-ROOM > if BAD -1 else OK at then exit
      then
      rec COMPACT
      rec AVAIL rec LINE-ROOM >= if BAD -1 exit then
      \ Counted from IN-AT, which COMPACT moves; the last byte is scanned again,
      \ as it may be a CR whose LF the next fill brings.
      rec AVAIL 1- 0 max {: next:n :}
      rec BODY-FILL {: outcome:fill-outcome :}
      outcome FILLED? 0= if outcome OUTCOME>RESULT -1 exit then
      next
   again ;


: SIZE-TAIL? ( ^conn n n -- bool ) {: rec:^conn at:n end:n :}
   rec at end at - TRIM-LEFT {: tail:n left:n :}
   left 0= if true exit then
   rec tail AT-BYTE SEMICOLON = ;


: HEX-SCAN ( ^conn n n -- n ) {: rec:^conn at:n end:n :}
   0
   end at ?do
      rec i AT-BYTE {: value:n c:n :}
      c STR:HEX-DIGIT? 0= if
         rec i end SIZE-TAIL? if value else -1 then unloop exit
      then
      c STR:HEX-DIGIT-VALUE {: digit:n :}
      value MEM-MAX-N digit - HEX-BASE / > if -1 unloop exit then
      value HEX-BASE * digit +
   loop ;


\ A size line is one or more hex digits, optional spaces and tabs, then an
\ extension or the line's end (RFC 9112 7.1); any other line answers -1.
: CHUNK-SIZE ( ^conn n n -- n ) {: rec:^conn at:n end:n :}
   end at <= if -1 exit then
   rec at AT-BYTE STR:HEX-DIGIT? 0= if -1 exit then
   rec at end HEX-SCAN ;


\ A chunk's size line; the last chunk's leaves room for the trailer's lines.
: SIZE-LINE ( ^conn -- body-step ) {: rec:^conn :}
   rec ENSURE-LINE {: outcome:parse-result at:n :}
   outcome COMPLETE? 0= if outcome rec STEP-CUT exit then
   rec rec IN-AT@ at CHUNK-SIZE {: size:n :}
   size 0 < if BAD rec STEP-CUT exit then
   at 2 + rec IN-AT!
   size 0= if MAX-HEADERS rec CONN-BODY-LEFT ! construct body-step last exit then
   size rec CONN-BODY-BOUND @ rec BODY-GOT - > if TOO-MUCH-BODY rec STEP-CUT exit then
   size rec CONN-BODY-LEFT !
   construct body-step more ;


ENUM chunk-close closed cut ;ENUM

\ The CRLF that closes a chunk's data, and nothing else.
: CLOSE-CHUNK ( ^conn -- chunk-close ) {: rec:^conn :}
   rec ENSURE-LINE {: outcome:parse-result at:n :}
   at rec IN-AT@ = if at 2 + rec IN-AT! construct chunk-close closed exit then
   outcome COMPLETE? if BAD else outcome then rec CONN-READ-RESULT !
   construct chunk-close cut ;


\ One trailer line, the empty one the last.
: TRAILER-LINE ( ^conn -- body-step ) {: rec:^conn :}
   rec CONN-BODY-LEFT @ 0= if TOO-MUCH-HEAD rec STEP-CUT exit then
   rec ENSURE-LINE {: outcome:parse-result at:n :}
   outcome COMPLETE? 0= if outcome rec STEP-CUT exit then
   at rec IN-AT@ = {: blank:bool :}
   at 2 + rec IN-AT!
   -1 rec CONN-BODY-LEFT +!
   blank if construct body-step last exit then
   construct body-step more ;


\ A Content-Length's value, -2 unless it is digits whose number a cell holds.
: LENGTH-VALUE ( str -- n ) {: v:str :}
   v STR:DIGITS? 0= if -2 exit then
   v STR:>NUMBER?
   MATCH option
      some OF ENDOF
      none OF -2 ENDOF
   ;MATCH ;


: CONTENT-LENGTH ( ^conn -- n ) {: rec:^conn :}
   rec s" content-length" COUNT-HEADER {: count:n :}
   count 0= if -1 exit then
   count 1 > if -2 exit then
   rec s" content-length" HEADER$ drop LENGTH-VALUE ;


: CHUNKED? ( ^conn -- bool ) {: rec:^conn :}
   rec s" transfer-encoding" HEADER$ {: v:str found:bool :}
   found 0= if false exit then
   v STR:TRIM s" chunked" STR:=CI ;


\ The body framing the head declares, rejected from the headers alone before
\ any handler runs (RFC 9112 6.3): both framings at once or a malformed length
\ is 400, a coding other than chunked 501.
: CHECK-BODY ( ^conn -- parse-result ) {: rec:^conn :}
   rec s" transfer-encoding" HEADER$ nip {: coded:bool :}
   rec CONTENT-LENGTH {: declared:n :}
   coded declared -1 <> and if BAD exit then
   coded if
      rec CHUNKED? 0= if NOT-SUPPORTED exit then
      OK exit
   then
   declared -2 = if BAD exit then
   OK ;


\ A length the head declares past the cap is 413; a chunked head declares none.
: CHECK-LENGTH ( ^conn n -- parse-result ) {: rec:^conn cap:n :}
   rec CONTENT-LENGTH cap > if TOO-MUCH-BODY exit then
   OK ;


\ A head CHECK-BODY passed declares a body when it is chunked or its length is
\ above 0.
: BODY-DECLARED? ( ^conn -- bool ) {: rec:^conn :}
   rec CHUNKED? rec CONTENT-LENGTH 0 > or ;


\ The rest of a head whose first byte the caller proves read.
: READ-HEAD ( TCP4:connection ^conn n -- parse-result )
   {: conn:TCP4:connection rec:^conn deadline:n :}
   rec IN-AT@ {: from:n :}
   from
   begin {: start:n :}
      rec start HEAD-END {: end:n :}
      end 0 >= if
         end from - HEAD-CAP > if TOO-MUCH-HEAD exit then
         end rec BODY-AT!
         end rec IN-AT!
         OK exit
      then
      rec AVAIL HEAD-CAP >= if TOO-MUCH-HEAD exit then
      rec IN-U@ {: scanned:n :}
      conn rec deadline FILL {: outcome:fill-outcome :}
      outcome FILLED? 0= if outcome OUTCOME>RESULT exit then
      scanned 3 - from max
   again ;


\ A handler that goes on in another protocol on its request's connection - a
\ WebSocket upgrade, src/lib/net/ws.f - takes the connection with TAKE-OVER. The
\ connection is on offer only while that handler runs and nothing of its answer
\ has been sent; once taken, its task answers nothing on it and leaves it to the
\ taker.
0 constant KEPT                   \ the connection task's own, as between handlers
1 constant OFFERED                \ a handler is running and may take it
2 constant TAKEN                  \ the handler took it for good

\ The throw that ends a handler whose body read did not complete. The server
\ answers it from READ-RESULT, never as a fault.
E-HTTP-BODY-READ constant E-BODY-READ


\ Sets the body the head declares to be read, held to the selected route's cap.
: BODY-AWAIT ( ^conn n -- ) {: rec:^conn cap:n :}
   cap rec CONN-BODY-BOUND !
   0 rec CONN-BODY-GOT !
   construct body-way unasked rec CONN-BODY-WAY !
   rec BODY-DECLARED? if construct body-phase unread else construct body-phase whole then
   rec CONN-BODY-STATE ! ;


\ RFC 9110 10.1.1: answer 100-continue in HTTP/1.1, ignore it in HTTP/1.0.
: EXPECTS-CONTINUE? ( ^conn -- bool ) {: rec:^conn :}
   rec SLOT-VERSION$ s" HTTP/1.1" STR:= 0= if false exit then
   rec s" expect" HEADER$ {: v:str found:bool :}
   found 0= if false exit then
   v s" 100-continue" STR:=CI ;


\ How a send of an answer's bytes ended: all taken by the OS, given up on a
\ peer that stopped reading, or failed.
ENUM written DERIVE eq sent stalled broken ;ENUM

MEM-MAX-N constant UNCOUNTED        \ above any count: no byte moved has been counted


HB-TARGET-WINDOWS? [if]
\ Winsock does not tell what a peer has acknowledged, so there only a send that
\ moves a byte sets the deadline again.
: UNACKED ( TCP4:connection n -- n ) nip ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ The bytes written that the peer has not acknowledged, or the count last taken
\ when the host rejects the question.
: UNACKED ( TCP4:connection n -- n ) {: conn:TCP4:connection last:n :}
   conn TCP4:UNSENT
   MATCH TCP4:queue-result
      queued OF BLEN>N ENDOF
      failed OF drop last ENDOF
   ;MATCH ;
[then]


: SEND-DEADLINE ( -- n )
   IDLE-MS @ >MS TIME:DEADLINE ;


\ The bytes past the first slice, to the send's deadline. Each slice that leaves
\ some is followed by a TASK:PAUSE, where a halt ends the task.
: SEND-REST ( TCP4:connection str n -- written )
   {: conn:TCP4:connection bytes:str from:n :}
   from SEND-DEADLINE UNCOUNTED
   begin {: at:n deadline:n last:n :}
      TASK:PAUSE
      conn bytes STR:DATA at + bytes STR:LEN at - >str TCP4:SEND-SLICE
      MATCH TCP4:slice-result
         moved OF
            BLEN>N at + {: to:n :}
            to bytes STR:LEN >= if construct written sent exit then
            to SEND-DEADLINE UNCOUNTED
         ENDOF
         empty OF
            mono-ns deadline < if
               at deadline last
            else
               conn last UNACKED {: left:n :}
               left last >= if construct written stalled exit then
               at SEND-DEADLINE left
            then
         ENDOF
         failed OF drop construct written broken exit ENDOF
      ;MATCH
   again ;


\ Most answers go in one slice, which reads no clock of its own.
: WRITE-SPAN ( TCP4:connection str -- written )
   {: conn:TCP4:connection bytes:str :}
   bytes STR:LEN 0= if construct written sent exit then
   conn bytes TCP4:SEND-SLICE
   MATCH TCP4:slice-result
      moved OF
         BLEN>N {: at:n :}
         at bytes STR:LEN >= if construct written sent exit then
         conn bytes at SEND-REST
      ENDOF
      empty OF conn bytes 0 SEND-REST ENDOF
      failed OF drop construct written broken ENDOF
   ;MATCH ;


\ WRITE-SPAN where no access line tells a stalled peer from a failed send.
: WROTE? ( TCP4:connection str -- bool )
   WRITE-SPAN construct written sent WRITTEN-EQ ;


\ The 100 a peer expects, sent: false when its send failed or stalled.
: ANSWER-EXPECT ( ^conn -- bool ) {: rec:^conn :}
   rec EXPECTS-CONTINUE? 0= if true exit then
   rec CONN-SERVING @ s\" HTTP/1.1 100 Continue\r\n\r\n" WROTE? ;


ENUM body-coding sized chunked cut ;ENUM

\ Begins the body's read, its deadline counted from here.
: BEGIN-BODY ( ^conn -- body-coding ) {: rec:^conn :}
   rec ANSWER-EXPECT 0= if
      FAULTED rec CONN-READ-RESULT !
      construct body-coding cut exit
   then
   rec RENEW-BODY
   rec CHUNKED? if construct body-coding chunked exit then
   rec CONTENT-LENGTH rec CONN-BODY-LEFT !
   construct body-coding sized ;


\ The body's framing (RFC 9112 6, 7.1). A step that throws moves nothing, so
\ the next goes on from where it stood; a failed read's result is READ-RESULT.
FSM:DEFINE FRAMING ( ^conn ) body-phase body-step
   IN unread  BEGIN-BODY ( body-coding )
      sized    -  >sized
      chunked  -  >chunk-size
      cut      -  >failed
   IN sized  TAKE-BODY
      more     -  >sized
      last     -  >whole
      cut      -  >failed
   IN chunk-size  SIZE-LINE
      more     -  >chunk-data
      last     -  >trailers
      cut      -  >failed
   IN chunk-data  TAKE-BODY
      more     -  >chunk-data
      last     -  >chunk-end
      cut      -  >failed
   IN chunk-end  CLOSE-CHUNK ( chunk-close )
      closed   -  >chunk-size
      cut      -  >failed
   IN trailers  TRAILER-LINE
      more     -  >trailers
      last     -  >whole
      cut      -  >failed
   FINAL whole   -
   FINAL failed  -
;DEFINE


\ The body's next bytes, n at most and n above 0, where they lie in the window
\ until its next fill; empty once the body is whole or its read failed.
: BODY-NEXT ( ^conn n -- str ) {: rec:^conn most:n :}
   most rec CONN-BODY-MOST !
   rec BODY-GOT {: before:n :}
   rec CONN-BODY-STATE @
   begin
      rec swap FRAMING-STEP {: rests:bool :}
      dup rec CONN-BODY-STATE !
      rests rec BODY-GOT before <> or
   until drop
   rec BODY-GOT before - {: got:n :}
   rec rec IN-AT@ got - got SPAN$ ;


\ A read that failed throws at the ask that met it and at each later one.
: BODY-SOUND ( ^conn -- )
   construct body-phase failed BODY-PHASE? if E-BODY-READ throw then ;


: OFFERED? ( ^conn -- bool )
   CONN-HOLDER @ OFFERED = ;


\ E-STATE for the call named on a request that is not OFFERED?.
: UNOFFERED ( ^conn str -- ) {: rec:^conn call:str :}
   rec CONN-HOLDER @ TAKEN = if call AFTER-TAKEN then
   rec BEGUN? if call AFTER-SENT then
   call s" outside the request's handler; call it in that handler"
   OUT-OF-TURN ;


\ The whole body into its vector, which grows only by bytes received.
: GATHER-BODY ( ^conn -- ) {: rec:^conn :}
   construct body-way gathering rec CONN-BODY-WAY !
   begin
      rec MEM-MAX-N BODY-NEXT {: bytes:str :}
      bytes STR:LEN 0<>
   while
      bytes rec BODY-APPEND
   repeat
   rec BODY-SOUND
   construct body-way gathered rec CONN-BODY-WAY ! ;


\ Reads the body on the first ask, from the request's own task inside its
\ handler; a later ask finds it whole or throws again.
: BODY-READY ( ^conn -- ) {: rec:^conn :}
   rec OFFERED? 0= if rec s" HTTP:BODY$" UNOFFERED then
   rec CONN-BODY-WAY @ MATCH body-way
      unasked OF rec GATHER-BODY ENDOF
      pieces OF
         s" HTTP:BODY$ after HTTP:READ; take a request's body by one of them"
         E-STATE REASON:THROW
      ENDOF
      gathering OF E-BODY-READ throw ENDOF
      gathered OF ENDOF
   ;MATCH ;


: READ-AFTER-BODY ( -- )
   s" HTTP:READ after HTTP:BODY$; take a request's body by one of them"
   E-STATE REASON:THROW ;


\ The handler takes the body in pieces from here on.
: BY-PIECES ( ^conn -- ) {: rec:^conn :}
   rec OFFERED? 0= if rec s" HTTP:READ" UNOFFERED then
   rec CONN-BODY-WAY @ MATCH body-way
      unasked OF construct body-way pieces rec CONN-BODY-WAY ! ENDOF
      pieces OF ENDOF
      gathering OF READ-AFTER-BODY ENDOF
      gathered OF READ-AFTER-BODY ENDOF
   ;MATCH ;


\ A query pair's name and value; a pair with no "=" has the empty value.
: PAIR ( str -- str str )
   {: s:str :}
   s EQUALS STR:INDEX-OF MATCH option
      none OF s s STR:DATA s STR:LEN + 0 >str ENDOF
      some OF
         IDX>N {: at:n :}
         s STR:DATA at >str
         s STR:DATA at + 1+ s STR:LEN at - 1- >str
      ENDOF
   ;MATCH ;


\ The Cookie pair from START, blanks before it skipped: name, value, the next
\ pair's start, whether one was there; a pair with no "=" is a nameless value.
: COOKIE-NEXT ( str n -- str str n bool )
   {: h:str start:n :}
   h SEMICOLON start STR:SPLIT-NEXT {: part:str next:n found:bool :}
   part STR:LTRIM {: s:str :}
   s EQUALS STR:INDEX-OF MATCH option
      none OF s STR:DATA 0 >str s ENDOF
      some OF
         IDX>N {: at:n :}
         s STR:DATA at >str
         s STR:DATA at + 1+ s STR:LEN at - 1- >str
      ENDOF
   ;MATCH next found ;


public

: METHOD$ ( request -- str )
   CONN-OF-REQUEST SLOT-METHOD$ ;


: PATH$ ( request -- str )
   CONN-OF-REQUEST SLOT-PATH$ ;


: QUERY$ ( request -- str )
   CONN-OF-REQUEST SLOT-QUERY$ ;


\ Appends to the vector the value of the query's first name=value pair whose
\ name is the given one and answers true; false, appending nothing, when no
\ pair has it. Names and values decode as a web form; a pair with no "=" has
\ the empty value. The parser checked every escape (ESCAPES-OK?), so each one
\ decodes.
: PARAM+ ( request str ^VEC:vector<u8> -- bool )
   {: subject:request key:str v:^ :}
   subject QUERY$ {: q:str :}
   0 begin {: start:n :}
      q AMPERSAND start STR:SPLIT-NEXT {: part:str next:n found:bool :}
      found 0= if false exit then
      part PAIR {: name:str value:str :}
      name key URI:FORM= if value v URI:FORM-DECODE+ true exit then
      next
   again ;


\ The version as sent: `HTTP/1.1`, `HTTP/1.0`.
: VERSION$ ( request -- str )
   CONN-OF-REQUEST SLOT-VERSION$ ;


\ The body is read off the connection the first time BODY$ asks, inside the
\ request's own handler, and every later ask returns the same bytes.
\ A read that does not complete throws out of the handler, and the request is
\ answered with that read's rejection (413, 400, or 408 when its deadline
\ passed) whatever the handler set, or not at all when the connection failed.
\ Asked from another task it is E-HANDLE; after the handler, its TAKE-OVER, the
\ first send of its WRITEs or a READ, E-STATE. A body the handler never asked
\ for is read and dropped before its answer, but one that does not come whole,
\ or that its peer holds for a 100 it was not sent, closes the connection after
\ the answer.
: BODY$ ( request -- str )
   CONN-OF-REQUEST {: rec:^conn :}
   rec BODY-READY
   rec SLOT-BODY$ ;


\ The body's next bytes into the front of the span, and how many: 0 at the
\ body's end and at every call after it, and for an empty span. It waits only
\ while it has no byte to give, never to fill the span. It fails as BODY$ does,
\ at every call from the one that met the failure on; after a BODY$ it is
\ E-STATE. What the handler leaves unread is dropped as for BODY$.
: READ ( request SPAN:span<u8> -- n ) {: subject:request room :}
   subject CONN-OF-REQUEST {: rec:^conn :}
   rec BY-PIECES
   room SPAN:LEN {: most:n :}
   most 0= if s" " else rec most BODY-NEXT then {: bytes:str :}
   rec BODY-SOUND
   bytes room SPAN:COPY
   bytes STR:LEN ;


\ The status a body read that did not complete answers with, 413, 400, or 408
\ when its deadline passed; 0 when it completed or was never asked for, or the
\ connection failed.
: BODY-REJECTION ( request -- n )
   CONN-OF-REQUEST CONN-READ-RESULT @ BODY-STATUS ;


: HEADER-OF$ ( request str -- str bool ) {: subject:request name:str :}
   subject CONN-OF-REQUEST name HEADER$ ;


\ A header whose value is trusted is read only when exactly one arrived.
: HEADER-COUNT-OF ( request str -- n ) {: subject:request name:str :}
   subject CONN-OF-REQUEST name COUNT-HEADER ;


\ The value, as sent, of the first cookie of that name in the one Cookie header:
\ name=value pairs split at ";", leading spaces and tabs skipped, names compared
\ exactly. False with no such cookie, no Cookie header, or more than one.
: COOKIE-OF$ ( request str -- str bool ) {: subject:request key:str :}
   subject s" cookie" HEADER-COUNT-OF 1 <> if key STR:DATA 0 >str false exit then
   subject s" cookie" HEADER-OF$ drop {: h:str :}
   0 begin {: start:n :}
      h start COOKIE-NEXT {: name:str value:str next:n found:bool :}
      found 0= if h STR:DATA 0 >str false exit then
      name key STR:= if value true exit then
      next
   again ;


\ True once the peer closed its sending side or the connection failed, bytes it
\ sent before and the handler has not read notwithstanding; a client that shut
\ only its sending side and still reads answers true too, and a peer that
\ vanished without closing answers false. One poll that neither waits nor takes
\ a byte; the server acts on nothing, so stopping is the handler's. E-HANDLE
\ from another task or for a stale request, E-STATE after TAKE-OVER, or outside
\ its handler unless the first send of its answer's WRITEs has gone.
: CLIENT-GONE? ( request -- bool )
   CONN-OF-REQUEST {: rec:^conn :}
   rec BEGUN? rec OFFERED? or 0= if
      rec s" HTTP:CLIENT-GONE?" UNOFFERED
   then
   rec CONN-SERVING @ TCP4:HUNG-UP? ;


\ Whether the request came over the unix socket HTTP:config's unix names.
: UNIX? ( request -- bool )
   CONN-OF-REQUEST CONN-UNIX @ ;


;package
