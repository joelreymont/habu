\ http-request.f - one HTTP/1.1 request read off a connection into a worker's
\ slot. Every span the parser records addresses the slot's own input buffer and
\ lives until the worker starts the next request.
\ The head is read before the handler runs; the body only when the handler
\ first asks for it (BODY$). Limits are answered, not thrown: a head past
\ HEAD-CAP is 431, a body past the route or server cap is 413, a transfer coding
\ other than chunked is 501, and anything the grammar rejects is 400.
\ DEADLINES. HTTP's START deadline bounds each head; a configured body timeout
\ starts at the handler's first BODY$, otherwise that same deadline also bounds
\ the body. Before its deadline a fill reads what the
\ socket holds, serving a pending TASK:HALT, and waits in AIO
\ only when it holds nothing. Past it WAIT-READABLE asks once without waiting,
\ and the first fill to find it passed takes the bytes then queued as the late
\ budget against that deadline: every later fill reads at most what is left of
\ it, however late it comes. The request is late once nothing is readable or
\ the budget is spent.
\ STOP. A fill reads STOPPING? first and after every wait, and no wait lasts
\ past STOP-READ-MS: once a stop is raised the request ends unserved (CLOSED),
\ however far off its deadline, past the parse of at most one window (IN-CAP).
require src/lib/net/http-arena.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/net/tcp4.f
require src/lib/num-types.f
require src/lib/span.f
require src/lib/task.f
require src/lib/uri.f
require src/lib/vector.f

package HTTP

private

\ How one request ended: complete, rejected with a status (400, 431, 413, 501),
\ or over before it was whole or answered (the peer left, the idle deadline
\ passed, the connection failed, a stop was raised).
SUMTYPE parse-result
   VARIANT complete ;VARIANT
   VARIANT malformed ;VARIANT
   VARIANT head-too-large ;VARIANT
   VARIANT body-too-large ;VARIANT
   VARIANT unsupported ;VARIANT
   VARIANT ended ;VARIANT
   VARIANT late ;VARIANT
   VARIANT broken ;VARIANT
;SUMTYPE


: COMPLETE? ( parse-result -- bool )
   MATCH parse-result
      complete OF true ENDOF
      malformed OF false ENDOF
      head-too-large OF false ENDOF
      body-too-large OF false ENDOF
      unsupported OF false ENDOF
      ended OF false ENDOF
      late OF false ENDOF
      broken OF false ENDOF
   ;MATCH ;


\ The status a rejected request is answered with; a result nothing answers
\ (the peer left, or the connection failed) has no status.
: REJECTION-STATUS ( parse-result -- n )
   MATCH parse-result
      complete OF 0 ENDOF
      malformed OF 400 ENDOF
      head-too-large OF 431 ENDOF
      body-too-large OF 413 ENDOF
      unsupported OF 501 ENDOF
      ended OF 0 ENDOF
      late OF 0 ENDOF
      broken OF 0 ENDOF
   ;MATCH ;


ENUM fill-outcome filled ended late broken stopped ;ENUM

CAST: BLEN>N ( NUM:byte-len -- n )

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
1000000 constant NS-PER-MS
16 constant HEX-BASE


: OK ( -- parse-result )          construct parse-result complete ;
: BAD ( -- parse-result )         construct parse-result malformed ;
: TOO-MUCH-HEAD ( -- parse-result ) construct parse-result head-too-large ;
: TOO-MUCH-BODY ( -- parse-result ) construct parse-result body-too-large ;
: NOT-SUPPORTED ( -- parse-result ) construct parse-result unsupported ;
: CLOSED ( -- parse-result )      construct parse-result ended ;
: TOO-LATE ( -- parse-result )    construct parse-result late ;
: FAULTED ( -- parse-result )     construct parse-result broken ;


: FLAG>N ( bool -- n )
   if 1 else 0 then ;


: AT-BYTE ( n n -- n ) {: idx:n at:n :}
   idx IN-BUF at SPAN:U8@ ;


: SPAN$ ( n n n -- str ) {: idx:n at:n len:n :}
   idx IN-BUF at len SPAN:SUB SPAN:$ ;


SCRATCH-VARIABLE STOPPING           \ raised by STOP (src/lib/net/http.f)
$C8 constant STOP-READ-MS         \ the longest the listener's pause or a waiting worker goes without reading the stop flag

public

\ True once a stop has been asked for, which is when a handler that took its
\ connection over is to end the protocol it speaks there and return, and when a
\ read of a request ends that request unserved (FILL).
: STOPPING? ( -- bool )
   STOPPING atomic@ 0 <> ;

private


: DEADLINE-AT ( n -- n ) {: ms:n :}
   mono-ns {: now:n :}
   ms MEM-MAX-N now - NS-PER-MS / > if MEM-MAX-N exit then
   now ms NS-PER-MS * + ;


-1 constant UNTAKEN                 \ the late budget before a read finds the deadline passed

\ A slot's next deadline, ms from now, with no late budget taken against it.
: READ-DEADLINE ( n n -- n ) {: idx:n ms:n :}
   UNTAKEN idx LATE-LEFT!
   ms DEADLINE-AT ;


\ What is left of the request's deadline, as the timed poll takes it: a
\ deadline already passed asks the question once without waiting. A part of a
\ millisecond counts as a whole one, so a poll that answers idle has outlasted
\ the deadline.
: REMAINING ( n -- ms ) {: deadline:n :}
   deadline mono-ns - {: left:n :}
   left 0 <= if 0 >MS exit then
   left NS-PER-MS /mod {: part:n whole:n :}
   part 0 > if whole 1+ >MS exit then
   whole >MS ;


\ Waits in the task's own AIO queue until the peer speaks or the deadline
\ passes.
: WAIT-READABLE ( TCP4:connection n -- bool )
   {: conn:TCP4:connection deadline:n :}
   conn deadline REMAINING TCP4:READABLE-WITHIN?
   MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF drop true ENDOF
   ;MATCH ;


\ Counts a transfer into the window, and off the late budget once one is taken.
: TOOK ( n n -- ) {: got:n idx:n :}
   idx IN-U@ got + idx IN-U!
   idx LATE-LEFT@ {: left:n :}
   left UNTAKEN = if exit then
   left got - idx LATE-LEFT! ;


\ Consumed bytes are dropped, but the head the handler still reads is not: the
\ stream window starts where the current head ends.
: COMPACT ( n -- ) {: idx:n :}
   idx HEAD-U@ {: base:n :}
   idx IN-AT@ base <= if exit then
   idx IN-U@ idx IN-AT@ - {: left:n :}
   idx IN-BUF idx IN-AT@ left SPAN:SUB SPAN:$ idx IN-BUF base SPAN:SKIP SPAN:COPY
   base idx IN-AT!
   base left + idx IN-U! ;


\ The free tail of the slot's input buffer, at most what is left of a late
\ budget once one is taken.
: READ-SPAN ( n -- ^u8 NUM:byte-len ) {: idx:n :}
   IN-CAP idx IN-U@ - {: room:n :}
   idx LATE-LEFT@ {: left:n :}
   left UNTAKEN = if room else room left min then {: want:n :}
   idx IN-BUF idx IN-U@ want SPAN:SUB SPAN:$ str>
   TCP4:TRANSFER-BYTES ;


: READ-INTO ( TCP4:connection n -- fill-outcome ) {: conn:TCP4:connection idx:n :}
   conn idx READ-SPAN TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N idx TOOK construct fill-outcome filled ENDOF
      closed OF drop construct fill-outcome ended ENDOF
      failed OF drop construct fill-outcome broken ENDOF
   ;MATCH ;


\ The late budget against the deadline the slot's reads run to: the bytes the
\ socket holds (FIONREAD) when a read first finds that deadline passed, taken
\ once. False when the socket cannot say.
: TAKE-BUDGET ( TCP4:connection n -- bool ) {: conn:TCP4:connection idx:n :}
   idx LATE-LEFT@ UNTAKEN <> if true exit then
   conn TCP4:UNREAD
   MATCH TCP4:queue-result
      queued OF BLEN>N idx LATE-LEFT! true ENDOF
      failed OF drop false ENDOF
   ;MATCH ;

\ Waits in STOP-READ-MS turns until the peer speaks, the deadline passes or a
\ stop is raised, reading STOPPING? after each turn: a turn that ends readable
\ after a stop takes no late budget.
: WAIT-FILL ( TCP4:connection n n -- fill-outcome ) {: conn:TCP4:connection idx:n deadline:n :}
   begin
      conn STOP-READ-MS DEADLINE-AT deadline min WAIT-READABLE
      STOPPING? if drop construct fill-outcome stopped exit then
      dup 0= mono-ns deadline >= and if drop construct fill-outcome late exit then
   until
   mono-ns deadline >= if
      conn idx TAKE-BUDGET 0= if construct fill-outcome broken exit then
      idx LATE-LEFT@ 0= if construct fill-outcome late exit then
   then
   conn idx READ-INTO ;


\ The read did not wait, so no AIO wait has served a pending TASK:HALT.
: COUNT-READ ( NUM:byte-len n -- ) {: got:NUM:byte-len idx:n :}
   got BLEN>N idx TOOK TASK:HALT-DUE? if TASK:PAUSE then ;


\ One transfer into the slot's window; the caller proves there is room for it.
\ Its deadlines and late budget: the file's header.
: FILL ( TCP4:connection n n -- fill-outcome ) {: conn:TCP4:connection idx:n deadline:n :}
   idx IN-U@ IN-CAP >= if E-CAPACITY throw then
   STOPPING? if construct fill-outcome stopped exit then
   mono-ns deadline >= if conn idx deadline WAIT-FILL exit then
   conn idx READ-SPAN TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF
         idx COUNT-READ
         construct fill-outcome filled
      ENDOF
      closed OF drop construct fill-outcome ended ENDOF
      empty OF conn idx deadline WAIT-FILL ENDOF
      failed OF drop construct fill-outcome broken ENDOF
   ;MATCH ;


ENUM first-read taken empty closed failed ;ENUM

\ One read into a window the caller proves empty.
: READ-FIRST ( TCP4:connection n n -- first-read ) {: conn:TCP4:connection idx:n deadline:n :}
   mono-ns deadline >= if construct first-read empty exit then
   conn idx READ-SPAN TCP4:TRY-READ
   MATCH TCP4:try-read-result
      data OF idx COUNT-READ construct first-read taken ENDOF
      closed OF drop construct first-read closed ENDOF
      empty OF construct first-read empty ENDOF
      failed OF drop construct first-read failed ENDOF
   ;MATCH ;


: AVAIL ( n -- n ) {: idx:n :}
   idx IN-U@ idx IN-AT@ - ;


: CRLF-AT? ( n n -- bool ) {: idx:n at:n :}
   at 1+ idx IN-U@ >= if false exit then
   idx at AT-BYTE CR <> if false exit then
   idx at 1+ AT-BYTE LF = ;


\ The offset just past the blank line that ends the head, or -1 while it is
\ absent, scanning from the given offset. READ-HEAD resumes three bytes before
\ the end of the window it last scanned, where a blank line a fill completes can
\ begin, so a head that arrives a byte at a time is scanned in linear time.
: HEAD-END ( n n -- n )
   {: idx:n start:n :}
   idx IN-U@ 3 - {: limit:n :}
   limit 1+ start ?do
      idx i CRLF-AT? if
         idx i 2 + CRLF-AT? if i 4 + unloop exit then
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


: TOKEN? ( n n n -- bool ) {: idx:n at:n len:n :}
   len 0 <= if false exit then
   len 0 ?do
      idx at i + AT-BYTE TOKEN-BYTE? 0= if false unloop exit then
   loop
   true ;


\ Percent escapes are validated once, here, so a route that decodes a bound
\ segment later can trust every escape it meets.
: ESCAPES-OK? ( n n n -- bool ) {: idx:n at:n len:n :}
   len 0 ?do
      idx at i + AT-BYTE PERCENT = if
         i 2 + len >= if false unloop exit then
         idx at i + 1+ AT-BYTE STR:HEX-DIGIT? 0= if false unloop exit then
         idx at i + 2 + AT-BYTE STR:HEX-DIGIT? 0= if false unloop exit then
      then
   loop
   true ;


: BYTE-INDEX ( n n n n -- n ) {: idx:n at:n len:n c:n :}
   len 0 ?do
      idx at i + AT-BYTE c = if i unloop exit then
   loop
   -1 ;


: TRIM-LEFT ( n n n -- n n ) {: idx:n at:n len:n :}
   len 0 <= if at len exit then
   idx at AT-BYTE {: c:n :}
   c SP <> c TAB <> and if at len exit then
   idx at 1+ len 1- RECURSE ;


: TRIM-RIGHT ( n n n -- n n ) {: idx:n at:n len:n :}
   len 0 <= if at len exit then
   idx at len + 1- AT-BYTE {: c:n :}
   c SP <> c TAB <> and if at len exit then
   idx at len 1- RECURSE ;


: TRIM-OWS ( n n n -- n n ) {: idx:n at:n len:n :}
   idx at len TRIM-LEFT {: la:n ll:n :}
   idx la ll TRIM-RIGHT ;


: LINE-END ( n n -- n ) {: idx:n at:n :}
   idx HEAD-U@ 1- {: limit:n :}
   limit at ?do
      idx i CRLF-AT? if i unloop exit then
   loop
   -1 ;


: VERSION-OK? ( n n n -- bool ) {: idx:n at:n len:n :}
   idx at len SPAN$ s" HTTP/1.1" STR:= if true exit then
   idx at len SPAN$ s" HTTP/1.0" STR:= ;


: SPLIT-TARGET ( n n n -- ) {: idx:n at:n len:n :}
   idx at len QUESTION BYTE-INDEX {: mark:n :}
   mark 0 < if
      at len idx PATH!
      at len + 0 idx QUERY!
      exit
   then
   at mark idx PATH!
   at mark + 1+ len mark - 1- idx QUERY! ;


: TARGET-OK? ( n n n -- bool ) {: idx:n at:n len:n :}
   len 0 <= if false exit then
   idx at AT-BYTE SLASH <> if false exit then
   idx at len ESCAPES-OK? ;


\ METHOD SP TARGET SP VERSION: two spaces exactly, and a version this server
\ speaks. A third space leaves the version unequal to either spelling.
: PARSE-REQUEST-LINE ( n n -- bool ) {: idx:n end:n :}
   idx 0 end SP BYTE-INDEX {: first:n :}
   first 1 < if false exit then
   idx first 1+ end first - 1- SP BYTE-INDEX {: gap:n :}
   gap 1 < if false exit then
   first 1+ gap + {: second:n :}
   idx 0 first TOKEN? 0= if false exit then
   idx first 1+ second first - 1- TARGET-OK? 0= if false exit then
   idx second 1+ end second - 1- VERSION-OK? 0= if false exit then
   0 first idx METHOD!
   idx first 1+ second first - 1- SPLIT-TARGET
   second 1+ end second - 1- idx VERSION!
   true ;


\ RFC 9110 5.5: a recipient rejects a field value that holds a CR, an LF or a
\ NUL, since a peer that ends a line at a bare LF reads a different request.
: VALUE-BYTES-OK? ( n n n -- bool ) {: idx:n at:n len:n :}
   len 0 ?do
      idx at i + AT-BYTE {: byte:n :}
      byte CR = byte LF = or byte 0= or if false unloop exit then
   loop
   true ;


\ name ":" OWS value OWS, with no space before the colon, no obsolete fold, and
\ no CR, LF or NUL in the value.
: PARSE-HEADER ( n n n -- bool ) {: idx:n at:n end:n :}
   idx at AT-BYTE SP = idx at AT-BYTE TAB = or if false exit then
   idx at end at - COLON BYTE-INDEX {: mark:n :}
   mark 1 < if false exit then
   idx at mark TOKEN? 0= if false exit then
   idx at mark + 1+ end at - mark - 1- TRIM-OWS {: va:n vl:n :}
   idx va vl VALUE-BYTES-OK? 0= if false exit then
   at mark va vl idx HEADER+
   true ;


: PARSE-HEADERS-FROM ( n n -- parse-result ) {: idx:n at:n :}
   idx at LINE-END {: end:n :}
   end 0 < if BAD exit then
   end at = if OK exit then
   idx HEADER-N@ MAX-HEADERS >= if TOO-MUCH-HEAD exit then
   idx at end PARSE-HEADER 0= if BAD exit then
   idx end 2 + RECURSE ;


: PARSE-HEAD ( n -- parse-result ) {: idx:n :}
   idx 0 LINE-END {: end:n :}
   end 0 < if BAD exit then
   idx end PARSE-REQUEST-LINE 0= if BAD exit then
   idx end 2 + PARSE-HEADERS-FROM ;


: HEADER-MATCH ( n n str -- n ) {: idx:n at:n name:str :}
   at idx HEADER-N@ >= if -1 exit then
   idx at HEADER-NAME$ name STR:=CI if at exit then
   idx at 1+ name RECURSE ;


: FIND-HEADER ( n str -- n ) {: idx:n name:str :}
   idx 0 name HEADER-MATCH ;


: COUNT-FROM ( n n str -- n ) {: idx:n at:n name:str :}
   at idx HEADER-N@ >= if 0 exit then
   idx at 1+ name RECURSE {: rest:n :}
   idx at HEADER-NAME$ name STR:=CI if rest 1+ exit then
   rest ;


: COUNT-HEADER ( n str -- n ) {: idx:n name:str :}
   idx 0 name COUNT-FROM ;


: HEADER$ ( n str -- str bool ) {: idx:n name:str :}
   idx name FIND-HEADER {: at:n :}
   at 0 < if idx 0 0 SPAN$ false exit then
   idx at HEADER-VALUE$ true ;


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
   {: s:str test :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ test execute 0= if false unloop exit then
   loop
   true ;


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
: HOST-OK? ( n -- bool )
   {: idx:n :}
   idx s" host" COUNT-HEADER {: count:n :}
   count 1 > if false exit then
   count 0= if idx SLOT-VERSION$ s" HTTP/1.0" STR:= exit then
   idx s" host" HEADER$ drop HOST-VALUE? ;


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

: KEEP-ALIVE-DEFAULT ( n -- bool ) {: idx:n :}
   idx SLOT-VERSION$ s" HTTP/1.1" STR:= ;


: DECIDE-KEEP-ALIVE ( n -- ) {: idx:n :}
   idx KEEP-ALIVE-DEFAULT {: alive:bool :}
   idx s" connection" HEADER$ {: v:str found:bool :}
   found 0= if alive FLAG>N idx KEEP-ALIVE! exit then
   v s" close" LIST-HAS? if 0 idx KEEP-ALIVE! exit then
   v s" keep-alive" LIST-HAS? if 1 idx KEEP-ALIVE! exit then
   alive FLAG>N idx KEEP-ALIVE! ;


: FILLED? ( fill-outcome -- bool )
   MATCH fill-outcome
      filled OF true ENDOF
      ended OF false ENDOF
      late OF false ENDOF
      broken OF false ENDOF
      stopped OF false ENDOF
   ;MATCH ;


: ENDED? ( fill-outcome -- bool )
   MATCH fill-outcome
      filled OF false ENDOF
      ended OF true ENDOF
      late OF false ENDOF
      broken OF false ENDOF
      stopped OF false ENDOF
   ;MATCH ;


\ What a transfer that did not deliver bytes means inside a request: a peer that
\ ends the stream mid-body has sent a request the grammar cannot complete; a
\ stop ends it unanswered.
: OUTCOME>RESULT ( fill-outcome -- parse-result )
   MATCH fill-outcome
      filled OF OK ENDOF
      ended OF BAD ENDOF
      late OF TOO-LATE ENDOF
      broken OF FAULTED ENDOF
      stopped OF CLOSED ENDOF
   ;MATCH ;


: TAKE-WINDOW ( n n -- ) {: idx:n end:n :}
   end idx BODY-U@ - idx AVAIL min {: take:n :}
   take 0 <= if exit then
   idx IN-BUF idx IN-AT@ take SPAN:SUB SPAN:$ idx BODY-APPEND
   idx IN-AT@ take + idx IN-AT! ;


\ Both body framings append through the input window. Its surplus stays there
\ for a pipelined request, while BUF grows only with bytes actually received.
: PUMP-BODY ( TCP4:connection n n n -- parse-result )
   {: conn:TCP4:connection idx:n end:n deadline:n :}
   begin
      idx BODY-U@ end >= if OK exit then
      idx AVAIL 0 > if
         idx end TAKE-WINDOW
      else
         idx COMPACT
         conn idx deadline FILL {: outcome:fill-outcome :}
         outcome FILLED? 0= if outcome OUTCOME>RESULT exit then
      then
   again ;


: WINDOW-LINE ( n -- n ) {: idx:n :}
   idx IN-U@ 1- {: limit:n :}
   limit idx IN-AT@ ?do
      idx i CRLF-AT? if i unloop exit then
   loop
   -1 ;


\ The offset of the CRLF that ends the next framing line, with the window
\ refilled until it holds one. A line that cannot fit the window is malformed.
: ENSURE-LINE ( TCP4:connection n n -- parse-result n )
   {: conn:TCP4:connection idx:n deadline:n :}
   begin
      idx WINDOW-LINE {: at:n :}
      at 0 >= if OK at exit then
      idx COMPACT
      idx IN-U@ IN-CAP >= if BAD -1 exit then
      conn idx deadline FILL {: outcome:fill-outcome :}
      outcome FILLED? 0= if outcome OUTCOME>RESULT -1 exit then
   again ;


: SIZE-TAIL? ( n n n -- bool ) {: idx:n at:n end:n :}
   at end >= if true exit then
   idx at AT-BYTE {: c:n :}
   c SEMICOLON = if true exit then
   c SP = c TAB = or 0= if false exit then
   idx at 1+ end RECURSE ;


: HEX-SCAN ( n n n n -- n ) {: idx:n at:n end:n value:n :}
   at end >= if value exit then
   idx at AT-BYTE {: c:n :}
   c STR:HEX-DIGIT? 0= if idx at end SIZE-TAIL? if value else -1 then exit then
   c STR:HEX-DIGIT-VALUE {: digit:n :}
   value MEM-MAX-N digit - HEX-BASE / > if -1 exit then
   value HEX-BASE * digit + {: next:n :}
   idx at 1+ end next RECURSE ;


\ A size line is one or more hex digits, optional spaces and tabs, then an
\ extension or the line's end (RFC 9112 7.1); any other line answers -1.
: CHUNK-SIZE ( n n n -- n ) {: idx:n at:n end:n :}
   end at <= if -1 exit then
   idx at AT-BYTE STR:HEX-DIGIT? 0= if -1 exit then
   idx at end 0 HEX-SCAN ;


\ The CRLF that closes a chunk's data, and nothing else.
: EXPECT-CRLF ( TCP4:connection n n -- parse-result )
   {: conn:TCP4:connection idx:n deadline:n :}
   conn idx deadline ENSURE-LINE {: outcome:parse-result at:n :}
   outcome COMPLETE? 0= if outcome exit then
   at idx IN-AT@ <> if BAD exit then
   at 2 + idx IN-AT!
   OK ;


: READ-TRAILERS ( TCP4:connection n n -- parse-result )
   {: conn:TCP4:connection idx:n deadline:n :}
   MAX-HEADERS 0 ?do
      conn idx deadline ENSURE-LINE {: outcome:parse-result at:n :}
      outcome COMPLETE? 0= if outcome unloop exit then
      at idx IN-AT@ = if at 2 + idx IN-AT! OK unloop exit then
      at 2 + idx IN-AT!
   loop
   TOO-MUCH-HEAD ;


: READ-CHUNKED ( TCP4:connection n n n -- parse-result )
   {: conn:TCP4:connection idx:n deadline:n cap:n :}
   begin
      conn idx deadline ENSURE-LINE {: outcome:parse-result at:n :}
      outcome COMPLETE? 0= if outcome exit then
      idx idx IN-AT@ at CHUNK-SIZE {: size:n :}
      size 0 < if BAD exit then
      at 2 + idx IN-AT!
      size 0= if conn idx deadline READ-TRAILERS exit then
      size cap idx BODY-U@ - > if TOO-MUCH-BODY exit then
      conn idx idx BODY-U@ size + deadline PUMP-BODY {: moved:parse-result :}
      moved COMPLETE? 0= if moved exit then
      conn idx deadline EXPECT-CRLF {: closed:parse-result :}
      closed COMPLETE? 0= if closed exit then
   again ;


: CONTENT-LENGTH ( n -- n ) {: idx:n :}
   idx s" content-length" COUNT-HEADER {: count:n :}
   count 0= if -1 exit then
   count 1 > if -2 exit then
   idx s" content-length" HEADER$ drop {: v:str :}
   v STR:LEN 0= if -2 exit then
   v STR:DIGITS? 0= if -2 exit then
   v STR:>NUMBER?
   MATCH option
      some OF ENDOF
      none OF -2 ENDOF
   ;MATCH ;


: CHUNKED? ( n -- bool ) {: idx:n :}
   idx s" transfer-encoding" HEADER$ {: v:str found:bool :}
   found 0= if false exit then
   v STR:TRIM s" chunked" STR:=CI ;


\ The body framing the head declares, rejected from the headers alone before
\ any handler runs (RFC 9112 6.3): both framings at once or a malformed length
\ is 400, a coding other than chunked 501, a length over the cap 413.
: CHECK-BODY ( n n -- parse-result ) {: idx:n cap:n :}
   idx s" transfer-encoding" HEADER$ nip {: coded:bool :}
   idx CONTENT-LENGTH {: declared:n :}
   coded declared -1 <> and if BAD exit then
   coded if
      idx CHUNKED? 0= if NOT-SUPPORTED exit then
      OK exit
   then
   declared -2 = if BAD exit then
   declared cap > if TOO-MUCH-BODY exit then
   OK ;


\ A head CHECK-BODY passed declares a body when it is chunked or its length is
\ above 0.
: BODY-DECLARED? ( n -- bool ) {: idx:n :}
   idx CHUNKED? idx CONTENT-LENGTH 0 > or ;


\ The body a head CHECK-BODY passed declares; the chunk sizes, known only while
\ reading, are held to the cap here.
: READ-BODY ( TCP4:connection n n n -- parse-result )
   {: conn:TCP4:connection idx:n deadline:n cap:n :}
   idx CHUNKED? if conn idx deadline cap READ-CHUNKED exit then
   conn idx idx CONTENT-LENGTH deadline PUMP-BODY ;


: READ-HEAD ( TCP4:connection n n -- parse-result )
   {: conn:TCP4:connection idx:n deadline:n :}
   0
   begin {: start:n :}
      idx start HEAD-END {: end:n :}
      end 0 >= if
         end HEAD-CAP > if TOO-MUCH-HEAD exit then
         end idx HEAD-U!
         end idx IN-AT!
         OK exit
      then
      idx IN-U@ {: scanned:n :}
      scanned HEAD-CAP >= if TOO-MUCH-HEAD exit then
      conn idx deadline FILL {: outcome:fill-outcome :}
      outcome FILLED? 0= if
         outcome ENDED? if
            idx IN-U@ 0= if CLOSED else BAD then exit
         then
         outcome OUTCOME>RESULT exit
      then
      scanned 3 - 0 max
   again ;


\ A handler that goes on in another protocol on its request's connection - a
\ WebSocket upgrade, src/lib/net/ws.f - takes the connection with TAKE-OVER. The
\ connection is on offer only while that handler runs; once taken, the worker
\ answers nothing on it and leaves it to the taker.
0 constant KEPT                   \ the worker's own, as between handlers
1 constant OFFERED                \ a handler is running and may take it
2 constant TAKEN                  \ the handler took it for good

MAX-WORKERS TYPED-BUFFER HOLDER n SCRATCH-ONLY


\ The connection each worker is serving, live from SERVE-CONNECTION's entry
\ until its close or until a handler takes it (TAKE-OVER): what TAKE-OVER
\ hands that handler, what a handler's body read reads from, and what the
\ worker's exit closes when a stop killed it before that close
\ (RUN-EXIT-HOOKS).
MAX-WORKERS TYPED-BUFFER SERVING TCP4:connection SCRATCH-ONLY
MAX-WORKERS TYPED-BUFFER SERVING-LIVE n SCRATCH-ONLY


\ How the request's read ended: its head's when READ-REQUEST returns, then its
\ body's once its handler has asked for that.
MAX-WORKERS TYPED-BUFFER READ-RESULT parse-result SCRATCH-ONLY

\ How far the request's body has been read: none of it, a read begun that did
\ not complete, or all of it. A request that declares no body starts whole.
0 constant UNREAD
1 constant READING
2 constant WHOLE

MAX-WORKERS TYPED-BUFFER BODY-STATE n SCRATCH-ONLY
MAX-WORKERS TYPED-BUFFER BODY-BOUND n SCRATCH-ONLY \ the selected route's body cap
MAX-WORKERS TYPED-BUFFER REQUEST-DEADLINE n SCRATCH-ONLY

\ The throw that ends a handler whose body read did not complete. The server
\ answers it from READ-RESULT, never as a fault.
E-HTTP-BODY-READ constant E-BODY-READ


\ What the body read needs once the handler asks: the request's deadline and
\ the selected route's cap.
: BODY-AWAIT ( n n n -- ) {: idx:n deadline:n cap:n :}
   deadline idx REQUEST-DEADLINE !
   cap idx BODY-BOUND !
   idx BODY-DECLARED? if UNREAD else WHOLE then idx BODY-STATE ! ;


: BODY-REJECTED? ( n -- bool )
   READ-RESULT @ COMPLETE? 0= ;


: BODY-UNREAD? ( n -- bool )
   BODY-STATE @ WHOLE <> ;


\ With BODY-TIMEOUT-MS 0 the body shares the request's deadline; a positive
\ value starts a fresh one now, as its read begins.
: BODY-DEADLINE ( n -- n ) {: idx:n :}
   BODY-TIMEOUT-MS @ {: ms:n :}
   ms 0 > if idx ms READ-DEADLINE exit then
   idx REQUEST-DEADLINE @ ;


\ RFC 9110 10.1.1: answer 100-continue in HTTP/1.1, ignore it in HTTP/1.0.
: EXPECTS-CONTINUE? ( n -- bool ) {: idx:n :}
   idx SLOT-VERSION$ s" HTTP/1.1" STR:= 0= if false exit then
   idx s" expect" HEADER$ {: v:str found:bool :}
   found 0= if false exit then
   v s" 100-continue" STR:=CI ;


: WRITE-SPAN ( TCP4:connection str -- bool )
   {: conn:TCP4:connection bytes:str :}
   bytes STR:LEN 0= if true exit then
   conn bytes TCP4:WRITE
   MATCH TCP4:status
      ok OF true ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ A rejected 100 ends the body read as a broken connection ends it.
: ANSWER-EXPECT ( n -- ) {: idx:n :}
   idx EXPECTS-CONTINUE? 0= if exit then
   idx SERVING @ s\" HTTP/1.1 100 Continue\r\n\r\n" WRITE-SPAN if exit then
   construct fill-outcome broken OUTCOME>RESULT idx READ-RESULT !
   E-BODY-READ throw ;


: HOLDING ( n -- ) {: idx:n :}
   idx SELF-SLOT <> if E-HANDLE throw then
   idx HOLDER @ OFFERED <> if E-STATE throw then ;


\ Reads the body on the first ask, from the request's own worker inside its
\ handler; a later ask finds it whole or throws again.
: BODY-READY ( n -- ) {: idx:n :}
   idx HOLDING
   idx BODY-STATE @ {: state:n :}
   state WHOLE = if exit then
   state READING = if E-BODY-READ throw then
   READING idx BODY-STATE !
   idx ANSWER-EXPECT
   idx SERVING @ idx idx BODY-DEADLINE idx BODY-BOUND @ READ-BODY
   {: result:parse-result :}
   result idx READ-RESULT !
   result COMPLETE? 0= if E-BODY-READ throw then
   WHOLE idx BODY-STATE ! ;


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
   SLOT-OF-REQUEST SLOT-METHOD$ ;


: PATH$ ( request -- str )
   SLOT-OF-REQUEST SLOT-PATH$ ;


: QUERY$ ( request -- str )
   SLOT-OF-REQUEST SLOT-QUERY$ ;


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
   SLOT-OF-REQUEST SLOT-VERSION$ ;


\ The body is read off the connection the first time BODY$ asks, inside the
\ request's own handler, and every later ask returns the same bytes.
\ A read that does not complete throws out of the handler, and the request is
\ answered with that read's rejection (413, 400) whatever the handler set, or not
\ at all when the peer left, the deadline passed or a stop was raised. Asked from another task it
\ is E-HANDLE; after the handler or its TAKE-OVER, E-STATE. A body the handler
\ never asked for closes the connection after the answer.
: BODY$ ( request -- str )
   SLOT-OF-REQUEST {: idx:n :}
   idx BODY-READY
   idx SLOT-BODY$ ;


\ The status the request is answered with because its body read did not
\ complete: 413 or 400; 0 when the read completed or was never asked for, or
\ when nothing is answered (the peer left, the deadline passed or a stop was
\ raised).
: BODY-REJECTION ( request -- n )
   SLOT-OF-REQUEST READ-RESULT @ REJECTION-STATUS ;


: HEADER-OF$ ( request str -- str bool ) {: subject:request name:str :}
   subject SLOT-OF-REQUEST name HEADER$ ;


\ A header whose value is trusted is read only when exactly one arrived.
: HEADER-COUNT-OF ( request str -- n ) {: subject:request name:str :}
   subject SLOT-OF-REQUEST name COUNT-HEADER ;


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


: CLIENT-GONE? ( request -- bool )
   SLOT-OF-REQUEST {: idx:n :}
   idx HOLDING
   idx SERVING @ TCP4:HUNG-UP? ;


;package
