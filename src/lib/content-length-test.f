\ content-length-test.f - Content-Length framing over files and real pipes, through
\ src/lib/content-length.f. Each TEST- word names the failures it covers.
\ TEST-FRAMING draws a reader's maximum and a stream of messages: Content-Length,
\ Content-Type, X-Pad and other header lines, each well formed or malformed in
\ one way the grammar names, ended by CR LF, LF or CR CR LF, then a body; the
\ stream may end anywhere. A reader with the smallest buffer BIND takes, or a
\ larger one, reads it beside a model of the grammar, built here, that walks the
\ same bytes: each answer, each body's bytes and the spent reader after a
\ rejection agree.
\ Run: bin/hb --load src/lib/content-length-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/process.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/process-fork.f [then]
require src/lib/task.f
require src/lib/test/ending.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fmt.f
require src/lib/adt/option.f
require src/lib/property.f
require src/lib/content-length.f

package CONTENT-LENGTH-TEST
using CONTENT-LENGTH
using SPAN
using FD
using MEM

$1000000 constant MAX-BODY        \ the reader's maximum: 16 MiB
$100000 constant BIG              \ 1 MiB: far past a pipe and the reader's buffer
251 constant PATTERN-MOD          \ prime, so no power-of-two chunk realigns the pattern
50 constant PIECE-MS              \ how long the piecemeal writer waits between pieces
3000 constant LONG                \ a body longer than one read into the reader's buffer

TYPED-VARIABLE R CONTENT-LENGTH:reader
TYPED-VARIABLE FRESH CONTENT-LENGTH:reader      \ never bound
2048 SPAN-BUFFER: INBUF           \ the reader's buffer
64 SPAN-BUFFER: SMALL             \ the small bodies
TYPED-VARIABLE BIG-BODY SPAN:span<u8>
variable FEED-FD                  \ the descriptor the reader is bound to
create FEED-BUF PATH-CAP allot
variable FEED-U                   \ the path in FEED-BUF, the file FEED-WITH writes
variable CHILD-FD                 \ the pipe end a forked writer writes
variable CHILD-CODE


: BIND-ON ( fd n -- )
   {: f:fd max:n :}
   R f INBUF max BIND ;

: FEED$ ( -- str )
   FEED-BUF FEED-U @ >str ;

: FEED-OPEN ( -- )
   s" content-length" FS:MKTEMP {: path:str f:fd :}
   f FD>N close
   path STR:DATA FEED-BUF path STR:LEN BYTE-COPY
   path STR:LEN FEED-U ! ;

\ A file of these bytes; a reader with that buffer, taking bodies up to the
\ maximum, reads it. No pipe: one nobody reads yet may hold only a page.
: FEED-WITH ( str SPAN:span<u8> n -- )
   {: s:str buf max:n :}
   FEED$ s FS:WRITE-ALL
   FEED$ FS:OPEN-SIZED {: f:fd size:n found:bool :}
   found TTRUE
   size s STR:LEN T=
   f FD>N FEED-FD !
   R f buf max BIND ;

: FEED ( str -- )
   INBUF MAX-BODY FEED-WITH ;

: DONE ( -- )
   FEED-FD @ close ;

\ The next body length, or -1 for the end on a boundary.
: NEXT-LEN ( -- n )
   R NEXT-LENGTH MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The pending body of u bytes, read into SMALL.
: BODY$ ( n -- str )
   {: u:n :}
   R SMALL BODY
   SMALL $ STR:DATA u >str ;

: SPENT ( -- )
   [: NEXT-LEN drop ;] E-CONTENT-LENGTH-STATE TTHROWSQ ;

: PATTERN! ( SPAN:span<u8> -- )
   $ {: p:str :}
   p STR:LEN 0 ?do i PATTERN-MOD mod >U8 p STR:DATA i + c! loop ;

: PATTERN? ( SPAN:span<u8> -- bool )
   $ {: p:str :}
   p STR:LEN 0 ?do
      p STR:DATA i + c@ i PATTERN-MOD mod <> if false unloop exit then
   loop
   true ;

\ Windows has no fork: the cases that fork a writer are off there.
HB-TARGET-WINDOWS? 0= [if]
: CHILD-EXIT ( n -- )
   s" " swap die ;

\ The rest of a forked child's life: its part runs under catch, and the exit
\ code is 1 for a throw, else the code the part chose.
: IN-CHILD ( [ -- ] -- )
   catch {: code:n :}
   code 0<> if 1 CHILD-EXIT then
   CHILD-CODE @ CHILD-EXIT ;

\ Runs a writer part in a forked child on a fresh pipe and opens the reader on
\ the read end; the child's pid comes back for the case to reap.
: FORKED ( [ -- ] -- pid )
   {: part :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N CHILD-FD !
   0 CHILD-CODE !
   PROC-FORK:CHECKED {: pid:pid :}
   pid PID>N 0= if r FD>N close part IN-CHILD then
   w FD>N close
   r FD>N FEED-FD !
   r MAX-BODY BIND-ON
   pid ;
[then]


9 constant TAB-BYTE
10 constant LF-BYTE
13 constant CR-BYTE
32 constant SP-BYTE
34 constant DQ-BYTE
$1000 constant WHOLE-CAP          \ the bodies' span, as long as the largest maximum drawn
$4000 constant STREAM-CAP
$2000 constant STREAM-SOFT        \ lists stop growing here; one more element fits
500 constant PROPERTY-CASES

create STREAM STREAM-CAP allot
variable STREAM-U
variable MOST                     \ the reader's maximum
variable BUF-U                    \ the reader's buffer length
variable MODEL-AT                 \ the model's offset in STREAM
variable LINE-AT                  \ where the model's last line starts
variable SEEN                     \ the block's Content-Length, -1 while none
variable RUNNING                  \ a count's value so far
WHOLE-CAP SPAN-BUFFER: WHOLE
TYPED-VARIABLE PROPERTY-RUN PROP:config

: STREAM+ ( str -- )
   {: s:str :}
   STREAM-U @ s STR:LEN + STREAM-CAP > if E-SPAN-CAPACITY throw then
   s STR:DATA STREAM STREAM-U @ + s STR:LEN BYTE-COPY
   STREAM-U @ s STR:LEN + STREAM-U ! ;

: BYTE+ ( n -- )
   {: c:n :}
   STREAM-U @ 1+ STREAM-CAP > if E-SPAN-CAPACITY throw then
   c >U8 STREAM STREAM-U @ + c!
   STREAM-U @ 1+ STREAM-U ! ;

: GROW? ( n -- bool )
   {: odds:n :}
   STREAM-U @ STREAM-SOFT < if odds PROP:MORE? else false then ;

\ Rarely true, so most elements are well formed.
: ODD? ( -- bool )
   16 PROP:RND% 15 = ;

: DECIMAL+ ( n -- )
   {: u:n :}
   u 9 > if u 10 / RECURSE then
   u 10 mod [char] 0 + BYTE+ ;

: BLANKS+ ( -- )
   begin 4 PROP:MORE? while
      2 PROP:RND% 0= if SP-BYTE else TAB-BYTE then BYTE+
   repeat ;

\ None, a few, or more than a cell has digits.
: ZEROS+ ( -- )
   3 PROP:RND% {: kind:n :}
   kind 1 = if begin 3 PROP:MORE? while [char] 0 BYTE+ repeat then
   kind 2 = if 18 4 PROP:RND% + 0 ?do [char] 0 BYTE+ loop then ;

\ CR LF, else a bare LF or CR CR LF.
: EOL+ ( -- )
   ODD? if 2 PROP:RND% 0<> if CR-BYTE BYTE+ CR-BYTE BYTE+ then else CR-BYTE BYTE+ then
   LF-BYTE BYTE+ ;

\ A value past a cell, letters, a sign, nothing, an inner blank or a hex prefix.
: ODD-COUNT+ ( n -- )
   {: u:n :}
   6 PROP:RND% {: kind:n :}
   kind 0 = if ZEROS+ s" 99999999999999999999" STREAM+ then
   kind 1 = if s" abc" STREAM+ then
   kind 2 = if 2 PROP:RND% 0= if [char] - else [char] + then BYTE+ u DECIMAL+ then
   kind 4 = if u DECIMAL+ SP-BYTE BYTE+ u DECIMAL+ then
   kind 5 = if s" 0x" STREAM+ u DECIMAL+ then ;

\ The count of u bytes, or a malformed one; blanks around it.
: COUNT+ ( n -- )
   {: u:n :}
   BLANKS+
   ODD? if u ODD-COUNT+ else ZEROS+ u DECIMAL+ then
   BLANKS+ ;

: LENGTH-NAME+ ( -- )
   ODD? if
      3 PROP:RND% {: odd:n :}
      odd 0 = if s" Content-Length :" STREAM+ then
      odd 1 = if s" Content-Length" STREAM+ then
      odd 2 = if s" :" STREAM+ then
      exit
   then
   3 PROP:RND% {: kind:n :}
   kind 0 = if s" Content-Length:" STREAM+ then
   kind 1 = if s" content-length:" STREAM+ then
   kind 2 = if s" CONTENT-LENGTH:" STREAM+ then ;

: LENGTH-LINE+ ( n -- )
   LENGTH-NAME+ COUNT+ EOL+ ;

: OTHER-NAME+ ( -- )
   ODD? if
      4 PROP:RND% {: odd:n :}
      odd 0 = if s" Bad Name:" STREAM+ then
      odd 1 = if s" X(y):" STREAM+ then
      odd 2 = if s" :" STREAM+ then
      odd 3 = if s" X-Other" STREAM+ then
      exit
   then
   3 PROP:RND% {: kind:n :}
   kind 0 = if s" X-Other:" STREAM+ then
   kind 1 = if s" X-A!#$%&'*+.^_`|~9:" STREAM+ then
   kind 2 = if s" Content-Len:" STREAM+ then ;

: OTHER-LINE+ ( -- )
   OTHER-NAME+
   ODD? if s" a" STREAM+ CR-BYTE BYTE+ s" b" STREAM+ else
      3 PROP:RND% {: value:n :}
      value 0 = if s"  y" STREAM+ then
      value 2 = if SP-BYTE BYTE+ TAB-BYTE BYTE+ then
   then
   EOL+ ;

: CHARSET+ ( -- )
   ODD? if
      4 PROP:RND% {: odd:n :}
      odd 0 = if s" latin1" STREAM+ then
      odd 1 = if s\" \"UTF-16\"" STREAM+ then
      odd 2 = if DQ-BYTE BYTE+ then
      odd 3 = if s" utf-8 x" STREAM+ then
      exit
   then
   6 PROP:RND% {: kind:n :}
   kind 0 = if s" utf-8" STREAM+ then
   kind 1 = if s" UTF-8" STREAM+ then
   kind 2 = if s" utf8" STREAM+ then
   kind 3 = if s" Utf8" STREAM+ then
   kind 4 = if s\" \"utf-8\"" STREAM+ then
   kind 5 = if s\" \"UTF8\"" STREAM+ then ;

: PARAMETER+ ( -- )
   2 PROP:RND% 0= if s" ; " else s" ;" then STREAM+
   4 PROP:RND% {: kind:n :}
   kind 0 = if s" charset=" STREAM+ then
   kind 1 = if s" Charset = " STREAM+ then
   kind 2 = if s" CHARSET=" STREAM+ then
   kind 3 = if s" foo=" STREAM+ then
   CHARSET+ ;

: TYPE-LINE+ ( -- )
   3 PROP:RND% {: kind:n :}
   kind 0 = if s" Content-Type: application/vscode-jsonrpc" STREAM+ then
   kind 1 = if s" content-type:application/json" STREAM+ then
   kind 2 = if s" CONTENT-TYPE: x" STREAM+ then
   begin 2 GROW? while PARAMETER+ repeat
   EOL+ ;

\ A line's length before its end: short, about LINE-CAP, or far past it.
: PAD-WIDTH ( -- n )
   4 PROP:RND% 3 <> if 8 8 PROP:RND% + exit then
   6 PROP:RND% {: kind:n :}
   kind 5 = if 3000 exit then
   LINE-CAP kind + 2 - ;

: PAD-LINE+ ( -- )
   PAD-WIDTH {: u:n :}
   s" X-Pad: " STREAM+
   u 7 - 0 ?do [char] a BYTE+ loop
   EOL+ ;

: EXTRA-LINE+ ( n -- )
   {: u:n :}
   8 PROP:RND% {: kind:n :}
   kind 3 < if OTHER-LINE+ exit then
   kind 5 < if TYPE-LINE+ exit then
   kind 7 < if PAD-LINE+ exit then
   ODD? if u LENGTH-LINE+ else OTHER-LINE+ then ;

: LINES+ ( n -- )
   {: u:n :}
   begin 2 GROW? while u EXTRA-LINE+ repeat ;

\ The reader's maximum or one past it, short, or longer than the smallest buffer.
: BODY-LENGTH ( -- n )
   8 PROP:RND% 7 = if MOST @ 2 PROP:RND% + exit then
   4 PROP:RND% 3 = if 1100 200 PROP:RND% + else 41 PROP:RND% then ;

: MESSAGE+ ( -- )
   BODY-LENGTH {: u:n :}
   u LINES+
   ODD? 0= if u LENGTH-LINE+ then
   u LINES+
   EOL+
   u 0 ?do STREAM-U @ PATTERN-MOD mod BYTE+ loop ;

: DRAW-CASE ( -- )
   0 STREAM-U !
   4 PROP:RND% 3 <> if WHOLE-CAP else 65 PROP:RND% then MOST !
   2 PROP:RND% 0= if LINE-CAP 2 + else INBUF LEN then BUF-U !
   begin 4 GROW? while MESSAGE+ repeat
   4 PROP:RND% 3 =  STREAM-U @ 0 >  and if STREAM-U @ PROP:RND% STREAM-U ! then ;

: BYTE@ ( n -- n )  STREAM + c@ ;

\ How far past p the first LF at or after it is, or -1.
: LF-AFTER ( n -- n )
   {: p:n :}
   STREAM-U @ p ?do i BYTE@ LF-BYTE = if i p - unloop exit then loop
   -1 ;

\ The next line's length without its CR LF, MODEL-AT past its LF; -2 for a
\ line the grammar rejects, -3 for end of file inside one. A line whose LF is
\ not in its first LINE-CAP + 2 bytes is over LINE-CAP even when the stream ends
\ there.
: MODEL-LINE ( -- n )
   MODEL-AT @ {: p:n :}
   p LF-AFTER {: k:n :}
   k 0 < if STREAM-U @ p - LINE-CAP 2 + < if -3 else -2 then exit then
   k LINE-CAP 1+ > if -2 exit then
   k 0= if -2 exit then
   p k + 1- BYTE@ CR-BYTE <> if -2 exit then
   p k + 1- p ?do i BYTE@ CR-BYTE = if -2 unloop exit then loop
   p LINE-AT !
   p k + 1+ MODEL-AT !
   k 1- ;

: FOLD ( n -- n )
   {: c:n :}
   c [char] A >= c [char] Z <= and if c 32 + else c then ;

: SAME-CI? ( str str -- bool )
   {: a:str b:str :}
   a STR:LEN b STR:LEN <> if false exit then
   a STR:LEN 0 ?do
      a STR:DATA i + c@ FOLD  b STR:DATA i + c@ FOLD  <> if false unloop exit then
   loop
   true ;

: BLANK? ( n -- bool )
   {: c:n :}
   c SP-BYTE = c TAB-BYTE = or ;

: TRIMMED ( str -- str )
   {: s:str :}
   0 begin dup s STR:LEN < if dup s STR:DATA + c@ BLANK? else false then while 1+ repeat
   {: a:n :}
   s STR:LEN begin dup a > if dup 1- s STR:DATA + c@ BLANK? else false then while 1- repeat
   {: b:n :}
   s STR:DATA a + b a - >str ;

\ The offset of the first byte c, or -1.
: OFFSET-OF ( str n -- n )
   {: s:str c:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c = if i unloop exit then loop
   -1 ;

: TCHAR? ( n -- bool )
   {: c:n :}
   c [char] 0 >= c [char] 9 <= and if true exit then
   c FOLD {: l:n :}
   l [char] a >= l [char] z <= and if true exit then
   s" !#$%&'*+-.^_`|~" c OFFSET-OF 0 >= ;

: TOKEN-NAME? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:LEN 0 ?do s STR:DATA i + c@ TCHAR? 0= if false unloop exit then loop
   true ;

: UNQUOTED ( str -- str )
   {: s:str :}
   s STR:LEN 2 < if s exit then
   s STR:DATA c@ DQ-BYTE <>  s STR:DATA s STR:LEN 1- + c@ DQ-BYTE <>  or if s exit then
   s STR:DATA 1+ s STR:LEN 2 - >str ;

\ False for a charset parameter naming another encoding than UTF-8.
: PARAMETER-OK? ( str -- bool )
   {: p:str :}
   p [char] = OFFSET-OF {: e:n :}
   e 0 < if true exit then
   p STR:DATA e >str TRIMMED s" charset" SAME-CI? 0= if true exit then
   p STR:DATA e + 1+ p STR:LEN e - 1- >str TRIMMED UNQUOTED {: v:str :}
   v s" utf-8" SAME-CI?  v s" utf8" SAME-CI?  or ;

: TYPE-OK? ( str -- bool )
   {: s:str :}
   s [char] ; OFFSET-OF {: k:n :}
   k 0 < if s PARAMETER-OK? exit then
   s STR:DATA k >str PARAMETER-OK? 0= if false exit then
   s STR:DATA k + 1+ s STR:LEN k - 1- >str RECURSE ;

\ A Content-Length value's count, or -2 unless it is decimal digits within MOST.
: COUNT-OF ( str -- n )
   TRIMMED {: s:str :}
   s STR:LEN 0= if -2 exit then
   0 RUNNING !
   s STR:LEN 0 ?do
      s STR:DATA i + c@ [char] 0 - {: d:n :}
      d 0 < d 9 > or if -2 unloop exit then
      RUNNING @ 10 * d + RUNNING !
      RUNNING @ MOST @ > if -2 unloop exit then
   loop
   RUNNING @ ;

\ A header line of u bytes at LINE-AT; SEEN is set by Content-Length. False
\ when the grammar rejects it.
: MODEL-HEADER ( n -- bool )
   {: u:n :}
   STREAM LINE-AT @ + u >str {: line:str :}
   line [char] : OFFSET-OF {: c:n :}
   c 0 < if false exit then
   line STR:DATA c >str {: name:str :}
   line STR:DATA c + 1+ u c - 1- >str {: rest:str :}
   name TOKEN-NAME? 0= if false exit then
   name s" Content-Type" SAME-CI? if rest TYPE-OK? 0= if false exit then then
   name s" Content-Length" SAME-CI? 0= if true exit then
   SEEN @ 0 >= if false exit then
   rest COUNT-OF SEEN !
   SEEN @ 0 >= ;

\ The next body's length; -1 for end of file on a message boundary, -2 for a
\ block the grammar rejects, -3 for end of file inside one.
: MODEL-NEXT ( -- n )
   MODEL-AT @ STREAM-U @ = if -1 exit then
   -1 SEEN !
   begin
      MODEL-LINE {: u:n :}
      u 0 < if u exit then
      u 0= if SEEN @ 0 < if -2 else SEEN @ then exit then
      u MODEL-HEADER 0= if -2 exit then
   again ;

\ MODEL-AT past a body of u bytes; false when the stream ends inside it.
: MODEL-BODY ( n -- bool )
   {: u:n :}
   STREAM-U @ MODEL-AT @ - u < if false exit then
   MODEL-AT @ u + MODEL-AT !
   true ;

\ A rejection as the model answers it; -5 for a spent reader, -4 for any other.
: OUTCOME ( n -- n )
   {: code:n :}
   code E-CONTENT-LENGTH-MALFORMED = if -2 exit then
   code E-CONTENT-LENGTH-TRUNCATED = if -3 exit then
   code E-CONTENT-LENGTH-STATE = if -5 exit then
   -4 ;

: READER-NEXT ( -- n )
   [: NEXT-LEN ;] catch {: code:n :}
   code 0= if exit then
   drop code OUTCOME ;

: READER-BODY ( -- n )
   [: R WHOLE BODY ;] catch {: code:n :}
   code 0= if 0 exit then
   code OUTCOME ;

: NOTE-N ( n -- )
   SB-RESET FMT:SB-INT SB$ PROP:NOTE ;

: NOTE-CASE ( -- )
   s" maximum " PROP:NOTE  MOST @ NOTE-N  s"  buffer " PROP:NOTE  BUF-U @ NOTE-N
   s"  stream " PROP:NOTE  STREAM STREAM-U @ >str PROP:NOTE ;

: REJECTED ( -- )
   READER-NEXT -5 s" read after a rejection" PROP:AGREE ;

: BODY-SAME ( n -- )
   {: u:n :}
   WHOLE $ STR:DATA u >str  STREAM MODEL-AT @ u - + u >str
   s" body" PROP:AGREE$ ;

\ Reads with the reader and the model until the stream ends or is rejected.
: FOLLOW ( -- )
   begin
      MODEL-NEXT {: want:n :}
      READER-NEXT want s" next length" PROP:AGREE
      want -1 = if exit then
      want 0 < if REJECTED exit then
      want MODEL-BODY {: whole:bool :}
      READER-BODY {: read:n :}
      whole 0= if read -3 s" short body" PROP:AGREE  REJECTED exit then
      read 0 s" body read" PROP:AGREE
      want BODY-SAME
   again ;

: FRAMING-OK? ( -- bool )
   DRAW-CASE  NOTE-CASE
   STREAM STREAM-U @ >str  INBUF BUF-U @ TAKE  MOST @ FEED-WITH
   0 MODEL-AT !
   [: FOLLOW ;] [: DONE ;] finally  true ;

\ Every boundary, truncation, malformation and form the generator draws.
: TEST-FRAMING ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   PROPERTY-RUN [: FRAMING-OK? ;] PROP:CHECK TTRUE ;



\ Off on Windows: each forks its writer, and Windows has no fork.
HB-TARGET-WINDOWS? 0= [if]
: BIG-WRITER ( -- )
   CHILD-FD @ >FD s\" Content-Length: 1048576\r\n\r\n" WRITE-FULL
   CHILD-FD @ >FD BIG-BODY @ $ WRITE-FULL
   CHILD-FD @ >FD s\" Content-Length: 2\r\n\r\n{}" WRITE-FULL ;

\ A body far longer than the pipe and the reader's buffer, from a writer that
\ blocks, then a message after it.
: TEST-BIG ( -- )
   BIG-BODY @ PATTERN!
   [: BIG-WRITER ;] FORKED {: pid:pid :}
   0 BIG-BODY @ FILL
   NEXT-LEN BIG T=
   R BIG-BODY @ BODY
   BIG-BODY @ PATTERN? TTRUE
   NEXT-LEN 2 T=  2 BODY$ s" {}" T$=
   NEXT-LEN -1 T=
   DONE
   s" big writer" s" " s" "
   pid PROCESS:WAIT PROCESS:STATUS>ENDING 0 T-ENDING-EXITED= ;


: PIECE ( str -- )
   {: s:str :}
   CHILD-FD @ >FD s WRITE-FULL
   PIECE-MS >MS TASK:SLEEP ;

: PIECE-WRITER ( -- )
   s" Content-" PIECE
   s\" Length: 3\r" PIECE
   s\" \n\r" PIECE
   s\" \nab" PIECE
   s" c" PIECE ;

\ A header and body arriving in pieces, each its own read.
: TEST-PIECES ( -- )
   [: PIECE-WRITER ;] FORKED {: pid:pid :}
   NEXT-LEN 3 T=
   3 BODY$ s" abc" T$=
   NEXT-LEN -1 T=
   DONE
   s" piece writer" s" " s" "
   pid PROCESS:WAIT PROCESS:STATUS>ENDING 0 T-ENDING-EXITED= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-BIG ( -- ) ;
: TEST-PIECES ( -- ) ;
[then]


: FRESH-NEXT ( -- )
   FRESH NEXT-LENGTH MATCH option none OF ENDOF some OF drop ENDOF ;MATCH ;

: SHORT-BIND ( -- )
   R 0 >FD INBUF LINE-CAP 1+ TAKE MAX-BODY BIND ;

: NEGATIVE-BIND ( -- )
   R 0 >FD INBUF -1 BIND ;

\ STATE: a reader never bound, a buffer under LINE-CAP + 2, a negative maximum,
\ BODY with no body pending, NEXT-LENGTH with one pending. A span shorter than
\ the body: E-SPAN-CAPACITY.
: TEST-MISUSE ( -- )
   [: FRESH-NEXT ;] E-CONTENT-LENGTH-STATE TTHROWSQ
   [: SHORT-BIND ;] E-CONTENT-LENGTH-STATE TTHROWSQ
   [: NEGATIVE-BIND ;] E-CONTENT-LENGTH-STATE TTHROWSQ
   s\" Content-Length: 5\r\n\r\nhello" FEED
   [: 0 BODY$ drop ;] E-CONTENT-LENGTH-STATE TTHROWSQ
   NEXT-LEN 5 T=
   [: NEXT-LEN drop ;] E-CONTENT-LENGTH-STATE TTHROWSQ
   [: R SMALL 4 TAKE BODY ;] E-SPAN-CAPACITY TTHROWSQ
   5 BODY$ s" hello" T$=
   NEXT-LEN -1 T=
   DONE ;

$1000 constant PAD-CAP
PAD-CAP BUFFER: PAD-BUF
TYPED-VARIABLE PAD-LEN len

\ A message whose body is LONG bytes of b.
: LONG$ ( -- str )
   SB-RESET  s" Content-Length: " SB-APPEND  LONG FMT:SB-U  s\" \r\n\r\n" SB-APPEND
   PAD-LEN BUF-RESET
   SB$ PAD-BUF PAD-CAP PAD-LEN BUF-APPEND
   LONG 0 ?do [char] b PAD-BUF PAD-CAP PAD-LEN BUF-APPEND-C loop
   PAD-BUF PAD-LEN BUF-LEN@ >str ;

: LONG-BODY ( -- )
   R BIG-BODY @ LONG TAKE BODY ;

\ The reader's descriptor is closed under it, before a header and inside a body
\ the buffer did not hold: the kernel rejects the read, and the reader is spent.
: TEST-READ-ERROR ( -- )
   s\" Content-Length: 2\r\n\r\n{}" FEED
   DONE
   [: NEXT-LEN drop ;] E-FS-IO TTHROWSQ
   SPENT
   LONG$ FEED
   NEXT-LEN LONG T=
   DONE
   [: LONG-BODY ;] E-FS-IO TTHROWSQ
   SPENT ;


: SENT$ ( fd n -- str )
   {: r:fd u:n :}
   r SMALL u TAKE READ-EXACT MATCH FD:fill
      full OF ENDOF
      eof OF drop 1 0 T= ENDOF
   ;MATCH
   SMALL $ STR:DATA u >str ;

: NO-READER ( -- )
   CHILD-FD @ >FD s" lost" SEND ;

\ The exact header and body, an empty body, a body built in SB, read back by a
\ reader. A pipe with no reader, SIGPIPE disarmed: E-FS-IO.
: TEST-SEND ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w s" hello" SEND
   r 26 SENT$ s\" Content-Length: 5\r\n\r\nhello" T$=
   w s" " SEND
   r 21 SENT$ s\" Content-Length: 0\r\n\r\n" T$=
   SB-RESET s" {}" SB-APPEND
   w SB$ SEND
   r 23 SENT$ s\" Content-Length: 2\r\n\r\n{}" T$=
   w s" {}" SEND
   w s" " SEND
   w FD>N close
   r FD>N FEED-FD !
   r MAX-BODY BIND-ON
   NEXT-LEN 2 T=  2 BODY$ s" {}" T$=
   NEXT-LEN 0 T=  0 BODY$ STR:LEN 0 T=
   NEXT-LEN -1 T=
   DONE
   FD:PIPE-PAIR {: r2:fd w2:fd :}
   w2 FD:FD-NOSIGPIPE!
   r2 FD>N close
   w2 FD>N CHILD-FD !
   [: NO-READER ;] E-FS-IO TTHROWSQ
   w2 FD>N close ;

: TEST-MAIN ( -- )
   BIG BYTES-ALLOC-LEN ALLOC-SPAN BIG-BODY !
   T-RESET
   FEED-OPEN
   TEST-FRAMING
   TEST-BIG
   TEST-PIECES
   TEST-MISUSE
   TEST-READ-ERROR
   TEST-SEND
   FEED$ FS:REMOVE-FILE
   BIG-BODY @ FREE-SPAN
   T-REPORT
   s" content-length-test: ok" type cr ;

TEST-MAIN

;using
;using
;using
;using
;package
