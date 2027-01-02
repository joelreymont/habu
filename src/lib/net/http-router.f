\ http-router.f - routes keyed on a method and a path pattern with named
\ segments, as in /items/{id}. A pattern segment written {name} matches one
\ nonempty path segment and binds its decoded text; every other segment
\ matches itself.
\ The router answers the two rejections that belong to it: 404 when no pattern
\ matches the path and 405, with Allow, when one does but not for this method.
require src/lib/net/http-response.f
require src/lib/string.f
require src/lib/span.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f

package HTTP

private

$7B constant LBRACE
$7D constant RBRACE

\ A route added may move the columns under a task reading them.
DYNAMIC-BUFFER ROUTE-METHOD-A ^u8
DYNAMIC-BUFFER ROUTE-METHOD-N n
DYNAMIC-BUFFER ROUTE-PATTERN-A ^u8
DYNAMIC-BUFFER ROUTE-PATTERN-N n
DYNAMIC-BUFFER ROUTE-HANDLER [ request response -- ]
DYNAMIC-BUFFER ROUTE-CAP n       \ -1 inherits BODY-CAP

SCRATCH-VARIABLE ROUTE-COUNT


: ROUTE-METHOD$ ( n -- str ) {: route:n :}
   route ROUTE-METHOD-A @ route ROUTE-METHOD-N @ >str ;


: ROUTE-PATTERN$ ( n -- str ) {: route:n :}
   route ROUTE-PATTERN-A @ route ROUTE-PATTERN-N @ >str ;


: ROUTE-BODY-CAP ( n -- n ) {: route:n :}
   route 0 < if BODY-CAP exit then
   route ROUTE-CAP @ {: cap:n :}
   cap 0 < if BODY-CAP exit then
   cap ;


\ ---- segments ---------------------------------------------------------------

: SEG-END ( str n -- n ) {: bytes:str from:n :}
   bytes STR:LEN from ?do
      bytes STR:DATA i + c@ SLASH = if i unloop exit then
   loop
   bytes STR:LEN ;


: NAMED? ( str -- bool ) {: bytes:str :}
   bytes STR:LEN 2 < if false exit then
   bytes STR:DATA c@ LBRACE <> if false exit then
   bytes STR:DATA bytes STR:LEN + 1- c@ RBRACE = ;


: SEGMENT-NAME$ ( str -- str ) {: bytes:str :}
   bytes STR:DATA 1+ bytes STR:LEN 2 - >str ;


\ The escapes were validated when the request line was parsed, so a percent
\ always carries the two hex digits this reads.
: COPY-SEGMENT ( str ^conn -- ) {: bytes:str rec:^conn :}
   0
   begin
      {: at:n :}
      at bytes STR:LEN >= if exit then
      bytes STR:DATA at + c@ PERCENT = at 3 + bytes STR:LEN <= and if
         bytes STR:DATA at 1+ + c@ STR:HEX-DIGIT-VALUE HEX-BASE *
         bytes STR:DATA at 2 + + c@ STR:HEX-DIGIT-VALUE + rec SEGMENT+C
         at 3 +
      else
         bytes STR:DATA at + c@ rec SEGMENT+C
         at 1+
      then
   again ;


: BIND-SEGMENT ( str ^conn -- ) {: bytes:str rec:^conn :}
   rec SEGMENT-OPEN {: start:n :}
   bytes rec COPY-SEGMENT
   start rec SEGMENT-CLOSE ;


\ ---- matching ---------------------------------------------------------------

\ Whether the pattern matches the path, read without copying named segments.
: PATTERN-MATCH? ( str str -- bool ) {: pat:str path:str :}
   pat STR:LEN path STR:LEN {: patlen:n pathlen:n :}
   0 0
   begin
      {: patat:n pathat:n :}
      patat patlen >= pathat pathlen >= and if true exit then
      patat patlen >= pathat pathlen >= or if false exit then
      pat patat 1+ SEG-END {: patend:n :}
      path pathat 1+ SEG-END {: pathend:n :}
      pat STR:DATA patat 1+ + patend patat - 1- >str {: pseg:str :}
      path STR:DATA pathat 1+ + pathend pathat - 1- >str {: hseg:str :}
      pseg NAMED? if
         hseg STR:LEN 0= if false exit then
      else
         pseg hseg STR:= 0= if false exit then
      then
      patend pathend
   again ;


\ Select a route from the validated path. The request's body limit is checked
\ before a selected route binds its named segments.
: SEGMENTS-MATCH? ( n ^conn -- bool ) {: route:n rec:^conn :}
   route ROUTE-PATTERN$ rec SLOT-PATH$ PATTERN-MATCH? ;


\ The selected pattern already matches this path. Copy only its named
\ segments once the body has been accepted, just before the handler runs.
: BIND-ROUTE ( n ^conn -- ) {: route:n rec:^conn :}
   route ROUTE-PATTERN$ {: pat:str :}
   rec SLOT-PATH$ {: path:str :}
   0 rec SEG-U!
   0 rec SEGMENT-N!
   0 0
   begin
      {: patat:n pathat:n :}
      patat pat STR:LEN >= if exit then
      pat patat 1+ SEG-END {: patend:n :}
      path pathat 1+ SEG-END {: pathend:n :}
      pat STR:DATA patat 1+ + patend patat - 1- >str NAMED? if
         path STR:DATA pathat 1+ + pathend pathat - 1- >str
         rec BIND-SEGMENT
      then
      patend pathend
   again ;


: METHOD-MATCH? ( n ^conn -- bool ) {: route:n rec:^conn :}
   rec SLOT-METHOD$ route ROUTE-METHOD$ STR:= ;


: FIND-ROUTE ( ^conn -- n ) {: rec:^conn :}
   ROUTE-COUNT @ 0 ?do
      i rec SEGMENTS-MATCH? if
         i rec METHOD-MATCH? if i unloop exit then
      then
   loop
   -1 ;


: PATH-MATCHED? ( ^conn -- bool ) {: rec:^conn :}
   ROUTE-COUNT @ 0 ?do
      i rec SEGMENTS-MATCH? if true unloop exit then
   loop
   false ;


: NAMED-INDEX ( n str -- n ) {: route:n name:str :}
   route ROUTE-PATTERN$ {: pat:str :}
   0 0
   begin
      {: at:n count:n :}
      at pat STR:LEN >= if -1 exit then
      pat at 1+ SEG-END {: end:n :}
      pat STR:DATA at 1+ + end at - 1- >str {: seg:str :}
      seg NAMED? if
         seg SEGMENT-NAME$ name STR:= if count exit then
         end count 1+
      else
         end count
      then
   again ;


\ The {name} segments the pattern has.
: PATTERN-BINDS ( str -- n ) {: pat:str :}
   0 0
   begin
      {: at:n count:n :}
      at pat STR:LEN >= if count exit then
      pat at 1+ SEG-END {: end:n :}
      pat STR:DATA at 1+ + end at - 1- >str NAMED? if
         end count 1+
      else
         end count
      then
   again ;


\ ---- the rejections the router owns -------------------------------------------

: ALLOW-HEADER ( ^conn -- ) {: rec:^conn :}
   s" Allow" rec HDR+
   COLON rec HDR+C
   SP rec HDR+C
   0
   ROUTE-COUNT @ 0 ?do
      i rec SEGMENTS-MATCH? if
         dup 0 > if CH-COMMA rec HDR+C SP rec HDR+C then
         i ROUTE-METHOD$ rec HDR+
         1+
      then
   loop
   drop
   CR rec HDR+C
   LF rec HDR+C ;


: NOT-FOUND ( ^conn -- ) {: rec:^conn :}
   rec RESPONSE-OF 404 s" not_found" s" no route answers this path" ERROR! ;


: NOT-ALLOWED ( ^conn -- ) {: rec:^conn :}
   rec ALLOW-HEADER
   rec RESPONSE-OF 405 s" method_not_allowed"
   s" this path does not answer that method" ERROR! ;


\ Whether an earlier route of the method matches every path the pattern
\ does: read as a path, the pattern is one the earlier route matches.
: COVERED? ( str str -- bool ) {: method:str pattern:str :}
   ROUTE-COUNT @ 0 ?do
      i ROUTE-METHOD$ method STR:=
      i ROUTE-PATTERN$ pattern PATTERN-MATCH? and
      if true unloop exit then
   loop
   false ;


: ROUTE-RESERVE ( n -- ) {: routes:n :}
   routes ROUTE-METHOD-A-RESERVE
   routes ROUTE-METHOD-N-RESERVE
   routes ROUTE-PATTERN-A-RESERVE
   routes ROUTE-PATTERN-N-RESERVE
   routes ROUTE-HANDLER-RESERVE
   routes ROUTE-CAP-RESERVE ;


: ADD-ROUTE ( str str n [ request response -- ] -- )
   {: method:str pattern:str cap:n handler :}
   method TOKEN? 0= if E-ROUTE throw then
   pattern STR:LEN 0= if E-ROUTE throw then
   pattern STR:DATA c@ SLASH <> if E-ROUTE throw then
   method pattern COVERED? if E-ROUTE throw then
   ROUTE-COUNT @ 1+ ROUTE-RESERVE
   ROUTE-COUNT @ {: at:n :}
   method STR:DATA at ROUTE-METHOD-A !
   method STR:LEN at ROUTE-METHOD-N !
   pattern STR:DATA at ROUTE-PATTERN-A !
   pattern STR:LEN at ROUTE-PATTERN-N !
   cap at ROUTE-CAP !
   handler at ROUTE-HANDLER !
   at 1+ ROUTE-COUNT !
   pattern PATTERN-BINDS MOST-BINDS @ max MOST-BINDS ! ;


public

\ One route. The method, the pattern and the handler are the caller's and must
\ outlive the server, which a literal and a definition both do. A built program
\ keeps no route: it adds them at run time. A request takes the first route
\ that matches, so E-ROUTE rejects one an earlier route of its method covers:
\ as many segments, each earlier one a {name} matching a nonempty one or
\ equal to the later's, as /items/new after /items/{id}.
: ROUTE ( str str [ &request &response -- ] -- )
   {: method:str pattern:str handler :}
   s" HTTP:ROUTE" NOT-RUNNING
   method pattern -1 handler ADD-ROUTE ;


\ An explicit byte limit for this route, including zero for an empty body. A
\ built program keeps no route: it adds them at run time.
: ROUTE-CAPPED ( str str n [ &request &response -- ] -- )
   {: method:str pattern:str cap:n handler :}
   cap 0 < if E-CAPACITY throw then
   s" HTTP:ROUTE-CAPPED" NOT-RUNNING
   method pattern cap handler ADD-ROUTE ;


: ROUTES-RESET ( -- )
   s" HTTP:ROUTES-RESET" NOT-RUNNING
   0 ROUTE-COUNT !
   0 MOST-BINDS ! ;


\ The text a named pattern segment bound, decoded. False when this request
\ matched no route, or that route names no such segment.
: SEGMENT-OF$ ( request str -- str bool )
   {: subject:request name:str :}
   subject CONN-OF-REQUEST {: rec:^conn :}
   rec ROUTE-AT@ {: route:n :}
   route 0 < if rec SEG-BUF 0 SPAN:TAKE SPAN:$ false exit then
   route name NAMED-INDEX {: at:n :}
   at 0 < if rec SEG-BUF 0 SPAN:TAKE SPAN:$ false exit then
   at rec SEGMENT-N@ >= if rec SEG-BUF 0 SPAN:TAKE SPAN:$ false exit then
   rec at SEGMENT$ true ;


;package
