\ test-ws-peer-test.f - TEST-WS-PEER against WS on a loopback HTTP server: a
\ handshake answered 101 opens and one answered 404 is E-PROTOCOL naming the
\ status, as is a 101 with a wrong Accept; text echoes, one message past the
\ 16-bit length form and a read included; a server's close is read through
\ NEXT; HANG-UP closes under 1000; a continuation outside a message or a text
\ frame inside one is E-PROTOCOL; a ping is answered by a pong of its payload
\ and an unsolicited pong let pass, neither returned; and a NEXT whose window
\ passes with nothing to read is E-FS-TIMEOUT with the socket open. The
\ handshakes and frames WS never sends come from routes that take the
\ connection and write them raw; the ping's route reads the answer and
\ writes its payload back as text only when it is a pong. Every other wait
\ is TIME:FOREVER: a hang is named by its WAIT line, never ended by a clock.
\ Run: bin/hb --load src/lib/net/test-ws-peer-test.f

require src/lib/net/http-arena.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/http.f
require src/lib/net/ws.f
require src/lib/net/ws-frame.f
require src/lib/net/tcp4.f
require src/lib/net/test-ws-peer.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/task.f
require src/lib/time.f

package TEST-WS-PEER-TEST
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS        \ 24 days: no request comes late
10 constant POLL-MS
125 constant CONTROL-MAX          \ a control frame's longest payload
70000 constant LONG               \ past the 16-bit length form and one read
$61 constant LONG-BYTE            \ 'a'

TYPED-VARIABLE SERVER-CFG HTTP:config
TYPED-VARIABLE WS-CFG WS:config
TYPED-VARIABLE URL ^VEC:vector<u8>
LONG SPAN-BUFFER: LONG-BUF
2 SPAN-BUFFER: STATUS
variable OPENED-N                 \ the sockets the handler saw open
variable CLOSED-STATUS            \ the last socket's closing status; 0 while open
WS:HEADER-MAX SPAN-BUFFER: IN-HEAD    \ the header of the frame the ping's route reads
CONTROL-MAX SPAN-BUFFER: IN-BODY      \ its payload
WS:HEADER-MAX SPAN-BUFFER: OUT-HEAD   \ the header of the text it writes
TYPED-VARIABLE IN-OP WS:opcode
variable IN-LEN
variable IN-KEY

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK SERVER-CFG HTTP-CONFIG:ADDRESS !
   0 SERVER-CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS SERVER-CFG HTTP-CONFIG:IDLE !
   SERVER-CFG ;

: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;

\ The server's URL for the path.
: URL$ ( str -- str ) {: path:str :}
   URL @ NULL-PTR = if HEAP:ALLOCATOR VEC:NEW-BYTES URL ! then
   URL @ 0 VEC:RESIZE-N
   s" ws://127.0.0.1:" URL @ VEC:APPEND
   HTTP:PORT FMT:INT$ URL @ VEC:APPEND
   path URL @ VEC:APPEND
   URL @ VEC:BYTES ;

: KIND ( WS:opcode -- n )
   MATCH WS:opcode
      continuation OF 0 ENDOF
      text OF 1 ENDOF
      binary OF 2 ENDOF
      close OF 8 ENDOF
      ping OF 9 ENDOF
      pong OF 10 ENDOF
   ;MATCH ;

: OP$ ( WS:opcode -- str )
   MATCH WS:opcode
      continuation OF s" continuation" ENDOF
      text OF s" text" ENDOF
      binary OF s" binary" ENDOF
      close OF s" close" ENDOF
      ping OF s" ping" ENDOF
      pong OF s" pong" ENDOF
   ;MATCH ;

: STATUS$ ( n -- str ) {: code:n :}
   code 8 rshift >U8 STATUS 0 SPAN:U8!
   code >U8 STATUS 1 SPAN:U8!
   STATUS SPAN:$ ;


\ The server.

: TEXT-IN ( str WS:socket -- ) {: s:str sock:WS:socket :}
   s s" bye" STR:= if sock 4000 WS:CLOSE exit then
   sock s WS:SEND-TEXT ;

: NOTE ( WS:socket n WS:message -- ) {: sock:WS:socket arg:n msg :}
   msg
   MATCH WS:message
      opened OF 1 OPENED-N atomic-add drop ENDOF
      text OF sock TEXT-IN ENDOF
      binary OF sock swap WS:SEND-BINARY ENDOF
      closed OF CLOSED-STATUS atomic! ENDOF
   ;MATCH ;

: KEEP ( WS:accepted -- )
   MATCH WS:accepted
      open OF drop ENDOF
      rejected OF drop ENDOF
   ;MATCH ;

: OPEN ( HTTP:request HTTP:response -- )
   [: NOTE ;] 0 WS:ACCEPT KEEP ;

\ The connection taken from the server, a head and frames written on it,
\ and closed.
: RAW ( HTTP:request str str -- ) {: asked:HTTP:request head:str frames:str :}
   asked HTTP:TAKE-OVER drop {: conn:TCP4:connection :}
   conn head TCP4:WRITE DROP-STATUS
   conn frames TCP4:WRITE DROP-STATUS
   conn TCP4:CLOSE DROP-STATUS ;

: SWITCHED$ ( -- str )
   S\" HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n\r\n" ;

: WRONG-ACCEPT ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked S\" HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: AAAAAAAAAAAAAAAAAAAAAAAAAAA=\r\n\r\n" s" " RAW ;

\ A 101 and then a whole continuation frame, with no message before it.
: STRAY ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked SWITCHED$ S\" \x80\x01x" RAW ;

\ A 101, a text frame without fin, then another text frame.
: INSIDE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked SWITCHED$ S\" \x01\x01a\x81\x01b" RAW ;

\ Fills the span from the connection: false when the stream ends or fails
\ first.
: READ-ALL ( TCP4:connection SPAN:span<u8> -- bool ) {: conn:TCP4:connection dst :}
   conn dst SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop true ENDOF
      closed OF drop false ENDOF
      failed OF drop false ENDOF
   ;MATCH ;

: KEPT ( WS:header n -- ) {: h size:n :}
   h WS-HEADER:UNMAKE {: fin:bool op len:n key:n :}
   op IN-OP !
   len IN-LEN !
   key IN-KEY ! ;

\ True once the n bytes held are a whole client header, kept in IN-OP, IN-LEN
\ and IN-KEY; until then the count it takes.
: DECODED? ( n -- n bool ) {: held:n :}
   IN-HEAD SPAN:$ STR:DATA held >str WS-SENDER:CLIENT CONTROL-MAX WS:DECODE-HEADER
   MATCH WS:decoded
      need OF false ENDOF
      frame OF KEPT held true ENDOF
   ;MATCH ;

\ The next frame's header read whole: false when the stream ends first.
: HEARD? ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn IN-HEAD 2 SPAN:TAKE READ-ALL 0= if false exit then
   2 DECODED? if drop true exit then {: size:n :}
   conn IN-HEAD 2 size 2 - SPAN:SUB READ-ALL 0= if false exit then
   size DECODED? nip ;

\ The payload of the frame heard, unmasked, when it is a pong; else the name
\ of what came.
: ANSWER$ ( TCP4:connection -- str ) {: conn:TCP4:connection :}
   IN-BODY IN-LEN @ SPAN:TAKE {: body :}
   conn body READ-ALL 0= if s" end of stream" exit then
   IN-KEY @ body WS:MASK
   IN-OP @ KIND 10 <> if IN-OP @ OP$ exit then
   body SPAN:$ ;

\ One text frame, as a server sends it.
: TEXT-OUT ( TCP4:connection str -- ) {: conn:TCP4:connection s:str :}
   true WS-OPCODE:TEXT s STR:LEN 0 WS-HEADER:MAKE WS-SENDER:SERVER OUT-HEAD WS:ENCODE-HEADER {: size:n :}
   conn OUT-HEAD size SPAN:TAKE SPAN:$ TCP4:WRITE DROP-STATUS
   conn s TCP4:WRITE DROP-STATUS ;

\ A 101, an unsolicited pong "x" and a ping "hb"; then the peer's answer,
\ written back as a text frame, and the connection closed.
: PINGS ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:TAKE-OVER drop {: conn:TCP4:connection :}
   conn SWITCHED$ TCP4:WRITE DROP-STATUS
   conn S\" \x8A\x01x\x89\x02hb" TCP4:WRITE DROP-STATUS
   conn HEARD? if conn ANSWER$ else s" end of stream" then {: said:str :}
   conn said TEXT-OUT
   conn TCP4:CLOSE DROP-STATUS ;

: ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /ws" [: OPEN ;] HTTP:ROUTE
   s" GET" s" /wrong-accept" [: WRONG-ACCEPT ;] HTTP:ROUTE
   s" GET" s" /stray" [: STRAY ;] HTTP:ROUTE
   s" GET" s" /inside" [: INSIDE ;] HTTP:ROUTE
   s" GET" s" /ping" [: PINGS ;] HTTP:ROUTE ;


\ Steps.

: DIAL ( str -- ) URL$ TIME:FOREVER TEST-WS-PEER:DIAL ;

: GOT ( n str -- ) {: kind:n want:str :}
   TIME:FOREVER TEST-WS-PEER:NEXT {: op:WS:opcode got:str :}
   op KIND kind T=
   got want T$= ;

\ The server's own status for the last socket, once it has one.
: CLOSED-WITH ( n -- ) {: want:n :}
   begin CLOSED-STATUS atomic@ 0 = while POLL-MS >MS TASK:SLEEP repeat
   CLOSED-STATUS atomic@ want T= ;

: OPEN-WS ( -- )
   0 CLOSED-STATUS atomic!
   0 OPENED-N atomic!
   s" /ws" DIAL ;

: NONE ( -- ) s" /none" DIAL ;
: WRONG ( -- ) s" /wrong-accept" DIAL ;
: READ-ONE ( -- ) TIME:FOREVER TEST-WS-PEER:NEXT drop drop ;


\ Cases.

: HANDSHAKE-CASES ( -- )
   s" a 101 opens the socket" T-LABEL
   OPEN-WS
   begin OPENED-N atomic@ 0 = while POLL-MS >MS TASK:SLEEP repeat
   OPENED-N atomic@ 1 T=
   TEST-WS-PEER:HANG-UP
   1000 CLOSED-WITH
   s" a 404 is E-PROTOCOL naming its status line" T-LABEL
   [: NONE ;] catch {: code:n :}
   code TEST-WS-PEER:E-PROTOCOL T=
   code REASON:TEXT$ s" HTTP/1.1 404" STR:CONTAINS? TTRUE
   s" a 101 with another Accept is E-PROTOCOL" T-LABEL
   [: WRONG ;] TEST-WS-PEER:E-PROTOCOL TTHROWS ;

: ECHO-CASE ( -- )
   s" text echoes" T-LABEL
   OPEN-WS
   s" hello" TEST-WS-PEER:SEND
   1 s" hello" GOT
   s" a message past the 16-bit length form echoes whole" T-LABEL
   LONG-BYTE LONG-BUF SPAN:FILL
   LONG-BUF SPAN:$ TEST-WS-PEER:SEND
   1 LONG-BUF SPAN:$ GOT
   TEST-WS-PEER:HANG-UP
   1000 CLOSED-WITH ;

: SERVER-CLOSE-CASE ( -- )
   s" the server's close is read through NEXT with its status" T-LABEL
   OPEN-WS
   s" bye" TEST-WS-PEER:SEND
   8 4000 STATUS$ GOT
   s" HANG-UP answers the server's close under 1000" T-LABEL
   TEST-WS-PEER:HANG-UP
   1000 CLOSED-WITH ;

: FRAGMENT-CASES ( -- )
   s" a continuation outside a message is E-PROTOCOL" T-LABEL
   s" /stray" DIAL
   [: READ-ONE ;] TEST-WS-PEER:E-PROTOCOL TTHROWS
   TEST-WS-PEER:HANG-UP
   s" a text frame inside a fragmented message is E-PROTOCOL" T-LABEL
   s" /inside" DIAL
   [: READ-ONE ;] TEST-WS-PEER:E-PROTOCOL TTHROWS
   TEST-WS-PEER:HANG-UP ;

\ The /ping route writes back as text the payload of the peer's answer only
\ when it is a pong, so "hb" says the ping was answered by a pong of its
\ payload and neither the ping nor the pong before it was returned.
: PING-CASE ( -- )
   s" a ping is answered by a pong of its payload, no ping or pong returned" T-LABEL
   s" /ping" DIAL
   1 s" hb" GOT
   TEST-WS-PEER:HANG-UP ;

\ NEXT's own deadline: the server writes nothing until it reads the peer's
\ next frame, so a window of 0 ms passes with nothing to read.
: DEADLINE-CASE ( -- )
   s" a NEXT whose window passes with nothing read is E-FS-TIMEOUT" T-LABEL
   OPEN-WS
   [: 0 >MS TEST-WS-PEER:NEXT drop drop ;] E-FS-TIMEOUT TTHROWS
   s" the socket is still open after it" T-LABEL
   s" after" TEST-WS-PEER:SEND
   1 s" after" GOT
   TEST-WS-PEER:HANG-UP
   1000 CLOSED-WITH ;

: RUN ( -- )
   T-RESET
   ROUTES
   SERVER-CONFIG HTTP:START
   WS-CFG WS:DEFAULTS
   WS-CFG WS:START
   HANDSHAKE-CASES ECHO-CASE SERVER-CLOSE-CASE FRAGMENT-CASES PING-CASE
   DEADLINE-CASE
   WS:STOP
   HTTP:STOP ;

RUN
T-REPORT

;package
