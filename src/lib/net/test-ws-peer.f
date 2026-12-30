\ test-ws-peer.f - a WebSocket client for tests, never a production one: one
\ connection at a time to a server on an IPv4 literal. DIAL takes
\ ws://<ipv4>:<port><path>?<query> and shakes hands within ms; a window of
\ TIME:FOREVER, there or in NEXT, waits with no deadline. The TCP connect
\ before the handshake is TCP4:CONNECT's, which ms does not bound. It sends RFC
\ 6455 section 1.3's sample key, so a 101 must carry the Accept of that key,
\ and SHA1 and BASE64 compute it. SEND sends one text frame, masked under one
\ fixed key: the RFC's unpredictable key guards proxies a test never
\ crosses; its bytes are sent as given, UTF-8 or not. NEXT answers the next
\ whole message, fragments joined, up to MESSAGE-MAX bytes: text, binary, or
\ close with the close frame's payload, status then reason; it answers
\ each ping with a pong of its payload and returns neither pings nor pongs.
\ An end of stream or a failed read before a frame is whole answers close
\ with status 1006, as WS reports a socket lost without a close frame
\ (src/lib/net/ws.f, message). HANG-UP sends close 1000 and closes the
\ connection without waiting: a test that wants the server's close calls
\ NEXT first. A DIAL hangs up the connection before it. With no connection,
\ SEND and HANG-UP do nothing and NEXT answers close 1006. A write that fails
\ is not reported: the read after it finds the end.
\ Rejections: a URL not of that form is TCP4:E-OPERAND; a failed connect
\ E-FS-IO with its errno; ms passing in DIAL or NEXT E-FS-TIMEOUT, never
\ for a window of TIME:FOREVER, which waits with no deadline; a server
\ that breaks RFC 6455 E-PROTOCOL, stating the status line or the frame;
\ a frame header the codec rejects its WS code, and a message past
\ MESSAGE-MAX E-WS-TOO-BIG. A DIAL that throws leaves no connection.
\ STORAGE CLASS. PROCESS-WIDE: the one connection, its read buffer and the
\ vectors NEXT answers from and frames are written in; one task uses them at
\ a time. NEXT's answer is valid until the next NEXT or DIAL.

require src/lib/error.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/number/types.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/time.f
require src/lib/fs.f
require src/lib/base64.f
require src/lib/crypto/sha1.f
require src/lib/net/tcp4.f
require src/lib/net/ws-frame.f

package TEST-WS-PEER
private

\ Codes -10340..-10349, the block after REGISTRY's.
-10340 constant E-FIRST
-10349 constant E-LAST

public

-10340 s" the server broke RFC 6455: a handshake answered other than 101 or with a wrong Sec-WebSocket-Accept, or a fragment sequence the RFC forbids"
   ERROR:CODE E-PROTOCOL

$4000000 constant MESSAGE-MAX     \ 64 MiB: the longest message NEXT joins

private

CAST: BLEN>N ( NUMBER:byte-len -- n )

$37FA213D constant MASK-KEY       \ the masking key of RFC 6455 section 5.7's examples
$10000 constant RX-CAP            \ what one read takes of the stream
$4000 constant HEAD-MAX           \ the longest answer head DIAL reads
125 constant CONTROL-MAX          \ a control frame's longest payload
1006 constant LOST-STATUS
10 constant LF

RX-CAP SPAN-BUFFER: RX            \ bytes read and not yet taken: RX-AT to RX-U
variable RX-AT
variable RX-U
WS:HEADER-MAX SPAN-BUFFER: RX-HEAD
WS:HEADER-MAX SPAN-BUFFER: TX-HEAD
CONTROL-MAX SPAN-BUFFER: CONTROL  \ a ping's or pong's payload
1 SPAN-BUFFER: ONE
2 SPAN-BUFFER: STATUS
SHA1:CTX-BYTES SPAN-BUFFER: SHA-CTX
SHA1:DIGEST-BYTES SPAN-BUFFER: DIGEST
$20 SPAN-BUFFER: ACCEPT-BUF
TYPED-VARIABLE CONN TCP4:connection
variable LIVE                     \ 1 while CONN is open
variable DEADLINE-AT              \ the mono-ns deadline of the DIAL under way
TYPED-VARIABLE TX ^VEC:vector<u8>     \ the request, then each frame sent
TYPED-VARIABLE MSG ^VEC:vector<u8>    \ the message NEXT answers, as it is joined
TYPED-VARIABLE HEAD ^VEC:vector<u8>   \ the answer head DIAL reads
\ The last frame header read.
variable RX-FIN
TYPED-VARIABLE RX-OP WS:opcode
variable RX-LEN
\ NEXT's one state past its frame: between messages (INSIDE 0) or inside a
\ fragmented one, whose opcode is MSG-OP (INSIDE 1). A text or binary frame
\ starts a message and one without fin enters it; a continuation is taken
\ only inside one, and the one with fin leaves it; a close or a lost stream
\ leaves it too.
variable INSIDE
TYPED-VARIABLE MSG-OP WS:opcode
TYPED-VARIABLE ANSWER-OP WS:opcode


: KEY$ ( -- str ) s" dGhlIHNhbXBsZSBub25jZQ==" ;
: GUID$ ( -- str ) s" 258EAFA5-E914-47DA-95CA-C5AB0DC85B11" ;

\ The vectors, made at the first DIAL and kept for the process.
: VECTORS ( -- )
   TX @ NULL-PTR = if HEAP:ALLOCATOR VEC:NEW-BYTES TX ! then
   MSG @ NULL-PTR = if HEAP:ALLOCATOR VEC:NEW-BYTES MSG ! then
   HEAD @ NULL-PTR = if HEAP:ALLOCATOR VEC:NEW-BYTES HEAD ! then ;

: TX+ ( str -- ) TX @ VEC:APPEND ;

: DROP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;

: DROP-CONN ( -- )
   LIVE @ 0= if exit then
   0 LIVE !
   CONN @ TCP4:CLOSE DROP-STATUS ;


\ URLs.

: BAD-URL ( str -- ) {: url:str :}
   REASON:OPEN
   url false REASON:QUOTE
   s" : give ws://<ipv4>:<port><path>?<query>, as ws://127.0.0.1:8080/ws" REASON:APPEND
   TCP4:E-OPERAND REASON:STOP ;

\ One strict decimal octet, no padding; -1 when it is not one.
: OCTET ( str -- n ) {: s:str :}
   s STR:LEN 3 > if -1 exit then
   s STR:LEN 1 > s STR:DATA c@ [char] 0 = and if -1 exit then
   s STR:PARSE-POS
   MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH
   dup 255 > if drop -1 then ;

\ The address of the dotted quad's last left octets, after acc; -1 when the
\ text is not one.
: QUAD ( n str n -- n ) {: acc:n s:str left:n :}
   left 1 = if
      s OCTET dup 0< if exit then
      acc 8 lshift or exit
   then
   s [char] . STR:CUT {: head:str rest:str found:bool :}
   found 0= if -1 exit then
   head OCTET {: v:n :}
   v 0< if -1 exit then
   acc 8 lshift v or rest left 1- RECURSE ;

\ Where the authority ends: at the first `/` or `?`, else the end.
: AUTHORITY-END ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c [char] / = c [char] ? = or if i unloop exit then
   loop
   s STR:LEN ;

\ The opening handshake's request, written in TX, and the address and port
\ the URL names.
: REQUEST ( str -- n n ) {: url:str :}
   url s" ws://" STR:STARTS-WITH? 0= if url BAD-URL then
   url 5 url STR:LEN 5 - STR:SLICE {: rest:str :}
   rest AUTHORITY-END {: at:n :}
   rest 0 at STR:SLICE {: auth:str :}
   rest at rest STR:LEN at - STR:SLICE {: target:str :}
   auth [char] : STR:CUT {: host:str digits:str colon:bool :}
   colon 0= if url BAD-URL then
   0 host 4 QUAD {: addr:n :}
   addr 0< if url BAD-URL then
   digits STR:PARSE-POS
   MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH {: port:n :}
   port 1 < port 65535 > or if url BAD-URL then
   TX @ 0 VEC:RESIZE-N
   s" GET " TX+
   target STR:LEN 0= if s" /" TX+ then
   target STR:LEN 0 > if target STR:DATA c@ [char] ? = if s" /" TX+ then then
   target TX+
   S\"  HTTP/1.1\r\nHost: " TX+ auth TX+
   S\" \r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: " TX+
   KEY$ TX+
   S\" \r\nSec-WebSocket-Version: 13\r\n\r\n" TX+
   addr port ;


\ Reading.

: AVAIL ( -- n ) RX-U @ RX-AT @ - ;

\ One read into RX once the stream answers: false at its end or a failed
\ read. E-FS-TIMEOUT once the deadline has passed with nothing to read.
: FILL ( n -- bool ) {: deadline:n :}
   begin
      CONN @ deadline TIME:LEFT TCP4:READABLE-WITHIN?
      MATCH TCP4:ready-result
         ready OF ENDOF
         idle OF E-FS-TIMEOUT throw ENDOF
         failed OF drop ENDOF
      ;MATCH
      CONN @ RX SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:TRY-READ
      MATCH TCP4:try-read-result
         data OF BLEN>N ENDOF
         closed OF drop -1 ENDOF
         empty OF 0 ENDOF
         failed OF drop -1 ENDOF
      ;MATCH
   dup 0 = while drop
   repeat {: k:n :}
   0 RX-AT !
   k 0 < if 0 RX-U ! false exit then
   k RX-U ! true ;

\ Fills the span from the stream: false when it ends first.
: TAKE ( SPAN:span<u8> n -- bool ) {: dst deadline:n :}
   0 begin dup dst SPAN:LEN < while {: done:n :}
      AVAIL 0= if deadline FILL 0= if false exit then then
      AVAIL dst SPAN:LEN done - min {: k:n :}
      RX RX-AT @ k SPAN:SUB SPAN:$ dst done k SPAN:SUB SPAN:COPY
      k RX-AT +!
      done k +
   repeat drop true ;


\ The handshake.

: REFUSED ( str -- ) {: why:str :}
   DROP-CONN
   why E-PROTOCOL REASON:THROW ;

: CRLF2$ ( -- str ) S\" \r\n\r\n" ;

\ The answer head, its blank line included, and not a byte past it.
: READ-HEAD ( -- )
   HEAD @ 0 VEC:RESIZE-N
   begin HEAD @ VEC:BYTES CRLF2$ STR:ENDS-WITH? 0= while
      HEAD @ VEC:COUNT HEAD-MAX >= if s" the handshake's answer head runs past 16384 bytes" REFUSED then
      ONE DEADLINE-AT @ TAKE 0= if s" the connection ended before the handshake's answer" REFUSED then
      ONE SPAN:$ HEAD @ VEC:APPEND
   repeat ;

\ The value of the head's Sec-WebSocket-Accept line, empty when it has none;
\ the head's lines after its first.
: ACCEPT-IN ( str -- str ) {: rest:str :}
   rest STR:LEN 0= if rest exit then
   rest LF STR:CUT drop {: line:str more:str :}
   line [char] : STR:CUT {: name:str value:str found:bool :}
   found name STR:TRIM s" Sec-WebSocket-Accept" STR:=CI and if value STR:TRIM exit then
   more RECURSE ;

\ The Accept a 101 must carry for KEY$ (section 4.2.2).
: ACCEPT$ ( -- str )
   SHA-CTX SHA1:START
   SHA-CTX KEY$ SHA1:FEED
   SHA-CTX GUID$ SHA1:FEED
   SHA-CTX SHA1:FINISH DIGEST SHA1:DIGEST!
   DIGEST SPAN:$ ACCEPT-BUF BASE64:ENCODE {: n:n :}
   ACCEPT-BUF n SPAN:TAKE SPAN:$ ;

: STATUS-LINE ( -- str )
   HEAD @ VEC:BYTES {: h:str :}
   h 13 STR:CUT drop drop ;

: SHAKE ( -- )
   CONN @ TX @ VEC:BYTES TCP4:WRITE DROP-STATUS
   READ-HEAD
   HEAD @ VEC:BYTES s" HTTP/1.1 101 " STR:STARTS-WITH? 0= if
      REASON:OPEN
      s" the handshake was answered " REASON:APPEND
      STATUS-LINE false REASON:QUOTE
      DROP-CONN
      E-PROTOCOL REASON:STOP
   then
   HEAD @ VEC:BYTES LF STR:CUT drop nip ACCEPT-IN {: got:str :}
   got ACCEPT$ STR:= 0= if
      REASON:OPEN
      s" the 101's Sec-WebSocket-Accept is " REASON:APPEND
      got false REASON:QUOTE
      s" , not " REASON:APPEND ACCEPT$ REASON:APPEND
      DROP-CONN
      E-PROTOCOL REASON:STOP
   then ;


\ Frames.

: FRAME-OUT ( bool WS:opcode str -- ) {: fin:bool op s:str :}
   fin op s STR:LEN MASK-KEY WS-HEADER:MAKE WS-SENDER:CLIENT TX-HEAD WS:ENCODE-HEADER {: size:n :}
   TX @ 0 VEC:RESIZE-N
   TX-HEAD size SPAN:TAKE SPAN:$ TX+
   s TX+
   MASK-KEY TX @ VEC:SPAN size s STR:LEN SPAN:SUB WS:MASK
   CONN @ TX @ VEC:BYTES TCP4:WRITE DROP-STATUS ;

: STATUS$ ( n -- str ) {: code:n :}
   code 8 rshift >U8 STATUS 0 SPAN:U8!
   code >U8 STATUS 1 SPAN:U8!
   STATUS SPAN:$ ;

\ The answer for a stream that ended with no close frame.
: LOST ( -- bool )
   0 INSIDE !
   MSG @ 0 VEC:RESIZE-N
   LOST-STATUS STATUS$ MSG @ VEC:APPEND
   WS-OPCODE:CLOSE ANSWER-OP !
   true ;

: KEEP ( WS:header n -- ) {: h size:n :}
   h WS-HEADER:UNMAKE {: fin:bool op len:n key:n :}
   fin bool>n RX-FIN !
   op RX-OP !
   len RX-LEN ! ;

\ True once the n bytes held are a whole header; until then the count it
\ takes.
: DECODED? ( n -- n bool ) {: held:n :}
   RX-HEAD SPAN:$ STR:DATA held >str WS-SENDER:SERVER MESSAGE-MAX WS:DECODE-HEADER
   MATCH WS:decoded
      need OF false ENDOF
      frame OF KEEP held true ENDOF
   ;MATCH ;

: READ-HEADER ( n -- bool ) {: deadline:n :}
   RX-HEAD 2 SPAN:TAKE deadline TAKE 0= if false exit then
   2 DECODED? if drop true exit then {: size:n :}
   RX-HEAD 2 size 2 - SPAN:SUB deadline TAKE 0= if false exit then
   size DECODED? nip ;

: OP$ ( WS:opcode -- str )
   MATCH WS:opcode
      continuation OF s" continuation" ENDOF
      text OF s" text" ENDOF
      binary OF s" binary" ENDOF
      close OF s" close" ENDOF
      ping OF s" ping" ENDOF
      pong OF s" pong" ENDOF
   ;MATCH ;

: OUT-OF-ORDER ( str -- ) {: why:str :}
   REASON:OPEN
   s" the server sent a " REASON:APPEND RX-OP @ OP$ REASON:APPEND
   s"  frame " REASON:APPEND why REASON:APPEND
   E-PROTOCOL REASON:STOP ;

\ The frame's payload behind the message joined so far: false when the
\ stream ends first.
: JOIN ( n -- bool ) {: deadline:n :}
   MSG @ VEC:COUNT RX-LEN @ + MESSAGE-MAX > if E-WS-TOO-BIG throw then
   MSG @ RX-LEN @ VEC:EXTEND-N deadline TAKE ;

\ Whether the frame just joined ended its message, which it then answers.
: ENDED? ( -- bool )
   RX-FIN @ 0= if 1 INSIDE ! false exit then
   0 INSIDE !
   MSG-OP @ ANSWER-OP !
   true ;

: STARTED ( n -- bool ) {: deadline:n :}
   INSIDE @ 0<> if s" inside a fragmented message" OUT-OF-ORDER then
   MSG @ 0 VEC:RESIZE-N
   RX-OP @ MSG-OP !
   deadline JOIN 0= if LOST exit then
   ENDED? ;

: CONTINUED ( n -- bool ) {: deadline:n :}
   INSIDE @ 0= if s" outside a message" OUT-OF-ORDER then
   deadline JOIN 0= if LOST exit then
   ENDED? ;

: CLOSING ( n -- bool ) {: deadline:n :}
   0 INSIDE !
   MSG @ 0 VEC:RESIZE-N
   deadline JOIN 0= if LOST exit then
   WS-OPCODE:CLOSE ANSWER-OP !
   true ;

\ A ping is answered (flag true) with its payload; a pong is let pass.
: CONTROL-FRAME ( n bool -- bool ) {: deadline:n answer:bool :}
   CONTROL RX-LEN @ SPAN:TAKE deadline TAKE 0= if LOST exit then
   answer if
      true WS-OPCODE:PONG CONTROL RX-LEN @ SPAN:TAKE SPAN:$ FRAME-OUT
   then
   false ;

\ One frame: true once a whole message, a close or the stream's end is the
\ answer.
: FRAME ( n -- bool ) {: deadline:n :}
   deadline READ-HEADER 0= if LOST exit then
   RX-OP @
   MATCH WS:opcode
      continuation OF deadline CONTINUED ENDOF
      text OF deadline STARTED ENDOF
      binary OF deadline STARTED ENDOF
      close OF deadline CLOSING ENDOF
      ping OF deadline true CONTROL-FRAME ENDOF
      pong OF deadline false CONTROL-FRAME ENDOF
   ;MATCH ;

: ANSWER ( -- WS:opcode str )
   ANSWER-OP @ MSG @ VEC:BYTES ;


\ One connection.

: OPENED ( TCP4:connection -- )
   CONN !
   1 LIVE !
   0 RX-AT ! 0 RX-U !
   0 INSIDE ! ;

public

: HANG-UP ( -- )
   LIVE @ 0= if exit then
   WS:CLOSE-NORMAL STATUS WS:CLOSE-CODE!
   true WS-OPCODE:CLOSE STATUS SPAN:$ FRAME-OUT
   DROP-CONN ;

: DIAL ( str ms -- ) {: url:str window:ms :}
   HANG-UP
   VECTORS
   window TIME:DEADLINE DEADLINE-AT !
   url REQUEST {: addr:n port:n :}
   addr TCP4:ADDRESS port TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF OPENED ENDOF
      failed OF TCP4:ERRNO>N E-FS-IO FS:ERRNO-STOP ENDOF
   ;MATCH
   [: SHAKE ;] catch {: code:n :}
   code 0<> if
      code REASON:KEEP {: why :}
      DROP-CONN
      why code REASON:THROW-KEPT
   then ;

: SEND ( str -- ) {: s:str :}
   LIVE @ 0= if exit then
   true WS-OPCODE:TEXT s FRAME-OUT ;

: NEXT ( ms -- WS:opcode str ) {: window:ms :}
   LIVE @ 0= if LOST drop ANSWER exit then
   window TIME:DEADLINE {: deadline:n :}
   begin deadline FRAME 0= while repeat
   ANSWER ;

;package
