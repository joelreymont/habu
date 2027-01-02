\ http-response.f - the response a handler builds in its connection's record: a
\ status, header lines, a borrowed body span or the pieces of one, and the
\ error answer every rejection shares, rendered by the one hook ON-ERROR
\ installs (src/lib/net/http.f).
require src/lib/net/http-request.f
require src/lib/json.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/error.f
require src/lib/span.f
require src/lib/net/http-arena.f
require src/lib/net/tcp4.f
require src/lib/byte-buffer.f
require src/lib/json/write.f
require src/lib/reason.f
require src/lib/fmt.f

package HTTP

private

$2D constant DASH-BYTE
10 constant DECIMAL
$30 constant ZERO-BYTE
1000 constant MS-PER-S
204 constant NO-CONTENT

\ The throw of a handler's WRITE whose send failed or stalled.
E-HTTP-BODY-WRITE constant E-BODY-WRITE

: OUT+ ( str ^conn -- ) {: src:str rec:^conn :}
   src STR:DATA src STR:LEN BUF:N>BLEN rec OUT-BUF BUF:APPEND-SPAN ;


: OUT+C ( n ^conn -- ) {: byte:n rec:^conn :}
   byte rec OUT-BUF BUF:APPEND-BYTE ;


: HDR+ ( str ^conn -- ) {: src:str rec:^conn :}
   src STR:DATA src STR:LEN BUF:N>BLEN rec HDR-BUF BUF:APPEND-SPAN ;


: HDR+C ( n ^conn -- ) {: byte:n rec:^conn :}
   byte rec HDR-BUF BUF:APPEND-BYTE ;


: CRLF+ ( ^conn -- ) {: rec:^conn :}
   CR rec OUT+C
   LF rec OUT+C ;


: NUM-DIGITS ( n ^conn n -- n ) {: value:n rec:^conn at:n :}
   value DECIMAL >= if value DECIMAL / rec at RECURSE else at then {: next:n :}
   value DECIMAL mod ZERO-BYTE + >U8 rec NUM-BUF next SPAN:U8!
   next 1+ ;


\ One nonnegative number as text in the record's number scratch, which the
\ next number in the same record overwrites.
: NUM$ ( n ^conn -- str ) {: value:n rec:^conn :}
   value 0 < if E-CAPACITY throw then
   value rec 0 NUM-DIGITS {: len:n :}
   rec NUM-BUF len SPAN:TAKE SPAN:$ ;


: ID+C ( u8 ^conn -- ) {: byte:u8 rec:^conn :}
   byte rec ID-BUF rec ID-U@ SPAN:U8!
   rec ID-U@ 1+ rec ID-U! ;


: ID+ ( str ^conn -- ) {: src:str rec:^conn :}
   src rec ID-BUF rec ID-U@ SPAN:SKIP SPAN:COPY
   rec ID-U@ src STR:LEN + rec ID-U! ;


\ The identity one request is reported under: its connection's number and how
\ many requests that connection has had, which no two live requests share.
: MAKE-ID ( ^conn -- ) {: rec:^conn :}
   mono-ns rec START-NS!
   construct access unanswered rec ACCESS-STATE!
   0 rec ID-U!
   s" r" rec ID+
   rec CONN-NUMBER @ rec NUM$ rec ID+
   DASH-BYTE rec ID+C
   rec NEXT-SEQ rec NUM$ rec ID+ ;


\ The reason phrase of each code in IANA's HTTP status code registry. An
\ unregistered code gets an empty phrase, which RFC 9112 section 4 allows.
: REASON$ ( n -- str )
   case
      100 of s" Continue" endof
      101 of s" Switching Protocols" endof
      102 of s" Processing" endof
      103 of s" Early Hints" endof
      200 of s" OK" endof
      201 of s" Created" endof
      202 of s" Accepted" endof
      203 of s" Non-Authoritative Information" endof
      204 of s" No Content" endof
      205 of s" Reset Content" endof
      206 of s" Partial Content" endof
      207 of s" Multi-Status" endof
      208 of s" Already Reported" endof
      226 of s" IM Used" endof
      300 of s" Multiple Choices" endof
      301 of s" Moved Permanently" endof
      302 of s" Found" endof
      303 of s" See Other" endof
      304 of s" Not Modified" endof
      305 of s" Use Proxy" endof
      307 of s" Temporary Redirect" endof
      308 of s" Permanent Redirect" endof
      400 of s" Bad Request" endof
      401 of s" Unauthorized" endof
      402 of s" Payment Required" endof
      403 of s" Forbidden" endof
      404 of s" Not Found" endof
      405 of s" Method Not Allowed" endof
      406 of s" Not Acceptable" endof
      407 of s" Proxy Authentication Required" endof
      408 of s" Request Timeout" endof
      409 of s" Conflict" endof
      410 of s" Gone" endof
      411 of s" Length Required" endof
      412 of s" Precondition Failed" endof
      413 of s" Content Too Large" endof
      414 of s" URI Too Long" endof
      415 of s" Unsupported Media Type" endof
      416 of s" Range Not Satisfiable" endof
      417 of s" Expectation Failed" endof
      421 of s" Misdirected Request" endof
      422 of s" Unprocessable Content" endof
      423 of s" Locked" endof
      424 of s" Failed Dependency" endof
      425 of s" Too Early" endof
      426 of s" Upgrade Required" endof
      428 of s" Precondition Required" endof
      429 of s" Too Many Requests" endof
      431 of s" Request Header Fields Too Large" endof
      451 of s" Unavailable For Legal Reasons" endof
      500 of s" Internal Server Error" endof
      501 of s" Not Implemented" endof
      502 of s" Bad Gateway" endof
      503 of s" Service Unavailable" endof
      504 of s" Gateway Timeout" endof
      505 of s" HTTP Version Not Supported" endof
      506 of s" Variant Also Negotiates" endof
      507 of s" Insufficient Storage" endof
      508 of s" Loop Detected" endof
      511 of s" Network Authentication Required" endof
      s" " swap
   endcase ;


: STATUS-LINE ( ^conn -- ) {: rec:^conn :}
   s" HTTP/1.1 " rec OUT+
   rec SLOT-STATUS@ rec NUM$ rec OUT+
   SP rec OUT+C
   rec SLOT-STATUS@ REASON$ rec OUT+
   rec CRLF+ ;


\ A kept answer states the idle deadline in whole seconds, rounded down, so a
\ client that honours Keep-Alive retires the connection before the server
\ closes it.
: CONNECTION-HEADER ( ^conn -- ) {: rec:^conn :}
   s" Connection: " rec OUT+
   rec KEEP-ALIVE@ 0= if s" close" rec OUT+ rec CRLF+ exit then
   s" keep-alive" rec OUT+
   rec CRLF+
   s" Keep-Alive: timeout=" rec OUT+
   IDLE-MS @ MS-PER-S / rec NUM$ rec OUT+
   rec CRLF+ ;


\ A 304 carries no body, and no length unless its handler states one: the cached
\ representation supplies both.
\ A 204 has nothing to send at all, so it carries neither.
: BODYLESS? ( n -- bool ) {: status:n :}
   status NO-CONTENT = if true exit then
   status 304 = ;


: LENGTH-LINE ( n ^conn -- ) {: len:n rec:^conn :}
   s" Content-Length: " rec OUT+
   len rec NUM$ rec OUT+
   rec CRLF+ ;


\ The length the handler stated, else the body's. RFC 9110 8.6 lets a 304 state
\ one and forbids it a 204.
: LENGTH-HEADER ( ^conn -- ) {: rec:^conn :}
   rec SLOT-STATUS@ {: status:n :}
   rec CONN-STATED @ {: stated:n :}
   stated 0 >= status NO-CONTENT <> and if stated rec LENGTH-LINE exit then
   status BODYLESS? if exit then
   rec BODY-LEN@ rec LENGTH-LINE ;


\ The Request-Id line, written through the quotation: a record's answer and a
\ taken connection's build their heads in different buffers.
: ID-LINE ( str [ str -- ] -- ) {: id:str put :}
   s" Request-Id: " put execute
   id put execute
   s\" \r\n" put execute ;


: HEAD-LINES ( ^conn -- ) {: rec:^conn :}
   rec OUT-BUF BUF:CLEAR
   rec STATUS-LINE
   rec HDR-BUF BUF$ rec OUT+
   rec SLOT-ID$ [: rec OUT+ ;] ID-LINE
   rec CONNECTION-HEADER ;


: HEAD-BYTES ( ^conn -- ) {: rec:^conn :}
   rec HEAD-LINES
   rec LENGTH-HEADER
   rec CRLF+ ;


: HEAD? ( ^conn -- bool )
   SLOT-METHOD$ s" HEAD" STR:= ;


\ An answer sent as its head alone: a bodyless status, or HEAD, which has the
\ same length as GET.
: NO-BODY? ( ^conn -- bool ) {: rec:^conn :}
   rec SLOT-STATUS@ BODYLESS? if true exit then
   rec HEAD? ;


\ Sends the answer's next bytes, its access line to say so when the peer stopped
\ reading them.
: SEND-SPAN ( TCP4:connection str ^conn -- bool )
   {: conn:TCP4:connection bytes:str rec:^conn :}
   conn bytes WRITE-SPAN
   MATCH written
      sent OF true ENDOF
      stalled OF construct access unread rec ACCESS-STATE! false ENDOF
      broken OF false ENDOF
   ;MATCH ;


: SEND-WHOLE ( TCP4:connection ^conn -- bool ) {: conn:TCP4:connection rec:^conn :}
   rec HEAD-BYTES
   conn rec OUT-BUF BUF$ rec SEND-SPAN 0= if false exit then
   rec NO-BODY? if true exit then
   conn rec BODY-PTR@ rec BODY-LEN@ >str rec SEND-SPAN ;


\ An answer in pieces whose handler stated no length is chunked; HTTP/1.0 has no
\ chunks, so there it ends at the close.
: CHUNKING? ( ^conn -- bool ) {: rec:^conn :}
   rec CONN-STATED @ 0 >= if false exit then
   rec SLOT-VERSION$ s" HTTP/1.1" STR:= ;


\ Whether the answer was cut short, by its handler, a send or a halt, and its
\ client has neither a length nor chunks to tell it so.
: CUT-UNTOLD? ( ^conn -- bool ) {: rec:^conn :}
   rec CONN-ANSWER @ MATCH answering
      building OF false ENDOF
      whole OF false ENDOF
      gathering OF false ENDOF
      flowing OF true ENDOF
      ended OF false ENDOF
      broken OF true ENDOF
   ;MATCH
   0= if false exit then
   rec CONN-STATED @ 0 < rec CHUNKING? 0= and ;


\ The head of an answer in pieces, built before the first of it is sent.
: PIECES-HEAD ( ^conn -- ) {: rec:^conn :}
   rec CONN-STATED @ {: stated:n :}
   rec CHUNKING? {: chunks:bool :}
   stated 0 < chunks 0= and if 0 rec KEEP-ALIVE! then
   rec HEAD-LINES
   stated 0 >= if stated rec LENGTH-LINE then
   chunks if s\" Transfer-Encoding: chunked\r\n" rec OUT+ then
   rec CRLF+ ;


\ A failed or stalled send breaks the answer and ends its handler.
: UNBROKEN ( bool ^conn -- ) {: sent:bool rec:^conn :}
   sent if exit then
   construct answering broken rec CONN-ANSWER !
   E-BODY-WRITE throw ;


: SEND-HEAD ( ^conn -- ) {: rec:^conn :}
   construct answering flowing rec CONN-ANSWER !
   rec CONN-SERVING @ rec OUT-BUF BUF$ rec SEND-SPAN rec UNBROKEN ;


: HEX-DIGIT ( n -- u8 ) {: d:n :}
   d DECIMAL < if d ZERO-BYTE + else d DECIMAL - [char] a + then >U8 ;


\ A chunk's line is written from its end, which lies where the room begins, to
\ its first byte, whose offset each word answers.
: BYTE-BEFORE ( u8 SPAN:span<u8> n -- n ) {: byte:u8 into:SPAN:span<u8> end:n :}
   end 1- {: at:n :}
   byte into at SPAN:U8!
   at ;


: CRLF-BEFORE ( SPAN:span<u8> n -- n ) {: into:SPAN:span<u8> end:n :}
   LF into end BYTE-BEFORE {: at:n :}
   CR into at BYTE-BEFORE ;


: HEX-BEFORE ( n SPAN:span<u8> n -- n ) {: value:n into:SPAN:span<u8> end:n :}
   value HEX-BASE mod HEX-DIGIT into end BYTE-BEFORE {: at:n :}
   value HEX-BASE < if at exit then
   value HEX-BASE / into at RECURSE ;


\ The line that opens a chunk of size bytes, behind the CRLF that closes the
\ chunk before it: that CRLF never goes in a send of its own.
: CHUNK-LINE ( n ^conn -- n ) {: size:n rec:^conn :}
   rec FRAMED-ROOM {: into:SPAN:span<u8> :}
   into CHUNK-HEAD-CAP CRLF-BEFORE {: end:n :}
   size into end HEX-BEFORE {: at:n :}
   rec BODY-LEN@ rec CONN-ROOM-U @ = if at exit then
   into at CRLF-BEFORE ;


\ Sends what the room holds as the start of a chunk of size bytes, 0 for none,
\ with the tail bytes laid behind it.
: SEND-ROOM ( n n ^conn -- bool ) {: size:n tail:n rec:^conn :}
   size 0 > rec CHUNKING? and if size rec CHUNK-LINE else CHUNK-HEAD-CAP then {: at:n :}
   CHUNK-HEAD-CAP at - rec CONN-ROOM-U @ + tail + {: len:n :}
   rec CONN-SERVING @ rec FRAMED-ROOM at len SPAN:SUB SPAN:$ rec SEND-SPAN ;


\ Lays the end of a chunked answer behind what the room holds; its length.
: LAST-CHUNK ( ^conn -- n ) {: rec:^conn :}
   rec CHUNKING? 0= if 0 exit then
   s\" \r\n0\r\n\r\n"
   rec FRAMED-ROOM CHUNK-HEAD-CAP rec CONN-ROOM-U @ + SPAN:SKIP SPAN:COPY
   CHUNK-END-CAP ;


: SEND-END ( ^conn -- bool ) {: rec:^conn :}
   rec CONN-ROOM-U @ rec LAST-CHUNK rec SEND-ROOM 0= if false exit then
   construct answering ended rec CONN-ANSWER !
   true ;


\ The handler has returned: what is left of its answer, true when all of it went.
: SEND ( TCP4:connection response -- bool ) {: conn:TCP4:connection subject:response :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec CONN-ANSWER @ MATCH answering
      building OF conn rec SEND-WHOLE ENDOF
      whole OF conn rec SEND-WHOLE ENDOF
      gathering OF conn rec SEND-WHOLE ENDOF
      flowing OF rec SEND-END ENDOF
      ended OF true ENDOF
      broken OF false ENDOF
   ;MATCH ;


: OPEN-ROOM ( ^conn -- ) {: rec:^conn :}
   0 rec CONN-ROOM-U !
   rec ROOM-BUF 0 SPAN:TAKE SPAN:$ rec BODY-SPAN!
   construct answering gathering rec CONN-ANSWER ! ;


: ROOM-LEFT ( ^conn -- n ) {: rec:^conn :}
   ROOM-CAP rec CONN-ROOM-U @ - ;


: GATHER ( str ^conn -- ) {: piece:str rec:^conn :}
   piece rec ROOM-BUF rec CONN-ROOM-U @ SPAN:SKIP SPAN:COPY
   piece STR:LEN rec CONN-ROOM-U +!
   piece STR:LEN rec CONN-BODY-LEN +! ;


\ Sends a room filled from a piece that is longer than what is left of it. The
\ rest gathers in the room when it fits there, else goes from where it lies, in
\ the same chunk.
: SPILL ( str ^conn -- ) {: piece:str rec:^conn :}
   rec ROOM-LEFT {: fill:n :}
   piece STR:DATA fill + piece STR:LEN fill - >str {: rest:str :}
   rest STR:LEN ROOM-CAP > {: long:bool :}
   piece STR:DATA fill >str rec GATHER
   ROOM-CAP long if rest STR:LEN + then 0 rec SEND-ROOM rec UNBROKEN
   0 rec CONN-ROOM-U !
   long 0= if rest rec GATHER exit then
   rec CONN-SERVING @ rest rec SEND-SPAN rec UNBROKEN
   rest STR:LEN rec CONN-BODY-LEN +! ;


\ While an answer gathers: whether HEAD or a status without a body dropped
\ pieces the room had no place for.
: PIECES-DROPPED? ( ^conn -- bool ) {: rec:^conn :}
   rec BODY-LEN@ rec CONN-ROOM-U @ <> ;


\ Whether the piece takes the body past the length its handler stated.
: PAST-STATED? ( str ^conn -- bool ) {: piece:str rec:^conn :}
   rec CONN-STATED @ {: stated:n :}
   stated 0 >= rec BODY-LEN@ piece STR:LEN + stated > and ;


: LENGTH-DIFFERS ( ^conn -- ) {: rec:^conn :}
   REASON:OPEN s" HTTP:HEADER! stated a Content-Length of " REASON:APPEND
   rec CONN-STATED @ FMT:INT$ REASON:APPEND
   s"  for a body of " REASON:APPEND rec BODY-LEN@ FMT:INT$ REASON:APPEND
   s"  bytes; state the body's length, or none" REASON:APPEND
   E-STATE REASON:STOP ;


\ A body of another length than its handler stated is the handler's fault. HEAD
\ and a status without a body may state one and give nothing, and a broken
\ answer has already failed.
: LENGTH-AGREES ( ^conn -- ) {: rec:^conn :}
   rec CONN-STATED @ {: stated:n :}
   stated 0 < stated rec BODY-LEN@ = or if exit then
   rec NO-BODY? rec BROKEN? or if exit then
   rec LENGTH-DIFFERS ;


\ Whether WRITE has given some of the body.
: PIECED? ( ^conn -- bool )
   CONN-ANSWER @ MATCH answering
      building OF false ENDOF
      whole OF false ENDOF
      gathering OF true ENDOF
      flowing OF true ENDOF
      ended OF true ENDOF
      broken OF true ENDOF
   ;MATCH ;


: AFTER-PIECE ( str -- )
   s" after HTTP:WRITE; give a body whole or in pieces, never both"
   OUT-OF-TURN ;


\ The record's writer over the record's JSON vector, empty and ready to be
\ chained. Each record holds its own writer and vector (src/lib/json/write.f keeps no
\ state), so two connections write JSON at once without a lock between them.
\ The writer may move the bytes a previous body borrowed, so that body goes
\ first: a body that does not finish leaves none.
: OPEN-JSON ( ^conn -- ) {: rec:^conn :}
   rec DROP-BODY
   rec CONN-JSON-W rec JSON-OUT JSON:OPEN drop ;


\ Whatever the body left behind, the writer is done with: a closed writer
\ rejects every emitter, so a body quotation that kept its writer cannot write
\ into the next request's answer.
: CLOSE-JSON ( ^conn -- ) {: rec:^conn :}
   rec CONN-JSON-W JSON:CLOSE ;


: BAD-NAME ( str -- ) {: name:str :}
   REASON:OPEN s" header name " REASON:APPEND
   name REASON:SHOWN REASON:QUOTE s" : " REASON:APPEND REASON:EXPECTED
   s" a token (RFC 9110 5.6.2): letters, digits and !#$%&'*+-.^_`|~"
   REASON:APPEND
   name STR:LEN 0= if
      REASON:FOUND s" an empty name" REASON:APPEND REASON:FIX
   else
      name [: TOKEN-BYTE? ;] REJECTED-AT {: at:n :}
      name STR:DATA at + c@ at REASON:FOUND-BYTE REASON:FIX
   then
   s" spell the name with those bytes only" REASON:APPEND
   E-HEADER REASON:STOP ;


\ The value may be a secret: the text shows of it only the CR, LF or NUL and
\ its offset.
: BAD-VALUE ( str str -- ) {: name:str value:str :}
   REASON:OPEN s" header " REASON:APPEND
   name REASON:SHOWN REASON:QUOTE s" 's value: " REASON:APPEND REASON:EXPECTED
   s" no CR, LF or NUL (RFC 9110 5.5)" REASON:APPEND
   value [: VALUE-BYTE? ;] REJECTED-AT {: at:n :}
   value STR:DATA at + c@ at REASON:FOUND-BYTE REASON:FIX
   s" encode the value or drop the byte" REASON:APPEND
   E-HEADER REASON:STOP ;


: BAD-LENGTH ( str -- ) {: value:str :}
   REASON:OPEN s" header `Content-Length`'s value: " REASON:APPEND
   REASON:EXPECTED s" decimal digits (RFC 9110 8.6)" REASON:APPEND
   REASON:FOUND value REASON:SHOWN REASON:QUOTE
   REASON:FIX s" state the body's length in bytes" REASON:APPEND
   E-HEADER REASON:STOP ;


: STATE-LENGTH ( str ^conn -- ) {: value:str rec:^conn :}
   value LENGTH-VALUE {: len:n :}
   len 0 < if value BAD-LENGTH then
   len rec CONN-STATED ! ;


\ A status that gives a body cannot follow pieces dropped for one that has none.
: PIECES-KEPT ( ^conn -- ) {: rec:^conn :}
   rec CONN-ANSWER @ construct answering gathering ANSWERING-EQ 0= if exit then
   rec PIECES-DROPPED? rec HEAD? 0= and if
      s" HTTP:STATUS! gives a body to an answer whose HTTP:WRITE bytes a status without one dropped; set the status before the first HTTP:WRITE"
      E-STATE REASON:THROW
   then ;


public

\ E-STATE once the first send of the answer's WRITEs has gone.
: STATUS! ( response n -- ) {: subject:response status:n :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec BEGUN? if s" HTTP:STATUS!" AFTER-SENT then
   status BODYLESS? 0= if rec PIECES-KEPT then
   status rec SLOT-STATUS! ;


\ The status the response will be sent with: 200 until STATUS! or an error
\ answer sets another.
: STATUS@ ( response -- n ) {: subject:response :}
   subject CONN-OF-RESPONSE SLOT-STATUS@ ;


\ The caller owns the name and the value only for this call. A name that is not
\ a token, or a value holding CR, LF or NUL, throws E-HEADER before any write.
\ A Connection value listing close writes no line: the answer says close alone,
\ and the server closes the connection after it, as for a request's close.
\ Content-Length writes no line of its own either: it states the body's length,
\ which the answer carries once. A body of another length is E-STATE, thrown by
\ the WRITE that passes it or once the handler returns; a value that is not
\ digits is E-HEADER. After the first send of the answer's WRITEs, E-STATE.
: HEADER! ( response str str -- )
   {: subject:response name:str value:str :}
   name TOKEN? 0= if name BAD-NAME then
   value FIELD-VALUE? 0= if name value BAD-VALUE then
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec BEGUN? if s" HTTP:HEADER!" AFTER-SENT then
   name s" Content-Length" STR:=CI if value rec STATE-LENGTH exit then
   name s" Connection" STR:=CI if
      value s" close" LIST-HAS? if 0 rec KEEP-ALIVE! exit then
   then
   name rec HDR+
   COLON rec HDR+C
   SP rec HDR+C
   value rec HDR+
   CR rec HDR+C
   LF rec HDR+C ;


private

\ States the answer's Content-Type as JSON, once an answer.
: JSON-TYPED ( response -- )
   {: subject:response :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec CONN-JSON-TYPED @ 0<> if exit then
   subject s" Content-Type" s" application/json" HEADER!
   1 rec CONN-JSON-TYPED ! ;

public

\ The body is BORROWED: it must stay valid until the response has been sent,
\ which a literal, a loaded static file and the record's own JSON vector all are.
\ A body is given whole, by BODY!, JSON! or BYTES!, the last one standing, or in
\ pieces by WRITE: one of them after a WRITE is E-STATE.
: BODY! ( response str -- ) {: subject:response bytes:str :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec PIECED? if s" HTTP:BODY!" AFTER-PIECE then
   bytes rec RESPONSE-BODY! ;


\ A JSON body written by `body` through the record's own writer and kept in the
\ record's own vector, with the Content-Type this word adds itself, once per
\ answer: a second JSON! replaces the body the first wrote. Only the task
\ that owns the record may build its response. The writer is closed however the
\ body ended, and a body that did not finish is no answer at all, the body an
\ earlier JSON! wrote dropped too.
: JSON! ( response [ ^JSON:writer -- ^JSON:writer ] -- )
   {: subject:response body :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec PIECED? if s" HTTP:JSON!" AFTER-PIECE then
   rec OPEN-JSON
   [: rec CONN-JSON-W body execute
      JSON:WRITTEN$ rec RESPONSE-BODY! ;]
   [: rec CLOSE-JSON ;] finally
   subject JSON-TYPED ;


\ A body appended by `body` into the record's own vector, emptied first, and
\ sent from there: unlike BODY!, nothing the quotation read need outlive this
\ call. It shares JSON!'s vector: a later BYTES! replaces the body, and an
\ answer is built by BYTES! or by JSON!, never both, since JSON! adds its own
\ Content-Type and BYTES! adds none: the caller states it. Only the task that
\ owns the record may build its response. A body that did not finish is no
\ answer at all, the body an earlier BYTES! or JSON! wrote dropped too. Once
\ an answer has grown the vector past JSON-START (1 MiB), the record gives it
\ back after the send and makes it again empty for the next request.
: BYTES! ( response [ &^VEC:vector<u8> -- ] -- )
   {: subject:response body :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec PIECED? if s" HTTP:BYTES!" AFTER-PIECE then
   rec DROP-BODY
   rec JSON-OUT {: out:^VEC:vector<u8> :}
   out 0 VEC:RESIZE
   out body execute
   out VEC:BYTES rec RESPONSE-BODY! ;


private

\ The whole error answer as text in the record's JSON vector: the code, the
\ message and the request id the fault was reported under, on one line.
: ERROR-TEXT+ ( str ^conn -- ) {: src:str rec:^conn :}
   src rec JSON-OUT VEC:APPEND ;


: PLAIN-ERROR ( response n str str -- )
   {: subject:response status:n code:str message:str :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   subject status STATUS!
   rec JSON-OUT 0 VEC:RESIZE
   code rec ERROR-TEXT+
   s" : " rec ERROR-TEXT+
   message rec ERROR-TEXT+
   s"  (request " rec ERROR-TEXT+
   rec SLOT-ID$ rec ERROR-TEXT+
   S\" )\n" rec ERROR-TEXT+
   subject s" Content-Type" s" text/plain; charset=utf-8" HEADER!
   rec JSON-OUT VEC:BYTES rec RESPONSE-BODY! ;


\ The quotation lives in a buffer declared to hold one, the checker's proven
\ quotation store (src/lib/task.f): an xt in a plain cell would lose the effect.
1 TYPED-BUFFER ERROR-HOOK [ response n str str -- ]


: PLAIN-ERRORS ( -- )
   [: PLAIN-ERROR ;] 0 ERROR-HOOK ! ;

PLAIN-ERRORS


\ A header line that describes the body: its name begins `Content-`, in any
\ case.
: BODY-HEADER? ( str -- bool ) {: line:str :}
   s" Content-" {: prefix:str :}
   line STR:LEN prefix STR:LEN < if false exit then
   line STR:DATA prefix STR:LEN >str prefix STR:=CI ;


\ Answers the length of the header lines kept. A move only goes down, so the
\ lines still to read are intact.
: KEEP-LINES ( ^conn -- n ) {: rec:^conn :}
   rec HDR-BUF BUF:SPAN {: lines :}
   0 0
   begin {: from:n to:n :}
      from lines SPAN:LEN >= if to exit then
      lines SPAN:$ LF from STR:SPLIT-NEXT drop {: line:str next:n :}
      line BODY-HEADER? if next to else
         next lines SPAN:LEN min from - {: len:n :}
         lines from len SPAN:SUB SPAN:$ lines to len SPAN:SUB SPAN:COPY
         next to len +
      then
   again ;


: DROP-BODY-HEADERS ( ^conn -- ) {: rec:^conn :}
   rec KEEP-LINES BUF:N>BLEN rec HDR-BUF BUF:LEN!
   -1 rec CONN-STATED !
   0 rec CONN-JSON-TYPED ! ;


: IN-REQUEST? ( ^conn -- bool )
   ACCESS-STATE@
   MATCH access
      unrequested OF false ENDOF
      unanswered OF true ENDOF
      undelivered OF true ENDOF
      unread OF true ENDOF
      delivered OF true ENDOF
      handed-off OF true ENDOF
   ;MATCH ;


\ The record of the request this task serves, if it serves one.
: SERVING ( -- nullable<conn> )
   MY-CONN @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: rec:^conn :}
         rec IN-REQUEST? if rec NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;


public

\ The id this request is reported under: the head of every answer sent from
\ the response carries it as `Request-Id`, and an error answer's body quotes it
\ too, so a client's report and the server's own line name one request.
\ The bytes are the record's, rewritten by its next request.
: REQUEST-ID$ ( response -- str )
   CONN-OF-RESPONSE SLOT-ID$ ;


\ The TIME:MONO-NS reading the request began at, which HTTP's access line
\ counts its milliseconds from.
: REQUEST-START-NS ( response -- n )
   CONN-OF-RESPONSE START-NS@ ;


\ On a connection's task serving a request, handed off or not, that request's
\ REQUEST-ID$ and true; anywhere else an empty string and false.
: CURRENT-ID$ ( -- str bool )
   SERVING MATCH nullable
      none OF s" " false ENDOF
      some OF SLOT-ID$ true ENDOF
   ;MATCH ;


\ On a connection's task serving a request, handed off or not, that request's
\ REQUEST-START-NS and true; anywhere else 0 and false.
: CURRENT-START-NS ( -- n bool )
   SERVING MATCH nullable
      none OF 0 false ENDOF
      some OF START-NS@ true ENDOF
   ;MATCH ;


\ Every rejection and fault this server answers, and any a handler answers
\ itself, as the installed hook renders it; plain text until ON-ERROR says
\ otherwise. Every hook renders on the answer less its body and the `Content-*`
\ headers that describe it; the other headers the handler wrote stay. E-STATE
\ once the first send of the answer's WRITEs has gone.
: ERROR! ( response n str str -- )
   {: subject:response status:n code:str message:str :}
   subject CONN-OF-RESPONSE {: rec:^conn :}
   rec BEGUN? if s" HTTP:ERROR!" AFTER-SENT then
   rec DROP-BODY
   rec DROP-BODY-HEADERS
   subject status code message 0 ERROR-HOOK @ execute
   rec LENGTH-AGREES ;


;package
