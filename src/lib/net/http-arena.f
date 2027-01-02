\ http-arena.f - per-connection storage for the HTTP/1.1 server
\ (src/lib/net/http.f): one record per accepted connection, holding its task,
\ its socket and what its request parses and answers, with one OS-backed span
\ carved into the input buffer, the fixed buffers, the headers of two growing
\ ones and the room an answer's pieces gather in, whose pages no answer given
\ whole touches; the body, JSON, header, segment and notes vectors are held
\ beside it, the JSON vector taking room only as a response is written into it,
\ the notes vector only while a request has notes and the body vector only
\ while a request is live.
\ STORAGE CLASS. Records on the heap, made by the listener as it accepts and
\ freed once the connection's task is joined; the running task's record is a
\ TASK:+USER slot.

\ A region is SPAN-BYTES long and each buffer's offset and capacity in it
\ follow from HEAD-LIMIT, which stays as it is while any region lives, so
\ every fixed narrowing stays in its record; an offset the parser records
\ lies inside the input it read. No socket here.

require src/lib/error.f
require src/lib/prelude.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/type/deftype.f
require src/lib/task.f
require src/lib/byte-buffer.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/adt/option.f
require src/core/exit-status.f
require src/lib/net/tcp4.f
require src/lib/json/write.f
require src/lib/reason.f

package HTTP

public
E-HTTP-STATE constant E-STATE
E-HTTP-HANDLE constant E-HANDLE
E-HTTP-IDLE constant E-IDLE
E-HTTP-CAPACITY constant E-CAPACITY
E-HTTP-ROUTE constant E-ROUTE
E-HTTP-STATIC constant E-STATIC
E-HTTP-SOCKET constant E-SOCKET
E-HTTP-HEADER constant E-HEADER

\ A connection's request under two names: the request it is parsing and the
\ response it is building. Both carry a serial no other request has had, so a
\ handle kept past the request it belonged to is rejected instead of
\ addressing the next one.
DEFTYPE REQUEST
DEFTYPE RESPONSE

\ The server's defence against a hostile client, as nginx's header limits
\ are; the head's byte limit is set before START.
64 constant MAX-HEADERS

$400 constant STREAM-CAP         \ room past the longest head, for chunk framing
$100000 constant DEFAULT-BODY-CAP
\ The body vector's room in its header's block; a longer body grows past it for
\ its request only.
$2000 constant BODY-START-CAP
$18 constant NUM-CAP             \ one number on its way into a buffer
\ The request id a fault is reported under: r, two numbers and a dash (MAKE-ID).
NUM-CAP 2 * 2 + constant ID-CAP

private

\ The header and output buffers' first capacities and the most room the JSON
\ vector keeps. Each grows past its own while one answer needs it; GIVE-BACK
\ says when all three are made again.
$800 constant HDR-START          \ response header lines
\ The JSON vector holds what JSON! or BYTES! writes, or the error text. It
\ starts with no room, and this is the most it keeps for a connection's body
\ between responses: GIVE-BACK gives it back once an answer grows it past this.
$100000 constant JSON-START
$1000 constant OUT-START         \ status line plus headers of one response, or a fault line

\ What an answer given in pieces (HTTP:WRITE) gathers before each send, and the
\ bytes kept around it for the chunk framing that goes out with it: ahead, the
\ CRLF that closes the chunk before, a size in hex and its CRLF; behind, the
\ CRLF that closes this one and the last chunk.
$10000 constant ROOM-CAP
20 constant CHUNK-HEAD-CAP
7 constant CHUNK-END-CAP

\ Where a record's access line stands: a zeroed record reads unrequested.
ENUM access unrequested unanswered undelivered unread delivered handed-off ;ENUM

\ How a record's answer is given: not yet, as one whole body, or in pieces,
\ which gather in the room until one does not fit, then flow, the head sent.
\ It has ended once the last of its pieces went. It breaks when a send fails or
\ it ends other than its head said: nothing more goes out and the connection
\ closes. A zeroed record reads building.
ENUM answering DERIVE eq building whole gathering flowing ended broken ;ENUM

\ How one request ended: complete, rejected with a status (400, 431, 413, 501),
\ or over before it was whole or answered (the deadline passed, the connection
\ failed).
SUMTYPE parse-result
   VARIANT complete ;VARIANT
   VARIANT malformed ;VARIANT
   VARIANT head-too-large ;VARIANT
   VARIANT body-too-large ;VARIANT
   VARIANT unsupported ;VARIANT
   VARIANT late ;VARIANT
   VARIANT broken ;VARIANT
;SUMTYPE

\ Where the reading of a request's body stands on the wire.
ENUM body-phase DERIVE eq
   unread sized chunk-size chunk-data chunk-end trailers whole failed
;ENUM

\ How the handler takes its request's body, one way a request: in pieces
\ (READ) or gathered whole (BODY$). A BODY$ a throw cut short stays gathering.
ENUM body-way DERIVE eq unasked pieces gathering gathered ;ENUM

\ One parsed header line, as offsets into the input buffer.
STRUCTURE header DERIVE addr
   FIELD name-at n
   FIELD name-n n
   FIELD value-at n
   FIELD value-n n
;STRUCTURE

\ One bound path segment, as offsets into the segment buffer.
STRUCTURE segment DERIVE addr
   FIELD offset n
   FIELD len n
;STRUCTURE

STRUCTURE conn DERIVE addr
   FIELD region SPAN:span<u8>
   FIELD live n
   FIELD serial n             \ the request its handles name
   FIELD number n             \ its place among the connections accepted since START
   FIELD unix bool            \ accepted on the unix socket
   FIELD task ^n
   \ What the task runs, given after-arg, once a handler took the connection.
   FIELD after [ n -- ]
   FIELD after-arg n
   FIELD next nullable<conn>  \ the LIVE list's links
   FIELD prev nullable<conn>
   FIELD gone nullable<conn>  \ the ENDED stack's link
   FIELD in-u n               \ bytes read into the input buffer
   FIELD in-at n              \ bytes of it already consumed
   FIELD body-at n            \ where the current request's head ends
   FIELD given-back n         \ 1: the answer buffers wait for MAKE-ROOM
   \ The request body BODY$ gathered so far; none while no request is live.
   FIELD body-in nullable<VEC:vector<u8>>
   \ What JSON! writes, or the error text; none while the record has none.
   FIELD json-out nullable<VEC:vector<u8>>
   FIELD json-w JSON:writer
   \ 1: JSON! has added its Content-Type to this answer's headers.
   FIELD json-typed n
   FIELD method-at n
   FIELD method-n n
   FIELD path-at n
   FIELD path-n n
   FIELD query-at n
   FIELD query-n n
   FIELD version-at n
   FIELD version-n n
   FIELD header-n n           \ headers parsed into the header vector
   FIELD headers ^VEC:vector<header>  \ MAX-HEADERS entries
   FIELD segment-n n          \ segments the matched route bound
   FIELD segments ^VEC:vector<segment> \ as many as the route naming the most binds
   FIELD route-at n           \ the matched route, -1 while none
   \ The request's notes for its access line.
   FIELD notes ^VEC:vector<u8>
   FIELD keep-alive n
   FIELD status n
   FIELD body-ptr ^u8         \ the response body, owned elsewhere
   FIELD body-len n           \ its bytes, or those of every piece given
   FIELD answer answering
   FIELD stated n             \ the Content-Length its handler stated, -1 for none
   FIELD room-u n             \ bytes of the pieces gathered, not yet sent
   FIELD seg-u n              \ bytes of decoded segment text
   FIELD id-u n               \ bytes of the current request id
   FIELD seq n                \ requests this connection has had
   FIELD start-ns n           \ mono-ns at the current request's id
   FIELD access-state access
   FIELD late-left n          \ bytes a request may still read past its deadline
   FIELD holder n             \ who holds the connection: KEPT, OFFERED or TAKEN
   \ The connection: what TAKE-OVER hands a handler and what a handler's body
   \ read reads from. serving-live is 1 until a handler takes it or a CAS to 0
   \ wins the close.
   FIELD serving TCP4:connection
   FIELD serving-live n
   \ How the request's read ended: its head's when READ-REQUEST returns, then
   \ its body's once its handler has asked for that.
   FIELD read-result parse-result
   FIELD body-state body-phase
   FIELD body-way body-way
   \ The body bytes to come of a length or a chunk, or the trailer lines a
   \ chunked body may still hold.
   FIELD body-left n
   FIELD body-got n           \ body bytes taken off the wire, whoever took them
   FIELD body-most n          \ the most body bytes the next step may take
   FIELD body-bound n         \ the selected route's body cap
   FIELD body-deadline n      \ mono-ns: the body read's deadline on silence
;STRUCTURE

HEAP CONNS conn

variable BODY-LIMIT
DEFAULT-BODY-CAP BODY-LIMIT !
$1C00 constant DEFAULT-HEAD-CAP
variable HEAD-LIMIT
DEFAULT-HEAD-CAP HEAD-LIMIT !
TYPED-VARIABLE BODY-TIMEOUT-MS option<n>  \ a body read's window of silence, ms
OPTION:NONE BODY-TIMEOUT-MS !
SCRATCH-VARIABLE IDLE-MS            \ how long a peer may stay silent, or read nothing sent to it; START sets it
SCRATCH-VARIABLE SERIALS            \ the serials minted so far, process-wide
SCRATCH-VARIABLE MOST-BINDS         \ the most {name} segments any route has

TASK:+USER MY-CONN nullable<conn>

\ Decoded path segments are never longer than the path they decode, which is
\ part of a head no longer than HEAD-LIMIT, so this buffer never grows.
: SEG-CAP ( -- n ) HEAD-LIMIT @ ;

\ What a request finds free from its first byte on.
: HEAD-ROOM ( -- n )  HEAD-LIMIT @ STREAM-CAP + ;
\ Two, so a request that begins anywhere in the first still has its room.
: IN-CAP ( -- n )     HEAD-ROOM 2 * ;
: HDR-OFF ( -- n )    IN-CAP ;
: OUT-OFF ( -- n )    HDR-OFF BUF:HDR-BYTES + ;
: SEG-OFF ( -- n )    OUT-OFF BUF:HDR-BYTES + ;
: ID-OFF ( -- n )     SEG-OFF SEG-CAP + ;
: NUM-OFF ( -- n )    ID-OFF ID-CAP + ;
: ROOM-OFF ( -- n )   NUM-OFF NUM-CAP + CHUNK-HEAD-CAP + ;
: SPAN-BYTES ( -- n ) ROOM-OFF ROOM-CAP + CHUNK-END-CAP + ;


: HANDLE ( ^conn -- n )
   CONN-SERIAL @ ;


\ Whether h names the record's current request.
: NAMES? ( n ^conn -- bool ) {: h:n rec:^conn :}
   rec CONN-LIVE @ 0<>  rec CONN-SERIAL @ h =  and ;


\ Whether h names the calling task's current request.
: CURRENT? ( n -- bool ) {: h:n :}
   MY-CONN @ MATCH nullable
      none OF false ENDOF
      some OF h swap NAMES? ENDOF
   ;MATCH ;


\ The running task's record, the only one a handler reaches without a handle.
\ A task that holds none gets E-HANDLE.
: SELF-CONN ( -- ^conn )
   MY-CONN @ MATCH nullable
      none OF E-HANDLE throw ENDOF
      some OF ENDOF
   ;MATCH ;


: RESOLVE ( n -- ^conn ) {: h:n :}
   SELF-CONN {: rec:^conn :}
   h rec NAMES? 0= if E-HANDLE throw then
   rec ;


private

: CONN-OF-REQUEST ( request -- ^conn )
   REQUEST>N RESOLVE ;


: CONN-OF-RESPONSE ( response -- ^conn )
   RESPONSE>N RESOLVE ;


: REQUEST-OF ( ^conn -- request )
   HANDLE >REQUEST ;


: RESPONSE-OF ( ^conn -- response )
   HANDLE >RESPONSE ;


\ A fresh serial retires every handle of the request before.
: MINT ( ^conn -- ) {: rec:^conn :}
   1 SERIALS atomic-add 1+ rec CONN-SERIAL ! ;


: CARVE ( SPAN:span<u8> ^conn -- ) {: region rec:^conn :}
   region rec CONN-REGION !
   rec MINT
   1 rec CONN-LIVE ! ;


: BUF-AT ( ^conn n -- ^n ) {: rec:^conn off:n :}
   rec CONN-REGION @ off BUF:HDR-BYTES SPAN:SUB SPAN:$ STR:DATA CELL-VIEW ;


: HDR-BUF ( ^conn -- ^n )     HDR-OFF BUF-AT ;
: OUT-BUF ( ^conn -- ^n )     OUT-OFF BUF-AT ;


\ The record's JSON vector deleted, if it has one.
: DROP-JSON ( ^conn -- ) {: rec:^conn :}
   rec CONN-JSON-OUT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE rec CONN-JSON-OUT ! ;


\ The record's JSON vector, which it holds while ANSWER-MADE?: every reader
\ runs only then.
: JSON-OUT ( ^conn -- ^VEC:vector<u8> )
   CONN-JSON-OUT @ MATCH nullable
      none OF
         s" http-arena.f: the JSON vector was read while given back"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH ;


\ The record's JSON vector deleted and made again empty, with no room
\ reserved: it takes room only as a response is written into it, so an idle
\ connection holds none.
: REMAKE-JSON ( ^conn -- ) {: rec:^conn :}
   rec DROP-JSON
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW
   NULLABLE:SOME rec CONN-JSON-OUT ! ;


: MAKE-VECTORS ( ^conn -- ) {: rec:^conn :}
   HEAP:ALLOCATOR MAX-HEADERS [type] header VEC:NEW
      rec CONN-HEADERS !
   HEAP:ALLOCATOR MOST-BINDS @ [type] segment VEC:NEW-N
      rec CONN-SEGMENTS !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW rec CONN-NOTES ! ;


\ The record of a connection, its number and whether it came over the unix
\ socket, otherwise zeroed: no span or vector is made yet.
: NEW-RECORD ( TCP4:connection n bool -- ^conn )
   {: conn:TCP4:connection number:n on-unix:bool :}
   CONNS-NEW {: rec:^conn :}
   conn rec CONN-SERVING !
   1 rec CONN-SERVING-LIVE !
   number rec CONN-NUMBER !
   on-unix rec CONN-UNIX !
   rec ;


\ A record's span, buffers and vectors, taken before its task is live.
\ A record is live once carved, so ARENA-CLOSE gives back whatever an open
\ that failed part way had taken: a header never opened is zero, which is a
\ disposed one, and a vector never made is NULL.
: ARENA-OPEN ( ^conn -- ) {: rec:^conn :}
   SPAN-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN rec CARVE
   rec HDR-BUF HDR-START BUF:N>BLEN BUF:INIT
   rec REMAKE-JSON
   rec OUT-BUF OUT-START BUF:N>BLEN BUF:INIT
   rec MAKE-VECTORS ;


\ The record's body vector deleted, if it has one.
: BODY-CLOSE ( ^conn -- ) {: rec:^conn :}
   rec CONN-BODY-IN @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE rec CONN-BODY-IN ! ;


\ Everything the record holds and the record itself, given back after its
\ task has been joined.
: ARENA-CLOSE ( ^conn -- ) {: rec:^conn :}
   rec CONN-LIVE @ 0 <> if
      rec BODY-CLOSE
      rec HDR-BUF BUF:DISPOSE
      rec DROP-JSON
      rec OUT-BUF BUF:DISPOSE
      rec CONN-REGION @ MEM:FREE-SPAN
   then
   rec CONN-HEADERS @ VEC:DELETE
   rec CONN-SEGMENTS @ VEC:DELETE
   rec CONN-NOTES @ VEC:DELETE
   rec CONNS-RELEASE ;


: IN-BUF ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ IN-CAP SPAN:TAKE ;


\ An empty body vector whose room, BODY-START-CAP bytes, lies in its header's
\ block, so a body that fits takes one allocation.
: BODY-OPEN ( ^conn -- ) {: rec:^conn :}
   HEAP:ALLOCATOR BODY-START-CAP [type] u8 VEC:NEW
   dup 0 VEC:RESIZE
   NULLABLE:SOME rec CONN-BODY-IN ! ;


\ The record's body vector, which it holds while a request is live: every
\ writer runs only then.
: BODY-VEC ( ^conn -- ^VEC:vector<u8> )
   CONN-BODY-IN @ MATCH nullable
      none OF
         s" http-arena.f: the body vector was written while closed"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH ;


: BODY-APPEND ( str ^conn -- ) {: bytes:str rec:^conn :}
   bytes rec BODY-VEC VEC:APPEND ;


: SEG-BUF ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ SEG-OFF SEG-CAP SPAN:SUB ;


: ID-BUF ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ ID-OFF ID-CAP SPAN:SUB ;


: NUM-BUF ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ NUM-OFF NUM-CAP SPAN:SUB ;


: ROOM-BUF ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ ROOM-OFF ROOM-CAP SPAN:SUB ;


\ The room and the framing bytes around it.
: FRAMED-ROOM ( ^conn -- SPAN:span<u8> )
   CONN-REGION @ ROOM-OFF CHUNK-HEAD-CAP - SPAN:SKIP ;


: IN-U@ ( ^conn -- n )        CONN-IN-U @ ;
: IN-U! ( n ^conn -- )        CONN-IN-U ! ;
: IN-AT@ ( ^conn -- n )       CONN-IN-AT @ ;
: IN-AT! ( n ^conn -- )       CONN-IN-AT ! ;
: BODY-AT@ ( ^conn -- n )     CONN-BODY-AT @ ;
: BODY-AT! ( n ^conn -- )     CONN-BODY-AT ! ;
: BODY-U@ ( ^conn -- n )
   CONN-BODY-IN @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;
: SLOT-STATUS@ ( ^conn -- n ) CONN-STATUS @ ;
: SLOT-STATUS! ( n ^conn -- ) CONN-STATUS ! ;
: KEEP-ALIVE@ ( ^conn -- n )  CONN-KEEP-ALIVE @ ;
: KEEP-ALIVE! ( n ^conn -- )  CONN-KEEP-ALIVE ! ;
: HEADER-N@ ( ^conn -- n )    CONN-HEADER-N @ ;
: HEADER-N! ( n ^conn -- )    CONN-HEADER-N ! ;
: SEGMENT-N@ ( ^conn -- n )   CONN-SEGMENT-N @ ;
: SEGMENT-N! ( n ^conn -- )   CONN-SEGMENT-N ! ;
: ROUTE-AT@ ( ^conn -- n )    CONN-ROUTE-AT @ ;
: ROUTE-AT! ( n ^conn -- )    CONN-ROUTE-AT ! ;
: SEG-U@ ( ^conn -- n )       CONN-SEG-U @ ;
: SEG-U! ( n ^conn -- )       CONN-SEG-U ! ;
: ID-U@ ( ^conn -- n )        CONN-ID-U @ ;
: ID-U! ( n ^conn -- )        CONN-ID-U ! ;
: BODY-LEN@ ( ^conn -- n )    CONN-BODY-LEN @ ;
: START-NS@ ( ^conn -- n )    CONN-START-NS @ ;
: START-NS! ( n ^conn -- )    CONN-START-NS ! ;
: ACCESS-STATE@ ( ^conn -- access ) CONN-ACCESS-STATE @ ;
: ACCESS-STATE! ( access ^conn -- ) CONN-ACCESS-STATE ! ;
: LATE-LEFT@ ( ^conn -- n )   CONN-LATE-LEFT @ ;
: LATE-LEFT! ( n ^conn -- )   CONN-LATE-LEFT ! ;
: BODY-PTR@ ( ^conn -- ^u8 )  CONN-BODY-PTR @ ;


: BODY-SPAN! ( str ^conn -- ) {: bytes:str rec:^conn :}
   bytes STR:DATA rec CONN-BODY-PTR !
   bytes STR:LEN rec CONN-BODY-LEN ! ;


: RESPONSE-BODY! ( str ^conn -- ) {: bytes:str rec:^conn :}
   bytes rec BODY-SPAN!
   construct answering whole rec CONN-ANSWER ! ;


\ No body at all, borrowed from nowhere: what a record answers before a body is
\ set, and what it must answer before the buffer a body borrowed is rewritten,
\ which may move it.
: DROP-BODY ( ^conn -- ) {: rec:^conn :}
   rec IN-BUF 0 SPAN:TAKE SPAN:$ rec BODY-SPAN!
   construct answering building rec CONN-ANSWER ! ;


\ Whether the answer's head has been sent, after which nothing of it changes.
: BEGUN? ( ^conn -- bool )
   CONN-ANSWER @ MATCH answering
      building OF false ENDOF
      whole OF false ENDOF
      gathering OF false ENDOF
      flowing OF true ENDOF
      ended OF true ENDOF
      broken OF true ENDOF
   ;MATCH ;


: BROKEN? ( ^conn -- bool )
   CONN-ANSWER @ construct answering broken ANSWERING-EQ ;


\ E-STATE for the call named, in the state and with the fix the second text says.
: OUT-OF-TURN ( str str -- ) {: call:str why:str :}
   REASON:OPEN call REASON:APPEND
   s"  " REASON:APPEND why REASON:APPEND
   E-STATE REASON:STOP ;


: AFTER-SENT ( str -- )
   s" after the answer's first bytes went; call it before the first HTTP:WRITE"
   OUT-OF-TURN ;


: AFTER-TAKEN ( str -- )
   s" after HTTP:TAKE-OVER; use the connection and the bytes it gave"
   OUT-OF-TURN ;


: BUF$ ( ^n -- str )  BUF:SPAN$ BUF:BLEN>N >str ;


: NEXT-SEQ ( ^conn -- n ) {: rec:^conn :}
   rec CONN-SEQ @ 1+ {: next:n :}
   next rec CONN-SEQ !
   next ;


: METHOD! ( n n ^conn -- ) {: at:n len:n rec:^conn :}
   at rec CONN-METHOD-AT ! len rec CONN-METHOD-N ! ;


: PATH! ( n n ^conn -- ) {: at:n len:n rec:^conn :}
   at rec CONN-PATH-AT ! len rec CONN-PATH-N ! ;


: QUERY! ( n n ^conn -- ) {: at:n len:n rec:^conn :}
   at rec CONN-QUERY-AT ! len rec CONN-QUERY-N ! ;


: VERSION! ( n n ^conn -- ) {: at:n len:n rec:^conn :}
   at rec CONN-VERSION-AT ! len rec CONN-VERSION-N ! ;


: SLOT-METHOD$ ( ^conn -- str ) {: rec:^conn :}
   rec IN-BUF rec CONN-METHOD-AT @ rec CONN-METHOD-N @ SPAN:SUB SPAN:$ ;


: SLOT-PATH$ ( ^conn -- str ) {: rec:^conn :}
   rec IN-BUF rec CONN-PATH-AT @ rec CONN-PATH-N @ SPAN:SUB SPAN:$ ;


: SLOT-QUERY$ ( ^conn -- str ) {: rec:^conn :}
   rec IN-BUF rec CONN-QUERY-AT @ rec CONN-QUERY-N @ SPAN:SUB SPAN:$ ;


: SLOT-VERSION$ ( ^conn -- str ) {: rec:^conn :}
   rec IN-BUF rec CONN-VERSION-AT @ rec CONN-VERSION-N @ SPAN:SUB SPAN:$ ;


\ Empty while the record holds no body vector.
: SLOT-BODY$ ( ^conn -- str )
   CONN-BODY-IN @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;


: SLOT-ID$ ( ^conn -- str ) {: rec:^conn :}
   rec ID-BUF rec ID-U@ SPAN:TAKE SPAN:$ ;


: CONN-HEADER ( ^conn n -- ^header ) {: rec:^conn at:n :}
   at 0 < if E-CAPACITY throw then
   at MAX-HEADERS >= if E-CAPACITY throw then
   rec CONN-HEADERS @ at VEC:AT ;


: HEADER+ ( n n n n ^conn -- ) {: name-at:n name-n:n value-at:n value-n:n rec:^conn :}
   rec HEADER-N@ {: at:n :}
   at MAX-HEADERS >= if E-CAPACITY throw then
   rec at CONN-HEADER {: hdr:^header :}
   name-at hdr HEADER-NAME-AT !
   name-n hdr HEADER-NAME-N !
   value-at hdr HEADER-VALUE-AT !
   value-n hdr HEADER-VALUE-N !
   at 1+ rec HEADER-N! ;


: HEADER-NAME$ ( ^conn n -- str ) {: rec:^conn at:n :}
   rec at CONN-HEADER {: hdr:^header :}
   rec IN-BUF hdr HEADER-NAME-AT @ hdr HEADER-NAME-N @ SPAN:SUB SPAN:$ ;


: HEADER-VALUE$ ( ^conn n -- str ) {: rec:^conn at:n :}
   rec at CONN-HEADER {: hdr:^header :}
   rec IN-BUF hdr HEADER-VALUE-AT @ hdr HEADER-VALUE-N @ SPAN:SUB SPAN:$ ;


: CONN-SEGMENT ( ^conn n -- ^segment ) {: rec:^conn at:n :}
   rec CONN-SEGMENTS @ at VEC:AT ;


\ A segment's value is decoded text in the record's segment buffer, not a span
\ of the request line: percent escapes make the two different strings.
: SEGMENT+C ( n ^conn -- ) {: byte:n rec:^conn :}
   byte >U8 rec SEG-BUF rec SEG-U@ SPAN:U8!
   rec SEG-U@ 1+ rec SEG-U! ;


: SEGMENT-OPEN ( ^conn -- n ) {: rec:^conn :}
   rec SEG-U@ ;


: SEGMENT-CLOSE ( n ^conn -- ) {: start:n rec:^conn :}
   rec SEGMENT-N@ {: count:n :}
   rec count CONN-SEGMENT {: seg:^segment :}
   start seg SEGMENT-OFFSET !
   rec SEG-U@ start - seg SEGMENT-LEN !
   count 1+ rec SEGMENT-N! ;


: SEGMENT$ ( ^conn n -- str ) {: rec:^conn at:n :}
   rec at CONN-SEGMENT {: seg:^segment :}
   rec SEG-BUF seg SEGMENT-OFFSET @ seg SEGMENT-LEN @ SPAN:SUB SPAN:$ ;


\ True when the buffer has grown past its first capacity n.
: GROWN? ( ^n n -- bool ) {: buf:^ start:n :}
   buf BUF:CAP@ BUF:BLEN>N start > ;


\ Disposes the buffer, live or not, and makes it again at its first capacity n.
: REMAKE ( ^n n -- ) {: buf:^ start:n :}
   buf BUF:DISPOSE
   buf start BUF:N>BLEN BUF:INIT ;


\ Once any answer buffer has grown, all three are given back. Until MAKE-ROOM
\ has made them again any of them may be disposed, so GROWN? does not read them.
: GIVE-BACK ( ^conn -- ) {: rec:^conn :}
   rec CONN-GIVEN-BACK @ 0<> if exit then
   rec HDR-BUF HDR-START GROWN?
   rec JSON-OUT VEC:CAP JSON-START > or
   rec OUT-BUF OUT-START GROWN? or 0= if exit then
   1 rec CONN-GIVEN-BACK !
   rec HDR-BUF BUF:DISPOSE
   rec DROP-JSON
   rec OUT-BUF BUF:DISPOSE ;


\ A failed allocation leaves GIVEN-BACK set, so the next request tries again.
: MAKE-ANSWER ( ^conn -- ) {: rec:^conn :}
   rec CONN-GIVEN-BACK @ 0= if exit then
   rec HDR-BUF HDR-START REMAKE
   rec REMAKE-JSON
   rec OUT-BUF OUT-START REMAKE
   0 rec CONN-GIVEN-BACK ! ;


\ True while the record has its answer buffers to build a response in.
: ANSWER-MADE? ( ^conn -- bool )  CONN-GIVEN-BACK @ 0= ;


\ The cells a request is answered and logged from, cleared before its reading
\ can throw. The input buffer's cursor survives: bytes of the next request may
\ already be in it.
: SLOT-RESET ( ^conn -- ) {: rec:^conn :}
   0 rec CONN-BODY-AT !
   0 rec CONN-METHOD-AT ! 0 rec CONN-METHOD-N !
   0 rec CONN-PATH-AT ! 0 rec CONN-PATH-N !
   0 rec CONN-QUERY-AT ! 0 rec CONN-QUERY-N !
   0 rec CONN-VERSION-AT ! 0 rec CONN-VERSION-N !
   0 rec CONN-JSON-TYPED !
   -1 rec CONN-STATED !
   0 rec CONN-SEG-U !
   0 rec CONN-ID-U !
   0 rec CONN-HEADER-N !
   0 rec CONN-SEGMENT-N !
   -1 rec CONN-ROUTE-AT !
   200 rec CONN-STATUS !
   1 rec CONN-KEEP-ALIVE !
   rec DROP-BODY ;


\ What a request is read and answered in, made once its first byte is in: an
\ idle connection holds no body block, nor the answer buffers GIVE-BACK disposed.
: MAKE-ROOM ( ^conn -- ) {: rec:^conn :}
   rec MAKE-ANSWER
   rec HDR-BUF BUF:CLEAR
   rec OUT-BUF BUF:CLEAR
   rec BODY-OPEN ;


\ A request handle is valid through SEND or takeover release, then retired
\ before its body's block goes away. Disposal also accepts a partial read.
: SLOT-FINISH ( ^conn -- ) {: rec:^conn :}
   rec MINT
   rec BODY-CLOSE
   rec GIVE-BACK ;


public

\ The configured incoming body maximum, in bytes; zero accepts empty bodies.
: BODY-CAP ( -- n ) BODY-LIMIT @ ;

\ The configured request-head maximum, in bytes.
: HEAD-CAP ( -- n ) HEAD-LIMIT @ ;

\ True only on the task answering that request: a retired handle, another
\ connection's request or a task that serves none answers false, never a throw.
: SERVING? ( request -- bool )
   REQUEST>N CURRENT? ;

;package
