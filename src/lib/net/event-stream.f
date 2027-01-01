\ event-stream.f - incremental Server-Sent Events framing over arbitrary bytes, by
\ the HTML "Parsing an event stream" algorithm (9.2.6); no socket, reconnect or
\ queue, and comments, unknown fields, id and retry are ignored. FEED's callback
\ borrows the type ("message" by default) and data; invalid UTF-8 is E-UTF8 first.
\ FINISH drops an unterminated event; FEED after it is E-STATE. A callback's throw
\ leaves the decoder failed: CLOSE it. STORAGE CLASS. CALLER-OWNED (a state record).
\
\ A line is read as a machine whose state, STATE-PLACE, says where its next
\ bytes go; a line's end, in any state, opens the next line in `name`.
\   name     LINE, up to the colon; `gap` at a colon, `ignored` at one that
\            starts the line
\   gap      one space is dropped, then the name in LINE picks the next state
\   data     BODY, and an LF at the line's end
\   event    EVENT, emptied as the state is entered
\   ignored  nowhere: a comment's or another field's
\ A line that ends in `name` is blank, which dispatches, or a field with an
\ empty value.

require src/lib/error.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/string.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package SSE
private

ENUM place name gap data event ignored ;ENUM

public

-9450 constant E-FIRST
-9459 constant E-LAST
-9450 s" a decoder was used out of turn: FEED or FINISH of one not live, CLOSE of one not open, or OPEN of storage still open"
   ERROR:FAULT E-STATE
\ Nothing in Habu throws this code; it stays public for programs that do.
-9452 s" a negative length, or bytes at a null address" ERROR:CODE E-SOURCE
-9453 s" an event's type or data is not valid UTF-8" ERROR:CODE E-UTF8

\ Each vector is made at its first use and deleted by CLOSE.
STRUCTURE state OPAQUE DERIVE addr
   FIELD run n
   FIELD bom n
   FIELD cr bool
   FIELD place place
   FIELD data bool
   FIELD line nullable<VEC:vector<u8>>
   FIELD body nullable<VEC:vector<u8>>
   FIELD event nullable<VEC:vector<u8>>
;STRUCTURE

STRUCTURE decoder OPAQUE FIELD state ^state ;STRUCTURE

private

0 constant CLOSED
1 constant LIVE
2 constant FINISHED
3 constant FAILED

0 constant BOM-START
1 constant BOM-EF
2 constant BOM-EF-BB
3 constant BOM-DONE
$EF constant BOM-FIRST
$BB constant BOM-SECOND
$BF constant BOM-THIRD
10 constant LF
13 constant CR
32 constant SP
58 constant COLON

\ The room an emptied BODY keeps.
4096 constant BODY-KEPT

: ST@ ( ^state -- n ) STATE-RUN @ ;
: ST! ( n ^state -- ) STATE-RUN ! ;
: BOM@ ( ^state -- n ) STATE-BOM @ ;
: BOM! ( n ^state -- ) STATE-BOM ! ;
: CR@ ( ^state -- bool ) STATE-CR @ ;
: CR! ( bool ^state -- ) STATE-CR ! ;
: DATA? ( ^state -- bool ) STATE-DATA @ ;
: DATA! ( bool ^state -- ) STATE-DATA ! ;
: PLACE! ( place ^state -- ) STATE-PLACE ! ;
\ The cell's vector, made when the cell holds none.
: MADE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME cell !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: LINE ( ^state -- ^VEC:vector<u8> ) STATE-LINE MADE ;
: BODY ( ^state -- ^VEC:vector<u8> ) STATE-BODY MADE ;
: EVENT ( ^state -- ^VEC:vector<u8> ) STATE-EVENT MADE ;

: CHECK-LIVE ( ^state -- ) ST@ LIVE <> if E-STATE throw then ;
: CHECK-OPEN ( ^state -- )
   ST@ dup CLOSED = if drop E-STATE throw then
   dup LIVE = if drop exit then
   dup FINISHED = if drop exit then
   FAILED = if exit then
   E-STATE throw ;

\ The cell's vector deleted, if made, and the cell holding none.
: DELETED ( ^nullable<VEC:vector<u8>> -- )
   {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE cell ! ;

: DELETE-VECS ( ^state -- )
   {: state:^ :}
   state STATE-LINE DELETED
   state STATE-BODY DELETED
   state STATE-EVENT DELETED ;

: RESET-EVENT ( ^state -- )
   {: state:^ :}
   state BODY 0 VEC:RESIZE
   state EVENT 0 VEC:RESIZE
   false state DATA! ;

: DISPATCH ( ^state a [ a str str -- ] -- )
   {: state:^ ctx:a cb :}
   state DATA? 0= if state RESET-EVENT exit then
   FAILED state ST!
   state EVENT VEC:BYTES {: kind:str :}
   state BODY VEC:BYTES {: body:str :}
   body STR:DATA body STR:LEN 1- >str {: data:str :}
   kind UTF8:VALID? 0= if E-UTF8 throw then
   data UTF8:VALID? 0= if E-UTF8 throw then
   ctx
   kind STR:LEN 0= if s" message" else kind then
   data cb execute
   state RESET-EVENT
   LIVE state ST! ;

\ The value of the field LINE names begins.
: VALUE-START ( ^state -- )
   {: state:^ :}
   state LINE VEC:BYTES {: field:str :}
   field s" data" STR:= if
      true state DATA!
      construct place data
   else field s" event" STR:= if
      state EVENT 0 VEC:RESIZE
      construct place event
   else
      construct place ignored
   then then state PLACE! ;

: VALUE-END ( ^state -- )
   {: state:^ :}
   state STATE-PLACE @ MATCH place
      name OF ENDOF
      gap OF ENDOF
      data OF LF state BODY VEC:PUSH c! ENDOF
      event OF ENDOF
      ignored OF ENDOF
   ;MATCH ;

: END-LINE ( ^state a [ a str str -- ] -- )
   {: state:^ ctx:a cb :}
   state STATE-PLACE @ MATCH place
      name OF
         state LINE VEC:COUNT 0= if state ctx cb DISPATCH
         else state VALUE-START then
      ENDOF
      gap OF state VALUE-START ENDOF
      data OF ENDOF
      event OF ENDOF
      ignored OF ENDOF
   ;MATCH
   state VALUE-END
   state LINE 0 VEC:RESIZE
   construct place name state PLACE! ;

\ The BOM machine's move on the next byte; the answer is the number of bytes
\ consumed. The start of a BOM that does not finish is the first line's.
: BOM-STEP ( ^state u8 -- n )
   {: state:^ byte:u8 :}
   state BOM@ BOM-START = if
      byte BOM-FIRST = if BOM-EF state BOM! 1 exit then
      BOM-DONE state BOM! 0 exit
   then
   state BOM@ BOM-EF = if
      byte BOM-SECOND = if BOM-EF-BB state BOM! 1 exit then
      BOM-DONE state BOM!
      s\" \xEF" state LINE VEC:APPEND 0 exit
   then
   BOM-DONE state BOM!
   byte BOM-THIRD = if 1 exit then
   s\" \xEF\xBB" state LINE VEC:APPEND 0 ;

: TERM? ( u8 -- bool ) dup LF = swap CR = or ;

\ The offset of the first CR or LF in the span, else its length.
: TERM-AT ( str -- n )
   {: src:str :}
   0 begin dup src STR:LEN < while
      dup src STR:DATA + c@ TERM? if exit then
      1+
   repeat ;

\ The offset of the first colon, CR or LF in the span, else its length.
: NAME-END ( str -- n )
   {: src:str :}
   0 begin dup src STR:LEN < while
      dup src STR:DATA + c@ dup COLON = swap TERM? or if exit then
      1+
   repeat ;

\ The bytes before the span's first terminator.
: RUN$ ( str -- str ) dup TERM-AT >r STR:DATA r> >str ;

: APPENDED ( str ^VEC:vector<u8> -- n )
   {: run:str v:^ :}
   run v VEC:APPEND  run STR:LEN ;

: COLON-SEEN ( ^state -- )
   {: state:^ :}
   state LINE VEC:COUNT 0= if construct place ignored
   else construct place gap then state PLACE! ;

\ Takes the name's bytes and a colon that ends it.
: NAME-STEP ( ^state str -- n )
   {: state:^ src:str :}
   src NAME-END {: u:n :}
   src STR:DATA u >str state LINE VEC:APPEND
   u src STR:LEN = if u exit then
   src STR:DATA u + c@ COLON <> if u exit then
   state COLON-SEEN
   u 1+ ;

: GAP-STEP ( ^state str -- n )
   {: state:^ src:str :}
   state VALUE-START
   src STR:DATA c@ SP = if 1 else 0 then ;

\ The line machine's move on the span, whose first byte ends no line; the
\ answer is the number of bytes consumed, 0 only as `gap` is left.
: LINE-STEP ( ^state str -- n )
   {: state:^ src:str :}
   state STATE-PLACE @ MATCH place
      name OF state src NAME-STEP ENDOF
      gap OF state src GAP-STEP ENDOF
      data OF src RUN$ state BODY APPENDED ENDOF
      event OF src RUN$ state EVENT APPENDED ENDOF
      ignored OF src TERM-AT ENDOF
   ;MATCH ;

\ The answer is the number of bytes consumed. An LF after a CR ends no line.
: STEP ( ^state str a [ a str str -- ] -- n )
   {: state:^ src:str ctx:a cb :}
   src STR:DATA c@ {: byte:u8 :}
   state BOM@ BOM-DONE <> if state byte BOM-STEP exit then
   state CR@ if
      false state CR!
      byte LF = if 1 exit then
   then
   byte TERM? 0= if state src LINE-STEP exit then
   state ctx cb END-LINE
   byte CR = state CR!
   1 ;

\ Gives back an empty BODY's room past BODY-KEPT, unless memory is too short to
\ move it. FEED asks once, after its last byte: its events share the room.
: BODY-TRIM ( ^state -- )
   BODY {: body:^ :}
   body VEC:COUNT 0<>  body VEC:CAP BODY-KEPT <=  or if exit then
   [: body BODY-KEPT VEC:TRIM-N ;] catch {: code:n :}
   code 0<> code E-MEM-MAP <> and if code throw then ;

public

\ A state record is zero-initialized before its first OPEN and remains exclusive
\ until CLOSE. CLOSE clears the run state so the same record can be reopened.
: OPEN ( ^state -- decoder )
   {: state:^ :}
   state ST@ CLOSED <> if E-STATE throw then
   BOM-START state BOM!
   construct place name state PLACE!
   false state CR! false state DATA!
   LIVE state ST!
   state DECODER-MAKE ;

: FEED ( decoder str a [ a &str &str -- ] -- )
   {: d:decoder src:str ctx:a cb :}
   d DECODER-UNMAKE {: state:^ :}
   state CHECK-LIVE
   0 begin dup src STR:LEN < while
      {: at:n :} state
      src STR:DATA at + src STR:LEN at - >str
      ctx cb STEP at +
   repeat drop
   state BODY-TRIM ;

: FINISH ( decoder -- )
   DECODER-UNMAKE {: state:^ :}
   state CHECK-LIVE
   FINISHED state ST! ;

: CLOSE ( decoder -- )
   DECODER-UNMAKE {: state:^ :}
   state CHECK-OPEN
   state DELETE-VECS
   CLOSED state ST! ;

;package
