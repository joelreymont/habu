\ event-stream.f - incremental Server-Sent Events framing over arbitrary bytes, by
\ the HTML "Parsing an event stream" algorithm (9.2.6); no socket, reconnect or
\ queue, and comments, unknown fields, id and retry are ignored. FEED's callback
\ borrows the type ("message" by default) and data; invalid UTF-8 is E-UTF8 first.
\ FINISH drops an unterminated event; FEED after it is E-STATE. A callback's throw
\ leaves the decoder failed: CLOSE it. STORAGE CLASS. CALLER-OWNED (a state record).

require src/lib/error.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/string.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package SSE
public

-9450 constant E-FIRST
-9459 constant E-LAST
-9450 s" a decoder was used out of turn: FEED or FINISH of one not live, CLOSE of one not open, or OPEN of storage still open"
   ERROR:FAULT E-STATE
-9452 s" FEED was given a negative length, or bytes at a null address" ERROR:CODE E-SOURCE
-9453 s" an event's type or data is not valid UTF-8" ERROR:CODE E-UTF8

\ Each vector is made at its first use and deleted by CLOSE.
STRUCTURE state OPAQUE DERIVE addr
   FIELD run n
   FIELD bom n
   FIELD cr bool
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

: ST@ ( ^state -- n ) STATE-RUN @ ;
: ST! ( n ^state -- ) STATE-RUN ! ;
: BOM@ ( ^state -- n ) STATE-BOM @ ;
: BOM! ( n ^state -- ) STATE-BOM ! ;
: CR@ ( ^state -- bool ) STATE-CR @ ;
: CR! ( bool ^state -- ) STATE-CR ! ;
: DATA? ( ^state -- bool ) STATE-DATA @ ;
: DATA! ( bool ^state -- ) STATE-DATA ! ;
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

: COLON-AT ( str -- n )
   {: src:str :}
   src STR:LEN 0 ?do
      src STR:DATA i + c@ COLON = if i unloop exit then
   loop
   src STR:LEN ;

: SPLIT-FIELD ( str -- str str )
   {: src:str :}
   src COLON-AT {: at:n :}
   at src STR:LEN = if
      src  src STR:DATA src STR:LEN + 0 >str exit
   then
   src STR:DATA at >str
   src STR:DATA at 1+ + src STR:LEN at 1+ - {: value:^ vu:n :}
   vu 0 > if value c@ SP = if value 1+ vu 1- >str exit then then
   value vu >str ;

: FIELD-LINE ( ^state -- )
   {: state:^ :}
   state LINE VEC:BYTES {: src:str :}
   src STR:DATA c@ COLON = if exit then
   src SPLIT-FIELD {: name:str value:str :}
   name s" data" STR:= if
      value state BODY VEC:APPEND
      LF state BODY VEC:PUSH c!
      true state DATA!
      exit
   then
   name s" event" STR:= if
      state EVENT 0 VEC:RESIZE
      value state EVENT VEC:APPEND
   then ;

: END-LINE ( ^state a [ a str str -- ] -- )
   {: state:^ ctx:a cb :}
   state LINE VEC:COUNT 0= if
      state ctx cb DISPATCH
   else
      state FIELD-LINE
   then
   state LINE 0 VEC:RESIZE ;

: BYTE ( ^state u8 a [ a str str -- ] -- )
   {: state:^ byte:u8 ctx:a cb :}
   state CR@ if
      false state CR!
      byte LF = if exit then
   then
   byte CR = if
      state ctx cb END-LINE
      true state CR!
      exit
   then
   byte LF = if state ctx cb END-LINE exit then
   byte state LINE VEC:PUSH c! ;

: BOM-BYTE ( ^state u8 a [ a str str -- ] -- )
   {: state:^ byte:u8 ctx:a cb :}
   state BOM@ BOM-START = if
      byte BOM-FIRST = if BOM-EF state BOM! exit then
      BOM-DONE state BOM!
      state byte ctx cb BYTE exit
   then
   state BOM@ BOM-EF = if
      byte BOM-SECOND = if BOM-EF-BB state BOM! exit then
      BOM-DONE state BOM!
      state BOM-FIRST ctx cb BYTE
      state byte ctx cb BYTE exit
   then
   state BOM@ BOM-EF-BB = if
      BOM-DONE state BOM!
      byte BOM-THIRD = if exit then
      state BOM-FIRST ctx cb BYTE
      state BOM-SECOND ctx cb BYTE
      state byte ctx cb BYTE exit
   then
   state byte ctx cb BYTE ;

\ The offset of the first CR or LF in the span, else its length.
: TERM-AT ( str -- n )
   {: src:str :}
   0 begin dup src STR:LEN < while
      dup src STR:DATA + c@ dup LF = swap CR = or if exit then
      1+
   repeat ;

\ Feed the bytes before the next terminator as one append, which is what BYTE
\ does for each of them once the BOM is settled: a pending CR is answered by
\ the first non-LF byte. Terminators and BOM bytes go through BOM-BYTE. The
\ answer is the number of bytes consumed.
: STEP ( ^state str a [ a str str -- ] -- n )
   {: state:^ src:str ctx:a cb :}
   state BOM@ BOM-DONE = if
      src TERM-AT {: run:n :}
      run 0 > if
         false state CR!
         src STR:DATA run >str state LINE VEC:APPEND
         run exit
      then
   then
   state src STR:DATA c@ ctx cb BOM-BYTE
   1 ;

public

\ A state record is zero-initialized before its first OPEN and remains exclusive
\ until CLOSE. CLOSE clears the run state so the same record can be reopened.
: OPEN ( ^state -- decoder )
   {: state:^ :}
   state ST@ CLOSED <> if E-STATE throw then
   BOM-START state BOM!
   false state CR! false state DATA!
   LIVE state ST!
   state DECODER-MAKE ;

: FEED ( decoder str a [ a &str &str -- ] -- )
   {: d:decoder src:str ctx:a cb :}
   d DECODER-UNMAKE {: state:^ :}
   state CHECK-LIVE
   src STR:LEN 0 < if E-SOURCE throw then
   src STR:LEN 0 > src STR:DATA 0= and if E-SOURCE throw then
   0 begin dup src STR:LEN < while
      {: at:n :} state
      src STR:DATA at + src STR:LEN at - >str
      ctx cb STEP at +
   repeat drop ;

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
