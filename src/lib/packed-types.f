\ A local byte-valued type directory. Callers own the extent, logical row
\ count and scratch; compact modes support point access without expanding
\ the block. The all-raw fallback never grows by more than one byte.
require src/lib/packed-array.f
require src/lib/string.f
require src/lib/le.f

package PACKED-TYPES
public
-113942 s" packed type directory is inconsistent" ERROR:CODE E-TYPES
4096 constant MAX-COUNT
256 constant SCRATCH-BYTES
private
0 constant CONSTANT-TYPE
1 constant RAW-TYPES
2 constant PALETTE-TYPES
3 constant RUN-TYPES
: NEED ( bool -- ) 0= if E-TYPES throw then ;
: SIZE? ( n -- ) dup 0 >= swap MAX-COUNT <= and NEED ;
: TYPE ( n str -- u8 ) STR:DATA swap + c@ ;
: RUNS ( str -- n ) {: input:str :}
   input STR:LEN 0= if 0 exit then
   1 input STR:LEN 1 ?do
      i input TYPE i 1- input TYPE <> if 1+ then
   loop ;
: FILL-PALETTE ( str ^u8 -- n ) {: input:str map:^u8 :}
   256 0 do 0 map i + c! loop
   input STR:LEN 0 ?do 1 map i input TYPE + c! loop
   0 256 0 do map i + c@ 0<> if 1+ then loop ;
: RAW ( str ^u8 -- n ) {: input:str out:^u8 :}
   RAW-TYPES >U8 out c! input STR:DATA out 1+ input STR:LEN BYTE-COPY
   input STR:LEN 1+ ;
: PALETTE ( str ^u8 ^u8 n -- n ) {: input:str out:^u8 map:^u8 kinds:n :}
   PALETTE-TYPES >U8 out c! kinds 1- >U8 out 1+ c!
   0 256 0 do {: code:n :}
      map i + c@ 0<> if
         code >U8 map i + c! i >U8 out 2 + code + c! code 1+
      else code then
   loop drop
   kinds 1- PACKED-ARRAY:WIDTH {: width:n :}
   input STR:LEN width PACKED-ARRAY:BYTES {: size:n :}
   out 2 + kinds + size >str {: lanes:str :}
   size 0 ?do 0 lanes STR:DATA i + c! loop
   input STR:LEN 0 ?do
      map i input TYPE + c@ i width lanes PACKED-ARRAY:PUT
   loop 2 kinds + size + ;
: RUN ( str ^u8 -- n ) {: input:str out:^u8 :}
   RUN-TYPES >U8 out c!
   1 input STR:LEN 1+ 1 ?do
      i input STR:LEN = if true else i input TYPE i 1- input TYPE <> then
      if {: at:n :}
         i out at + LE:U16! i 1- input TYPE out at 2 + + c! at 3 +
      then
   loop ;
public
\ Nonoverlapping caller buffers: output room input length + one, scratch
\ 256 bytes. For AT and RANK, VERIFY the admitted sealed representation.
: PACK ( str str ^u8 -- n ) {: input:str output:str scratch:^u8 :}
   input STR:LEN {: count:n :} count SIZE?
   output STR:LEN count 1+ >= NEED
   count 0= if input output STR:DATA RAW exit then
   input RUNS {: runs:n :}
   runs 1 = if CONSTANT-TYPE >U8 output STR:DATA c!
      0 input TYPE output STR:DATA 1+ c! 2 exit then
   input scratch FILL-PALETTE {: kinds:n :}
   count kinds 1- PACKED-ARRAY:WIDTH PACKED-ARRAY:BYTES kinds + 2 + {: palette:n :}
   runs 3 * 1+ {: run:n :}
   palette count 1+ <= palette run <= and if
      input output STR:DATA scratch kinds PALETTE exit then
   run count 1+ <= if input output STR:DATA RUN exit then
   input output STR:DATA RAW ;
private
: RUN-END ( n str -- n ) STR:DATA swap 3 * 1+ + LE:U16@ ;
: RUN-VALUE ( n str -- u8 ) STR:DATA swap 3 * 3 + + c@ ;
: RUN-SLOT ( n n str -- n ) {: at:n runs:n input:str :}
   0 runs begin {: lo:n hi:n :}
      lo hi >= if lo exit then
      lo hi + 2 / {: mid:n :}
      mid input RUN-END at <= if mid 1+ hi else lo mid then
   again ;
: PALETTE-LAYOUT ( n str -- n n str ) {: count:n input:str :}
   input STR:LEN 2 >= NEED
   1 input TYPE 1+ {: kinds:n :}
   kinds 1- PACKED-ARRAY:WIDTH {: width:n :}
   count width PACKED-ARRAY:BYTES {: size:n :}
   input STR:LEN 2 kinds + size + = NEED
   kinds width input STR:DATA 2 + kinds + size >str ;
: RUN-COUNT ( n str -- n ) {: count:n input:str :}
   input STR:LEN 1- 3 mod 0= NEED
   input STR:LEN 1- 3 / {: runs:n :}
   runs 0 > NEED runs 1- input RUN-END count = NEED runs ;
public
: AT ( n n str -- u8 ) {: at:n count:n input:str :}
   count SIZE? at 0 >= at count < and NEED input STR:LEN 0 > NEED
   0 input TYPE case
      CONSTANT-TYPE of input STR:LEN 2 = NEED 1 input TYPE endof
      RAW-TYPES of input STR:LEN count 1+ = NEED at 1+ input TYPE endof
      PALETTE-TYPES of
         count input PALETTE-LAYOUT {: kinds:n width:n lanes:str :}
         at width lanes PACKED-ARRAY:AT {: code:n :}
         code kinds < NEED code 2 + input TYPE endof
      RUN-TYPES of
         count input RUN-COUNT {: runs:n :}
         at runs input RUN-SLOT {: slot:n :}
         slot runs < NEED slot input RUN-VALUE endof
      E-TYPES throw
   endcase ;
\ Verify once before publishing or admitting an untrusted sealed extent.
: VERIFY ( n str -- ) {: count:n input:str :}
   count SIZE? input STR:LEN 0 > NEED
   0 input TYPE case
      CONSTANT-TYPE of count 0 > input STR:LEN 2 = and NEED endof
      RAW-TYPES of input STR:LEN count 1+ = NEED endof
      PALETTE-TYPES of
         count input PALETTE-LAYOUT {: kinds:n width:n lanes:str :}
         kinds 1 > NEED count 0 > NEED
         kinds 1 ?do i 2 + input TYPE i 1+ input TYPE > NEED loop
         count 0 ?do i width lanes PACKED-ARRAY:AT kinds < NEED loop
      endof
      RUN-TYPES of
         count input RUN-COUNT {: runs:n :}
         0 runs 0 ?do {: prior:n :}
            i input RUN-END {: last:n :}
            last prior > last count <= and NEED
            i 0<> if i input RUN-VALUE i 1- input RUN-VALUE <> NEED then last
         loop drop
      endof
      E-TYPES throw
   endcase ;
\ Count a symbol on [first,last). A directory can store periodic rank
\ checkpoints and call this on only the final short suffix.
: RANK ( u8 n n n str -- n ) {: wanted:u8 first:n last:n count:n input:str :}
   count SIZE? first 0 >= first last <= and last count <= and NEED
   input STR:LEN 0 > NEED first last = if 0 exit then
   0 input TYPE case
      CONSTANT-TYPE of
         input STR:LEN 2 = NEED 1 input TYPE wanted = if last first - else 0 then
      endof
      RAW-TYPES of
         input STR:LEN count 1+ = NEED
         0 last first ?do i 1+ input TYPE wanted = if 1+ then loop
      endof
      PALETTE-TYPES of
         count input PALETTE-LAYOUT {: kinds:n width:n lanes:str :}
         -1 kinds 0 ?do i 2 + input TYPE wanted = if drop i then loop {: wanted-code:n :}
         wanted-code 0< if 0 else
            0 last first ?do i width lanes PACKED-ARRAY:AT wanted-code = if 1+ then loop
         then
      endof
      RUN-TYPES of
         count input RUN-COUNT {: runs:n :}
         first runs input RUN-SLOT {: slot:n :} slot runs < NEED
         0 slot 0= if 0 else slot 1- input RUN-END then
         runs slot ?do {: total:n prior:n :}
            i input RUN-END {: finish:n :}
            i input RUN-VALUE wanted = if finish last min prior first max - 0 max total + else total then
            finish last >= if unloop exit then finish
         loop drop
      endof
      E-TYPES throw
   endcase ;
;package
