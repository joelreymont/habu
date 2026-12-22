\ elf32.f - bounded ELF32 little-endian header and program-segment reader, in
\ `package ELF32`; it never allocates, loads code, reads sections or relocations
\ or picks an ABI. The caller supplies the input's real readable extent;
\ addresses are file values, never host pointers. A segment's data span borrows
\ the input: do not release, mutate or resize it while the span is in use.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state; no error changes input.
require src/lib/type/deftype.f
require src/lib/number/types.f
require src/lib/error.f

package ELF32
public

DEFTYPE FILE-KIND
DEFTYPE MACHINE-ID
DEFTYPE ADDRESS
DEFTYPE PROGRAM-COUNT
DEFTYPE PROGRAM-INDEX
DEFTYPE SEGMENT-KIND

E-ELF32-FORMAT constant E-FORMAT
E-ELF32-BOUNDS constant E-BOUNDS
E-ELF32-UNSUPPORTED constant E-UNSUPPORTED

STRUCTURE header
   FIELD kind file-kind
   FIELD machine machine-id
   FIELD entry address
   FIELD flags n
   FIELD os-abi n
   FIELD abi-version n
   FIELD programs program-count
;STRUCTURE

STRUCTURE segment
   FIELD bytes str
   FIELD kind segment-kind
   FIELD virtual address
   FIELD physical address
   FIELD memory-size NUMBER:byte-len
   FIELD flags n
   FIELD alignment n
;STRUCTURE

private

$34 constant HEADER-BYTES
$20 constant PROGRAM-BYTES

\ Each caller has shown the cell nonnegative.
CAST: N>BLEN ( n -- NUMBER:byte-len )

: CHECK-RANGE ( n n n -- ) {: total:n offset:n size:n :}
   offset 0 < size 0 < or if E-BOUNDS throw then
   offset total > if E-BOUNDS throw then
   size total offset - > if E-BOUNDS throw then ;

: LE16@ ( ^u8 -- n ) {: data :}
   data c@ data $01 + c@ 8 lshift or ;

: LE32@ ( ^u8 -- n ) {: data :}
   data LE16@ data $02 + LE16@ 16 lshift or ;

: PH-OFFSET ( ^u8 -- n )
   $1C + LE32@ ;

: PH-STRIDE ( ^u8 -- n )
   $2A + LE16@ ;

: PH-COUNT ( ^u8 -- n )
   $2C + LE16@ ;

: CHECK-IDENT ( ^u8 -- ) {: data :}
   data LE32@ $464C457F <> if E-FORMAT throw then
   data $04 + c@ 1 <> data $05 + c@ 1 <> or if E-UNSUPPORTED throw then
   data $06 + c@ 1 <> data $14 + LE32@ 1 <> or if E-UNSUPPORTED throw then ;

: CHECK-HEADER ( str -- ) {: data:str :}
   data STR:LEN 0 HEADER-BYTES CHECK-RANGE data STR:DATA CHECK-IDENT
   data STR:DATA $28 + LE16@ dup HEADER-BYTES < if E-FORMAT throw then
   data STR:LEN 0 rot CHECK-RANGE ;

: CHECK-TABLE ( str -- ) {: data:str :}
   data STR:DATA PH-COUNT dup $FFFF = if E-UNSUPPORTED throw then
   dup 0= if drop exit then
   data STR:DATA PH-STRIDE dup PROGRAM-BYTES < if E-FORMAT throw then
   * data STR:LEN data STR:DATA PH-OFFSET rot CHECK-RANGE
   data STR:DATA PH-OFFSET 0= if E-FORMAT throw then ;

: HEADER-CHECKED ( str -- )
   dup CHECK-HEADER CHECK-TABLE ;

: PROGRAM-ENTRY ( ^u8 n -- ^u8 ) {: data index:n :}
   data data PH-OFFSET + index data PH-STRIDE * + ;

: CHECK-INDEX ( ^u8 n -- ) {: data index:n :}
   index 0 < index data PH-COUNT >= or if E-BOUNDS throw then ;

: CHECK-LOAD-EXTENT ( ^u8 -- ) {: entry :}
   entry $10 + LE32@ entry $14 + LE32@ > if E-FORMAT throw then
   entry $08 + LE32@ entry $14 + LE32@ + $100000000 > if E-BOUNDS throw then ;

: CHECK-LOAD-ALIGNMENT ( ^u8 -- ) {: entry :}
   entry $1C + LE32@ dup 1 <= if drop exit then {: alignment:n :}
   alignment alignment 1 - and 0 <> if E-FORMAT throw then
   entry $08 + LE32@ alignment mod entry $04 + LE32@ alignment mod
   <> if E-FORMAT throw then ;

: CHECK-ENTRY ( ^u8 n -- ) {: entry total:n :}
   entry LE32@ 0= if exit then
   entry $10 + LE32@ dup 0 <> if
      total entry $04 + LE32@ rot CHECK-RANGE
   else drop then
   entry LE32@ 1 = if entry CHECK-LOAD-EXTENT entry CHECK-LOAD-ALIGNMENT then ;

: SEGMENT-SPAN ( ^u8 ^u8 -- str ) {: data entry :}
   entry LE32@ 0= entry $10 + LE32@ 0= or if data 0 >str exit then
   data entry $04 + LE32@ + entry $10 + LE32@ >str ;

: MAKE-HEADER ( ^u8 -- header ) {: data :}
   data $10 + LE16@ >FILE-KIND data $12 + LE16@ >MACHINE-ID
   data $18 + LE32@ >ADDRESS data $24 + LE32@
   data $07 + c@ data $08 + c@ data PH-COUNT >PROGRAM-COUNT
   ELF32-HEADER:MAKE ;

: MAKE-SEGMENT ( ^u8 ^u8 -- segment ) {: data entry :}
   data entry SEGMENT-SPAN entry LE32@ >SEGMENT-KIND
   entry $08 + LE32@ >ADDRESS entry $0C + LE32@ >ADDRESS
   entry $14 + LE32@ N>BLEN entry $18 + LE32@ entry $1C + LE32@
   ELF32-SEGMENT:MAKE ;

public

\ INFO validates the header and table bounds, not every segment or the sections.
: INFO ( str -- header ) {: data:str :}
   data HEADER-CHECKED data STR:DATA MAKE-HEADER ;

\ The result borrows bytes from the unchanged input until its caller is finished.
: PROGRAM ( str program-index -- segment )
   {: data:str index:program-index :}
   data HEADER-CHECKED data STR:DATA index PROGRAM-INDEX>N CHECK-INDEX
   data STR:DATA index PROGRAM-INDEX>N PROGRAM-ENTRY {: entry :}
   entry data STR:LEN CHECK-ENTRY data STR:DATA entry MAKE-SEGMENT ;

\ Accepted: version 1, ELFCLASS32, ELFDATA2LSB, larger declared header and entry
\ strides with valid bounds, no program entries; PN_XNUM is E-UNSUPPORTED. Every
\ nonempty non-null segment fits the input; PT_LOAD also needs file size <=
\ memory size, a virtual extent inside 32 bits and valid alignment. A zero-length
\ segment and PT_NULL answer an empty span at the input start. Physical
\ addresses and unknown machine and segment ids pass through; ordering, dynamic
\ linking, permissions, entry and machine flags are not checked.
: VALIDATE ( str -- ) {: data:str :}
   data HEADER-CHECKED
   data STR:DATA PH-COUNT 0 ?do
      data STR:DATA i PROGRAM-ENTRY data STR:LEN CHECK-ENTRY
   loop ;

;package
