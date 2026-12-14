\ link.f - WLINK, the Wasm backend's linker: encoded functions, a data image and
\ table slots written as one Wasm module (docs/xcomp.md "Linking"); the entries
\ come from LINKER's Wasm writer (src/arch/wasm/link-module.f). The image's byte
\ at offset off is memory's byte at WPROF:DATA-VA + off. LINK checks every entry
\ before it writes, stores the data cells into its copy of the image and patches
\ only the module, so LINK can run again.
\ STORAGE CLASS. MODULE-OWNED: the tables, bodies and image live in this package's
\ buffers until RESET, and the module LINK answers until the next LINK.
\
\ THE WRAPPERS. The exports are memory and the wrappers. run initializes the
\ task DATA stack header and empties the return and loop stacks, so a throw
\ uncaught inside a loop leaves no frame for the next host turn; it stores the
\ empty data stack's offset, WPROF's STACK-BYTES, in ctx's stack base and top and
\ 0 in its out-len and err-len, on the instance's first run WPROF's OUT and
\ ERR in ctx's base and cap fields, which a grown stream keeps across runs,
\ calls the entry with WPROF's ctx base and answers its status; throw-code
\ answers ctx's throw code, out-base ctx's out-base, the current OUT's
\ address, out-len ctx's out-len; fault-kind and fault-addr answer ctx's fault
\ kind and address; err-base and err-len answer ERR's as out-base and out-len
\ answer OUT's. reserve, (i64 bytes) -> (i64 address), calls map-anon and
\ answers its address, 0 when map-anon fails: a host copies each delivery into pages
\ the module reserved (src/lib/browser/turn.js).
\
\ THE SECTIONS. In the specification's order: type, function, table when a slot
\ was added, memory, export, element from slot 1, code, and data, one active
\ segment per run of the image, then, once NAME! named a function, the custom
\ section "name" with its function names, by index. Memory's minimum is the
\ pages holding the DATA region and the image, its maximum memory32's 65536,
\ which map-anon grows toward. No global is declared (ctx lives in memory at
\ WPROF's ctx base), nothing is imported and no start function runs.

require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/span.f
require src/lib/utf8-scalar.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/os-memory.f
require src/arch/wasm/leb.f
require src/habu/layout.f
require src/arch/wasm/profile.f
require src/arch/wasm/code.f
require src/compiler/native/emission.f

-9830 constant E-WLINK-FIRST
-9834 constant E-WLINK-LAST
-9830 s" an entry, site, cell or slot names no function, image byte or table slot of the link"
   ERROR:CODE E-WLINK-UNRESOLVED
-9831 s" the data image's end, from WPROF's DATA base, passes memory32's 65536 pages"
   ERROR:CODE E-WLINK-MEMORY
-9832 s" an entry takes or answers a lane, or a reserve callee is outside the aligned frame"
   ERROR:CODE E-WLINK-ARITY
-9833 s" an address kind is outside NONE, DATA and CODE" ERROR:CODE E-WLINK-KIND

package WLINK
public

\ Where a function comes from, which places it in index order.
ENUM origin
   kernel
   captured
   adapter
;ENUM

private
using WCODE

\ ---- Wasm's numbers ----------------------------------------------------------
$6D736100 constant MAGIC             \ "\0asm", low byte first
1 constant VERSION
1 constant SEC-TYPE
2 constant SEC-IMPORT
3 constant SEC-FUNCTION
4 constant SEC-TABLE
5 constant SEC-MEMORY
7 constant SEC-EXPORT
9 constant SEC-ELEMENT
10 constant SEC-CODE
11 constant SEC-DATA
0 constant SEC-CUSTOM
1 constant NAMES-FUNCTION            \ the name section's function names subsection
$60 constant FUNC-FORM               \ a function type's first byte
$70 constant FUNCREF
1 constant LIMITS-MAX                \ limits stating a maximum as well
0 constant EXPORT-FUNC
2 constant EXPORT-MEMORY
0 constant ACTIVE                    \ an active segment of table or memory zero
1 constant FIRST-SLOT                \ the first slot holding a function; 0 is null
0 constant ADDR-NONE                 \ the address kind of a field holding no address
WPROF:PAGE-BYTES constant PAGE-BYTES
WPROF:PAGES-MAX constant PAGES-MAX
WPROF:DATA-MAX constant IMAGE-MAX     \ the most image bytes the DATA region holds
\ The shared layout's reserved band through DATA-START, in whole pages.
DATA-START PAGE-BYTES 1- + PAGE-BYTES / PAGE-BYTES * constant DATA-BYTES
10 constant LEB-MOST                 \ the widest LEB, a 64-bit one
8 constant CELL-BYTES                \ a data cell

\ ---- the signatures an emission states -----------------------------------------
1 constant FRAME-ALIGNED             \ the lanes are in the aligned frame
8 constant WRAPPERS                  \ the wrappers before reserve
SCRATCH-VARIABLE RESERVES            \ 1 once RESERVE! named reserve's callee, else 0
SCRATCH-VARIABLE RES-FN              \ that callee
SCRATCH-VARIABLE DICT-AT             \ engine record image offset
SCRATCH-VARIABLE DICT-U              \ engine record image length, zero for an app
3 constant RANKS

: RANK ( WLINK:origin -- n )
   MATCH origin
      kernel OF 0 ENDOF
      captured OF 1 ENDOF
      adapter OF 2 ENDOF
   ;MATCH ;

\ ---- the tables -----------------------------------------------------------------
DYNAMIC-BUFFER BODIES u8             \ every body, in the order added
SCRATCH-VARIABLE BODIES-U
SCRATCH-VARIABLE NF                  \ functions
DYNAMIC-BUFFER FN-AT n               \ each one's body in BODIES
DYNAMIC-BUFFER FN-LEN n
DYNAMIC-BUFFER FN-IN n               \ its lanes in and out, and its frame variant
DYNAMIC-BUFFER FN-OUT n
DYNAMIC-BUFFER FN-VAR n
DYNAMIC-BUFFER FN-RANK n             \ its origin's place in index order
DYNAMIC-BUFFER FN-IDX n              \ its index, once LINK has numbered it
DYNAMIC-BUFFER FN-TYPE n             \ its type's index, likewise
DYNAMIC-BUFFER FN-POS n              \ where LINK wrote its body in the module
DYNAMIC-BUFFER FN-NAME-AT n          \ its name in NAMES
DYNAMIC-BUFFER FN-NAME-LEN n         \ its name's length, 0 for none
DYNAMIC-BUFFER NAMES u8              \ every name, in the order given
SCRATCH-VARIABLE NAMES-U
SCRATCH-VARIABLE NNAMED              \ the functions named
SCRATCH-VARIABLE NCALLS
DYNAMIC-BUFFER CALL-FN n             \ each call site's caller
DYNAMIC-BUFFER CALL-AT n             \ its field, from the start of the body
DYNAMIC-BUFFER CALL-TGT n            \ its callee
DYNAMIC-BUFFER CALL-SLOT n           \ 1 when LINK writes the call opcode before the field too
SCRATCH-VARIABLE NADDRS
DYNAMIC-BUFFER ADDR-FN n             \ each address site's function
DYNAMIC-BUFFER ADDR-AT n
DYNAMIC-BUFFER ADDR-KIND n
DYNAMIC-BUFFER ADDR-TGT n
DYNAMIC-BUFFER IMAGE u8              \ the data image
SCRATCH-VARIABLE IMAGE-U
SCRATCH-VARIABLE NCELLS
DYNAMIC-BUFFER CELL-AT n             \ each data cell's offset in the image
DYNAMIC-BUFFER CELL-KIND n
DYNAMIC-BUFFER CELL-TGT n
SCRATCH-VARIABLE NRUNS               \ the image's runs of non-zero bytes, once LINK found them
DYNAMIC-BUFFER RUN-AT n              \ each run's first offset in the image
DYNAMIC-BUFFER RUN-LEN n
SCRATCH-VARIABLE NSLOTS              \ the slots holding a function
DYNAMIC-BUFFER SLOT-FN n             \ the function in slot FIRST-SLOT + k

\ ---- writing the module ------------------------------------------------------
\ The writer runs dry to measure what it would write, so a size precedes what it
\ counts and OUT is reserved for the whole module.
DYNAMIC-BUFFER OUT u8                \ the module
SCRATCH-VARIABLE AT                  \ where the next byte goes
SCRATCH-VARIABLE DRY                 \ nonzero while the writer only measures
create LEB-BUF LEB-MOST SCRATCH-ALLOT
\ One LEB, before it is put.
: LEB ( -- SPAN:span<u8> ) LEB-BUF LEB-MOST SPAN:MAKE ;

\ Never empty: a name, a type, a body or the image.
: PUT-BYTES ( str -- )
   {: s:str :}
   DRY @ 0= if  s  AT @ OUT s STR:LEN SPAN:MAKE  SPAN:COPY  then
   s STR:LEN AT +! ;

: PUT-BYTE ( n -- )
   {: v:n :}
   DRY @ 0= if  v >U8 AT @ OUT c!  then
   1 AT +! ;

: PUT-LEB ( n -- )
   {: u:n :}
   LEB SPAN:$ STR:DATA u >str PUT-BYTES ;

: PUT-U32 ( n -- )  LEB WLEB:U32! PUT-LEB ;
: PUT-S32 ( n -- )  LEB WLEB:S32! PUT-LEB ;
: PUT-S64 ( n -- )  LEB WLEB:S64! PUT-LEB ;

: PUT-LE32 ( n -- )
   {: v:n :}
   4 0 do  v i 8 * rshift $FF and PUT-BYTE  loop ;


\ i32.const of a number below 2^31, as every address of WPROF's layout is.
: I32-CONST ( n -- )
   OP-I32-CONST PUT-BYTE  PUT-S32 ;

: I64-CONST ( n -- )
   OP-I64-CONST PUT-BYTE  PUT-S64 ;

\ i32.const of a memory address, 0 to 2^32 - 1: one from 2^31 up is written as
\ the negative number of the same 32 bits.
: ADDRESS-CONST ( n -- )
   {: a:n :}
   a $7FFFFFFF > if  a $100000000 -  else  a  then  I32-CONST ;

\ What body writes, after its size.
: SIZED ( [ -- ] -- )
   {: body :}
   AT @ DRY @ {: at:n dry:n :}
   1 DRY !  body execute
   AT @ at - {: u:n :}
   at AT !  dry DRY !
   u PUT-U32  body execute ;

: SECTION ( n [ -- ] -- )
   {: id:n body :}
   id PUT-BYTE  body SIZED ;

\ ---- index order ----------------------------------------------------------------
\ Functions are numbered by origin (kernel, captured, adapter), each in the order
\ added, then the wrappers: run, throw-code, out-base, out-len, fault-kind,
\ fault-addr, err-base, err-len and, once RESERVE! named its callee, reserve.
: RANKED ( n [ n -- ] -- )
   {: r:n fn :}
   NF @ 0 ?do  i FN-RANK @ r = if  i fn execute  then  loop ;

: IN-ORDER ( [ n -- ] -- )
   {: fn :}
   RANKS 0 do  i fn RANKED  loop ;

SCRATCH-VARIABLE NEXT                \ the next index to number
SCRATCH-VARIABLE ENTRY-IDX

: NUMBER ( n -- )
   NEXT @ swap FN-IDX !
   1 NEXT +! ;

\ ---- types ----------------------------------------------------------------------
\ Types are deduplicated by their encoding, after (i32) -> (i32) in the order the
\ numbering first uses them. A function keeps its own signature beside its type:
\ the aligned frame and a function of no lanes share a type, and only the latter
\ can be the entry.
\ The longest type: its form, then two vectors of a count's LEB and 256 types.
1 LEB-MOST 256 + 2 * + constant TY-CAP
TY-CAP SCRATCH-BUFFER: TY            \ the type being interned
SCRATCH-VARIABLE TY-U
DYNAMIC-BUFFER TYPES u8              \ each type once, in the order first used
SCRATCH-VARIABLE TYPES-U
SCRATCH-VARIABLE NTYPES
DYNAMIC-BUFFER TYPE-AT n
DYNAMIC-BUFFER TYPE-LEN n
SCRATCH-VARIABLE WR-I32              \ () -> (i32): run, out-base, out-len, fault-kind, err-base, err-len
SCRATCH-VARIABLE WR-I64              \ () -> (i64): throw-code, fault-addr
SCRATCH-VARIABLE IMPORT-DISPATCH-TYPE
SCRATCH-VARIABLE WR-RES              \ (i64) -> (i64): reserve

: TY-BYTE ( u8 -- )
   TY-U @ TY + c!
   1 TY-U +! ;

: TY-U32 ( n -- )
   TY TY-U @ +  LEB-MOST SPAN:MAKE  WLEB:U32!  TY-U +! ;

\ ( i32, k x i64 ), a Habu row: its ctx or status lane, then k cells.
: ROW ( n -- )
   {: k:n :}
   k 1+ TY-U32
   I32 TY-BYTE
   k 0 ?do  I64 TY-BYTE  loop ;

: FN-TYPE-OF ( n -- )
   {: k:n :}
   k FN-VAR @ FRAME-ALIGNED = if 0 0 else k FN-IN @ k FN-OUT @ then {: in:n out:n :}
   0 TY-U !
   FUNC-FORM TY-BYTE  in ROW  out ROW ;

\ () -> (t), a wrapper's type.
: RESULT-TYPE ( u8 -- )
   {: t:u8 :}
   0 TY-U !
   FUNC-FORM TY-BYTE  0 TY-U32  1 TY-U32  t TY-BYTE ;

: TYPE$ ( n -- str )
   {: k:n :}
   k TYPE-AT @ TYPES  k TYPE-LEN @ >str ;

\ The index of the type in TY, which a type equal to it already has.
: INTERN ( -- n )
   NTYPES @ 0 ?do
      i TYPE$  TY TY-U @ >str  STR:= if i unloop exit then
   loop
   NTYPES @ {: k:n :}
   k 1+ TYPE-AT-RESERVE  k 1+ TYPE-LEN-RESERVE
   TYPES-U @ TY-U @ + TYPES-RESERVE
   TY TY-U @ >str  TYPES-U @ TYPES TY-U @ SPAN:MAKE  SPAN:COPY
   TYPES-U @ k TYPE-AT !  TY-U @ k TYPE-LEN !
   TY-U @ TYPES-U +!
   1 NTYPES +!
   k ;

: TYPE-FN ( n -- )
   {: k:n :}
   k FN-TYPE-OF  INTERN k FN-TYPE ! ;

: TYPE-ALL ( -- )
   0 NTYPES !  0 TYPES-U !
   0 TY-U !  FUNC-FORM TY-BYTE  0 ROW  0 ROW  INTERN drop
   [: TYPE-FN ;] IN-ORDER
   HOST-DISPATCH @ if
      0 TY-U ! FUNC-FORM TY-BYTE
      2 TY-U32 I32 TY-BYTE I32 TY-BYTE 1 TY-U32 I32 TY-BYTE
      INTERN IMPORT-DISPATCH-TYPE !
   then
   I32 RESULT-TYPE INTERN WR-I32 !
   I64 RESULT-TYPE INTERN WR-I64 !
   RESERVES @ 0<> if
      0 TY-U !  FUNC-FORM TY-BYTE  1 TY-U32  I64 TY-BYTE  1 TY-U32  I64 TY-BYTE
      INTERN WR-RES !
   then ;

\ ---- the wrappers ---------------------------------------------------------------
\ ctx's field at off := v, an i32.
: CTX! ( n n -- )
   {: v:n off:n :}
   WPROF:CTX-BASE I32-CONST  v I32-CONST
   OP-I32-STORE PUT-BYTE  ALIGN-32 PUT-U32  off PUT-U32 ;

\ A full cell in the task-local DATA header; the copied native image holds no
\ Wasm stack address or capacity.
: DATA-CELL! ( n n -- )
   {: v:n off:n :}
   WPROF:DATA-VA off + I32-CONST  v I64-CONST
   OP-I64-STORE PUT-BYTE  ALIGN-64 PUT-U32  0 PUT-U32 ;

\ The data stack's first cell, at its region's end, := local k, an i64.
: STACK-CELL! ( n -- )
   {: k:n :}
   WPROF:STACK-END CELL-BYTES - I32-CONST  OP-LOCAL-GET PUT-BYTE  k PUT-U32
   OP-I64-STORE PUT-BYTE  ALIGN-64 PUT-U32  0 PUT-U32 ;

: STACK-CELL@ ( -- )
   WPROF:STACK-END CELL-BYTES - I32-CONST
   OP-I64-LOAD PUT-BYTE  ALIGN-64 PUT-U32  0 PUT-U32 ;

\ ctx's field at off, read by a load of the alignment al.
: CTX@ ( n n n -- )
   {: op:n al:n off:n :}
   WPROF:CTX-BASE I32-CONST
   op PUT-BYTE  al PUT-U32  off PUT-U32 ;

\ The export bodies below declare no local.
: RUN-BODY ( -- )
   0 PUT-U32
   WPROF:STACK-BASE STACK-ABI:BASE-CELL DATA-CELL!
   WPROF:STACK-BYTES STACK-ABI:CAP-CELL DATA-CELL!
   STACK-ABI:RETURN-BYTES RSP-CELL DATA-CELL!
   STACK-ABI:LOOP-BYTES LOOPSP-CELL DATA-CELL!
   WPROF:STACK-BYTES WPROF:CTX-STACK-BASE CTX!
   WPROF:STACK-BYTES WPROF:CTX-STACK-TOP CTX!
   0 WPROF:CTX-OUT-LEN CTX!
   0 WPROF:CTX-ERR-LEN CTX!
   DICT-U @ 0<> if
      WPROF:DATA-VA DICT-AT @ + WPROF:CTX-DICT-BASE CTX!
      DICT-U @ WPROF:CTX-DICT-BYTES CTX!
      NSLOTS @ FIRST-SLOT + WPROF:CTX-CODE-NEXT CTX!
   then
   OP-I32-LOAD ALIGN-32 WPROF:CTX-OUT-CAP CTX@  OP-I32-EQZ PUT-BYTE
   OP-IF PUT-BYTE  EMPTY-TYPE PUT-BYTE
      WPROF:OUT-BASE WPROF:CTX-OUT-BASE CTX!
      WPROF:OUT-CAP WPROF:CTX-OUT-CAP CTX!
      WPROF:ERR-BASE WPROF:CTX-ERR-BASE CTX!
      WPROF:ERR-CAP WPROF:CTX-ERR-CAP CTX!
   OP-END PUT-BYTE
   WPROF:CTX-BASE I32-CONST
   OP-CALL PUT-BYTE  ENTRY-IDX @ PUT-U32
   OP-END PUT-BYTE ;

: THROW-CODE-BODY ( -- )
   0 PUT-U32
   OP-I64-LOAD ALIGN-64 WPROF:CTX-THROW-CODE CTX@
   OP-END PUT-BYTE ;

: OUT-BASE-BODY ( -- )
   0 PUT-U32
   OP-I32-LOAD ALIGN-32 WPROF:CTX-OUT-BASE CTX@
   OP-END PUT-BYTE ;

: OUT-LEN-BODY ( -- )
   0 PUT-U32
   OP-I32-LOAD ALIGN-32 WPROF:CTX-OUT-LEN CTX@
   OP-END PUT-BYTE ;

: FAULT-KIND-BODY ( -- )
   0 PUT-U32
   OP-I32-LOAD ALIGN-32 WPROF:CTX-FAULT-KIND CTX@
   OP-END PUT-BYTE ;

: FAULT-ADDR-BODY ( -- )
   0 PUT-U32
   OP-I64-LOAD ALIGN-64 WPROF:CTX-FAULT-ADDR CTX@
   OP-END PUT-BYTE ;

: ERR-BASE-BODY ( -- )
   0 PUT-U32
   OP-I32-LOAD ALIGN-32 WPROF:CTX-ERR-BASE CTX@
   OP-END PUT-BYTE ;

: ERR-LEN-BODY ( -- )
   0 PUT-U32
   OP-I32-LOAD ALIGN-32 WPROF:CTX-ERR-LEN CTX@
   OP-END PUT-BYTE ;

\ Reserve's body. Its callee, in the aligned frame, takes the count at the data
\ stack's first cell, empty between runs, and leaves the address there, ior above.
: RESERVE-BODY ( -- )
   0 PUT-U32
   WPROF:STACK-BYTES CELL-BYTES - WPROF:CTX-STACK-TOP CTX!
   0 STACK-CELL!
   WPROF:CTX-BASE I32-CONST
   OP-CALL PUT-BYTE  RES-FN @ FN-IDX @ PUT-U32
   OP-DROP PUT-BYTE
   STACK-CELL@
   OP-END PUT-BYTE ;

\ ---- the sections -------------------------------------------------------------
: BODY$ ( n -- str )
   {: k:n :}
   k FN-AT @ BODIES  k FN-LEN @ >str ;

\ The pages holding every region and the image. The run wrapper and tier 0's
\ code store into the DATA region's header cells whatever the image's length.
: PAGES ( -- n )
   WPROF:DATA-VA  IMAGE-U @ DATA-BYTES max +  PAGE-BYTES 1- +  PAGE-BYTES / ;

: TYPE-SEC ( -- )
   NTYPES @ PUT-U32
   0 TYPES TYPES-U @ >str PUT-BYTES ;

: FUNCTION-SEC ( -- )
   NF @ WRAPPERS + RESERVES @ + PUT-U32
   [: FN-TYPE @ PUT-U32 ;] IN-ORDER
   WR-I32 @ PUT-U32  WR-I64 @ PUT-U32  WR-I32 @ PUT-U32  WR-I32 @ PUT-U32
   WR-I32 @ PUT-U32  WR-I64 @ PUT-U32  WR-I32 @ PUT-U32  WR-I32 @ PUT-U32
   RESERVES @ 0<> if  WR-RES @ PUT-U32  then ;

: TABLE-SEC ( -- )
   NSLOTS @ FIRST-SLOT + {: n:n :}
   1 PUT-U32
   FUNCREF PUT-BYTE  LIMITS-MAX PUT-BYTE  n PUT-U32  n PUT-U32 ;

: MEMORY-SEC ( -- )
   1 PUT-U32
   LIMITS-MAX PUT-BYTE  PAGES PUT-U32  PAGES-MAX PUT-U32 ;

: PUT-EXPORT ( str n n -- )
   {: s:str kind:n idx:n :}
   s STR:LEN PUT-U32  s PUT-BYTES  kind PUT-BYTE  idx PUT-U32 ;

\ The wrappers follow the functions, so run's index is their count.
: WRAPPER-BASE ( -- n ) NF @ HOST-DISPATCH @ if 1+ then ;

: IMPORT-SEC ( -- )
   1 PUT-U32
   s" habu.engine" dup STR:LEN PUT-U32 PUT-BYTES
   s" dispatch" dup STR:LEN PUT-U32 PUT-BYTES
   EXPORT-FUNC PUT-BYTE IMPORT-DISPATCH-TYPE @ PUT-U32 ;

: EXPORT-SEC ( -- )
   WRAPPERS 1+ RESERVES @ + PUT-U32
   s" memory" EXPORT-MEMORY 0 PUT-EXPORT
   s" run" EXPORT-FUNC WRAPPER-BASE PUT-EXPORT
   s" throw-code" EXPORT-FUNC WRAPPER-BASE 1+ PUT-EXPORT
   s" out-base" EXPORT-FUNC WRAPPER-BASE 2 + PUT-EXPORT
   s" out-len" EXPORT-FUNC WRAPPER-BASE 3 + PUT-EXPORT
   s" fault-kind" EXPORT-FUNC WRAPPER-BASE 4 + PUT-EXPORT
   s" fault-addr" EXPORT-FUNC WRAPPER-BASE 5 + PUT-EXPORT
   s" err-base" EXPORT-FUNC WRAPPER-BASE 6 + PUT-EXPORT
   s" err-len" EXPORT-FUNC WRAPPER-BASE 7 + PUT-EXPORT
   RESERVES @ 0<> if  s" reserve" EXPORT-FUNC WRAPPER-BASE WRAPPERS + PUT-EXPORT  then ;

: ELEMENT-SEC ( -- )
   1 PUT-U32
   ACTIVE PUT-U32  FIRST-SLOT I32-CONST  OP-END PUT-BYTE
   NSLOTS @ PUT-U32
   NSLOTS @ 0 ?do  i SLOT-FN @ FN-IDX @ PUT-U32  loop ;

: CODE-ENTRY ( n -- )
   {: k:n :}
   k FN-LEN @ PUT-U32
   DRY @ 0= if  AT @ k FN-POS !  then
   k BODY$ PUT-BYTES ;

: CODE-SEC ( -- )
   NF @ WRAPPERS + RESERVES @ + PUT-U32
   [: CODE-ENTRY ;] IN-ORDER
   [: RUN-BODY ;] SIZED
   [: THROW-CODE-BODY ;] SIZED
   [: OUT-BASE-BODY ;] SIZED
   [: OUT-LEN-BODY ;] SIZED
   [: FAULT-KIND-BODY ;] SIZED
   [: FAULT-ADDR-BODY ;] SIZED
   [: ERR-BASE-BODY ;] SIZED
   [: ERR-LEN-BODY ;] SIZED
   RESERVES @ 0<> if  [: RESERVE-BODY ;] SIZED  then ;

: DATA-SEC ( -- )
   NRUNS @ PUT-U32
   NRUNS @ 0 ?do
      ACTIVE PUT-U32  WPROF:DATA-VA i RUN-AT @ + ADDRESS-CONST  OP-END PUT-BYTE
      i RUN-LEN @ PUT-U32
      i RUN-AT @ IMAGE  i RUN-LEN @ >str PUT-BYTES
   loop ;

: NAME$ ( n -- str )
   {: k:n :}
   k FN-NAME-AT @ NAMES  k FN-NAME-LEN @ >str ;

: PUT-NAME ( n -- )
   {: k:n :}
   k FN-NAME-LEN @ 0= if exit then
   k FN-IDX @ PUT-U32
   k FN-NAME-LEN @ PUT-U32  k NAME$ PUT-BYTES ;

: FUNCTION-NAMES ( -- )
   NNAMED @ PUT-U32
   [: PUT-NAME ;] IN-ORDER ;

: NAME-SEC ( -- )
   s" name" {: id:str :}
   id STR:LEN PUT-U32  id PUT-BYTES
   NAMES-FUNCTION PUT-BYTE  [: FUNCTION-NAMES ;] SIZED ;

: WRITE-MODULE ( -- )
   MAGIC PUT-LE32  VERSION PUT-LE32
   SEC-TYPE [: TYPE-SEC ;] SECTION
   HOST-DISPATCH @ if SEC-IMPORT [: IMPORT-SEC ;] SECTION then
   SEC-FUNCTION [: FUNCTION-SEC ;] SECTION
   NSLOTS @ 0 > if  SEC-TABLE [: TABLE-SEC ;] SECTION  then
   SEC-MEMORY [: MEMORY-SEC ;] SECTION
   SEC-EXPORT [: EXPORT-SEC ;] SECTION
   NSLOTS @ 0 > if  SEC-ELEMENT [: ELEMENT-SEC ;] SECTION  then
   SEC-CODE [: CODE-SEC ;] SECTION
   SEC-DATA [: DATA-SEC ;] SECTION
   NNAMED @ 0 > if  SEC-CUSTOM [: NAME-SEC ;] SECTION  then ;

\ ---- reading the tables ----------------------------------------------------------
\ An entry, site, cell or slot naming no function, image byte or slot, and an
\ address of kind NONE, are E-WLINK-UNRESOLVED; a kind outside NONE, DATA and
\ CODE is E-WLINK-KIND. A reserve callee naming no function is E-WLINK-UNRESOLVED,
\ and one outside the aligned frame E-WLINK-ARITY, as is an entry that takes or
\ answers a lane. A field that is not a padded LEB of its width inside its body is
\ WLEB's rejection, and a cell outside the image E-SPAN-RANGE. A does> slot holds
\ no field until PATCH writes one.
\ A handle of a function the link holds.
: RESOLVED ( n -- n )
   {: k:n :}
   k 0 <  k NF @ >= or if E-WLINK-UNRESOLVED throw then
   k ;

\ The value an address of a kind and a target is written as: a DATA target is an
\ image offset, 0 to its length, written as WPROF's DATA base plus it; a CODE
\ target is a table slot, written as the slot.
: FINAL ( n n -- n )
   {: kind:n t:n :}
   kind NEMIT:ADDR-DATA = if
      t 0 <  t IMAGE-U @ > or if E-WLINK-UNRESOLVED throw then
      WPROF:DATA-VA t +  exit
   then
   kind NEMIT:ADDR-CODE = if
      t FIRST-SLOT <  t NSLOTS @ FIRST-SLOT + >= or if E-WLINK-UNRESOLVED throw then
      t exit
   then
   kind ADDR-NONE = if E-WLINK-UNRESOLVED throw then
   E-WLINK-KIND throw ;

\ Run calls the entry with ctx alone and answers its status, so the entry takes
\ and answers no lane; FUNCTION+ held a function of none to its lanes variant.
: ENTRY-CK ( n -- )
   {: e:n :}
   e RESOLVED drop
   e FN-IN @ 0<>  e FN-OUT @ 0<> or if E-WLINK-ARITY throw then ;

: CALL-CK ( n -- )
   {: k:n :}
   k CALL-TGT @ RESOLVED drop
   k CALL-SLOT @ 0<> if exit then
   k CALL-FN @ RESOLVED BODY$  k CALL-AT @  WLEB:U32-PAD@ drop ;

: ADDR-CK ( n -- )
   {: k:n :}
   k ADDR-FN @ RESOLVED BODY$  k ADDR-AT @  WLEB:S64-PAD@ drop
   k ADDR-KIND @ k ADDR-TGT @ FINAL drop ;

\ Bounded by the image's length less a cell: at plus a cell wraps near MAX-N.
: CELL-CK ( n -- )
   {: k:n :}
   k CELL-AT @ {: at:n :}
   at 0 <  at IMAGE-U @ CELL-BYTES - > or if E-SPAN-RANGE throw then
   k CELL-KIND @ k CELL-TGT @ FINAL drop ;

: RESERVE-CK ( -- )
   RESERVES @ 0= if exit then
   RES-FN @ RESOLVED {: f:n :}
   f FN-VAR @ FRAME-ALIGNED <> if E-WLINK-ARITY throw then ;

: TABLES-CK ( n -- )
   ENTRY-CK
   RESERVE-CK
   NSLOTS @ 0 ?do  i SLOT-FN @ RESOLVED drop  loop
   NCALLS @ 0 ?do  i CALL-CK  loop
   NADDRS @ 0 ?do  i ADDR-CK  loop
   NCELLS @ 0 ?do  i CELL-CK  loop ;

\ ---- the image's cells and runs ---------------------------------------------------
\ A data cell is eight image bytes, low first, holding its kind and target's FINAL
\ value; LINK stores every cell before it finds the runs.
: IMAGE-CELL! ( n -- )
   {: k:n :}
   k CELL-KIND @ k CELL-TGT @ FINAL  k CELL-AT @  {: v:n off:n :}
   CELL-BYTES 0 do  v i 8 * rshift >U8  off i + IMAGE c!  loop ;

\ Memory starts zeroed: the data section holds the image's non-zero runs, split
\ at GAP zero bytes: GAP-MIN, over a segment header's 13, doubled to fit RUNS-MAX.
16 constant GAP-MIN
100000 constant RUNS-MAX             \ the most data segments a JS host must load (the JS API's limit)
SCRATCH-VARIABLE GAP                 \ the zero bytes that end a run
SCRATCH-VARIABLE RUN-FIRST           \ the open run's first offset, -1 while none is open
SCRATCH-VARIABLE RUN-LAST            \ its last non-zero byte's offset

: RUN-CLOSE ( -- )
   NRUNS @ {: k:n :}
   k 1+ RUN-AT-RESERVE  k 1+ RUN-LEN-RESERVE
   RUN-FIRST @ k RUN-AT !  RUN-LAST @ 1+ RUN-FIRST @ - k RUN-LEN !
   1 NRUNS +!
   -1 RUN-FIRST ! ;

\ Byte at, which is non-zero, ends the open run when GAP zero bytes lie before
\ it, then opens a run or extends the open one.
: RUN-BYTE ( n -- )
   {: at:n :}
   RUN-FIRST @ 0 >=  at RUN-LAST @ - 1- GAP @ >= and if RUN-CLOSE then
   RUN-FIRST @ 0 < if at RUN-FIRST ! then
   at RUN-LAST ! ;

: SCAN-RUNS ( ^VEC:vector<n> -- )
   {: v:^ :}
   0 NRUNS !  -1 RUN-FIRST !
   v VEC:COUNT 0 ?do
      v i 1+ VEC:AT @  v i VEC:AT @  ?do  i IMAGE c@ 0<> if i RUN-BYTE then  loop
   2 +loop
   RUN-FIRST @ 0 >= if RUN-CLOSE then ;

\ The scans read IMAGE's touched pages only: DATA-SIZE! made it a fresh
\ map-anon mapping. The doubling ends: a gap as long as the image leaves one run.
: FIND-RUNS ( -- )
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   [: 0 IMAGE IMAGE-U @ v OS-MEMORY:TOUCHED+
      GAP-MIN GAP !  v SCAN-RUNS
      begin  NRUNS @ RUNS-MAX >  while  GAP @ 2 * GAP !  v SCAN-RUNS  repeat ;]
   [: v VEC:DELETE ;] finally ;

\ ---- patching the module ---------------------------------------------------------
\ A call site is a padded five-byte field in its caller's body and gets its
\ callee's index; a does> slot gets the call opcode and then that field. An
\ address site, a padded ten-byte field, gets its kind and target's FINAL
\ value.
: MODULE ( -- SPAN:span<u8> )
   0 OUT AT @ SPAN:MAKE ;

: PATCH ( -- )
   NCALLS @ 0 ?do
      i CALL-TGT @ FN-IDX @ {: t:n :}
      i CALL-FN @ FN-POS @ i CALL-AT @ + {: at:n :}
      i CALL-SLOT @ 0<> if
         OP-CALL at 1- OUT c!
         t  MODULE at SPAN:SKIP  WLEB:U32-PAD! drop
      else
         t MODULE at WLEB:U32-PATCH
      then
   loop
   NADDRS @ 0 ?do
      i ADDR-KIND @ i ADDR-TGT @ FINAL  MODULE  i ADDR-FN @ FN-POS @ i ADDR-AT @ +
      WLEB:S64-PATCH
   loop ;

: COLUMN+ ( n -- )
   {: k:n :}
   k 1+ FN-AT-RESERVE  k 1+ FN-LEN-RESERVE  k 1+ FN-IN-RESERVE  k 1+ FN-OUT-RESERVE
   k 1+ FN-VAR-RESERVE  k 1+ FN-RANK-RESERVE  k 1+ FN-IDX-RESERVE
   k 1+ FN-TYPE-RESERVE  k 1+ FN-POS-RESERVE
   k 1+ FN-NAME-AT-RESERVE  k 1+ FN-NAME-LEN-RESERVE ;

: CALL-SITE+ ( n n n n -- )
   {: f:n at:n t:n slot:n :}
   NCALLS @ {: k:n :}
   k 1+ CALL-FN-RESERVE  k 1+ CALL-AT-RESERVE  k 1+ CALL-TGT-RESERVE
   k 1+ CALL-SLOT-RESERVE
   f k CALL-FN !  at k CALL-AT !  t k CALL-TGT !  slot k CALL-SLOT !
   1 NCALLS +! ;

public

: RESET ( -- )
   0 NF !  0 BODIES-U !  0 NCALLS !  0 NADDRS !  0 IMAGE-U !  0 NCELLS !  0 NSLOTS !
   0 RESERVES !  0 DICT-AT !  0 DICT-U !  0 NRUNS !  0 NAMES-U !  0 NNAMED ! ;

\ A body as a code entry holds it (local declarations, code, end), the lanes in and out
\ its emission states, its frame variant and its origin; answers its handle,
\ the order it was added in. Every lane is an i64 at a word boundary: a function
\ in its lanes has type (i32 ctx, inputs x i64) -> (i32 status, outputs x i64),
\ one in the aligned frame (i32) -> (i32).
: FUNCTION+ ( str n n n WLINK:origin -- n )
   {: s:str in:n out:n var:n o:WLINK:origin :}
   NF @ {: k:n :}
   k COLUMN+
   BODIES-U @ s STR:LEN + BODIES-RESERVE
   s  BODIES-U @ BODIES s STR:LEN SPAN:MAKE  SPAN:COPY
   BODIES-U @ k FN-AT !  s STR:LEN k FN-LEN !
   in k FN-IN !  out k FN-OUT !  var k FN-VAR !  o RANK k FN-RANK !
   0 k FN-NAME-LEN !
   s STR:LEN BODIES-U +!
   1 NF +!
   k ;

\ Function f's call field at offset at of its body calls the function t.
: CALL+ ( n n n -- )
   0 CALL-SITE+ ;

\ Function f's does> slot, six bytes at offset at of its body, becomes a call of
\ the function t, which takes the context the slot holds and answers the status.
: SLOT-CALL+ ( n n n -- )
   {: f:n at:n t:n :}
   f at 1+ t 1 CALL-SITE+ ;

\ Function f's call site, six bytes at offset at of its body, calls nothing: it
\ drops the context `call` would take and answers status 0 in its place.
: NO-CALL! ( n n -- )
   {: f:n at:n :}
   f RESOLVED drop
   at 0 <  at f FN-LEN @ 6 - > or if E-SPAN-RANGE throw then
   f FN-AT @ at + {: k:n :}
   OP-DROP k BODIES c!  OP-I32-CONST k 1+ BODIES c!  0 k 2 + BODIES c!
   OP-NOP k 3 + BODIES c!  OP-NOP k 4 + BODIES c!  OP-NOP k 5 + BODIES c! ;

\ Function f's address field at offset at of its body holds the address of a
\ kind and a target.
: ADDRESS+ ( n n n n -- )
   {: f:n at:n kind:n t:n :}
   NADDRS @ {: k:n :}
   k 1+ ADDR-FN-RESERVE  k 1+ ADDR-AT-RESERVE  k 1+ ADDR-KIND-RESERVE
   k 1+ ADDR-TGT-RESERVE
   f k ADDR-FN !  at k ADDR-AT !  kind k ADDR-KIND !  t k ADDR-TGT !
   1 NADDRS +! ;

\ A fresh map-anon image of n bytes, in place of any before it. One whose end from
\ WPROF's DATA base passes memory32's 65536 pages is rejected before a byte is reserved.
: DATA-SIZE! ( n -- )
   {: u:n :}
   u 0 < if E-SPAN-LENGTH throw then
   u IMAGE-MAX > if E-WLINK-MEMORY throw then
   IMAGE-RELEASE  u IMAGE-RESERVE
   u IMAGE-U ! ;

\ The text's bytes at image offset at; a range outside the image is
\ E-SPAN-LENGTH.
: DATA-BYTES! ( str n -- )
   {: s:str at:n :}
   s STR:LEN {: u:n :}
   at 0 <  u 0 < or  at IMAGE-U @ u - > or if E-SPAN-LENGTH throw then
   u 0 > if  s  at IMAGE u SPAN:MAKE  SPAN:COPY  then ;

\ The image's cell at offset at holds the address of a kind and a target, which
\ LINK stores into the image before it writes the module.
: DATA-CELL+ ( n n n -- )
   {: at:n kind:n t:n :}
   NCELLS @ {: k:n :}
   k 1+ CELL-AT-RESERVE  k 1+ CELL-KIND-RESERVE  k 1+ CELL-TGT-RESERVE
   at k CELL-AT !  kind k CELL-KIND !  t k CELL-TGT !
   1 NCELLS +! ;

\ Function f in the table's next slot; answers the slot. Slots count from 1:
\ slot 0 is a null funcref, so call_indirect of xt 0 traps as native execute of 0
\ fails.
: TABLE+ ( n -- n )
   {: f:n :}
   NSLOTS @ {: k:n :}
   k 1+ SLOT-FN-RESERVE
   f k SLOT-FN !
   1 NSLOTS +!
   k FIRST-SLOT + ;

\ Function f's name in the module's name section; a function named already
\ keeps its first name, and an empty name or one that is not UTF-8 names none.
: NAME! ( str n -- )
   {: s:str f:n :}
   f RESOLVED drop
   s STR:LEN 0=  s UTF8:VALID? 0= or  f FN-NAME-LEN @ 0<> or if exit then
   NAMES-U @ s STR:LEN + NAMES-RESERVE
   s  NAMES-U @ NAMES s STR:LEN SPAN:MAKE  SPAN:COPY
   NAMES-U @ f FN-NAME-AT !  s STR:LEN f FN-NAME-LEN !
   s STR:LEN NAMES-U +!
   1 NNAMED +! ;

\ The module exports reserve, calling map-anon, function f, tier 0's routine in
\ the aligned frame: ( bytes -- address ior ).
: RESERVE! ( n -- )
   RES-FN !  1 RESERVES ! ;

\ The engine's seeded record span, already reserved in the data image.
: ENGINE-DICTIONARY! ( n n -- ) {: off:n size:n :}
   off 0< size 0< or off IMAGE-U @ size - > or
   off CELL 1- and 0<> or size DREC mod 0<> or if E-SPAN-RANGE throw then
   off DICT-AT ! size DICT-U ! ;

\ The module, run calling the function e.
: LINK ( n -- str )
   {: e:n :}
   e TABLES-CK
   NCELLS @ 0 ?do  i IMAGE-CELL!  loop
   FIND-RUNS
   HOST-DISPATCH @ if 1 else 0 then NEXT !  [: NUMBER ;] IN-ORDER
   e FN-IDX @ ENTRY-IDX !
   TYPE-ALL
   0 AT !  1 DRY !  WRITE-MODULE
   AT @ {: u:n :}
   u OUT-RESERVE
   0 AT !  0 DRY !  WRITE-MODULE
   PATCH
   0 OUT u >str ;

;using
;package

WLINK:RESET
