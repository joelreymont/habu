\ libc.f - device kernel calls of public Darwin libc entries. The existing
\ low-level ABI returns a word and carry (positive errno on failure). A
\ shared thunk bridges the C ABI once per entry and result shape. The
\ caller's current x1..x17 and link register survive, as they do across
\ the old system-call boundary. No dependency on a running DATA register.

require src/arch/arm64/icode.f
require src/arch/arm64/asm.f
require src/arch/arm64/mnem.f
require src/os/macos/macho.f
require src/core/dynamic-storage.f

package IOS-LIBC
using A64ICODE
using A64ASM

public

ENUM call-shape DERIVE eq
   int-result
   wide-result
   variadic-int
   pipe-result
;ENUM

private

DYNAMIC-BUFFER SLOTS n
DYNAMIC-BUFFER SHAPES call-shape
DYNAMIC-BUFFER ENTRIES n
variable THUNKS-N

: FIND-THUNK ( n call-shape -- n )
   {: slot:n shape:call-shape :}
   THUNKS-N @ 0 ?do
      i SLOTS @ slot = i SHAPES @ shape IOS--LIBC-CALL--SHAPE:EQ and if
         i ENTRIES @ unloop exit
      then
   loop -1 ;

: THUNK ( n call-shape -- label )
   {: slot:n shape:call-shape :}
   slot shape FIND-THUNK dup 0 >= if >LABEL exit then drop
   THUNKS-N @ {: idx:n :}
   idx 1+ SLOTS-RESERVE
   idx 1+ SHAPES-RESERVE
   idx 1+ ENTRIES-RESERVE
   LBL {: entry:label :}
   slot idx SLOTS !
   shape idx SHAPES !
   entry LABEL>N idx ENTRIES !
   1 THUNKS-N +!
   entry ;

\ First two cells are for a variadic argument or the pipe result array.
16 18 cells + constant FRAME-BYTES

: SAVE, ( -- )
   SP SP FRAME-BYTES SUBI,
   17 1 do i i 1+ SP 16 i 1- cells + STP, 2 +loop
   17 30 SP 144 STP, ;

: RESTORE, ( -- )
   17 1 do i i 1+ SP 16 i 1- cells + LDP, 2 +loop
   17 30 SP 144 LDP,
   SP SP FRAME-BYTES ADDI, ;

: FOREIGN, ( n -- )
   16 swap IMPORT-ADDRESS,
   16 FOREIGN-BLR, ;

\ libc's int result only defines w0. Pointer and ssize_t results instead
\ compare the whole word to -1. Carry returned to the calling kernel is
\ established after the C call, not inherited from the callee.
: RESULT, ( call-shape -- )
   {: shape:call-shape :}
   LBL LBL {: success:label done:label :}
   shape IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS--LIBC-CALL--SHAPE:EQ 0= if
      0 0 32 LSLI, 0 0 32 ASRI,
   then
   9 0 MOVN, 0 9 CMP, C-NE success BCOND,
   s" __error" MACHO:IOS-IMPORT-SLOT FOREIGN,
   0 0 0 LDRW,
   9 9 CMP, done B,
   success LBL,
   shape IOS--LIBC-CALL--SHAPE:PIPE-RESULT IOS--LIBC-CALL--SHAPE:EQ if
      0 SP 0 LDRW,
      9 SP 4 LDRW, 9 SP 16 STR,
   then
   9 0 MOVZ, 9 1 CMPI,
   done LBL, ;

: EMIT-THUNK ( n -- )
   {: idx:n :}
   idx ENTRIES @ >LABEL LBL,
   idx SHAPES @ {: shape:call-shape :}
   SAVE,
   shape IOS--LIBC-CALL--SHAPE:VARIADIC-INT IOS--LIBC-CALL--SHAPE:EQ if
      2 SP 0 STR,
   then
   shape IOS--LIBC-CALL--SHAPE:PIPE-RESULT IOS--LIBC-CALL--SHAPE:EQ if
      0 SP 0 ADDI,
   then
   idx SLOTS @ FOREIGN,
   shape RESULT,
   RESTORE,
   RET, ;

public

: RESET ( -- ) 0 THUNKS-N ! ;

\ Preserve a leaf kernel caller's link register around the shared call.
: CALL, ( str call-shape -- )
   {: name:str shape:call-shape :}
   name MACHO:IOS-IMPORT-SLOT shape THUNK {: entry:label :}
   SP SP 16 SUBI, 30 SP 0 STR,
   entry BL,
   30 SP 0 LDR, SP SP 16 ADDI, ;

\ The kernel emits these after the ordinary primitive bodies; the regular
\ label reachability walk and import compaction keep only used thunks.
: FINISH ( -- )
   THUNKS-N @ 0 ?do i EMIT-THUNK loop
   SLOTS-RELEASE SHAPES-RELEASE ENTRIES-RELEASE
   0 THUNKS-N ! ;

;using
;using
;package
