\ rows.f - the windows-x86-64 seam's OS row groups, package X64KERNEL.
require src/habu/primitive-registry.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/windows-x86-64/sys.f
require src/habu/kernel-x64.f

package X64KERNEL
using X64ASM
using X64CODE
using X64RT

public

\ The Windows seam answers only the rows a minimal program reaches and the
\ integer FFI rows; a reached call to any other row is the link's
\ E-LINK-FOREIGN-WORD.
: SYSCALLS, ( -- )
   s" write" [: RDX POP, RSI POP, RDI POP,  OS-WRITE, FS-SYS-PUSH ;] PRIM
   s" map-anon" [: MAP-ANON-ROW ;] PRIM
   s" munmap" [: MUNMAP-ROW ;] PRIM ;

private

\ With rax argument 1's address and r10 the function: call it under the
\ Microsoft convention with n argument cells, push the answer.
: FFI-CALL, ( n -- ) {: n:n :}
   n WIN-FRAME,  R10 ASM-SINK ENC-CALL-REG  n WIN-UNFRAME,  RAX PUSH, ;

\ ffi-call-n ( argbuf nargs fn -- ret ): argbuf's eight cells, whatever nargs
\ is.
: FFI-CALL-N-BODY ( -- )
   R10 POP,  DROP,  RAX POP,  8 FFI-CALL, ;

\ ffi-call-k ( x1 .. xk fn -- n ), k from 0 to 8: x1, the deepest cell, is
\ argument 1.
: FFI-CALL-K-BODY ( n -- ) {: k:n :}
   R10 POP,
   k 0 > if  DSP k CELL * >IMM8 ASM-SINK ENC-SUB-RI8  then
   RAX DSP ASM-SINK ENC-MOV-RR
   k FFI-CALL, ;

public

: FFI, ( -- )
   s" dlopen-entry" [: s" LoadLibraryW" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" dlsym-entry" [: s" GetProcAddress" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" ffi-call-n" [: FFI-CALL-N-BODY ;] PRIM
   s" ffi-call-0" [: 0 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-1" [: 1 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-2" [: 2 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-3" [: 3 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-4" [: 4 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-5" [: 5 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-6" [: 6 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-7" [: 7 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-8" [: 8 FFI-CALL-K-BODY ;] PRIM ;
: TASK, ( -- ) ;
: PROFILER, ( -- ) ;

;using
;using
;using
;package
