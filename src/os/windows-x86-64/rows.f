\ rows.f - the windows-x86-64 seam's OS row groups, package X64KERNEL.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/spawn-abi.f
require src/habu/stack-abi.f
require src/habu/task-abi.f
require src/habu/prof-abi.f
require src/habu/fault-record.f
require src/habu/primitive-registry.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/windows-x86-64/sys.f
require src/habu/kernel-x64.f

package X64KERNEL
using X64ASM
using X64RT

public

\ The Windows seam answers only the rows a minimal program reaches; a reached
\ call to any other row is the link's E-LINK-FOREIGN-WORD.
: SYSCALLS, ( -- )
   s" write" [: RDX POP, RSI POP, RDI POP,  OS-WRITE, FS-SYS-PUSH ;] PRIM
   s" map-anon" [: MAP-ANON-ROW ;] PRIM
   s" munmap" [: MUNMAP-ROW ;] PRIM ;
: FFI, ( -- ) ;
: TASK, ( -- ) ;
: PROFILER, ( -- ) ;

;using
;using
;package
