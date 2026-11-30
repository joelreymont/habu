\ kernel.f - KERNEL,, package X64KERNEL: the order of the x86-64 kernel's row
\ groups, the shared ones and the seam's.
require src/habu/layout.f
require src/habu/primitive-registry.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/habu/kernel-x64.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/rows.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/rows.f
[then]

package X64KERNEL
using X64ASM
using X64CODE

public

\ The kernel writer checks every emitted primitive against prims.f;
\ provided rows dispatch through cells the linked Habu runtime fills.
: KERNEL, ( -- )
   HELPERS,
   X64CODE:LBL SCOPE-SEED-CELL !
   X64CODE:LBL SCOPE-SEED-END-CELL !
   X64CODE:LBL SCOPE-KIND-CELL !
   s" (SCOPE-SEED)" SCOPE-SEED-LBL LABEL>N SCOPE-SEED-END-LBL LABEL>N
   ENGINE-PRIMS:HELPER-REGISTER
   SYSCALLS,
   UNCAUGHT-HELPER,
   CONTROL,
   ATOMICS,
   PUBLICATION,
   DICT-SEARCH,
   ENGINE-STATE,
   FFI,
   TASK,
   DEFINITION,
   PURE,
   PROFILER,
   SCOPE-SEED-LBL X64CODE:LBL,
   R8 ENGINE-PRIMS:COUNT DREC * IMM32,
   RET,
   SCOPE-SEED-END-LBL X64CODE:LBL, ;

;using
;using
;package
