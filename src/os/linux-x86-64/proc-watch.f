\ proc-watch.f -- Linux/x86-64 exact process-lifetime watch primitive emitter.

HB-TARGET-LINUX? HB-TARGET-X86-64? and ?TARGET
require src/arch/x86-64/rt.f
require src/os/linux-x86-64/sys.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f

using X64ASM
using X64RT
using X64CODE

\ SYS, leaves the syscall's fd or negative errno in rax.
: BPROCWATCHOPEN ( -- )            \ ( pid -- fd|-errno ) pidfd_open(pid, 0)
   7 G-POP                         \ rdi = pid
   RSI ZERO-REG,                   \ flags 0
   NR-PIDFD-OPEN SYS,
   0 G-PUSH ;

;using
;using
;using
