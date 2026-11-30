\ proc-watch.f -- Linux/x86-64 exact process-lifetime watch primitive emitter.

require src/arch/x86-64/rt.f
require src/os/linux-x86-64/sys.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f

\ The register names are package X64ASM's public surface
\ (src/arch/x86-64/asm.f), and the data-stack pop G-POP and the syscall-result
\ push G-PUSH are package X64RT's (src/arch/x86-64/rt.f) and ZERO-REG, is
\ package X64CODE's (src/arch/x86-64/icode.f), imported here rather
\ than qualified at each call so the emitter below keeps the shape its aarch64
\ counterpart has: this file carries no package, so the ownership gate reports a
\ changed global definition in it.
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
