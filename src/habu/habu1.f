\ habu1.f, engine builder part 1: emits the native engine's primitive bodies,
\ helper routines and seed dictionary for arm64 (Linux and macOS).
\ Requests run before any package or `using` opens, so each file links
\ (linker.f TOP-SCOPE?). A64ASM's encoders live in src/arch/arm64/asm.f.
\
\ An indirect call through an xt fences before it branches: an xt at or above
\ the thread's CP register gets an ISB, the reader's half of publication. An xt
\ held as data may name code main compiled after this thread started, and no
\ instruction fetched before the xt arrived may run in its place. An xt below
\ CP needs none. On main every xt is below the live CP and main's flushes end
\ in an ISB. A task's CP is the snapshot taken as the task went live, after
\ every earlier flush and before the thread existed, so an xt below it names
\ code published before the thread. With a definition pending the snapshot is
\ that definition's body start, not CP: its body is flushed only at `;`, after
\ the thread exists, and CP may move back within it. Everything below a live
\ task's CP stays unwritten, since a rollback with a task live lowers nothing,
\ except a `does>` or patch32 rewrite, which is outside the architecture's
\ concurrent-modification guarantee (only B, BL, BRK, HVC, ISB, NOP, SMC and
\ SVC may be rewritten under a running thread). The compare is the control
\ dependency that orders the fence after the xt's load; the comparison is
\ unsigned. A direct BL needs no fence: its target was published before the
\ caller was compiled.
\
\ spawn-fds's Linux child, which shares this process's memory until it execs
\ (the note "spawn-fds on Linux" below says how), puts every caught signal and
\ SIGPIPE back to its default and takes the parent's mask with BLOCKED's
\ signals added, then setpgid(0, PGROUP) puts it in the request's group, or
\ setsid() in a session of its own where PGROUP is 0 and PLACE is DETACHED.
\ Each source is then lifted to a fresh fd at or above the floor in the cell
\ past the request, kept in a scratch array, before any slot is placed, so a
\ source that is another slot's target (map [0 2 1]) survives until it is
\ read, and no lifted copy takes the number of a later source the parent has
\ closed; dup3 with no flags places each one, and a -1 slot is closed. Then
\ every fd at or above NFDS, the lifted copies among them, is closed. The
\ child closes these itself rather than leave them to exec: Linux wakes a
\ CLONE_VFORK parent when the exec replaces the child's memory, before it
\ closes close-on-exec descriptors (fs/exec.c: exec_mmap's exec_mm_release,
\ then begin_new_exec's do_close_on_exec), so a flock held through one could
\ outlive the parent's close of its copy and refuse the parent's next flock of
\ that file after the spawn answered.
\ Then a DATA-LIMIT other than 0 becomes its RLIMIT_DATA, soft and
\ hard, through the frame's limit pair. Then an OPEN-FILES other than 0, at
\ most the hard RLIMIT_NOFILE read and kept, unsigned, becomes its soft one.
\ Then, where LISTEN-PID is not 0, getpid's decimal digits and a NUL are
\ written there, so the environment the child execs with names its own pid.
\
\ On macOS, spawn-fds's POSIX_SPAWN_CLOEXEC_DEFAULT closes every fd no record
\ targets: a -1 slot and every fd at or above NFDS. Each source is first
\ duplicated to T+i, T above NFDS and every source, so a source that is another
\ slot's target (map [0 2 1]) survives until it is read; then T+i goes to i and
\ is closed. POSIX_SPAWN_SETPGROUP puts the child in the request's PGROUP, or
\ POSIX_SPAWN_SETSID in a session of its own where Linux calls setsid, and
\ a BLOCKED set takes POSIX_SPAWN_SETSIGMASK with this thread's mask and that
\ set.
require src/core/exit-status.f
require src/arch/arm64/icode.f
require src/habu/primitive-registry.f
require src/habu/data-claims.f
require src/habu/task-abi.f
require src/habu/spawn-abi.f
require src/habu/code-span.f
require src/habu/code.f
require src/habu/prof-abi.f
require src/os/macos/macho.f
require src/os/linux/elf.f
require src/core/sha256.f
require src/habu/fnv.f
require src/arch/arm64/asm.f
require src/arch/arm64/mnem.f
require src/habu/crash.f
require src/habu/fault-record.f
require src/habu/rt.f
HB-TARGET-LINUX? [if]
   require src/os/linux-aarch64/proc-control.f
   require src/os/linux-aarch64/proc-watch.f
   require src/os/linux-aarch64/sys.f
[then]
HB-TARGET-MACOS? [if]
   require src/os/macos-aarch64/proc-control.f
   require src/os/macos-aarch64/proc-watch.f
   require src/os/macos-aarch64/sys.f
[then]
using A64ASM
using A64ICODE
using CRASH
using RT
using SYSCALL

package ENGINE-EMIT
public
$D65F03C0 constant W-RET
;package
using ENGINE-EMIT
package ENGINE-EMIT
TYPED-VARIABLE FP-NAME str SCRATCH-ONLY

defer FP-EMIT ( -- )

variable FPL  variable FPE

\ The record ends at FPE.
: FP-END ( -- )  FPE A64ICODE:LABEL@ A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

: FP-ARGS ( str [ -- ] -- )
   is FP-EMIT  FP-NAME !
   FP-NAME @ ENGINE-PRIMS:SPEC-CHECK ;

: FP-REG ( -- )
   FP-NAME @ FPL A64ICODE:LABEL@ FPE A64ICODE:LABEL@ ENGINE-PRIMS:ADD drop ;

public
: FPRIM ( str [ -- ] -- )
   FP-ARGS
   LBL FPL !  LBL FPE !
   FP-REG
   FPL A64ICODE:LABEL@ A64ICODE:LBL,
   RT:RECORD-OPEN,
   FP-EMIT  RT:RECORD-CLOSE,  A64ICODE:RET,  FP-END ;

\ FPRIM-L for a body that pushes a frame record around each call it makes,
\ except a fault exit's; any other body uses FPRIM, whose record keeps x30.
: FPRIM-L ( str [ -- ] -- )
   FP-ARGS
   LBL FPL !  LBL FPE !
   FP-REG
   FPL A64ICODE:LABEL@ A64ICODE:LBL,  FP-EMIT  A64ICODE:RET,  FP-END ;

\ label ids (forward refs)
variable LFIND  variable LDICT
variable LTOK  variable LFLUSH variable LFLUSHTO variable LNCOUNT
\ The process-exit trampoline, declared here because BDIE below calls it.
variable LEXITHOOK
private
\ A compiler-owned callback stub branches to this disjoint shared C entry.
\ Reserve its label before callback-entry is emitted, then register its own
\ span afterward.
variable LCALLBACKTHUNK
variable LCALLBACKADDR
;package
package ENGINE-EMIT
public
variable LDPBAD   \ DP-CHECK's out-of-range target: throws E-DATA-SPACE (habu2.f EM-COMPILE-DIE)
variable LBGROWFAIL   \ the body text could not grow: throws E-BODY-TEXT (habu2.f EM-BODY-GROW-DIE)
;package
\ Hash-index label ids, bound in EMIT-HIDX: LREBUILD for the in-place compaction
\ LHIDXADD and LHIDXBUILD call, LFULL for the cannot-maintain exit, LREKEY for
\ the re-key after a write to a record's wid cell.
package HIDX-EMIT
public
variable LREBUILD
variable LFULL
variable LREKEY
;package
package ENGINE-EMIT
public
variable LHIDXADD
;package

package EM-DEF-OCC
public
variable LCOUNT
variable LAPPEND
variable LISSUE
variable LINIT
variable LBEFORE
variable LAFTER
variable LMATCH
variable LRECLAIM
variable LREWIND-CP
variable LREWIND-NDICT
;package
\ The one-wordlist search shared by the `bare-search-wl` primitive and the AOT
\ seed's call-site pass.
package WLFIND
public
variable LENTRY  variable LPAIR  variable LHASHED
;package
package ENGINE-EMIT
public
variable LBCS  variable LDOESPATCH
variable LFINDUSED-CORE variable LSCOPEREC
;package
package ENGINE-EMIT
public
9 constant A   10 constant B   11 constant C
private
12 constant DREG  13 constant EREG
;package

\ Every target selector below names the Linux-aarch64 and macOS arms and calls
\ this otherwise: this file holds primitive bodies for those two targets only,
\ so emitting one for any other target fails closed.
package ENGINE-EMIT
public
: TARGET-UNKNOWN ( -- )
   s" hb: habu1: no primitive body for this target" EXIT-STATUS:INTERNAL die ;
;package

package ENGINE-EMIT
EXPORT REASON-ABI:HOLDS-CELL
\ Primitive bodies operate on the x19 data stack.
: B+ ( -- )
   B G-POP  A G-POP  A A B ADD,  A G-PUSH ;

: B- ( -- )
   B G-POP  A G-POP  A A B SUB,  A G-PUSH ;

: B* ( -- )
   B G-POP  A G-POP  A A B MUL,  A G-PUSH ;

: BDUP ( -- )
   A G-POP  A G-PUSH  A G-PUSH ;

: BDROP ( -- )
   XDS XDS 8 SUBI, ;

: BSWAP ( -- )
   A G-POP  B G-POP  A G-PUSH  B G-PUSH ;

: BDOT ( -- )
   A G-POP  G-PRINT9 ;

: BU. ( -- )
   A G-POP  G-PRINTU9 ;

\ LINUX-SPAWN's seven arguments or spawn-fds's request and its lift floor at
\ SPAWN-ABI:BYTES, then the error pipe's u32 fds, errno, pid, status, rlimit,
\ then spawn-fds's child stack, the parent's signal mask and the child's
\ struct sigaction.
SPAWN-ABI:BYTES 8 + constant LINUX-SPAWN-PIPE-R-OFF
LINUX-SPAWN-PIPE-R-OFF 4 + constant LINUX-SPAWN-PIPE-W-OFF
LINUX-SPAWN-PIPE-R-OFF 8 + constant LINUX-SPAWN-ERR-OFF
LINUX-SPAWN-ERR-OFF 8 + constant LINUX-SPAWN-PID-OFF
LINUX-SPAWN-PID-OFF 8 + constant LINUX-SPAWN-STATUS-OFF
LINUX-SPAWN-STATUS-OFF 8 + constant LINUX-SPAWN-LIMIT-OFF
LINUX-SPAWN-LIMIT-OFF 16 + constant LINUX-SPAWN-STACK-OFF
LINUX-SPAWN-STACK-OFF 8 + constant LINUX-SPAWN-MASK-OFF
LINUX-SPAWN-MASK-OFF 8 + constant LINUX-SPAWN-ACTION-OFF
LINUX-SPAWN-ACTION-OFF 32 + 15 + -16 and constant LINUX-SPAWN-FRAME
3 constant LINUX-SPAWN-MIN-ERRFD
1024 constant LINUX-F-LINUX-SPECIFIC-BASE
6 constant LINUX-F-DUPFD-CLOEXEC-OFF
2 constant LINUX-F-SETFD
$80000 constant LINUX-O-CLOEXEC
LINUX-F-LINUX-SPECIFIC-BASE LINUX-F-DUPFD-CLOEXEC-OFF + constant LINUX-F-DUPFD-CLOEXEC

variable LNX-ERR
variable LNX-FD
variable LNX-NEW
variable LNX-CWD
variable LNX-OK
variable LNX-DONE
variable LNX-PNEG
variable LNX-PCALL
variable LNX-PATH
variable LNX-ARGV
variable LNX-ENV
variable LNX-IN
variable LNX-OUT
variable TIME-OK
variable PS-LOOP
variable PS-DONE
variable CMP-COND
variable PRIM-DONE
variable RSTK-REG
variable DP-REG
variable DP-LOW
variable DP-HIGH
variable SYS-OK
variable SYS-DONE
variable FFI-DREG
variable FFI-OFF
variable FFI-SKIP
variable FFI-LOOP
variable FFI-DONE
public
variable STAT-BUF
private
variable STAT-OK
variable STAT-DONE
variable CATCH-RES
variable CATCH-PUSH
variable FINALLY-DONE
variable C2-INVOKE-DONE
variable C2-INVOKE-CLEAN
variable THROW-NOH
variable THROW-NOREC-FB
variable THROW-NOREC-FB2
public
variable SWL-LOOP
variable SWL-END
variable SWL-NEXT
variable SWL-MATCH
private
variable PARSE-NONE
variable PARSE-DONE
variable FP-COND
variable FD-FRAC
variable FD-INT
variable FD-SIGN
variable FD-NAN
variable FD-INF
variable FD-TAIL
variable BCAP-OK
variable BCAP-CP
variable BCAP-CD
variable TOK-SKIP
variable TOK-HAS
variable TOK-SCAN
variable TOK-GOT
variable TOK-NONE
variable FL-DL
variable FL-DD
variable FL-IL
variable FL-ID

: LINUX-SPAWN-FAIL-N ( n -- )
   0 swap 0 ADDI,
   15 1 MOVZ,  15 SP LINUX-SPAWN-ERR-OFF STRB,
   1 SP LINUX-SPAWN-ERR-OFF ADDI,  2 1 MOVZ,  NR-WRITE SYS,
   0 EXIT-STATUS:EXEC MOVZ,  OS-EXIT, ;

: LINUX-SPAWN-FAIL ( reg -- )
   REG>N LINUX-SPAWN-FAIL-N ;

: LINUX-DUP2-ARGS ( reg fd reg -- )
   REG>N LNX-ERR !
   FD>N LNX-NEW !
   REG>N LNX-FD ! ;

\ Put the child's descriptor in the first reg on fd n: dup3 it there, or, when
\ it already sits on n, clear the close-on-exec flag a dup3 would have cleared.
\ A negative descriptor leaves n alone.
: LINUX-DUP2-FD ( reg fd reg -- )
   LINUX-DUP2-ARGS
   LBL {: skip:label :}
   LBL {: keep:label :}
   LBL {: done:label :}
   LNX-FD @ 0 CMPI,  C-LT skip BCOND,
   0 LNX-FD @ 0 ADDI,
   LNX-FD @ LNX-NEW @ CMPI,  C-EQ keep BCOND,
   1 LNX-NEW @ MOVZ,  2 0 MOVZ,  NR-DUP2 SYS,  done B,
   keep LBL,
   1 LINUX-F-SETFD MOVZ,  2 0 MOVZ,  NR-FCNTL SYS,
   done LBL,
   9 C-CS CSET,  9 skip CBZ,
      LNX-ERR @ LINUX-SPAWN-FAIL-N
   skip LBL, ;

: LINUX-CHDIR-ARGS ( reg reg -- )
   REG>N LNX-ERR !
   REG>N LNX-CWD ! ;

: LINUX-CHDIR-FD ( reg reg -- )
   LINUX-CHDIR-ARGS
   LBL {: skip:label :}
   LBL {: ok:label :}
   LNX-CWD @ 0 CMPI,  C-LT skip BCOND,
   0 LNX-CWD @ 0 ADDI,  NR-CHDIR SYS,
   9 C-CS CSET,  9 ok CBZ,
      LNX-ERR @ LINUX-SPAWN-FAIL-N
   ok LBL,
   skip LBL, ;

: LINUX-SETPGID-SELF ( reg -- )
   REG>N LNX-ERR !
   LBL {: ok:label :}
   0 0 MOVZ,  1 0 MOVZ,  NR-SETPGID SYS,
   9 C-CS CSET,  9 ok CBZ,
      LNX-ERR @ LINUX-SPAWN-FAIL-N
   ok LBL, ;

: LINUX-SPAWN-CLOSE-R ( -- )
   0 SP LINUX-SPAWN-PIPE-R-OFF LDRW,  NR-CLOSE SYS, ;

: LINUX-SPAWN-CLOSE-W ( -- )
   0 SP LINUX-SPAWN-PIPE-W-OFF LDRW,  NR-CLOSE SYS, ;

: LINUX-SPAWN-CLOSE-PIPE ( -- )
   LINUX-SPAWN-CLOSE-R
   LINUX-SPAWN-CLOSE-W ;

\ Move the pipe's write end in the frame to the fd in x12 or above, so no
\ descriptor the child places can replace it. x9 becomes 0, or the fcntl's
\ -errno.
: LINUX-SPAWN-LIFT-W ( -- )
   LBL {: fail:label :}
   LBL {: done:label :}
   9 0 MOVZ,
   0 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   0 12 CMP,  C-GE done BCOND,
      1 LINUX-F-DUPFD-CLOEXEC MOVZ,  2 12 0 ADDI,
      NR-FCNTL SYS,
      C-CS fail BCOND,
      14 0 0 ADDI,
      0 SP LINUX-SPAWN-PIPE-W-OFF LDRW,  NR-CLOSE SYS,
      14 SP LINUX-SPAWN-PIPE-W-OFF STRW,
      done B,
   fail LBL,
      9 0 0 ADDI,
   done LBL, ;

: LINUX-SPAWN-PREP-W ( -- )
   12 LINUX-SPAWN-MIN-ERRFD MOVZ,
   LINUX-SPAWN-LIFT-W ;

: LINUX-SPAWN-WAIT-STORED ( -- )
   0 SP LINUX-SPAWN-PID-OFF LDR,
   1 SP LINUX-SPAWN-STATUS-OFF ADDI,  2 0 MOVZ,  3 0 MOVZ,
   NR-WAIT4 SYS, ;

: LINUX-SPAWN-PARENT ( -- )
   LBL {: ok:label :}
   LBL {: fail:label :}
   LBL {: done:label :}
   0 SP LINUX-SPAWN-PID-OFF STR,
   LINUX-SPAWN-CLOSE-W
   0 SP LINUX-SPAWN-PIPE-R-OFF LDRW,
   1 SP LINUX-SPAWN-ERR-OFF ADDI,  2 1 MOVZ,  NR-READ SYS,
   9 C-CS CSET,  9 fail CBNZ,
   0 0 CMPI,  C-EQ ok BCOND,
   fail LBL,
      LINUX-SPAWN-CLOSE-R
      LINUX-SPAWN-WAIT-STORED
      9 0 MOVN,  done B,
   ok LBL,
      LINUX-SPAWN-CLOSE-R
      9 SP LINUX-SPAWN-PID-OFF LDR,
   done LBL, ;

\ Close every fd above 2 but the exec-failure pipe's write end, in x14 and at
\ LINUX-SPAWN-MIN-ERRFD or above, the stdio sources among them, before the
\ exec. Left to exec, a close-on-exec fd is released only as the exec returns,
\ in one batch with the write end (fs/file_table.c fput's task_work), so the
\ parent could read the pipe's end of file while the child still holds one;
\ any other would outlive the exec.
: LINUX-SPAWN-CLOSE-REST ( -- )
   LBL {: fail:label :}
   LBL {: done:label :}
   0 14 1 ADDI,  1 0 MOVN,  2 0 MOVZ,  NR-CLOSE-RANGE SYS,  C-CS fail BCOND,
   14 LINUX-SPAWN-MIN-ERRFD CMPI,  C-EQ done BCOND,
   0 LINUX-SPAWN-MIN-ERRFD MOVZ,  1 14 1 SUBI,  2 0 MOVZ,
   NR-CLOSE-RANGE SYS,  C-CC done BCOND,
   fail LBL,
      14 LINUX-SPAWN-FAIL-N
   done LBL, ;

13 constant LINUX-SIGPIPE
0 constant LINUX-SIG-DFL
public
8 constant LINUX-SIGSET-SIZE
private

\ SIGPIPE's disposition becomes its default. x0 and C-CS answer as SYS, leaves
\ them: the add that gives SP back keeps the flags.
: LINUX-SIGPIPE-DEFAULT ( -- )
   SP SP 64 SUBI,
   9 LINUX-SIG-DFL MOVZ,  9 SP 0 STR,
   9 0 MOVZ,  9 SP 8 STR,  9 SP 16 STR,  9 SP 24 STR,
   0 LINUX-SIGPIPE MOVZ,  1 SP 0 ADDI,  2 0 MOVZ,  3 LINUX-SIGSET-SIZE MOVZ,
   NR-SIGACTION SYS,
   SP SP 64 ADDI, ;

\ An ignored disposition survives execve, so a child sets SIGPIPE's default.
: LINUX-SPAWN-SIGPIPE ( reg -- )
   REG>N LNX-ERR !
   LBL {: ok:label :}
   LINUX-SIGPIPE-DEFAULT
   9 C-CS CSET,  9 ok CBZ,
      LNX-ERR @ LINUX-SPAWN-FAIL-N
   ok LBL, ;

: LINUX-SPAWN-CHILD ( -- )
   LINUX-SPAWN-CLOSE-R
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   14 >REG LINUX-SPAWN-SIGPIPE
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   14 >REG LINUX-SETPGID-SELF
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   9 SP 24 LDR,  9 >REG 14 >REG LINUX-CHDIR-FD
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   9 SP 32 LDR,  9 >REG 0 >FD 14 >REG LINUX-DUP2-FD
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   9 SP 40 LDR,  9 >REG 1 >FD 14 >REG LINUX-DUP2-FD
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   9 SP 48 LDR,  9 >REG 2 >FD 14 >REG LINUX-DUP2-FD
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   LINUX-SPAWN-CLOSE-REST
   0 SP 0 LDR,  1 SP 8 LDR,  2 SP 16 LDR,
   NR-EXECVE SYS,
   14 SP LINUX-SPAWN-PIPE-W-OFF LDRW,
   14 >REG LINUX-SPAWN-FAIL ;

: LINUX-SPAWN ( reg reg reg reg reg reg reg -- )
   REG>N LNX-ERR !
   REG>N LNX-OUT !
   REG>N LNX-IN !
   REG>N LNX-CWD !
   REG>N LNX-ENV !
   REG>N LNX-ARGV !
   REG>N LNX-PATH !
   LBL {: child:label :}
   LBL {: closefail:label :}
   LBL {: fail:label :}
   LBL {: done:label :}
   SP SP LINUX-SPAWN-FRAME SUBI,
   LNX-PATH @ SP 0 STR,  LNX-ARGV @ SP 8 STR,  LNX-ENV @ SP 16 STR,  LNX-CWD @ SP 24 STR,
   LNX-IN @ SP 32 STR,  LNX-OUT @ SP 40 STR,  LNX-ERR @ SP 48 STR,
   0 SP LINUX-SPAWN-PIPE-R-OFF ADDI,  1 LINUX-O-CLOEXEC LIT64,  NR-PIPE SYS,
   9 C-CS CSET,  9 fail CBNZ,
   LINUX-SPAWN-PREP-W
   9 closefail CBNZ,
   0 17 MOVZ,  1 0 MOVZ,  2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,
   NR-SPAWN SYS,
   9 C-CS CSET,  9 closefail CBNZ,
   0 child CBZ,
      LINUX-SPAWN-PARENT
      done B,
   child LBL,
      LINUX-SPAWN-CHILD
   closefail LBL,
      LINUX-SPAWN-CLOSE-PIPE
   fail LBL,
      9 0 MOVN,
   done LBL,
   SP SP LINUX-SPAWN-FRAME ADDI,
   9 G-PUSH ;

\ madvise is Linux arm64's syscall 233 (include/uapi/asm-generic/unistd.h) and
\ Darwin's 75 (xnu bsd/kern/syscalls.master).
: MADVISE-SYS, ( -- )
   HB-TARGET-LINUX? IF 233 ELSE 75 THEN SYS, ;

12 constant LINUX-ENOMEM
4 constant LINUX-DONTNEED    \ include/uapi/asm-generic/mman-common.h

\ x0 = a failed Linux call's answer: goes to the label unless it is -ENOMEM.
\ Clobbers x16.
: ENOMEM-ONLY, ( label -- ) {: failed:label :}
   16 LINUX-ENOMEM 1- MOVN,  0 16 CMP,  C-NE failed BCOND, ;

\ Gives back the pages of the x1 bytes at x0: x0 = 0, or to the label when
\ Linux refuses (locked pages). Clobbers x2, x8 and x16.
: PAGES-DROP, ( label -- ) {: failed:label :}
   2 LINUX-DONTNEED MOVZ,  MADVISE-SYS,  C-CS failed BCOND, ;

\ A process at its mapping limit (vm.max_map_count) is refused, with ENOMEM, a
\ munmap that would split a mapping, and anonymous mappings beside each other
\ are one: the span's pages go back instead. x0 = 0, or -1 when refused.
: LINUX-MUNMAP ( -- )
   LBL LBL {: failed:label done:label :}
   2 0 0 ADDI,
   NR-MUNMAP SYS,  C-CC done BCOND,
   failed ENOMEM-ONLY,
   0 2 0 ADDI,  failed PAGES-DROP,  done B,
   failed LBL,  0 0 MOVN,
   done LBL, ;

public
\ Releases the x1 bytes mapped at x0: x0 = 0, or not 0 when the system refuses.
\ On Linux clobbers x2, x8 and x16; on macOS what a system call does.
: SPAN-RELEASE, ( -- )
   HB-TARGET-LINUX? IF LINUX-MUNMAP ELSE NR-MUNMAP SYS, THEN ;
private

\ spawn-fds on Linux, over LINUX-SPAWN's frame, the request's cells copied to
\ SPAWN-ABI's offsets.
\
\ The child shares this process's memory, as glibc's posix_spawn makes it
\ (sysdeps/unix/sysv/linux/spawni.c, __spawnix and __spawni_child): clone with
\ CLONE_VM | CLONE_VFORK copies no page table: with 4 GiB of private memory
\ written, a spawn of /bin/true took a median 134 ms by fork and 0.21 ms so.
\ The parent maps the child a stack of its own, blocks every signal on its
\ thread, copies the frame to the stack's top and clones the child onto it;
\ CLONE_VFORK resumes the parent only once the child has exec'd or exited, and
\ the parent then puts its mask back, reads the errno a failed child stored at
\ ERR-OFF on that stack, as glibc's args.err, and unmaps the stack. The child
\ touches no memory but that stack and the request's strings and descriptor
\ array: it sets every caught signal to its default, so no handler of the
\ parent's runs in it, and puts the parent's mask back with BLOCKED's signals
\ added before it applies the request. Its lifted descriptors sit on the
\ stack's mapping, above the frame.
3 constant SPAWN-PROT-RW                \ PROT_READ | PROT_WRITE
22 constant SPAWN-EINVAL
2 constant LINUX-SIG-SETMASK
1 constant LINUX-SIG-IGN
64 constant LINUX-SIG-LAST
$20000 constant LINUX-MAP-STACK
$4111 constant LINUX-CLONE-VFORK        \ CLONE_VM | CLONE_VFORK | SIGCHLD
\ The child's stack: the frame at its top, at most 64 bytes below it, and no
\ handler ever runs on it.
4096 constant SPAWN-STACK-BYTES

\ x1 the child's stack mapping's length: SPAWN-STACK-BYTES, then NFDS cells for
\ its lifted descriptors. Clobbers x11.
: LINUX-SPAWN-STACK-LEN ( -- )
   1 SP SPAWN-ABI:NFDS LDR,  1 1 3 LSLI,
   11 SPAWN-STACK-BYTES LIT64,  1 1 11 ADD, ;

\ Maps the child's stack, kept at STACK-OFF; x9 0, or mmap's -errno.
: LINUX-SPAWN-MAP-STACK ( -- )
   LBL {: done:label :}
   0 0 MOVZ,  LINUX-SPAWN-STACK-LEN
   2 SPAWN-PROT-RW MOVZ,  3 MAP-ANON-PRIVATE LINUX-MAP-STACK or LIT64,
   4 0 MOVN,  5 0 MOVZ,
   NR-MMAP SYS,
   9 0 0 ADDI,  C-CS done BCOND,
   0 SP LINUX-SPAWN-STACK-OFF STR,  9 0 MOVZ,
   done LBL, ;

: LINUX-SPAWN-UNMAP-STACK ( -- )
   0 SP LINUX-SPAWN-STACK-OFF LDR,  LINUX-SPAWN-STACK-LEN
   SPAN-RELEASE, ;

\ Blocks every signal on this thread, its mask kept at MASK-OFF, the full set
\ staged in ACTION-OFF's first cell; x9 0, or -errno.
: LINUX-SPAWN-BLOCK-ALL ( -- )
   LBL {: done:label :}
   9 0 MOVN,  9 SP LINUX-SPAWN-ACTION-OFF STR,
   0 LINUX-SIG-SETMASK MOVZ,  1 SP LINUX-SPAWN-ACTION-OFF ADDI,
   2 SP LINUX-SPAWN-MASK-OFF ADDI,  3 LINUX-SIGSET-SIZE MOVZ,
   NR-RT-SIGPROCMASK SYS,
   9 0 0 ADDI,  C-CS done BCOND,
   9 0 MOVZ,
   done LBL, ;

\ The thread's mask becomes the one at MASK-OFF. x0 and C-CS answer as SYS,.
: LINUX-SPAWN-SET-MASK ( -- )
   0 LINUX-SIG-SETMASK MOVZ,  1 SP LINUX-SPAWN-MASK-OFF ADDI,  2 0 MOVZ,
   3 LINUX-SIGSET-SIZE MOVZ,  NR-RT-SIGPROCMASK SYS, ;

\ Copies the frame to the top of the child's stack and clones the child onto
\ it: clone(CLONE_VM | CLONE_VFORK | SIGCHLD, its sp, 0, 0, 0). Clobbers x11.
: LINUX-SPAWN-CLONE ( -- )
   1 SP LINUX-SPAWN-STACK-OFF LDR,
   1 1 SPAWN-STACK-BYTES LINUX-SPAWN-FRAME - ADDI,
   LINUX-SPAWN-FRAME 0 ?do
      11 SP i LDR,  11 1 i STR,
   8 +loop
   0 LINUX-CLONE-VFORK MOVZ,  2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,
   NR-SPAWN SYS, ;

\ Every caught signal's disposition becomes its default, read and written
\ through ACTION-OFF; an ignored or default one stays. A failure branches to
\ the label with x0 and C-CS as SYS, leaves them.
: LINUX-SPAWN-DEFAULTS ( label -- )
   {: fail:label :}
   LBL {: top:label :}
   LBL {: next:label :}
   13 1 MOVZ,
   top LBL,
      0 13 0 ADDI,  1 0 MOVZ,  2 SP LINUX-SPAWN-ACTION-OFF ADDI,
      3 LINUX-SIGSET-SIZE MOVZ,  NR-SIGACTION SYS,  C-CS fail BCOND,
      9 SP LINUX-SPAWN-ACTION-OFF LDR,
      9 LINUX-SIG-IGN CMPI,  C-LS next BCOND,
      9 LINUX-SIG-DFL MOVZ,  9 SP LINUX-SPAWN-ACTION-OFF STR,
      0 13 0 ADDI,  1 SP LINUX-SPAWN-ACTION-OFF ADDI,  2 0 MOVZ,
      3 LINUX-SIGSET-SIZE MOVZ,  NR-SIGACTION SYS,  C-CS fail BCOND,
   next LBL,
      13 13 1 ADDI,  13 LINUX-SIG-LAST CMPI,  C-LS top BCOND, ;

\ The parent's mask, BLOCKED's signals added, becomes the child's.
: LINUX-SPAWN-CHILD-MASK ( label -- )
   {: fail:label :}
   0 SP LINUX-SPAWN-MASK-OFF LDR,  1 SP SPAWN-ABI:BLOCKED LDR,  0 0 1 ORR,
   0 SP LINUX-SPAWN-MASK-OFF STR,
   LINUX-SPAWN-SET-MASK  C-CS fail BCOND, ;

\ x0's decimal digits and a NUL, written at LISTEN-PID: the digits are counted
\ first, then written from the last. Clobbers x0 and x9-x12.
: LINUX-SPAWN-PID-DIGITS ( -- )
   LBL {: count:label :}
   LBL {: digit:label :}
   9 SP SPAWN-ABI:LISTEN-PID LDR,  10 $A MOVZ,  11 0 0 ADDI,
   count LBL,
      11 11 10 UDIV,  9 9 1 ADDI,  11 count CBNZ,
   31 9 0 STRB,
   digit LBL,
      11 0 10 UDIV,  12 11 10 MUL,  12 0 12 SUB,  12 12 $30 ADDI,
      9 9 1 SUBI,  12 9 0 STRB,  0 11 0 ADDI,  0 digit CBNZ, ;

\ The child, frame at SP, through the header's steps. A failing step stores its
\ errno at ERR-OFF, on the stack's mapping the parent reads, and exits 127.
: LINUX-SPAWN-FDS-CHILD ( -- )
   LBL {: fail:label :}
   LBL {: nocwd:label :}
   LBL {: lift:label :}
   LBL {: keep:label :}
   LBL {: lifted:label :}
   LBL {: place:label :}
   LBL {: shut:label :}
   LBL {: next:label :}
   LBL {: placed:label :}
   LBL {: unlimited:label :}
   LBL {: nofiles:label :}
   LBL {: group:label :}
   LBL {: joined:label :}
   LBL {: nopid:label :}
   fail LINUX-SPAWN-DEFAULTS
   LINUX-SIGPIPE-DEFAULT  C-CS fail BCOND,
   fail LINUX-SPAWN-CHILD-MASK
   1 SP SPAWN-ABI:PGROUP LDR,  1 group CBNZ,
   0 SP SPAWN-ABI:PLACE LDR,  0 SPAWN-ABI:DETACHED CMPI,  C-NE group BCOND,
      NR-SETSID SYS,  C-CS fail BCOND,  joined B,
   group LBL,
      0 0 MOVZ,  NR-SETPGID SYS,  C-CS fail BCOND,
   joined LBL,
   0 SP SPAWN-ABI:CWD LDR,  0 nocwd CBZ,
      NR-CHDIR SYS,  C-CS fail BCOND,
   nocwd LBL,
   13 SP LINUX-SPAWN-FRAME ADDI,
   10 SP SPAWN-ABI:NFDS LDR,  11 SP SPAWN-ABI:FDS LDR,  15 13 0 ADDI,
   lift LBL,
      10 lifted CBZ,
      9 11 0 LDR,  9 0 CMPI,  C-LT keep BCOND,
      0 9 0 ADDI,  1 LINUX-F-DUPFD-CLOEXEC MOVZ,  2 SP SPAWN-ABI:BYTES LDR,
      NR-FCNTL SYS,  C-CS fail BCOND,
      9 0 0 ADDI,
   keep LBL,
      9 15 0 STR,
      11 11 8 ADDI,  15 15 8 ADDI,  10 10 1 SUBI,
      lift B,
   lifted LBL,
   10 0 MOVZ,  12 SP SPAWN-ABI:NFDS LDR,  15 13 0 ADDI,
   place LBL,
      10 12 CMP,  C-GE placed BCOND,
      0 15 0 LDR,  0 0 CMPI,  C-LT shut BCOND,
      1 10 0 ADDI,  2 0 MOVZ,  NR-DUP2 SYS,  C-CS fail BCOND,
      next B,
   shut LBL,
      0 10 0 ADDI,  1 10 0 ADDI,  2 0 MOVZ,  NR-CLOSE-RANGE SYS,  C-CS fail BCOND,
   next LBL,
      15 15 8 ADDI,  10 10 1 ADDI,
      place B,
   placed LBL,
   0 12 0 ADDI,  1 0 MOVN,  2 0 MOVZ,  NR-CLOSE-RANGE SYS,  C-CS fail BCOND,
   0 SP SPAWN-ABI:DATA-LIMIT LDR,  0 unlimited CBZ,
      0 SP LINUX-SPAWN-LIMIT-OFF STR,  0 SP LINUX-SPAWN-LIMIT-OFF 8 + STR,
      0 0 MOVZ,  1 RLIMIT-DATA MOVZ,  2 SP LINUX-SPAWN-LIMIT-OFF ADDI,  3 0 MOVZ,
      NR-PRLIMIT64 SYS,  C-CS fail BCOND,
   unlimited LBL,
   0 SP SPAWN-ABI:OPEN-FILES LDR,  0 nofiles CBZ,
      0 0 MOVZ,  1 RLIMIT-NOFILE MOVZ,  2 0 MOVZ,  3 SP LINUX-SPAWN-LIMIT-OFF ADDI,
      NR-PRLIMIT64 SYS,  C-CS fail BCOND,
      0 SP SPAWN-ABI:OPEN-FILES LDR,  1 SP LINUX-SPAWN-LIMIT-OFF 8 + LDR,
      0 1 CMP,  0 0 1 C-LS CSEL,  0 SP LINUX-SPAWN-LIMIT-OFF STR,
      0 0 MOVZ,  1 RLIMIT-NOFILE MOVZ,  2 SP LINUX-SPAWN-LIMIT-OFF ADDI,  3 0 MOVZ,
      NR-PRLIMIT64 SYS,  C-CS fail BCOND,
   nofiles LBL,
   0 SP SPAWN-ABI:LISTEN-PID LDR,  0 nopid CBZ,
      NR-GETPID SYS,  LINUX-SPAWN-PID-DIGITS
   nopid LBL,
   0 SP SPAWN-ABI:PATH LDR,  1 SP SPAWN-ABI:ARGV LDR,  2 SP SPAWN-ABI:ENVP LDR,
   NR-EXECVE SYS,
   fail LBL,
   9 31 0 SUB,  9 SP LINUX-SPAWN-ERR-OFF STRW,
   0 EXIT-STATUS:EXEC MOVZ,  OS-EXIT, ;

\ The parent, once the child has exec'd or exited, x9 its pid: a child that
\ stored an errno on its stack's mapping is reaped and x9 becomes -errno, as
\ glibc's __spawnix reads args.err. Clobbers x0-x3, x8, x14 and x16.
: LINUX-SPAWN-FDS-REPORTED ( -- )
   LBL {: done:label :}
   0 SP LINUX-SPAWN-STACK-OFF LDR,
   0 0 SPAWN-STACK-BYTES LINUX-SPAWN-FRAME - ADDI,
   14 0 LINUX-SPAWN-ERR-OFF LDRW,  14 done CBZ,
   0 9 0 ADDI,  1 SP LINUX-SPAWN-STATUS-OFF ADDI,  2 0 MOVZ,  3 0 MOVZ,
   NR-WAIT4 SYS,
   9 31 14 SUB,
   done LBL, ;

\ x10 the request; x9 becomes the pid or the mapping's, mask's, clone's or
\ child's -errno. No descriptor is made here, so the spawn takes no FD-LOCK.
: LINUX-SPAWN-FDS ( -- )
   LBL {: child:label :}
   LBL {: resume:label :}
   LBL {: unmap:label :}
   LBL {: leave:label :}
   LBL {: top:label :}
   LBL {: below:label :}
   LBL {: topped:label :}
   SP SP LINUX-SPAWN-FRAME SUBI,
   SPAWN-ABI:BYTES 0 ?do
      11 10 i LDR,  11 SP i STR,
   8 +loop
   12 SP SPAWN-ABI:NFDS LDR,  13 12 0 ADDI,  11 SP SPAWN-ABI:FDS LDR,
   top LBL,
      13 topped CBZ,
      9 11 0 LDR,  9 12 CMP,  C-LT below BCOND,
      12 9 1 ADDI,
   below LBL,
      11 11 8 ADDI,  13 13 1 SUBI,
      top B,
   topped LBL,
   12 SP SPAWN-ABI:BYTES STR,
   LINUX-SPAWN-MAP-STACK
   9 leave CBNZ,
   LINUX-SPAWN-BLOCK-ALL
   9 unmap CBNZ,
   14 0 MOVZ,  14 SP LINUX-SPAWN-ERR-OFF STR,
   LINUX-SPAWN-CLONE
   9 0 0 ADDI,  C-CS resume BCOND,
   0 child CBZ,
   resume LBL,
      LINUX-SPAWN-SET-MASK
      9 0 CMPI,  C-LT unmap BCOND,
      LINUX-SPAWN-FDS-REPORTED
      unmap B,
   child LBL,
      LINUX-SPAWN-FDS-CHILD
   unmap LBL,
      LINUX-SPAWN-UNMAP-STACK
   leave LBL,
   SP SP LINUX-SPAWN-FRAME ADDI, ;

: BPIPE ( -- )                     \ ( -- rfd wfd rc ) rc=0, or -errno thrice
   LBL LNX-OK !
   LBL LNX-DONE !
   HB-TARGET-LINUX? IF
      SP SP 16 SUBI,
      0 SP 0 ADDI,  1 0 MOVZ,  NR-PIPE SYS,
      9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
         0 G-PUSH  0 G-PUSH  0 G-PUSH  LNX-DONE LABEL@ B,
      LNX-OK LABEL@ LBL,
      0 SP 0 LDRW,  1 SP 4 LDRW,
      0 G-PUSH  1 G-PUSH  9 0 MOVZ,  9 G-PUSH
      LNX-DONE LABEL@ LBL,
      SP SP 16 ADDI,
      exit
   THEN
   HB-TARGET-MACOS? IF
      NR-PIPE SYS,
      9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
         0 31 0 SUB,  0 G-PUSH  0 G-PUSH  0 G-PUSH  LNX-DONE LABEL@ B,
      LNX-OK LABEL@ LBL,
      0 G-PUSH  1 G-PUSH  9 0 MOVZ,  9 G-PUSH
      LNX-DONE LABEL@ LBL,
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BDUP2 ( -- )                     \ ( oldfd newfd -- rc ) rc=newfd or -1
   1 G-POP  0 G-POP
   LBL LNX-OK !
   LBL LNX-DONE !
   HB-TARGET-LINUX? IF
      2 0 MOVZ,
      NR-DUP2 SYS,
      9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
         0 0 MOVN,  LNX-DONE LABEL@ B,
      LNX-OK LABEL@ LBL,
      LNX-DONE LABEL@ LBL,
      0 G-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF
      NR-DUP2 SYS,
      9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
         0 0 MOVN,  LNX-DONE LABEL@ B,
      LNX-OK LABEL@ LBL,
      LNX-DONE LABEL@ LBL,
      0 G-PUSH
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BFCNTL ( -- )                    \ ( fd cmd arg -- rc ) rc=sysret or -errno
   2 G-POP  1 G-POP  0 G-POP
   LBL {: ok:label :}
   LBL {: done:label :}
   HB-TARGET-LINUX? IF
      NR-FCNTL SYS,
      0 G-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF
      NR-FCNTL SYS,
      9 C-CS CSET,  9 ok CBZ,
         0 31 0 SUB,  done B,
      ok LBL,
      done LBL,
      0 G-PUSH
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

\ BPOLL publishes -errno: poll(2) is the one blocking call the kernel never
\ restarts. read, write and wait4 restart under SA_RESTART, which the engine's
\ only handler sets; a handler without it would need -errno on those too.
\ Linux leaves 0/-errno in x0; macOS sets carry with a positive errno, negated
\ here.
: BPOLL ( -- )                     \ ( fds nfds timeout -- rc ) rc=nready/0 or -errno
   2 G-POP  1 G-POP  0 G-POP
   LBL LNX-PNEG !
   LBL LNX-PCALL !
   HB-TARGET-LINUX? IF
      SP SP 32 SUBI,
      2 0 CMPI,  C-LT LNX-PNEG LABEL@ BCOND,
         5 1000 MOVZ,  6 2 5 UDIV,
         7 6 5 MUL,  7 2 7 SUB,
         5 1000 MOVZ,  7 7 5 MUL,  5 1000 MOVZ,  7 7 5 MUL,
         6 SP 0 STR,  7 SP 8 STR,
         2 SP 0 ADDI,  LNX-PCALL LABEL@ B,
      LNX-PNEG LABEL@ LBL,
         2 0 MOVZ,
      LNX-PCALL LABEL@ LBL,
      3 0 MOVZ,  4 0 MOVZ,
      NR-POLL SYS,
      0 G-PUSH                                  \ x0 already holds nready/0 or -errno
      SP SP 32 ADDI,
      exit
   THEN
   HB-TARGET-MACOS? IF
      LBL {: ok:label :}
      NR-POLL SYS,
      9 C-CS CSET,  9 ok CBZ,          \ carry clear -> x0 already holds nready or 0
         10 0 MOVZ,  0 10 0 SUB,        \ carry set -> x0 = 0 - errno = -errno
      ok LBL,
      0 G-PUSH
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BKILL ( -- )                     \ ( pid sig -- rc ) rc=0 or -1
   1 G-POP  0 G-POP
   LBL LNX-OK !
   LBL LNX-DONE !
   NR-KILL SYS,
   9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
      0 0 MOVN,  LNX-DONE LABEL@ B,
   LNX-OK LABEL@ LBL,
   LNX-DONE LABEL@ LBL,
   0 G-PUSH ;

: BSETPGID ( -- )                  \ ( pid pgid -- rc ) rc=0 or -1
   1 G-POP  0 G-POP
   LBL LNX-OK !
   LBL LNX-DONE !
   NR-SETPGID SYS,
   9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
      0 0 MOVN,  LNX-DONE LABEL@ B,
   LNX-OK LABEL@ LBL,
   LNX-DONE LABEL@ LBL,
   0 G-PUSH ;

: BWAITSTATUS ( -- )               \ ( pid -- status ) wait4 raw status; -1 = wait failed
   A G-POP
   LBL LNX-OK !
   LBL LNX-DONE !
   SP SP 16 SUBI,
   0 9 0 ADDI,
   1 SP 0 ADDI,  2 0 MOVZ,  3 0 MOVZ,
   NR-WAIT4 SYS,
   9 C-CS CSET,  9 LNX-OK LABEL@ CBZ,
      9 0 MOVN,  LNX-DONE LABEL@ B,
   LNX-OK LABEL@ LBL,
   9 SP 0 LDRW,
   LNX-DONE LABEL@ LBL,
   9 G-PUSH
   SP SP 16 ADDI, ;

1040 constant SPAWN-ACTION-SIZE
7 constant SPAWN-ACTION-CAP            \ a chdir, three stdio records, three closes
0 constant SPAWN-PID-OFF
16 constant SPAWN-ARGV-OFF
24 constant SPAWN-ARGV-END-OFF
32 constant SPAWN-ENVP-OFF
48 constant SPAWN-ADESC-OFF
48 constant SPAWN-ADESC-ATTR-SIZE-OFF
56 constant SPAWN-ADESC-ATTR-PTR-OFF
64 constant SPAWN-ADESC-FA-SIZE-OFF
72 constant SPAWN-ADESC-FA-PTR-OFF
128 constant SPAWN-ADESC-SIZE
176 constant SPAWN-ATTR-OFF
184 constant SPAWN-ATTR-SIZE
0 constant SPAWN-ATTR-FLAGS-OFF
8 constant SPAWN-ATTR-SIGMASK-OFF          \ psa_sigmask, a u32 sigset_t
12 constant SPAWN-ATTR-PGROUP-OFF          \ psa_pgroup, a pid_t
56 constant SPAWN-ATTR-RESERVED-OFF
68 constant SPAWN-ATTR-PRIORITY-OFF
72 constant SPAWN-ATTR-MEMLIMIT-ACTIVE-OFF
76 constant SPAWN-ATTR-MEMLIMIT-INACTIVE-OFF
112 constant SPAWN-ATTR-SUBCPU-OFF
2 constant POSIX-SPAWN-SETPGROUP
8 constant POSIX-SPAWN-SETSIGMASK
$400 constant POSIX-SPAWN-SETSID
1 constant DARWIN-SIG-BLOCK
368 constant SPAWN-ACTIONS-OFF
0 constant SPAWN-FA-CAP-OFF
4 constant SPAWN-FA-COUNT-OFF
8 constant SPAWN-FA-ACTS-OFF
1 constant PSFA-CLOSE
2 constant PSFA-DUP2
3 constant PSFA-INHERIT
5 constant PSFA-CHDIR
8 constant SPAWN-CHDIR-PATH-OFF
SPAWN-ACTION-SIZE SPAWN-CHDIR-PATH-OFF - constant SPAWN-CHDIR-PATH-CAP

\ The frame ends with room for SPAWN-ACTION-CAP records, rounded to 16 bytes.
\ SUBI takes at most 4095, so it is entered in two steps.
SPAWN-ACTIONS-OFF SPAWN-FA-ACTS-OFF + SPAWN-ACTION-CAP SPAWN-ACTION-SIZE * +
   15 + -16 and constant SPAWN-FRAME
4080 constant SPAWN-FRAME-STEP

variable SDA-FD  variable SDA-NEW  variable SDA-SKIP
variable SCA-CWD  variable SCA-FAIL
variable SCA-COPY  variable SCA-OVER  variable SCA-DONE
variable SPD-PATH  variable SAE-ARGV  variable SAE-ENVP
variable SDEF-PATH  variable SADV-ARGV
variable SFIN-OK  variable SFIN-FAIL
variable BSP-OK  variable BSP-DN
variable SZA-I

\ Point x14 at the next record of the runtime file-actions blob at x13.
: SPAWN-NEXT-ACTION ( -- )
   14 13 SPAWN-FA-COUNT-OFF LDRW,  15 SPAWN-ACTION-SIZE MOVZ,  14 14 15 MUL,
   14 14 SPAWN-FA-ACTS-OFF ADDI,  14 14 13 ADD, ;

: SPAWN-COUNT-ACTION ( -- )
   14 13 SPAWN-FA-COUNT-OFF LDRW,  14 14 1 ADDI,  14 13 SPAWN-FA-COUNT-OFF STRW, ;

: SPAWN-DUP2-ARGS ( reg fd -- )
   SDA-NEW !  SDA-FD ! ;

\ Emit the record that puts the descriptor in reg on fd n: PSFA_DUP2, or
\ PSFA_INHERIT when it already sits on n, since xnu's dup2 of a descriptor onto
\ itself keeps close-on-exec. A negative descriptor emits nothing.
: SPAWN-DUP2-ACTION ( reg fd -- )
   SPAWN-DUP2-ARGS
   LBL SDA-SKIP !
   SDA-FD @ 0 CMPI,  C-LT SDA-SKIP LABEL@ BCOND,
   SPAWN-NEXT-ACTION
   15 PSFA-DUP2 MOVZ,  16 PSFA-INHERIT MOVZ,
   SDA-FD @ SDA-NEW @ CMPI,  15 16 15 C-EQ CSEL,
   15 14 0 STRW,
   SDA-FD @ 14 4 STRW,
   15 SDA-NEW @ MOVZ,  15 14 8 STRW,
   SPAWN-COUNT-ACTION
   SDA-SKIP LABEL@ LBL, ;

\ Emit a PSFA_CLOSE record for the stdio source in reg (x10, x11 or x12), after
\ the three stdio records. No record for a source at or below 2 (-1 or already
\ a stdio number) or for one an earlier stdio register also holds, whose record
\ closes it: xnu fails the whole spawn when a close action fails, so each
\ source is closed exactly once.
: SPAWN-CLOSE-ACTION ( reg -- )
   REG>N {: r:n :}
   LBL {: skip:label :}
   r 2 CMPI,  C-LE skip BCOND,
   10 BEGIN dup r < WHILE
      r over CMP,  C-EQ skip BCOND,
      1+
   REPEAT drop
   SPAWN-NEXT-ACTION
   15 PSFA-CLOSE MOVZ,  15 14 0 STRW,
   r 14 4 STRW,
   SPAWN-COUNT-ACTION
   skip LBL, ;

: SPAWN-CHDIR-ARGS ( reg label -- )
   SCA-FAIL !  SCA-CWD ! ;

: SPAWN-CHDIR-LABELS ( -- )
   LBL SCA-COPY !  LBL SCA-OVER !  LBL SCA-DONE ! ;

: SPAWN-CHDIR-ACTION ( reg label -- )
   SPAWN-CHDIR-ARGS
   SPAWN-CHDIR-LABELS
   SPAWN-NEXT-ACTION
   15 PSFA-CHDIR MOVZ,  15 14 0 STRW,
   16 SCA-CWD @ 0 ADDI,
   17 14 SPAWN-CHDIR-PATH-OFF ADDI,
   5 SPAWN-CHDIR-PATH-CAP MOVZ,
   SCA-COPY LABEL@ LBL,
      5 0 CMPI,  C-EQ SCA-OVER LABEL@ BCOND,
      15 16 0 LDRB,
      15 17 0 STRB,
      16 16 1 ADDI,
      17 17 1 ADDI,
      5 5 1 SUBI,
      15 SCA-COPY LABEL@ CBNZ,
   SPAWN-COUNT-ACTION
   SCA-DONE LABEL@ B,
   SCA-OVER LABEL@ LBL,
   9 0 MOVN,  SCA-FAIL LABEL@ B,
   SCA-DONE LABEL@ LBL, ;

: SPAWN-DARWIN-FRAME-ENTER ( -- )
   SP SP SPAWN-FRAME-STEP SUBI,
   SP SP SPAWN-FRAME SPAWN-FRAME-STEP - SUBI, ;

: SPAWN-DARWIN-FRAME-LEAVE ( -- )
   SP SP SPAWN-FRAME SPAWN-FRAME-STEP - ADDI,
   SP SP SPAWN-FRAME-STEP ADDI, ;

: SPAWN-DARWIN-ACTIONS-RESET ( -- )
   13 SP SPAWN-ACTIONS-OFF ADDI,
   14 SPAWN-ACTION-CAP MOVZ,  14 13 SPAWN-FA-CAP-OFF STRW,
   14 0 MOVZ,  14 13 SPAWN-FA-COUNT-OFF STRW, ;

\ The stdio records, then the closes, so a source two roles share is closed
\ after both records read it.
: SPAWN-DARWIN-STDIO-ACTIONS ( -- )
   10 >REG 0 >FD SPAWN-DUP2-ACTION
   11 >REG 1 >FD SPAWN-DUP2-ACTION
   12 >REG 2 >FD SPAWN-DUP2-ACTION
   10 >REG SPAWN-CLOSE-ACTION
   11 >REG SPAWN-CLOSE-ACTION
   12 >REG SPAWN-CLOSE-ACTION ;

: SPAWN-DARWIN-ZERO-ADESC ( -- )
   14 0 MOVZ,
   0 SZA-I !
   BEGIN SZA-I @ SPAWN-ADESC-SIZE < WHILE
      14 SP SPAWN-ADESC-OFF SZA-I @ + STR,
      SZA-I @ 8 + SZA-I !
   REPEAT ;

: SPAWN-DARWIN-ZERO-ATTR ( -- )
   14 0 MOVZ,
   0 SZA-I !
   BEGIN SZA-I @ SPAWN-ATTR-SIZE < WHILE
      14 SP SPAWN-ATTR-OFF SZA-I @ + STR,
      SZA-I @ 8 + SZA-I !
   REPEAT ;

: SPAWN-DARWIN-ATTR-DEFAULTS ( -- )
   14 POSIX-SPAWN-SETPGROUP MOVZ,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-FLAGS-OFF + STRW,
   14 1 MOVZ,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-RESERVED-OFF + STR,
   14 0 MOVN,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-PRIORITY-OFF + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-MEMLIMIT-ACTIVE-OFF + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-MEMLIMIT-INACTIVE-OFF + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-SUBCPU-OFF + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-SUBCPU-OFF 4 + + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-SUBCPU-OFF 8 + + STRW,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-SUBCPU-OFF 12 + + STRW, ;

: SPAWN-DARWIN-FILL-ADESC ( -- )
   LBL {: done:label :}
   SPAWN-DARWIN-ATTR-DEFAULTS
   14 SPAWN-ATTR-SIZE MOVZ,
   14 SP SPAWN-ADESC-ATTR-SIZE-OFF STR,
   14 SP SPAWN-ATTR-OFF ADDI,
   14 SP SPAWN-ADESC-ATTR-PTR-OFF STR,
   14 13 SPAWN-FA-COUNT-OFF LDRW,
   14 done CBZ,
   15 SPAWN-ACTION-SIZE MOVZ,
   14 14 15 MUL,
   14 14 SPAWN-FA-ACTS-OFF ADDI,
   14 SP SPAWN-ADESC-FA-SIZE-OFF STR,
   13 SP SPAWN-ADESC-FA-PTR-OFF STR,
   done LBL, ;

: SPAWN-DARWIN-USE-ADESC ( -- )
   2 SP SPAWN-ADESC-OFF ADDI, ;

: SPAWN-DARWIN-PID-PATH ( reg -- )
   SPD-PATH !
   0 SP SPAWN-PID-OFF ADDI,
   1 SPD-PATH @ 0 ADDI, ;

: SPAWN-DARWIN-ARGV-ENVP ( reg reg -- )
   SAE-ENVP !  SAE-ARGV !
   3 SAE-ARGV @ 0 ADDI,
   4 SAE-ENVP @ 0 ADDI, ;

: SPAWN-DARWIN-DEFAULT-ARGV-ENVP ( reg -- )
   SDEF-PATH !
   SDEF-PATH @ SP SPAWN-ARGV-OFF STR,
   14 0 MOVZ,
   14 SP SPAWN-ARGV-END-OFF STR,
   14 SP SPAWN-ENVP-OFF STR, ;

: SPAWN-DARWIN-DEFAULT-ENVP ( -- )
   14 0 MOVZ,
   14 SP SPAWN-ARGV-OFF STR, ;

: SPAWN-DARWIN-USE-DEFAULT-ARGV-ENVP ( -- )
   3 SP SPAWN-ARGV-OFF ADDI,
   4 SP SPAWN-ENVP-OFF ADDI, ;

: SPAWN-DARWIN-ARGV-DEFAULT-ENVP ( reg -- )
   SADV-ARGV !
   3 SADV-ARGV @ 0 ADDI,
   4 SP SPAWN-ARGV-OFF ADDI, ;

: SPAWN-DARWIN-FINISH ( label label -- )
   SFIN-FAIL !  SFIN-OK !
   NR-SPAWN SYS,
   9 C-CS CSET,  9 SFIN-OK LABEL@ CBZ,
      9 0 MOVZ,  9 9 0 SUB,  SFIN-FAIL LABEL@ B,
   SFIN-OK LABEL@ LBL,
   9 SP SPAWN-PID-OFF LDRW,
   SFIN-FAIL LABEL@ LBL,
   9 G-PUSH ;

: BSP-LABELS3 ( -- )
   LBL BSP-OK !  LBL BSP-DN ! ;

: BSP-LABELS2 ( -- )
   LBL BSP-OK !  LBL BSP-DN ! ;

: BSPAWNIO ( -- )                  \ ( pathz stdinfd stdoutfd stderrfd -- pid|-errno )
   BSP-LABELS3
   12 G-POP  11 G-POP  10 G-POP  9 G-POP
   HB-TARGET-LINUX? IF
      SP SP 64 SUBI,
      9 SP 16 STR,
      13 0 MOVZ,  13 SP 24 STR,
      13 SP 32 STR,
      13 0 MOVN,
      14 SP 16 ADDI,  15 SP 32 ADDI,
      9 >REG 14 >REG 15 >REG 13 >REG 10 >REG 11 >REG 12 >REG LINUX-SPAWN
      SP SP 64 ADDI,
      exit
   THEN
   HB-TARGET-MACOS? IF
      SPAWN-DARWIN-FRAME-ENTER
      9 >REG SPAWN-DARWIN-DEFAULT-ARGV-ENVP
      SPAWN-DARWIN-ACTIONS-RESET
      SPAWN-DARWIN-STDIO-ACTIONS
      SPAWN-DARWIN-ZERO-ADESC
      SPAWN-DARWIN-ZERO-ATTR
      SPAWN-DARWIN-FILL-ADESC
      9 >REG SPAWN-DARWIN-PID-PATH
      SPAWN-DARWIN-USE-ADESC
      SPAWN-DARWIN-USE-DEFAULT-ARGV-ENVP
      BSP-OK @ >LABEL BSP-DN @ >LABEL SPAWN-DARWIN-FINISH
      SPAWN-DARWIN-FRAME-LEAVE
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BSPAWNARGVIO ( -- )              \ ( pathz argvp stdinfd stdoutfd stderrfd -- pid|-errno )
   BSP-LABELS3
   12 G-POP  11 G-POP  10 G-POP  9 G-POP  8 G-POP
   HB-TARGET-LINUX? IF
      SP SP 16 SUBI,
      13 0 MOVZ,  13 SP 0 STR,
      13 0 MOVN,
      15 SP 0 ADDI,
      8 >REG 9 >REG 15 >REG 13 >REG 10 >REG 11 >REG 12 >REG LINUX-SPAWN
      SP SP 16 ADDI,
      exit
   THEN
   HB-TARGET-MACOS? IF
      SPAWN-DARWIN-FRAME-ENTER
      SPAWN-DARWIN-DEFAULT-ENVP
      SPAWN-DARWIN-ACTIONS-RESET
      SPAWN-DARWIN-STDIO-ACTIONS
      SPAWN-DARWIN-ZERO-ADESC
      SPAWN-DARWIN-ZERO-ATTR
      SPAWN-DARWIN-FILL-ADESC
      8 >REG SPAWN-DARWIN-PID-PATH
      SPAWN-DARWIN-USE-ADESC
      9 >REG SPAWN-DARWIN-ARGV-DEFAULT-ENVP
      BSP-OK @ >LABEL BSP-DN @ >LABEL SPAWN-DARWIN-FINISH
      SPAWN-DARWIN-FRAME-LEAVE
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BSPAWNARGVENVIO ( -- )           \ ( pathz argvp envp stdinfd stdoutfd stderrfd -- pid|-errno )
   BSP-LABELS3
   12 G-POP  11 G-POP  10 G-POP  7 G-POP  9 G-POP  8 G-POP
   HB-TARGET-LINUX? IF
      13 0 MOVN,
      8 >REG 9 >REG 7 >REG 13 >REG 10 >REG 11 >REG 12 >REG LINUX-SPAWN
      exit
   THEN
   HB-TARGET-MACOS? IF
      SPAWN-DARWIN-FRAME-ENTER
      SPAWN-DARWIN-ACTIONS-RESET
      SPAWN-DARWIN-STDIO-ACTIONS
      SPAWN-DARWIN-ZERO-ADESC
      SPAWN-DARWIN-ZERO-ATTR
      SPAWN-DARWIN-FILL-ADESC
      8 >REG SPAWN-DARWIN-PID-PATH
      SPAWN-DARWIN-USE-ADESC
      9 >REG 7 >REG SPAWN-DARWIN-ARGV-ENVP
      BSP-OK @ >LABEL BSP-DN @ >LABEL SPAWN-DARWIN-FINISH
      SPAWN-DARWIN-FRAME-LEAVE
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BSPAWNARGVENVCWDIO ( -- )        \ ( pathz argvp envp cwdz stdinfd stdoutfd stderrfd -- pid|-errno )
   BSP-LABELS2
   12 G-POP  11 G-POP  10 G-POP  6 G-POP  7 G-POP  9 G-POP  8 G-POP
   HB-TARGET-LINUX? IF
      8 >REG 9 >REG 7 >REG 6 >REG 10 >REG 11 >REG 12 >REG LINUX-SPAWN
      exit
   THEN
   HB-TARGET-MACOS? IF
      SPAWN-DARWIN-FRAME-ENTER
      SPAWN-DARWIN-ACTIONS-RESET
      6 >REG BSP-DN @ >LABEL SPAWN-CHDIR-ACTION
      SPAWN-DARWIN-STDIO-ACTIONS
      SPAWN-DARWIN-ZERO-ADESC
      SPAWN-DARWIN-ZERO-ATTR
      SPAWN-DARWIN-FILL-ADESC
      8 >REG SPAWN-DARWIN-PID-PATH
      SPAWN-DARWIN-USE-ADESC
      9 >REG 7 >REG SPAWN-DARWIN-ARGV-ENVP
      BSP-OK @ >LABEL BSP-DN @ >LABEL SPAWN-DARWIN-FINISH
      SPAWN-DARWIN-FRAME-LEAVE
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

\ spawn-fds on macOS. The frame keeps SPAWN-FRAME's descriptor, attributes and
\ pid offsets; the file-actions blob, three records per slot plus a chdir, is
\ mapped for the call, and its address and size sit where SPAWN-FRAME's own
\ blob starts, followed by the request, which the mmap's SYS, may clobber.
SPAWN-ACTIONS-OFF constant SPAWN-FDS-BLOB-OFF
SPAWN-ACTIONS-OFF 8 + constant SPAWN-FDS-BLOB-U-OFF
SPAWN-ACTIONS-OFF 16 + constant SPAWN-FDS-REQ-OFF
SPAWN-ACTIONS-OFF 32 + constant SPAWN-FDS-FRAME
$4000 constant POSIX-SPAWN-CLOEXEC-DEFAULT
63 constant SPAWN-ENAMETOOLONG

\ spawn-fds on macOS, through the header's steps. The request's address is in
\ x8; x9 becomes the child's pid or -errno.
: DARWIN-SPAWN-FDS ( -- )
   LBL {: mapped:label :}
   LBL {: nocwd:label :}
   LBL {: toolong:label :}
   LBL {: top:label :}
   LBL {: below:label :}
   LBL {: topped:label :}
   LBL {: lift:label :}
   LBL {: lskip:label :}
   LBL {: lifted:label :}
   LBL {: place:label :}
   LBL {: pskip:label :}
   LBL {: placed:label :}
   LBL {: spawned:label :}
   LBL {: unmap:label :}
   LBL {: leave:label :}
   LBL {: masked:label :}
   LBL {: unmasked:label :}
   LBL {: flagged:label :}
   SP SP SPAWN-FDS-FRAME SUBI,
   8 SP SPAWN-FDS-REQ-OFF STR,
   6 8 SPAWN-ABI:NFDS LDR,
   7 6 1 LSLI,  7 7 6 ADD,  7 7 1 ADDI,
   1 SPAWN-ACTION-SIZE MOVZ,  1 7 1 MUL,  1 1 SPAWN-FA-ACTS-OFF ADDI,
   1 SP SPAWN-FDS-BLOB-U-OFF STR,
   0 0 MOVZ,  2 SPAWN-PROT-RW MOVZ,  3 MAP-ANON-PRIVATE MOVZ,  4 0 MOVN,  5 0 MOVZ,
   NR-MMAP SYS,
   C-CC mapped BCOND,
      9 31 0 SUB,  leave B,
   mapped LBL,
   8 SP SPAWN-FDS-REQ-OFF LDR,
   0 SP SPAWN-FDS-BLOB-OFF STR,  13 0 0 ADDI,
   7 13 SPAWN-FA-CAP-OFF STRW,
   5 8 SPAWN-ABI:CWD LDR,  5 nocwd CBZ,
      5 >REG toolong SPAWN-CHDIR-ACTION
   nocwd LBL,
   12 6 0 ADDI,  11 8 SPAWN-ABI:FDS LDR,  10 6 0 ADDI,
   top LBL,
      10 topped CBZ,
      9 11 0 LDR,  9 12 CMP,  C-LT below BCOND,
      12 9 1 ADDI,
   below LBL,
      11 11 8 ADDI,  10 10 1 SUBI,
      top B,
   topped LBL,
   10 0 MOVZ,  11 8 SPAWN-ABI:FDS LDR,
   lift LBL,
      10 6 CMP,  C-GE lifted BCOND,
      9 11 0 LDR,  9 0 CMPI,  C-LT lskip BCOND,
      SPAWN-NEXT-ACTION
      15 PSFA-DUP2 MOVZ,  15 14 0 STRW,  9 14 4 STRW,
      15 12 10 ADD,  15 14 8 STRW,
      SPAWN-COUNT-ACTION
   lskip LBL,
      11 11 8 ADDI,  10 10 1 ADDI,
      lift B,
   lifted LBL,
   10 0 MOVZ,  11 8 SPAWN-ABI:FDS LDR,
   place LBL,
      10 6 CMP,  C-GE placed BCOND,
      9 11 0 LDR,  9 0 CMPI,  C-LT pskip BCOND,
      SPAWN-NEXT-ACTION
      15 PSFA-DUP2 MOVZ,  15 14 0 STRW,
      15 12 10 ADD,  15 14 4 STRW,  10 14 8 STRW,
      SPAWN-COUNT-ACTION
      SPAWN-NEXT-ACTION
      15 PSFA-CLOSE MOVZ,  15 14 0 STRW,
      15 12 10 ADD,  15 14 4 STRW,
      SPAWN-COUNT-ACTION
   pskip LBL,
      11 11 8 ADDI,  10 10 1 ADDI,
      place B,
   placed LBL,
   SPAWN-DARWIN-ZERO-ADESC
   SPAWN-DARWIN-ZERO-ATTR
   SPAWN-DARWIN-FILL-ADESC
   14 8 SPAWN-ABI:PGROUP LDR,
   14 SP SPAWN-ATTR-OFF SPAWN-ATTR-PGROUP-OFF + STRW,
   15 POSIX-SPAWN-SETPGROUP POSIX-SPAWN-CLOEXEC-DEFAULT or MOVZ,
   14 flagged CBNZ,
   14 8 SPAWN-ABI:PLACE LDR,  14 SPAWN-ABI:DETACHED CMPI,  C-NE flagged BCOND,
      15 POSIX-SPAWN-SETSID POSIX-SPAWN-CLOEXEC-DEFAULT or MOVZ,
   flagged LBL,
   15 SP SPAWN-ATTR-OFF SPAWN-ATTR-FLAGS-OFF + STRW,
   14 8 SPAWN-ABI:BLOCKED LDR,  14 unmasked CBZ,
      0 DARWIN-SIG-BLOCK MOVZ,  1 0 MOVZ,
      2 SP SPAWN-ATTR-OFF SPAWN-ATTR-SIGMASK-OFF + ADDI,
      NR-RT-SIGPROCMASK SYS,
      C-CC masked BCOND,
         9 31 0 SUB,  unmap B,
      masked LBL,
      8 SP SPAWN-FDS-REQ-OFF LDR,
      14 8 SPAWN-ABI:BLOCKED LDR,
      15 SP SPAWN-ATTR-OFF SPAWN-ATTR-SIGMASK-OFF + LDRW,
      15 15 14 ORR,
      15 SP SPAWN-ATTR-OFF SPAWN-ATTR-SIGMASK-OFF + STRW,
      14 SP SPAWN-ATTR-OFF SPAWN-ATTR-FLAGS-OFF + LDRW,
      15 POSIX-SPAWN-SETSIGMASK MOVZ,  14 14 15 ORR,
      14 SP SPAWN-ATTR-OFF SPAWN-ATTR-FLAGS-OFF + STRW,
   unmasked LBL,
   0 SP SPAWN-PID-OFF ADDI,  1 8 SPAWN-ABI:PATH LDR,  2 SP SPAWN-ADESC-OFF ADDI,
   3 8 SPAWN-ABI:ARGV LDR,  4 8 SPAWN-ABI:ENVP LDR,
   NR-SPAWN SYS,
   C-CC spawned BCOND,
      9 31 0 SUB,  unmap B,
   spawned LBL,
   9 SP SPAWN-PID-OFF LDRW,  unmap B,
   toolong LBL,
   9 SPAWN-ENAMETOOLONG 1- MOVN,
   unmap LBL,
   0 SP SPAWN-FDS-BLOB-OFF LDR,  1 SP SPAWN-FDS-BLOB-U-OFF LDR,  NR-MUNMAP SYS,
   leave LBL,
   SP SP SPAWN-FDS-FRAME ADDI, ;

\ spawn-fds ( request -- pid|-errno ). A negative NFDS is -EINVAL.
: BSPAWNFDS ( -- )
   LBL {: valid:label :}
   LBL {: push:label :}
   HB-TARGET-LINUX? HB-TARGET-MACOS? or 0= IF ENGINE-EMIT:TARGET-UNKNOWN THEN
   10 G-POP
   11 0 MOVN,  11 10 SPAWN-ABI:REPORT STR,
   11 10 SPAWN-ABI:NFDS LDR,  11 0 CMPI,  C-GE valid BCOND,
      9 SPAWN-EINVAL 1- MOVN,  push B,
   valid LBL,
   HB-TARGET-LINUX? IF LINUX-SPAWN-FDS THEN
   HB-TARGET-MACOS? IF 8 10 0 ADDI,  DARWIN-SPAWN-FDS THEN
   push LBL,
   9 G-PUSH ;

: BCPFETCH ( -- ) 9 CP 0 ADDI,  A G-PUSH ;     \ ( -- addr ) live CP (snapshot writer)
: BNDICTFETCH ( -- ) 9 NDICT 0 ADDI,  A G-PUSH ;  \ ( -- n ) live dict count
: BDBASEFETCH ( -- ) 9 DBASE 0 ADDI,  A G-PUSH ;  \ ( -- addr ) region base
: BDATAFETCH ( -- ) 9 XREG-RBASE 0 ADDI,  A G-PUSH ;   \ ( -- addr ) live DATA base
: BNULLPTR ( -- ) 31 G-PUSH ;   \ ( -- 0 ) the null: register 31 as a store source is xzr
: BCHECKFETCH ( -- ) 9 XREG-RBASE HOOK-CELL LDR,  A G-PUSH ;  \ ( -- xt ) live checker hook — getter for set-check ([x20/XREG-RBASE + HOOK-CELL])

private
\ x3 = the lr, copied before FAULT-OPEN,'s calls replace x30.
: GUARD-RECORD, ( str str str str -- )
   {: c:str p:str r:str h:str :}
   3 30 0 A64ICODE:ADDI,
   c  p r FAULT-RECORD:GUARD-MSG$  CRASH:FAULT-OPEN,
   4 DBASE 0 A64ICODE:ADDI,  6 NDICT 0 A64ICODE:ADDI,  CRASH:FAULT-IN,
   h EXIT-STATUS:TASK-COMPILE CRASH:FAULT-STOP, ;

public
\ The main thread is the compiler: only the thread whose DATA is the main
\ region, TASK-TCB-CELL 0, defines, allots, evaluates or changes package scope.
\ A task and a callback thread hold a TCB there, and B-TASK-GUARD exits on
\ one. It takes the code and the primitive's name and prints a record naming
\ the primitive, its note `in` the word whose code holds the lr, so it runs
\ before the body's first BL. Clobbers x9.
: B-TASK-GUARD ( str str -- )
   {: c:str p:str :}
   A64ICODE:LBL {: ok:label :}
   9 XREG-RBASE TASK-TCB-CELL A64ICODE:LDR,  9 ok A64ICODE:CBZ,
      c p  FAULT-RECORD:TASK-GUARD$  FAULT-RECORD:TASK-GUARD-HELP$
      GUARD-RECORD,
   ok LBL, ;
;package

\ An open checker overlay restores NDICT, CP and WIDN at its close or rollback,
\ so every writer but its own runs GUARD, first and is rejected. Clobbers x9.
package OVERLAY-EMIT
public
variable LDIE
: GUARD, ( -- )
   LBL {: ok:label :}
   9 REPLAY-SCOPE:LATCH LIT64,  9 XREG-RBASE 9 ADD,  9 9 0 LDR,  9 ok CBZ,
      LDIE LABEL@ B,
   ok LBL, ;
;package

package ENGINE-EMIT
\ cp! and ndict! lower CP and NDICT. A caller lowers only with no task live and
\ retires instead while one is, except a token's CP rewind in a pending body.
: BCPSET ( -- )
   A G-POP
   EM-DEF-OCC:LRECLAIM LABEL@ BL,  CP A 0 ADDI, ;   \ ( addr -- ) set CP
\ ndict! calls this after lowering NDICT: a LASTC-CELL record (does>'s target) at or
\ above the count is cleared, so does> rejects by name. Clobbers both scratch registers.
private
: LASTC-TRIM, ( n n -- ) {: t:n u:n :}
   LBL {: live:label :}
   t DREC MOVZ,  t NDICT t MUL,  t DBASE t ADD,        \ the first record past the count
   u XREG-RBASE LASTC-CELL LDR,  u t CMP,  C-CC live BCOND,
   u 0 MOVZ,  u XREG-RBASE LASTC-CELL STR,
   live LBL, ;

: BNDSET ( -- )                                     \ ( n -- ) set NDICT — forget dict entries past a mark
   A G-POP
   SP SP 16 SUBI,  30 SP 0 STR,
   EM-DEF-OCC:LCOUNT LABEL@ BL,
   A B LASTC-TRIM,
   30 SP 0 LDR,  SP SP 16 ADDI, ;

\ Append the completed native pending record at the caller's expected index.
\ NPUB proves the emission and record shape; this sink owns the live count and
\ index and checks pending ownership before changing either. DOES> publishes
\ its parent, then its one prepared companion, which CLAUSE-CELL admits; no
\ other record is eligible.
: BNDAPPEND ( -- )                                  \ ( expected-index -- )
   s" E-TASK-COMPILE" s" ndict-append" B-TASK-GUARD  A G-POP
   LBL LBL LBL {: owner:label bad:label done:label :}
   A NDICT CMP,  C-NE bad BCOND,
   14 DICT-CAP LIT64,  A 14 CMP,  C-CS bad BCOND,
   14 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL LDR,  14 bad CBZ,
   C DREC MOVZ,  B A C MUL,  B DBASE B ADD,
   14 XREG-RBASE PEND-CELL LDR,  14 bad CBZ,
   14 B CMP,  C-EQ owner BCOND,
   14 14 DREC ADDI,  14 B CMP,  C-NE bad BCOND,
   14 XREG-RBASE CLAUSE-CELL LDR,  14 bad CBZ,
   owner LBL,
   EM-DEF-OCC:LAPPEND LABEL@ BL,
   LHIDXADD LABEL@ BL,
   done B,
   bad LBL,  CALLER-LR,
   s" E-SEAL-VIOLATION habu: ndict-append index not NDICT and the pending native record, or at or past DICT-CAP:"
   EXIT-STATUS:SEAL-VIOLATION A DIE-LINE-VALUE,
   done LBL, ;

: BEPOCHSECONDS ( -- )
   LBL TIME-OK !
   0 XREG-RBASE GTOD-SCRATCH ADDI,  1 0 MOVZ,  2 0 MOVZ,  NR-GETTIMEOFDAY SYS,
   9 C-CS CSET,  9 9 0 ORR,  9 0 CMPI,  C-EQ TIME-OK LABEL@ BCOND,  BRK,
   TIME-OK LABEL@ LBL,
   9 XREG-RBASE GTOD-SCRATCH LDR,  9 G-PUSH ;

\ Darwin has no clock_gettime system call, so it reads gettimeofday's
\ microseconds. Either sub-second field fits its low 32 bits.
: BEPOCHNS ( -- )
   LBL TIME-OK !
   HB-TARGET-LINUX? IF
      0 CLOCK-REALTIME MOVZ,  1 XREG-RBASE GTOD-SCRATCH ADDI,  NR-CLOCK-GETTIME SYS,
   ELSE
      HB-TARGET-MACOS? IF
         0 XREG-RBASE GTOD-SCRATCH ADDI,  1 0 MOVZ,  2 0 MOVZ,  NR-GETTIMEOFDAY SYS,
      ELSE ENGINE-EMIT:TARGET-UNKNOWN THEN
   THEN
   9 C-CS CSET,  9 9 0 ORR,  9 0 CMPI,  C-EQ TIME-OK LABEL@ BCOND,  BRK,
   TIME-OK LABEL@ LBL,
   9 XREG-RBASE GTOD-SCRATCH LDR,  10 XREG-RBASE GTOD-SCRATCH 8 + LDRW,
   11 $3B9ACA00 LIT64,  9 9 11 MUL,
   HB-TARGET-MACOS? IF  11 1000 LIT64,  10 10 11 MUL,  THEN
   9 9 10 ADD,  9 G-PUSH ;

\ Monotonic nanoseconds on the clock the OS's timers expire on; quotient and
\ remainder keep the ticks * 10^9 multiply from overflowing.
: BMONONS ( -- )
   LBL TIME-OK !
   9 OS-TIMER-NOW  10 OS-TIMER-HZ
   10 TIME-OK LABEL@ CBNZ,  BRK,  TIME-OK LABEL@ LBL,
   11 9 10 UDIV,                            \ q = ticks / freq
   12 11 10 MUL,  9 9 12 SUB,               \ r = ticks % freq
   13 $3B9ACA00 LIT64,                      \ 1_000_000_000 ns/s
   11 11 13 MUL,
   9 9 13 MUL,  9 9 10 UDIV,
   9 11 9 ADD,  9 G-PUSH ;
;package

\ The source checker's operations and its record mark.
package DECL-OWNER
public

\ x11 = the operation at off in the source owner's record, or 0 with no record.
: FIND ( n -- ) {: off:n :}
   LBL {: done:label :}
   11 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  11 done CBZ,
   11 11 off LDR,
   done LBL, ;

\ x11 = the operation at off in the target owner's record; no record, or a 0
\ operation, branches to absent. The active native compiler retains its
\ checker even while a build replaces the source dictionary: a distinct target
\ checker owns this second record during source replacement.
: TARGET ( n label -- ) {: off:n absent:label :}
   11 XREG-RBASE NCOMP-DISPATCH:TARGET-DECL-CELL LDR,  11 absent CBZ,
   11 11 off LDR,  11 absent CBZ, ;
;package

package ENGINE-EMIT
public

private
\ B-EVAL and the bodies after it jump, their arguments on the data stack,
\ through their PROVIDED-XT cell.
: B-EVAL ( -- )
   s" E-TASK-COMPILE" s" evaluate" B-TASK-GUARD
   9 XREG-RBASE PROVIDED-XT:EVALUATE-CELL LDR,  9 BR, ;

: B-EVAL-RANGE ( -- )
   s" E-TASK-COMPILE" s" evaluate-range" B-TASK-GUARD
   9 XREG-RBASE PROVIDED-XT:EVALUATE-RANGE-CELL LDR,  9 BR, ;

: B-LITERAL ( -- )
   s" E-TASK-COMPILE" s" literal" B-TASK-GUARD
   9 XREG-RBASE PROVIDED-XT:LITERAL-CELL LDR,  9 BR, ;

: B-COMPILE ( -- )
   s" E-TASK-COMPILE" s" compile," B-TASK-GUARD
   9 XREG-RBASE PROVIDED-XT:COMPILE-CELL LDR,  9 BR, ;

: B-END ( -- )
   s" E-TASK-COMPILE" s" ;" B-TASK-GUARD
   9 XREG-RBASE PROVIDED-XT:END-CELL LDR,  9 BR, ;

: B-POLICY-ADMIT ( -- )
   9 XREG-RBASE PROVIDED-XT:POLICY-ADMIT-CELL LDR,  9 BR, ;

: B-POLICY-SEAL ( -- )
   9 XREG-RBASE PROVIDED-XT:POLICY-SEAL-CELL LDR,  9 BR, ;

: BCREATE ( -- )
   s" E-TASK-COMPILE" s" create" B-TASK-GUARD
   15 0 MOVZ,  16 20 CREATEP-CELL LDR,  16 BLR, ;   \ ( "name" -- ) runtime CREATE via the
                                     \ startup-stored cell: subsets emit prims w/o labels;
                                     \ LCREATE publishes the word's `-- ^a` in both modes

: BEMIT ( -- )
   A G-POP  13 9 0 ADDI,  G-EMITC ;

public
: BCR ( -- )
   13 10 MOVZ,  G-EMITC ;

private
: BSPACE ( -- )
   13 32 MOVZ,  G-EMITC ;

: B.S ( -- )
   LBL PS-LOOP !
   LBL PS-DONE !
   9 XREG-RBASE S0-CELL LDR,  9 XREG-RBASE SSCR-CELL STR,
   PS-LOOP LABEL@ LBL,
      9 XREG-RBASE SSCR-CELL LDR,  9 XDS CMP,  C-CS PS-DONE LABEL@ BCOND,
      9 9 0 LDR,  G-PRINT9
      9 XREG-RBASE SSCR-CELL LDR,  9 9 8 ADDI,  9 XREG-RBASE SSCR-CELL STR,
      PS-LOOP LABEL@ B,
   PS-DONE LABEL@ LBL, ;

: BDEPTH ( -- )
   A XREG-RBASE S0-CELL LDR,
   A XDS A SUB,
   A A 3 LSRI,
   A G-PUSH ;

: (CMP) ( n -- )
   CMP-COND !
   B G-POP  A G-POP  A B CMP,  A CMP-COND @ CSET,  A SP A SUB,  A G-PUSH ;

: B= ( -- )
   C-EQ (CMP) ;

: B<> ( -- )
   C-NE (CMP) ;

: B< ( -- )
   C-LT (CMP) ;

: B> ( -- )
   C-GT (CMP) ;

: B<= ( -- )
   C-LE (CMP) ;

: B>= ( -- )
   C-GE (CMP) ;

: B0= ( -- )
   A G-POP  A 0 CMPI,  A C-EQ CSET,  A SP A SUB,  A G-PUSH ;

: B0< ( -- )
   A G-POP  A 0 CMPI,  A C-LT CSET,  A SP A SUB,  A G-PUSH ;

: B0<> ( -- )
   A G-POP  A 0 CMPI,  A C-NE CSET,  A SP A SUB,  A G-PUSH ;

: B1+ ( -- )
   A G-POP  A A 1 ADDI,  A G-PUSH ;

: B1- ( -- )
   A G-POP  A A 1 SUBI,  A G-PUSH ;

: BAND ( -- )
   B G-POP A G-POP  A A B AND, A G-PUSH ;

: BOR ( -- )
   B G-POP A G-POP  A A B ORR, A G-PUSH ;

: BXOR ( -- )
   B G-POP A G-POP  A A B EOR, A G-PUSH ;

: BINV ( -- )
   A G-POP  B 0 MOVN,  A A B EOR,  A G-PUSH ;

: BNEG ( -- )
   A G-POP  A SP A SUB,  A G-PUSH ;

: BCLZ ( -- )
   A G-POP  A A CLZ,  A G-PUSH ;

\ The lowest set bit reversed is the highest.
: BCTZ ( -- )
   A G-POP  A A RBIT,  A A CLZ,  A G-PUSH ;

: BLSH ( -- )
   B G-POP A G-POP  A A B LSLV, A G-PUSH ;

: BRSH ( -- )
   B G-POP A G-POP  A A B LSRV, A G-PUSH ;

\ arm64 SDIV by zero answers 0.
\
\ MIN-N -1 / is MIN-N, SDIV's modular answer, like the wrap of `+`, `-` and
\ `*`; a guard for it would cost every division a compare no caller in this
\ tree can fail.
: BDIV ( -- )
   B G-POP A G-POP  A A B SDIV, A G-PUSH ;

: BMOD ( -- )
   B G-POP A G-POP  C A B SDIV,  C C B MUL,  A A C SUB,  A G-PUSH ;

: BDIVMOD ( -- )
   B G-POP A G-POP  C A B SDIV,  DREG C B MUL,  A A DREG SUB,  A G-PUSH C G-PUSH ;

: BABS ( -- )
   LBL PRIM-DONE !
   A G-POP  A 0 CMPI,  C-GE PRIM-DONE LABEL@ BCOND,  A SP A SUB,  PRIM-DONE LABEL@ LBL,  A G-PUSH ;

: BMIN ( -- )
   LBL PRIM-DONE !
   B G-POP A G-POP  A B CMP,  C-LE PRIM-DONE LABEL@ BCOND,  A B 0 ADDI,  PRIM-DONE LABEL@ LBL,  A G-PUSH ;

: BMAX ( -- )
   LBL PRIM-DONE !
   B G-POP A G-POP  A B CMP,  C-GE PRIM-DONE LABEL@ BCOND,  A B 0 ADDI,  PRIM-DONE LABEL@ LBL,  A G-PUSH ;

: BNIP ( -- )
   A G-POP  XDS XDS 8 SUBI,  A G-PUSH ;

: BOVER ( -- )
   B G-POP A G-POP  A G-PUSH B G-PUSH A G-PUSH ;

: BTUCK ( -- )
   B G-POP A G-POP  B G-PUSH A G-PUSH B G-PUSH ;

: BROT ( -- )
   C G-POP B G-POP A G-POP  B G-PUSH C G-PUSH A G-PUSH ;

: BMROT ( -- )
   C G-POP B G-POP A G-POP  C G-PUSH A G-PUSH B G-PUSH ;

: B2DUP ( -- )
   B G-POP A G-POP  A G-PUSH B G-PUSH A G-PUSH B G-PUSH ;

: B2DROP ( -- )
   XDS XDS 16 SUBI, ;

: B2SWAP ( -- )
   EREG G-POP DREG G-POP C G-POP A G-POP  DREG G-PUSH EREG G-PUSH A G-PUSH C G-PUSH ;

: B2OVER ( -- )
   EREG G-POP DREG G-POP C G-POP A G-POP  A G-PUSH C G-PUSH DREG G-PUSH EREG G-PUSH A G-PUSH C G-PUSH ;

: BFETCH ( -- )
   A G-POP  A A 0 LDR,  A G-PUSH ;

public
: BSTORE ( -- )
   B G-POP A G-POP  A B 0 STR, ;

private
: BPTRFIELD ( -- )
   B G-POP  A G-POP  B B 3 LSLI,  A A B ADD,  A G-PUSH ;

: BPLUSSTORE ( -- )
   B G-POP A G-POP  C B 0 LDR,  C C A ADD,  C B 0 STR, ;

: BCFETCH ( -- )
   A G-POP  A A 0 LDRB, A G-PUSH ;

: BCSTORE ( -- )
   B G-POP A G-POP  A B 0 STRB, ;

: BHFETCH ( -- )
   A G-POP  A A 0 LDRH, A G-PUSH ;

: BHSTORE ( -- )
   B G-POP A G-POP  A B 0 STRH, ;

: BWFETCH ( -- )
   A G-POP  A A 0 LDRW, A G-PUSH ;

: BWSTORE ( -- )
   B G-POP A G-POP  A B 0 STRW, ;

\ Atomic primitives (ARMv8.1 LSE). A=x9 B=x10 C=x11.
: BATFETCH ( -- )   \ atomic@ ( ^a -- a ) : LDAR x9,[x9]
   A G-POP  A A LDAR,  A G-PUSH ;
: BATSTORE ( -- )   \ atomic! ( a ^a -- ) : STLR x9,[x10]
   B G-POP A G-POP  A B STLR, ;
: BATFETCH32 ( -- )   \ atomic-u32@ ( ^u8 -- n ) : LDAR w9,[x9], zero-extended
   A G-POP  A A LDARW,  A G-PUSH ;
: BATSTORE32 ( -- )   \ atomic-u32! ( n ^u8 -- ) : STLR w9,[x10]
   B G-POP A G-POP  A B STLRW, ;
: BATADD ( -- )     \ atomic-add ( delta addr -- old ) : LDADDAL x9,x9,[x10]
   B G-POP A G-POP  A A B LDADDAL,  A G-PUSH ;
: BATCAS ( -- )     \ atomic-cas ( expected new addr -- actual ) : CASAL x9,x10,[x11]
   C G-POP B G-POP A G-POP
   A B C CASAL,  A G-PUSH ;
: BFENCE ( -- )     \ fence ( -- ) : DMB ISH
   DMB-ISH, ;

: BCELLS ( -- )
   A G-POP  A A 3 LSLI, A G-PUSH ;

: BCELLPLUS ( -- )
   A G-POP  A A 8 ADDI, A G-PUSH ;

: BCHARS ( -- ) ;

\ Memory views, PTR>N, >str and str> change only the checked type; the machine
\ cells are unchanged.
: BADDRESSVIEW ( -- ) ;

: BCHARPLUS ( -- )
   A G-POP  A A 1 ADDI, A G-PUSH ;

: BCOUNT ( -- )
   A G-POP  B A 0 LDRB,  A A 1 ADDI,  A G-PUSH  B G-PUSH ;

\ The return stack is a guarded mapping. The depth is stored before x14 is
\ reloaded with the base, so two scratch registers suffice. A push past
\ RETURN-CELLS faults on the mapping's guard page; there is no capacity compare.
: RSTK-PUSH ( n -- )
   RSTK-REG !
   14 XREG-RBASE RSP-CELL LDR,
   15 14 3 LSLI,
   14 14 1 ADDI,  14 XREG-RBASE RSP-CELL STR,
   14 XREG-RBASE STACK-ABI:RETURN-BASE-CELL LDR,  15 14 15 ADD,
   RSTK-REG @ 15 0 STR, ;

: RSTK-POP ( n -- )
   RSTK-REG !
   14 XREG-RBASE RSP-CELL LDR,
   14 14 1 SUBI,
   15 14 3 LSLI,
   14 XREG-RBASE RSP-CELL STR,
   14 XREG-RBASE STACK-ABI:RETURN-BASE-CELL LDR,  15 14 15 ADD,
   RSTK-REG @ 15 0 LDR, ;

: B2TOR ( -- )
   B G-POP A G-POP  A RSTK-PUSH  B RSTK-PUSH ;

: B2RFROM ( -- )
   B RSTK-POP  A RSTK-POP  A G-PUSH  B G-PUSH ;

: B2RFETCH ( -- )
   B RSTK-POP  A RSTK-POP  A RSTK-PUSH  B RSTK-PUSH  A G-PUSH  B G-PUSH ;

: BHERE ( -- )
   7 XREG-RBASE 0 LDR,  7 G-PUSH ;

public
\ Bound the DP heap before any allot , c, or definer stores a new DP: outside
\ it, LDPBAD throws E-DATA-SPACE.
: DP-CHECK ( n -- )
   DP-REG !
   LBL DP-LOW !
   LBL DP-HIGH !
   5 XREG-RBASE BOOT:DP-FLOOR-CELL LDR,
   DP-REG @ 5 CMP,  C-GE DP-LOW LABEL@ BCOND,
      LDPBAD LABEL@ B,
   DP-LOW LABEL@ LBL,
   5 XREG-RBASE BOOT:DP-CEILING-CELL LDR,
   DP-REG @ 5 CMP,  C-LE DP-HIGH LABEL@ BCOND,
      LDPBAD LABEL@ B,
   DP-HIGH LABEL@ LBL, ;

private
\ Before DP becomes register new: ends the `,` run and raises the release
\ high-water to the DP when that is above new. Clobbers both scratch registers.
: DP-LOWER, ( n n n -- )
   {: new:n t:n u:n :}
   LBL {: done:label :}
   31 XREG-RBASE COMMA-RUN-CELL STR,
   t XREG-RBASE DP-CELL LDR,  t new CMP,  C-LS done BCOND,
   t t XREG-RBASE SUB,
   u XREG-RBASE DPHW-CELL LDR,  t u CMP,  C-LS done BCOND,
   t XREG-RBASE DPHW-CELL STR,
   done LBL, ;

: BALIGN ( -- )
   s" E-TASK-COMPILE" s" align" B-TASK-GUARD
   7 XREG-RBASE 0 LDR,  7 7 7 ADDI,  7 7 3 LSRI,  7 7 3 LSLI,  7 DP-CHECK  7 XREG-RBASE 0 STR, ;

\ `,` keeps the latest run of its cells that starts at a created body: a cell
\ written at the body start starts a run, even where the last run ended; one
\ written at the run's end extends it.
: BCOMMA ( -- )
   LBL LBL LBL {: more:label grow:label done:label :}
   s" E-TASK-COMPILE" s" ," B-TASK-GUARD
   A G-POP  7 XREG-RBASE 0 LDR,  C 7 8 ADDI,  C DP-CHECK  A 7 0 STR,  C XREG-RBASE 0 STR,
   A XREG-RBASE COMMA-BASE-CELL LDR,  A 7 CMP,  C-NE more BCOND,
   7 XREG-RBASE COMMA-RUN-CELL STR,  grow B,
   more LBL,  A XREG-RBASE COMMA-END-CELL LDR,  A 7 CMP,  C-NE done BCOND,
   grow LBL,  C XREG-RBASE COMMA-END-CELL STR,
   done LBL, ;

: BCCOMMA ( -- )
   s" E-TASK-COMPILE" s" c," B-TASK-GUARD
   A G-POP  7 XREG-RBASE 0 LDR,  C 7 1 ADDI,  C DP-CHECK  A 7 0 STRB, C XREG-RBASE 0 STR, ;

public
: BTYPE ( -- )
   2 G-POP  1 G-POP  G-OUT ;

private
10 constant DIE-NL

\ An empty span writes nothing, so a site whose report already ends in a
\ newline passes `s" "`. Leaves the rc in x0 and x7.
: DIE-TEXT, ( -- )
   LBL {: quiet:label :}
   7 G-POP  2 G-POP  1 G-POP
   2 quiet CBZ,
      0 2 MOVZ,  NR-WRITE SYS,
      SP SP $10 SUBI,  A DIE-NL MOVZ,  A SP 0 STRB,
      0 2 MOVZ,  1 SP 0 ADDI,  2 1 MOVZ,  NR-WRITE SYS,
      SP SP $10 ADDI,
   quiet LBL,
   0 7 0 ADDI, ;

\ exit_group with the rc in x0 and x7. An rc outside [0,255] maps to
\ EXIT-STATUS:UNCAUGHT: the kernel masks rc & 0xFF, and a negative throw code
\ reused as rc could exit 0.
: DIE-EXIT, ( -- )
   LBL {: lfixed:label :}
   7 0 CMPI,    C-LT lfixed BCOND,
   7 255 CMPI,  C-GT lfixed BCOND,
   OS-EXIT,
   lfixed LBL,  0 EXIT-STATUS:UNCAUGHT MOVZ,  OS-EXIT, ;

: BDIE ( -- )
   DIE-TEXT,
   \ The trampoline preserves x0; x7 is re-derived because the hook is compiled
   \ code owning every caller-saved register. BDIE never returns: no close.
   RECORD-OPEN,  LEXITHOOK LABEL@ BL,  7 0 0 ADDI,
   DIE-EXIT, ;

\ die-closed ends the process at once: no exit action runs, and no other
\ thread's exit holds it.
: BDIECLOSED ( -- )
   DIE-TEXT,  DIE-EXIT, ;

: SYS-PUSH ( -- )
   LBL SYS-OK !
   LBL SYS-DONE !
   9 C-CS CSET,  9 SYS-OK LABEL@ CBZ,
      0 0 MOVN,  SYS-DONE LABEL@ B,
   SYS-OK LABEL@ LBL,
   SYS-DONE LABEL@ LBL,
   0 G-PUSH ;

\ x10 = the errno of the failed syscall that left x0: Linux leaves -errno there,
\ Darwin the positive errno.
: SYS-ERRNO, ( -- )
   HB-TARGET-LINUX? IF 10 31 0 SUB, ELSE
      HB-TARGET-MACOS? IF 10 0 0 ADDI, ELSE ENGINE-EMIT:TARGET-UNKNOWN THEN
   THEN ;

\ x9 holds the carry sampled immediately after a filesystem syscall.
: FS-SYS-PUSH-FLAG ( -- )
   LBL LBL {: ok:label done:label :}
   9 ok CBZ,
      SYS-ERRNO,
      10 XREG-RBASE FS-ABI:ERRNO-OFF STR,
      0 0 MOVN, done B,
   ok LBL,
   10 0 MOVZ,  10 XREG-RBASE FS-ABI:ERRNO-OFF STR,
   done LBL,
   0 G-PUSH ;

: FS-SYS-PUSH ( -- )
   9 C-CS CSET,  FS-SYS-PUSH-FLAG ;

9 constant MACOS-EBADF
22 constant MACOS-EINVAL
32 constant MACOS-CLOSE-FRAME   \ fd, last, rc; SP stays 16-byte aligned

\ macOS has no close_range: x0..x1 are closed one by one below the descriptor
\ table's size; EBADF closed nothing open, any other failure answers -1 and
\ leaves its errno as FS-SYS-PUSH does.
: MACOS-CLOSE-RANGE ( -- )
   LBL {: top:label :}  LBL {: skip:label :}
   LBL {: fail:label :}  LBL {: done:label :}
   SP SP MACOS-CLOSE-FRAME SUBI,
   0 SP 0 STR,  1 SP 8 STR,  9 0 MOVZ,  9 SP 16 STR,
   9 XREG-RBASE FS-ABI:ERRNO-OFF STR,
   0 1 CMP,  C-HI fail BCOND,
   NR-GETDTABLESIZE SYS,
   10 SP 0 LDR,  10 0 CMP,  C-CS done BCOND,
   0 0 1 SUBI,  10 SP 8 LDR,  10 0 CMP,  10 10 0 C-LS CSEL,
   10 SP 8 STR,
   top LBL,
      0 SP 0 LDR,  10 SP 8 LDR,  0 10 CMP,  C-HI done BCOND,
      NR-CLOSE SYS,  C-CC skip BCOND,
      0 MACOS-EBADF CMPI,  C-EQ skip BCOND,
      SYS-ERRNO,  10 XREG-RBASE FS-ABI:ERRNO-OFF STR,
      9 0 MOVN,  9 SP 16 STR,
   skip LBL,
      9 SP 0 LDR,  9 9 1 ADDI,  9 SP 0 STR,
      top B,
   fail LBL,
      9 MACOS-EINVAL MOVZ,  9 XREG-RBASE FS-ABI:ERRNO-OFF STR,
      9 0 MOVN,  9 SP 16 STR,
   done LBL,
   0 SP 16 LDR,
   SP SP MACOS-CLOSE-FRAME ADDI,
   0 G-PUSH ;

\ close_range takes 32-bit numbers, so a number above the largest becomes ~0U.
: BCLOSE-RANGE ( -- )
   1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      16 $FFFFFFFF LIT64,  1 16 CMP,  1 1 16 C-LS CSEL,
      0 16 CMP,  0 0 16 C-LS CSEL,
      2 0 MOVZ,  NR-CLOSE-RANGE SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF
      MACOS-CLOSE-RANGE
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BOPEN ( -- )
   2 G-POP  1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      3 2 0 ADDI,
      OS-OPEN-FLAGS
      1 0 0 ADDI,
      0 99 MOVN,
      NR-OPEN SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-OPEN SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BWRITE ( -- )
   2 G-POP  1 G-POP  0 G-POP  NR-WRITE SYS,  FS-SYS-PUSH ;

: BREAD ( -- )
   2 G-POP  1 G-POP  0 G-POP  NR-READ SYS,  FS-SYS-PUSH ;

: BIOCTL ( -- )
   2 G-POP  1 G-POP  0 G-POP  NR-IOCTL SYS,  FS-SYS-PUSH ;

\ Darwin maps a length of 0 and then fails to unmap it; a length not above zero
\ answers -1 before the call, as Linux's EINVAL does.
: BMMAP ( -- )                     \ ( addr len prot flags fd off -- addr|-1 )
   5 G-POP  4 G-POP  3 G-POP  2 G-POP  1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF OS-MMAP-FLAGS  NR-MMAP SYS,  SYS-PUSH  exit THEN
   LBL LBL {: failed:label done:label :}
   HB-TARGET-MACOS? IF
      1 0 CMPI,  C-LE failed BCOND,
      NR-MMAP SYS,  C-CS failed BCOND,  done B,
      failed LBL,  0 0 MOVN,
      done LBL,  0 G-PUSH  exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

\ Fresh anonymous storage has no prior element type. The caller chooses the
\ pointee type; the OS boundary returns a null pointer and -1 on failure.
\ Darwin accepts a zero-length mmap; an empty extent owns no storage here.
: BMAPANON ( -- )                      \ ( bytes -- ^a ior )
   LBL {: failed:label :}
   LBL {: done:label :}
   1 G-POP
   1 0 CMPI,  C-LE failed BCOND,
   0 0 MOVZ,  2 3 MOVZ,  3 MAP-ANON-PRIVATE LIT64,
   4 0 MOVN,  5 0 MOVZ,
   NR-MMAP SYS,  C-CS failed BCOND,
   1 0 MOVZ,  done B,
   failed LBL,  0 0 MOVZ,  1 0 MOVN,
   done LBL,  0 G-PUSH  1 G-PUSH ;

: BMADVISE ( -- )                  \ ( addr len advice -- 0|-1 )
   2 G-POP  1 G-POP  0 G-POP  MADVISE-SYS,  SYS-PUSH ;

: BMUNMAP ( -- )                   \ ( addr len -- 0|-1 )
   1 G-POP  0 G-POP  SPAN-RELEASE,
   HB-TARGET-LINUX? IF 0 G-PUSH ELSE SYS-PUSH THEN ;

\ Bit 0 of each byte of x12, gathered into its low byte, byte k's at bit k:
\ the product puts byte k's bit at bit 56+k, and no other term reaches them.
: RESIDENT-BITS, ( -- )
   12 12 $0101010101010101 ANDI,  12 12 11 MUL,  12 12 56 LSRI, ;

\ mincore is Linux arm64's syscall 232 and Darwin's 78 (xnu
\ bsd/kern/syscalls.master); each sets bit 0 of a resident page's byte.
: BMINCORE ( -- )                  \ ( addr len -- bits|-1 )
   LBL {: failed:label :}
   LBL {: done:label :}
   1 G-POP  0 G-POP
   SP SP 64 SUBI,
   31 31 SP 0 STP,  31 31 SP 16 STP,  31 31 SP 32 STP,  31 31 SP 48 STP,
   2 SP 0 ADDI,
   HB-TARGET-LINUX? IF 232 ELSE 78 THEN SYS,
   C-CS failed BCOND,
   9 0 MOVZ,  11 $0102040810204080 LIT64,
   8 0 ?do
      12 SP i 8 * LDR,  RESIDENT-BITS,
      i 0<> if 12 12 i 8 * LSLI, then
      9 9 12 ORR,
   loop
   0 9 0 ADDI,  done B,
   failed LBL,  0 0 MOVN,
   done LBL,  SP SP 64 ADDI,  0 G-PUSH ;

\ x14 = the value of type n in Linux's auxiliary vector, the pairs after envp's
\ NULL; branches to the label at AT_NULL or with no envp.
: AUX-VALUE, ( label n -- )
   {: none:label type:n :}
   LBL LBL {: env:label aux:label :}
   12 XREG-RBASE ENVP-CELL LDR,  12 none CBZ,
   env LBL,  13 12 0 LDR,  12 12 8 ADDI,  13 env CBNZ,
   aux LBL,  13 12 0 LDR,  14 12 8 LDR,  12 12 16 ADDI,
   13 none CBZ,  13 type CMPI,  C-NE aux BCOND, ;

\ x14 = the page's bytes, x12 and x13 lost: macOS maps 16 KiB pages; Linux
\ arm64 4, 16 or 64 KiB as AT_PAGESZ (6) says, asked once as each ask walks
\ envp, else 64 KiB: a page count never falls short.
: PAGE-BYTES, ( -- )
   HB-TARGET-LINUX? IF
      LBL LBL LBL {: none:label told:label known:label :}
      12 DATA-VA LIT64,  14 12 PAGE-BYTES-CELL LDR,  14 known CBNZ,
      none 6 AUX-VALUE,  told B,
      none LBL,  14 STACK-ABI:PAGE-BYTES LIT64,
      told LBL,  12 DATA-VA LIT64,  14 12 PAGE-BYTES-CELL STR,
      known LBL,
   ELSE
      14 16384 LIT64,
   THEN ;

\ x0 = Linux's refusal to resize the x1 bytes at x9 to x2: a shrink refused as
\ LINUX-MUNMAP's munmap is gives back the pages past the new size and goes to
\ done with x9's address and 0, any other refusal to failed. Clobbers x0-x2, x8,
\ x12-x14 and x16.
: LINUX-SHRINK, ( label label -- ) {: failed:label done:label :}
   failed ENOMEM-ONLY,
   2 1 CMP,  C-CS failed BCOND,
   PAGE-BYTES,
   2 2 14 ADD,  2 2 1 SUBI,  13 31 14 SUB,  2 2 13 AND,
   0 9 2 ADD,  1 1 2 SUB,  failed PAGES-DROP,
   0 9 0 ADDI,  1 0 MOVZ,  done B, ;

\ A new size not above zero, or a resize the system rejects, leaves the mapping
\ as it was and answers its address and -1.
: BMREMAP ( -- )                   \ ( addr old new -- addr' 0|addr -1 )
   LBL {: refused:label :}
   LBL {: failed:label :}
   LBL {: done:label :}
   2 G-POP  1 G-POP  0 G-POP
   9 0 0 ADDI,
   2 0 CMPI,  C-LE failed BCOND,
   refused OS-MREMAP
   1 0 MOVZ,  done B,
   refused LBL,
   HB-TARGET-LINUX? IF failed done LINUX-SHRINK, THEN
   failed LBL,  0 9 0 ADDI,  1 0 MOVN,
   done LBL,  0 G-PUSH  1 G-PUSH ;

\ x12 = the answer of a memory primitive whose body just ran, its arguments
\ in the frame HOOKED keeps at sp; a failed call branches to skip.
: MEM-ANSWER ( n label -- ) {: kind:n skip:label :}
   LBL {: hooked:label :}
   kind PROVIDED-XT:MEM-FREE =  kind PROVIDED-XT:MEM-BLOCK = or if
      12 0 MOVZ,  exit
   then
   kind PROVIDED-XT:MEM-MAP-ANON =  kind PROVIDED-XT:MEM-MREMAP = or if
      10 XDS 16 SUBI,  11 10 8 LDR,  11 skip CBNZ,  12 10 0 LDR,  exit
   then
   10 XDS 8 SUBI,  12 10 0 LDR,
   kind PROVIDED-XT:MEM-CALLOC = if 12 skip CBZ, exit then
   kind PROVIDED-XT:MEM-REALLOC = if
      12 hooked CBNZ,  11 SP 8 LDR,  11 skip CBNZ,  hooked LBL,  exit
   then
   11 0 MOVN,  12 11 CMP,  C-EQ skip BCOND, ;

\ The body is emitted twice so an empty PROVIDED-XT:MEMORY-CELL costs only its
\ test; the slow copy saves the arguments the body pops, for the cell's word.
: HOOKED ( [ -- ] n n -- ) {: body nargs:n kind:n :}
   LBL LBL {: slow:label skip:label :}
   16 PROVIDED-XT:MEMORY-CELL ABI-WORD,  16 16 0 LDR,  16 slow CBNZ,
   body execute
   RECORD-CLOSE,  RET,
   slow LBL,
   SP SP 64 SUBI,  16 SP 48 STR,                    \ [0..40] the arguments, [48] the word
   10 XDS nargs cells SUBI,
   nargs 0 ?do  9 10 i cells LDR,  9 SP i cells STR,  loop
   body execute
   kind skip MEM-ANSWER
   9 kind MOVZ,  9 G-PUSH
   6 0 ?do
      i nargs < if 9 SP i cells LDR, else 9 0 MOVZ, then  9 G-PUSH
   loop
   12 G-PUSH
   9 ENGINE-GPR:A64-FRAME 8 LDR,  9 G-PUSH         \ the return address
   9 ENGINE-GPR:A64-FRAME 0 LDR,  9 G-PUSH         \ the calling word's record
   16 SP 48 LDR,  16 BLR,
   skip LBL,
   SP SP 64 ADDI, ;

\ ( entry query -- n ): the value's offset when the entry starts with the
\ query's bytes and `=` follows them, else -1. An empty query matches no
\ entry: a name is never empty.
: BENVMATCH ( -- )
   LBL LBL LBL LBL {: scan:label tail:label miss:label done:label :}
   2 G-POP  1 G-POP  0 G-POP
   2 0 CMPI,  C-LE miss BCOND,
   3 0 MOVZ,
   scan LBL,
      3 2 CMP,  C-GE tail BCOND,
      4 0 3 ADD,  4 4 0 LDRB,
      5 1 3 ADD,  5 5 0 LDRB,
      4 5 CMP,  C-NE miss BCOND,
      3 3 1 ADDI,  scan B,
   tail LBL,
      4 0 2 ADD,  4 4 0 LDRB,  4 $3D CMPI,  C-NE miss BCOND,
      0 2 1 ADDI,  done B,
   miss LBL,  0 0 MOVN,
   done LBL,  0 G-PUSH ;

: BGETPID ( -- )                   \ ( -- pid )
   NR-GETPID SYS,  SYS-PUSH ;

\ XDS (x19) is callee-saved, so the data stack survives the call.

: BFFI-LOAD-X0-X7 ( -- )
   0 15 0  LDR,   1 15 8  LDR,   2 15 16 LDR,   3 15 24 LDR,
   4 15 32 LDR,   5 15 40 LDR,   6 15 48 LDR,   7 15 56 LDR, ;

public
\ This thread's pointer, compared with CB-OWNER and a slot: one value for a
\ thread's life, distinct across live threads. Linux: TPIDR_EL0, the TLS base
\ clone gives each thread. macOS: TPIDRRO_EL0, the kernel's current cthread
\ pointer. The low three bits are cleared anyway, for kernels that kept the
\ CPU number there.
: CB-SELF, ( n -- ) {: r:n :}
   HB-TARGET-LINUX? IF
      $D53BD040 r or EMITW
   ELSE
      $D53BD060 r or EMITW
      r r 3 LSRI,  r r 3 LSLI,
   THEN ;
private

\ Every outbound core runs this after its pops and guards, before its BLR. The
\ owner comes first: LDAR CB-OWNER; this thread already is nested and claims
\ nothing; 0 is CASAL'd 0 -> self; any other owner, or a lost CAS, dies 106
\ with the region untouched. Only then the $30 frame - the claim flag at [sp],
\ [sp+8] for the core's own x20 park, the four cells it replaces at
\ [sp+$10..$28] - and the live cursors go out. Scratch is x9..x12, which no
\ core holds across this point.
: BCB-ENTER ( -- )
   LBL LBL LBL {: held:label busy:label go:label :}
   12 CB-SELF,
   11 CB-OWNER MOVZ,  11 XREG-RBASE 11 ADD,
   9 11 LDAR,
   10 0 MOVZ,
   9 12 CMP,  C-EQ held BCOND,
   9 busy CBNZ,
   9 12 11 CASAL,
   9 busy CBNZ,
   10 1 MOVZ,
   held LBL,
   SP SP $30 SUBI,
   10 SP 0 STR,
   9 XREG-RBASE CB-XDS LDR,    9 SP $10 STR,
   9 XREG-RBASE CB-DBASE LDR,  9 SP $18 STR,
   9 XREG-RBASE CB-NDICT LDR,  9 SP $20 STR,
   9 XREG-RBASE CB-CP LDR,     9 SP $28 STR,
   XDS XREG-RBASE CB-XDS STR,
   DBASE XREG-RBASE CB-DBASE STR,
   NDICT XREG-RBASE CB-NDICT STR,
   CP XREG-RBASE CB-CP STR,
   go B,
   busy LBL,
   3 SP STACK-ABI:RECORD-LR LDR,           \ the lr, saved by the primitive's frame
   s" E-CALLBACK" FAULT-RECORD:CB-CONTEXT-BUSY$ FAULT-OPEN,
   4 DBASE 0 ADDI,  6 NDICT 0 ADDI,  FAULT-IN,
   FAULT-RECORD:CB-CONTEXT-BUSY-HELP$ EXIT-STATUS:CALLBACK FAULT-STOP,
   go LBL, ;

\ After the BLR, with sp back at the $30 frame and x20 = DATA: the four cells
\ are restored first and a claimed owner is released last, by STLR, so a
\ thread that acquires the owner sees a complete frame or CB-XDS 0. x0 and d0
\ carry the result, so the scratch is x9..x11.
: BCB-LEAVE ( -- )
   LBL {: kept:label :}
   9 SP $10 LDR,  9 XREG-RBASE CB-XDS STR,
   9 SP $18 LDR,  9 XREG-RBASE CB-DBASE STR,
   9 SP $20 LDR,  9 XREG-RBASE CB-NDICT STR,
   9 SP $28 LDR,  9 XREG-RBASE CB-CP STR,
   9 SP 0 LDR,
   SP SP $30 ADDI,
   9 kept CBZ,
      11 CB-OWNER MOVZ,  11 XREG-RBASE 11 ADD,  10 0 MOVZ,  10 11 STLR,
   kept LBL, ;

: BFFI-CALL ( -- )
   16 G-POP                                            \ x16 = fn
   14 G-POP                                            \ x14 = nargs
   15 G-POP                                            \ x15 = argbuf
   BCB-ENTER
   BFFI-LOAD-X0-X7
   16 FOREIGN-BLR,
   BCB-LEAVE
   0 G-PUSH ;

\ The body of ffi-call-k ( x1 .. xk fn -- n ), k from 0 to 8: x1, the deepest
\ cell, goes to x0 and xk to x(k-1). The pops precede BCB-ENTER, which keeps
\ x0..x7 and x16, so the frame it publishes holds the stack without them.
: BFFI-CALL-K ( n -- ) {: k:n :}
   16 G-POP
   k 0 ?do  k 1- i - G-POP  loop
   BCB-ENTER
   16 FOREIGN-BLR,
   BCB-LEAVE
   0 G-PUSH ;

: BFFI-LOAD-DREG ( n n -- )
   FFI-OFF !
   FFI-DREG !
   9 17 FFI-OFF @ LDR,  FFI-DREG @ 9 FMOVXD, ;

: BFFI-LOAD-D0-D7 ( -- )
   0 0 BFFI-LOAD-DREG    1 $8 BFFI-LOAD-DREG
   2 $10 BFFI-LOAD-DREG  3 $18 BFFI-LOAD-DREG
   4 $20 BFFI-LOAD-DREG  5 $28 BFFI-LOAD-DREG
   6 $30 BFFI-LOAD-DREG  7 $38 BFFI-LOAD-DREG ;

: BFFI-COPY-ABI-STACK ( -- )
   LBL FFI-SKIP !
   LBL FFI-LOOP !
   LBL FFI-DONE !
   14 0 CMPI,  C-LE FFI-SKIP LABEL@ BCOND,
   10 14 0 ADDI,                                      \ x10 = cells left
   11 10 3 LSLI,  11 11 $F ADDI,  11 11 4 LSRI,  11 11 4 LSLI,
   12 SP 0 ADDI,  12 12 11 SUB,  SP 12 0 ADDI,        \ sp -= align(cells*8,16)
   12 13 0 ADDI,  13 SP 0 ADDI,                       \ x12=src, x13=dst
   FFI-LOOP LABEL@ LBL,
      10 FFI-DONE LABEL@ CBZ,
      9 12 0 LDR,  9 13 0 STR,
      12 12 $8 ADDI,  13 13 $8 ADDI,
      10 10 1 SUBI,  FFI-LOOP LABEL@ B,
   FFI-DONE LABEL@ LBL,
   FFI-SKIP LABEL@ LBL, ;

\ A relocated cell's prepacked-buffer address moves by x13, the distance to
\ the copy on the native stack; x12 holds the bitmap's register bits.
: BFFI-RELOC-REG ( n -- ) LBL {: r:n skip:label :}
   11 12 63 r - LSLI,  11 11 63 LSRI,  11 skip CBZ,
   r r 13 ADD,
   skip LBL, ;

\ Moves each of the x14 copied cells whose bit is set in the bitmap at x12: x9
\ counts cells, x10 is its bit, x11 its bitmap cell; LSRV shifts by x10 mod 64.
: BFFI-RELOC-CELLS ( -- )
   LBL LBL LBL {: next:label skip:label done:label :}
   9 0 MOVZ,
   next LBL,
      9 14 CMP,  C-GE done BCOND,
      10 9 FFI-ABI:RELOC-REGS ADDI,
      11 10 6 LSRI,  11 11 3 LSLI,  11 12 11 ADD,  11 11 0 LDR,
      11 11 10 LSRV,  11 11 1 ANDI,  11 skip CBZ,
      10 SP 0 ADDI,  11 9 3 LSLI,  10 10 11 ADD,
      11 10 0 LDR,  11 11 13 ADD,  11 10 0 STR,
   skip LBL,
      9 9 1 ADDI,  next B,
   done LBL, ;

\ x20 holds DATA through every load that can fault; d0-d7 load first, so x17
\ carries the frame sp to the BLR and x20 (callee-saved) only across the BLR.
: BFFI-CALL-ABI-CORE ( bool -- ) {: reloc:bool :}
   16 G-POP                                            \ x16 = fn
   reloc if 2 G-POP then                               \ x2  = bitmap address
   14 G-POP                                            \ x14 = stack cell count
   13 G-POP                                            \ x13 = prepacked stack cells
   17 G-POP                                            \ x17 = FP argbuf
   15 G-POP                                            \ x15 = integer argbuf
   reloc if 3 13 0 ADDI, then
   BCB-ENTER
   20 SP $8 STR,
   BFFI-LOAD-D0-D7
   17 SP 0 ADDI,
   BFFI-COPY-ABI-STACK
   reloc if
      13 SP 0 ADDI,  13 13 3 SUB,
      12 2 0 ADDI,  BFFI-RELOC-CELLS
      12 12 0 LDR,                                     \ x0-x7 load over x2/x3
   then
   BFFI-LOAD-X0-X7
   8 15 $40 LDR,                                       \ x8 = indirect-result address
   reloc if FFI-ABI:RELOC-REGS 0 do i BFFI-RELOC-REG loop then
   20 17 0 ADDI,
   16 FOREIGN-BLR,
   SP 20 0 ADDI,
   20 SP $8 LDR,
   BCB-LEAVE ;

: BFFI-CALL-ABI ( -- )
   false BFFI-CALL-ABI-CORE
   0 G-PUSH ;

: BFFI-CALL-ABI-R ( -- )
   false BFFI-CALL-ABI-CORE
   9 0 FMOVDX,  9 G-PUSH ;

\ Returns an immutable pthread entry, not a Habu xt; its C argument is the
\ TASK-ABI descriptor and the body enters that task's VM state. It writes two
\ task cells: the TCB address into the task's data region, and DONE into the
\ status after the body. Not RUNNING: ACTIVATE stores it before pthread_create,
\ and a store here could land after a TASK:HALT took RUNNING -> HALT-REQ in the
\ create window. DONE is release-published by STLR: it is the task's last write
\ another thread reads, so an owner polling TASK:DONE? (an acquire load) sees
\ the body's writes without joining. STLR takes no offset, so the status address
\ is formed first, in x11. x20 is 0 from before the frame's first store, C's x20
\ reaching its slot through x10, so an overflow at a store reads as other code
\ (crash.f C-CRASH-DATA>R24).
: BTASK-ENTRY ( -- )
   LBL LBL {: entry:label done:label :}
   A entry ADR, A G-PUSH done B,
   entry LBL,
   10 XREG-RBASE 0 ADDI,  XREG-RBASE 0 MOVZ,
   SP SP $A0 SUBI,
   29 19 do i dup XREG-RBASE = if drop 10 then SP i 19 - cells STR, loop
   29 SP $50 STR, 30 SP $58 STR,
   16 8 do i SP i 8 - cells $60 + ENC-STRD EMITW loop
   29 SP $50 ADDI,                         \ previous FP/LR form the C frame
   19 0 0 ADDI,                            \ the descriptor across the registration
   C-SIGNAL-STACK                          \ this thread's own: below the frame
   0 19 0 ADDI,
   9 0 TASK-ABI:XT-OFF LDR,
   XDS 0 TASK-ABI:STACK-OFF LDR,
   XREG-RBASE 0 TASK-ABI:REGION-OFF LDR,
   DBASE 0 TASK-ABI:DBASE-OFF LDR,
   NDICT 0 TASK-ABI:NDICT-OFF LDR,
   CP 0 TASK-ABI:CP-OFF LDR,
   0 XREG-RBASE TASK-TCB-CELL STR,
   ISB,  9 BLR,
   C-SIGNAL-STACK-OFF
   SP SP STACK-ABI:SIGNAL-BYTES ADDI-4K,   \ the band back: sp is the frame's again
   9 XREG-RBASE TASK-TCB-CELL LDR,
   10 TASK-ABI:DONE MOVZ, 11 9 TASK-ABI:STATUS-OFF ADDI,  10 11 STLR,
   0 0 MOVZ,
   16 8 do i SP i 8 - cells $60 + ENC-LDRD EMITW loop
   29 19 do i SP i 19 - cells LDR, loop
   29 SP $50 LDR, 30 SP $58 LDR,
   SP SP $A0 ADDI, RET,
   done LBL, ;

: BWRITE-ENTRY ( -- ) 9 0 MOVZ,  9 G-PUSH ;
: BCLOSE-ENTRY ( -- ) 9 0 MOVZ,  9 G-PUSH ;

\ The thunk's frame: C's callee-saved set, the marshal frame and all the thunk
\ needs after its BLR, since checked code may use x21..x25 and x29.
$A0 constant CBT-MARSHAL
CBT-MARSHAL CB-FRAME-FLOATS + constant CBT-FLOATS
CBT-MARSHAL CB-FRAME-STACK + constant CBT-STACK
$128 constant CBT-SLOT-PTR              \ the slot's address
$130 constant CBT-REGION                \ the region the slot named
$138 constant CBT-SLOT-CLAIM            \ 0 none, 1 the slot, 2 a caller count
$140 constant CBT-OWNER-CLAIM           \ 1 when this entry claimed CB-OWNER
$148 constant CBT-OUTER                 \ the CB-FRAME this entry replaced
$150 constant CBT-SLOT
$158 constant CBT-HANDLER               \ the HND-CELL this entry replaced
$160 constant CBT-BYTES                 \ sp stays 16-byte aligned
$50 constant CBT-FP                     \ C's x29
$58 constant CBT-LR                     \ C's x30

\ A callback rejection at the label, sp at the thunk's frame: its record with
\ the slot and C's lr, which no word owns, then exit EXIT-STATUS:CALLBACK.
\ FAULT-OPEN, moves sp and the record writes no x3 or x4, so both are read first.
: CBT-DIE, ( str str label -- ) {: msg:str help:str at:label :}
   at A64ICODE:LBL,
   3 A64ICODE:SP CBT-SLOT A64ICODE:LDR,  4 A64ICODE:SP CBT-LR A64ICODE:LDR,
   s" E-CALLBACK" msg CRASH:FAULT-OPEN,
   s" slot" 3 CRASH:FAULT-NUMBER,
   s" caller" 4 CRASH:FAULT-ADDRESS,
   help EXIT-STATUS:CALLBACK CRASH:FAULT-STOP, ;

\ Entered from a stub with the slot in x9. The slot is claimed before the region
\ it names is read: LDAR the slot's owner; a thread already nested through this
\ slot claims nothing; 0 is CASAL'd 0 -> self; another thread dies. CB-BINDING-BUSY
\ (read, or answered by a lost CAS) is a mover holding the slot for a few steps
\ that call and wait on nothing, so the thunk spins on LDAR with YIELD until the
\ slot is handed back and claims it as left; a slot dropped meanwhile reads
\ unbound and dies unless a bind took it. A caller slot names no region: the
\ region is this thread's own, mapped while the thread runs. A region stays
\ mapped while a slot names it, so the region is read only then: its CB-OWNER
\ claimed as BCB-ENTER claims it, a live frame (CB-XDS <> 0) and the slot's xt,
\ a ( -- ) dispatch that reads its arguments through CB-FRAME and leaves its
\ result in the x0 or d0 slot.
\ A body whose NDICT or CP differs from the frame's dies: the way out restores
\ C's callee-saved registers, the caller's VM among them, and would drop what a
\ definition added. Otherwise CB-FRAME, then the owner if claimed, then the
\ slot are restored, each by STLR.
\ A C-started thread has no alternate signal stack. Only an owner-claiming
\ entry can be on one (an owner already its own means a registered thread), so
\ it queries before the branch and carves one below the frame when none is
\ registered; a 16-byte cell at the branch's sp records that, so the way out
\ gives the band back before reading the frame. x20 is 0 from before the frame's
\ first store until DATA loads, as at BTASK-ENTRY.
\ HND-CELL holds 0 from before DATA loads, so the dispatch's catch links to no
\ frame below this C entry, and the way out puts the caller's back: an overflow
\ before that catch ends the process with its record.
: BCALLBACK-THUNK ( -- )
   LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL
   LBL LBL LBL LBL
   {: slot-read:label slot-wait:label slot-held:label owner-held:label
      owner-kept:label slot-kept:label no-table:label slot-busy:label
      unbound:label owner-busy:label no-frame:label no-xt:label
      defined:label signal-had:label signal-kept:label caller-slot:label
      region-found:label caller-leave:label no-region:label :}
   10 XREG-RBASE 0 ADDI,  XREG-RBASE 0 MOVZ,
   SP SP CBT-BYTES SUBI,
   \ C's callee-saved set is saved and restored in this body.
   29 19 do i dup XREG-RBASE = if drop 10 then SP i 19 - cells STR, loop
   29 SP CBT-FP STR, 30 SP CBT-LR STR,
   16 8 do i SP i 8 - cells $60 + ENC-STRD EMITW loop
   29 SP CBT-FP ADDI,                                  \ previous FP/LR form the C frame
   8 0 do i SP CBT-MARSHAL i cells + STR, loop
   8 0 do i SP CBT-FLOATS i cells + ENC-STRD EMITW loop
   10 SP CBT-BYTES ADDI,  10 SP CBT-STACK STR,
   9 SP CBT-SLOT STR,
   10 DATA-VA LIT64,                              \ x10 = the main region
   11 CB-BINDINGS MOVZ,  11 10 11 ADD,  11 11 LDAR,
   11 no-table CBZ,
   12 CB-BINDING-BYTES MOVZ,  12 9 12 MUL,  11 11 12 ADD,  \ x11 = the slot
   11 SP CBT-SLOT-PTR STR,
   12 CB-SELF,
   13 11 CB-BINDING-OWNER ADDI,
   15 0 MOVZ,
   slot-read LBL,
   14 13 LDAR,
   16 14 3 ANDI,  16 CB-BINDING-CALLER CMPI,  C-EQ caller-slot BCOND,
   14 12 CMP,  C-EQ slot-held BCOND,
   14 CB-BINDING-BUSY CMPI,  C-EQ slot-wait BCOND,
   14 slot-busy CBNZ,
   14 12 13 CASAL,
   16 14 3 ANDI,  16 CB-BINDING-CALLER CMPI,  C-EQ slot-read BCOND,
   14 CB-BINDING-BUSY CMPI,  C-EQ slot-wait BCOND,
   14 slot-busy CBNZ,
   15 1 MOVZ,
   slot-held LBL,
   15 SP CBT-SLOT-CLAIM STR,
   14 11 LDAR,                                         \ x14 = CB-BINDING-REGION, offset 0
   14 unbound CBZ,
   region-found LBL,
   14 SP CBT-REGION STR,
   13 CB-OWNER MOVZ,  13 14 13 ADD,
   15 13 LDAR,
   16 0 MOVZ,
   15 12 CMP,  C-EQ owner-held BCOND,
   15 owner-busy CBNZ,
   15 12 13 CASAL,
   15 owner-busy CBNZ,
   16 1 MOVZ,
   owner-held LBL,
   16 SP CBT-OWNER-CLAIM STR,
   15 14 CB-XDS LDR,
   15 no-frame CBZ,
   13 CB-XTS MOVZ,  13 10 13 ADD,  13 13 LDAR,
   13 no-xt CBZ,
   12 9 2 LSLI,  12 12 9 ADD,  12 12 3 LSLI,          \ five cells per descriptor
   13 13 12 ADD,  13 13 0 LDR,
   13 no-xt CBZ,
   12 14 CB-FRAME LDR,  12 SP CBT-OUTER STR,
   12 SP CBT-MARSHAL ADDI,  12 14 CB-FRAME STR,
   12 14 HND-CELL LDR,  12 SP CBT-HANDLER STR,
   12 0 MOVZ,  12 14 HND-CELL STR,
   XDS 15 0 ADDI,
   XREG-RBASE 14 0 ADDI,
   DBASE 14 CB-DBASE LDR,
   NDICT 14 CB-NDICT LDR,
   CP 14 CB-CP LDR,
   12 0 MOVZ,
   16 signal-had CBZ,                                  \ x16 = the owner claim, still live
      C-SIGNAL-STACK-ABSENT>R12
      12 signal-had CBZ,
      C-SIGNAL-STACK                                   \ sp drops below the band
      12 1 MOVZ,
   signal-had LBL,
   SP SP 16 SUBI,  12 SP 0 STR,                        \ 1 when the band below the frame is this entry's
   ISB,  13 BLR,
   12 SP 0 LDR,  SP SP 16 ADDI,
   12 signal-kept CBZ,
      C-SIGNAL-STACK-OFF
      SP SP STACK-ABI:SIGNAL-BYTES ADDI-4K,            \ the band back: sp is the frame's again
   signal-kept LBL,
   14 SP CBT-REGION LDR,
   12 14 CB-NDICT LDR,  12 NDICT CMP,  C-NE defined BCOND,
   12 14 CB-CP LDR,  12 CP CMP,  C-NE defined BCOND,
   12 SP CBT-OUTER LDR,  12 14 CB-FRAME STR,
   12 SP CBT-HANDLER LDR,  12 14 HND-CELL STR,
   10 0 MOVZ,
   12 SP CBT-OWNER-CLAIM LDR,  12 owner-kept CBZ,
      13 CB-OWNER MOVZ,  13 14 13 ADD,  10 13 STLR,
   owner-kept LBL,
   12 SP CBT-SLOT-CLAIM LDR,  12 slot-kept CBZ,
      13 SP CBT-SLOT-PTR LDR,  13 13 CB-BINDING-OWNER ADDI,
      12 1 CMPI,  C-NE caller-leave BCOND,
      10 13 STLR,
   slot-kept LBL,
   0 SP CBT-MARSHAL LDR,
   0 SP CBT-FLOATS ENC-LDRD EMITW
   16 8 do i SP i 8 - cells $60 + ENC-LDRD EMITW loop
   29 19 do i SP i 19 - cells LDR, loop
   29 SP CBT-FP LDR, 30 SP CBT-LR LDR,
   SP SP CBT-BYTES ADDI,
   RET,
   \ x14 is the owner read, x13 its cell.
   caller-slot LBL,
      16 14 4 ADDI,  17 14 0 ADDI,  17 16 13 CASAL,
      17 14 CMP,  C-NE slot-read BCOND,
      16 2 MOVZ,  16 SP CBT-SLOT-CLAIM STR,
      11 CB-TLS-GET MOVZ,  11 10 11 ADD,  11 11 LDAR,
      11 unbound CBZ,
      0 10 CB-TLS-KEY LDR,
      11 FOREIGN-BLR,                                   \ C: x0..x18 are lost
      9 SP CBT-SLOT LDR,
      10 DATA-VA LIT64,
      12 CB-SELF,
      0 no-region CBZ,
      14 0 0 ADDI,
      region-found B,
   caller-leave LBL,
      14 13 LDAR,
      15 14 4 SUBI,  16 14 0 ADDI,  16 15 13 CASAL,
      16 14 CMP,  C-NE caller-leave BCOND,
      slot-kept B,
   slot-wait LBL,  YIELD,  slot-read B,
   FAULT-RECORD:CB-NO-TABLE$ FAULT-RECORD:CB-NO-TABLE-HELP$ no-table CBT-DIE,
   FAULT-RECORD:CB-BUSY$ FAULT-RECORD:CB-BUSY-HELP$ slot-busy CBT-DIE,
   FAULT-RECORD:CB-UNBOUND$ FAULT-RECORD:CB-UNBOUND-HELP$ unbound CBT-DIE,
   FAULT-RECORD:CB-NO-REGION$ FAULT-RECORD:CB-NO-REGION-HELP$ no-region CBT-DIE,
   FAULT-RECORD:CB-OWNER-BUSY$ FAULT-RECORD:CB-OWNER-BUSY-HELP$
      owner-busy CBT-DIE,
   FAULT-RECORD:CB-NO-FRAME$ FAULT-RECORD:CB-NO-FRAME-HELP$ no-frame CBT-DIE,
   FAULT-RECORD:CB-NO-XT$ FAULT-RECORD:CB-NO-XT-HELP$ no-xt CBT-DIE,
   FAULT-RECORD:CB-DEFINED$ FAULT-RECORD:CB-DEFINED-HELP$ defined CBT-DIE, ;

\ Answers the shared C thunk every compiler-owned callback stub branches to.
\ This primitive ends before the separately owned thunk begins.
: BCALLBACK-ENTRY ( -- )
   LCALLBACKADDR LABEL@ BL,  A G-PUSH ;

\ A native callback stub carries this address across FILE and image builds.
\ The thunk follows callback-entry's completed primitive record, so its sealed
\ helper record is disjoint even when an image also uses the public primitive.
: EMIT-CALLBACK-THUNK ( -- )
   LBL LBL {: body:label done:label :}
   s" (CALLBACK-THUNK)" LCALLBACKTHUNK LABEL@ LABEL>N
      done LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LCALLBACKTHUNK LABEL@ LBL,
   body B,
   \ The public primitive calls this tiny accessor. Its ADR points to the
   \ same member's C entry, so the image relocates it within this record.
   LCALLBACKADDR LABEL@ LBL,
   A LCALLBACKTHUNK LABEL@ ADR,  RET,
   body LBL,
   BCALLBACK-THUNK
   done A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

\ A C struct returned by value: x0 then x1, both intact through BCB-LEAVE.
\ FFI stores the record they hold; an x8-indirect record is already written.
: BFFI-CALL-STRUCT ( -- )
   true BFFI-CALL-ABI-CORE
   0 G-PUSH  1 G-PUSH ;

: BOPENRD ( -- )
   A G-POP  A OS-OPEN-RD  FS-SYS-PUSH ;

\ A body ( path -- fd|-1 ) that opens the path read-only with the flags its
\ target takes: openat(AT_FDCWD, path, linux, 0) or open(path, macos, 0).
: BOPEN-FLAGGED ( n n -- ) {: linux:n macos:n :}
   A G-POP
   HB-TARGET-LINUX? IF
      1 A 0 ADDI,  0 99 MOVN,  2 linux LIT64,  3 0 MOVZ,  NR-OPEN SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF
      0 A 0 ADDI,  1 macos LIT64,  2 0 MOVZ,  NR-OPEN SYS,  FS-SYS-PUSH
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

\ open-dir: O_DIRECTORY|O_CLOEXEC (Linux arm64 O_DIRECTORY $4000, asm/fcntl.h;
\ xnu $100000 and O_CLOEXEC $1000000, bsd/sys/fcntl.h).
: BOPENDIR ( -- )  $84000 $1100000 BOPEN-FLAGGED ;

\ open-nowait: O_NONBLOCK|O_NOCTTY|O_CLOEXEC (Linux $800 and $100, xnu 4 and
\ $20000): no wait on a FIFO with no writer, and no controlling terminal.
: BOPENNOWAIT ( -- )  $80900 $1020004 BOPEN-FLAGGED ;

: BACCESS ( -- )
   1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      2 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,  3 0 MOVZ,
      NR-ACCESS SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-ACCESS SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BUNLINK ( -- )
   0 G-POP
   HB-TARGET-LINUX? IF
      1 0 0 ADDI,  0 99 MOVN,  2 0 MOVZ,
      NR-UNLINK SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-UNLINK SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BRENAME ( -- )
   1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      3 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,  2 99 MOVN,
      NR-RENAME SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-RENAME SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BCHMOD ( -- )
   1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      2 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,  3 0 MOVZ,
      NR-CHMOD SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-CHMOD SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BSYMLINK ( -- )
   2 G-POP  0 G-POP
   HB-TARGET-LINUX? IF 1 99 MOVN, ELSE
      HB-TARGET-MACOS? IF 1 1 MOVN, ELSE ENGINE-EMIT:TARGET-UNKNOWN THEN
   THEN
   3 0 MOVZ,  4 0 MOVZ,  5 0 MOVZ,
   NR-SYMLINKAT SYS,  FS-SYS-PUSH ;

: BREADLINK ( -- )
   3 G-POP  2 G-POP  1 G-POP
   HB-TARGET-LINUX? IF 0 99 MOVN, ELSE
      HB-TARGET-MACOS? IF 0 1 MOVN, ELSE ENGINE-EMIT:TARGET-UNKNOWN THEN
   THEN
   4 0 MOVZ,  5 0 MOVZ,
   NR-READLINKAT SYS,  FS-SYS-PUSH ;
;package

package LIBC-OS
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL

: SLOT, ( str -- )   16 XREG-RBASE RBASE-CELL LDR,  SLOT-AT, ;

\ Copy [x1, x2) of the region to the same offsets x12 bytes away, a cell at a
\ time; x1 and x2 are 8-byte aligned. Clobbers x1, x3, x4.
: ALIAS-COPY, ( -- )
   LBL LBL {: top:label done:label :}
   top LBL,  1 2 CMP,  C-CS done BCOND,
      3 1 0 LDR,  4 1 12 ADD,  3 4 0 STR,
      1 1 8 ADDI,  top B,
   done LBL, ;

\ The text's eight bytes from off as one little-endian cell, zero past its end.
: TEXT-CELL ( str n -- n )
   {: s:str off:n :}
   0
   8 0 ?do
      8 lshift
      off 7 + i -  dup s STR:LEN < if
         s STR:DATA swap + c@ or
      else drop then
   loop ;

\ Clobbers x0-x2, x9 and the system call's registers.
: ERR-TEXT, ( str -- )
   {: s:str :}
   s STR:LEN 15 + -16 and {: frame:n :}
   A64ICODE:SP A64ICODE:SP frame A64ICODE:SUBI,
   frame 8 / 0 ?do
      9 s i 8 * TEXT-CELL A64ICODE:LIT64,  9 A64ICODE:SP i 8 * A64ICODE:STR,
   loop
   0 2 A64ICODE:MOVZ,  1 A64ICODE:SP 0 A64ICODE:ADDI,  2 s STR:LEN A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
   A64ICODE:SP A64ICODE:SP frame A64ICODE:ADDI, ;

public

\ Linux: x9 = x11 shared anonymous RX bytes at x0 by flags x3, x10 = a RW view;
\ x11, the region's length, is the caller's and survives. A failure unmaps
\ what it mapped and jumps to fail. Clobbers x0-x5, x8, x16.
: REGION-PAIR ( label -- ) {: fail:label :}
   LBL LBL {: unview:label done:label :}
   1 11 0 ADDI,  2 5 MOVZ,  4 0 MOVN,  5 0 MOVZ,  NR-MMAP SYS,  C-CS fail BCOND,
   9 0 0 ADDI,  1 0 MOVZ,  2 11 0 ADDI,  3 MREMAP-MAYMOVE MOVZ,
   NR-MREMAP SYS,  C-CS unview BCOND,
   10 0 0 ADDI,  1 11 0 ADDI,  2 3 MOVZ,  NR-MPROTECT SYS,  C-CC done BCOND,
   0 10 0 ADDI,  NR-MUNMAP SYS,
   unview LBL,  0 9 0 ADDI,  1 11 0 ADDI,  NR-MUNMAP SYS,  fail B,
   done LBL, ;

\ macOS: map the region's RW alias over [x0, x0+x11) with mach_vm_remap
\ (copy FALSE) and leave x0 = alias - x0. x16 = __text base and x11 = the
\ region's length on entry, set by the caller; x11 survives. fixed
\ maps the alias at exactly x1, replacing what is mapped there, else anywhere.
\ A forked child inherits the alias as a private copy, like the RX view: libc's
\ fork handlers allocate in the child before fork() returns, so the alias range
\ must stay mapped until the child replaces it. Clobbers x0-x10 and x12-x17;
\ jumps to fail with SP restored if the remap fails. Frame: [0] &cur [8] &max
\ [16] inheritance (the call's stack arguments), [24] task port, [32] alias,
\ [40] cur [44] max, [48] RX base, [56] __text base, [64] length.
: REGION-REMAP ( bool label -- ) {: fixed:bool fail:label :}
   LBL LBL {: bad:label ok:label :}
   SP SP 80 SUBI,
   0 SP 48 STR,  16 SP 56 STR,  11 SP 64 STR,
   9 SP 40 ADDI,  9 SP 0 STR,  9 SP 44 ADDI,  9 SP 8 STR,
   9 1 MOVZ,  9 SP 16 STR,                          \ VM_INHERIT_COPY
   fixed if 1 SP 32 STR, else 9 0 MOVZ,  9 SP 32 STR, then
   s" mach_task_self_" SLOT-AT,  0 16 0 LDRW,  0 SP 24 STR,
   16 SP 56 LDR,  s" mach_vm_remap" SLOT-AT,
   0 SP 24 LDR,  1 SP 32 ADDI,  2 SP 64 LDR,  3 0 MOVZ,
   fixed if 4 $4000 MOVZ, else 4 1 MOVZ, then       \ VM_FLAGS_FIXED | _OVERWRITE, or _ANYWHERE
   5 0 0 ADDI,  6 SP 48 LDR,  7 0 MOVZ,             \ copy FALSE
   16 FOREIGN-BLR,
   0 0 $FFFFFFFF ANDI,  0 bad CBNZ,                 \ kern_return_t
   0 SP 32 LDR,  1 SP 48 LDR,  0 0 1 SUB,  11 SP 64 LDR,
   SP SP 80 ADDI,  ok B,
   bad LBL,  11 SP 64 LDR,  SP SP 80 ADDI,  fail B,
   ok LBL, ;

\ dlopen-entry ( -- n ): the address the loader bound to dlopen.
: DLOPEN-ENTRY ( -- )   s" dlopen" SLOT,  16 G-PUSH ;

\ dlsym-entry ( -- n ): the address the loader bound to dlsym.
: DLSYM-ENTRY ( -- )   s" dlsym" SLOT,  16 G-PUSH ;

private
\ The realpath frame: [0] dst, [8] capacity, then the buffer realpath resolves
\ into, Linux's PATH_MAX and above macOS's.
16 constant RP-BUF
$1000 constant RP-BUF-BYTES
public

\ ( pathz dst capacity -- length | -1 | -2 )
\ realpath resolves into the frame's buffer; only a result that fits dst with
\ its NUL is copied there. -1 = resolution failure, -2 = no room for the
\ complete C string.
: REALPATH ( -- )
   LBL LBL LBL {: short:label failed:label done:label :}
   LBL LBL LBL {: count:label counted:label copy:label :}
   2 G-POP  1 G-POP  0 G-POP
   SP SP RP-BUF-BYTES SUBI-4K,  SP SP RP-BUF SUBI,
   1 SP 0 STR,  2 SP 8 STR,
   2 0 CMPI,  C-LE short BCOND,
   s" realpath" SLOT,
   1 SP RP-BUF ADDI,  16 FOREIGN-BLR,
   0 failed CBZ,
   9 SP RP-BUF ADDI,  0 0 MOVZ,
   count LBL,
      11 9 0 LDRB,  11 counted CBZ,
      9 9 1 ADDI,  0 0 1 ADDI,  count B,
   counted LBL,
   12 SP 8 LDR,
   0 12 CMP,  C-CS short BCOND,
   9 SP RP-BUF ADDI,  11 0 1 ADDI,  10 SP 0 LDR,
   copy LBL,
      12 9 0 LDRB,  12 10 0 STRB,
      9 9 1 ADDI,  10 10 1 ADDI,  11 11 1 SUBI,
      11 copy CBNZ,
   done B,
   short LBL,  0 1 MOVN,  done B,
   failed LBL,  0 0 MOVN,
   done LBL,
   SP SP RP-BUF ADDI,  SP SP RP-BUF-BYTES ADDI-4K,
   0 G-PUSH ;

: CALLOC ( -- )    1 G-POP  0 G-POP  s" calloc" SLOT,  16 FOREIGN-BLR,  0 G-PUSH ;

: REALLOC ( -- )   1 G-POP  0 G-POP  s" realloc" SLOT,  16 FOREIGN-BLR,  0 G-PUSH ;

: FREE ( -- )      0 G-POP  s" free" SLOT,  16 FOREIGN-BLR, ;

\ errno-cell ( -- ^u32 ): libc's errno location for the calling thread.
: ERRNO-CELL ( -- )
   HB-TARGET-MACOS? IF s" __error" ELSE s" __errno_location" THEN SLOT,
   16 FOREIGN-BLR,  0 G-PUSH ;

\ strerror-r ( n ^u8 n -- n ): XSI strerror_r, glibc's __xpg_strerror_r; its
\ int result widened to a cell.
: STRERROR-R ( -- )
   2 G-POP  1 G-POP  0 G-POP
   HB-TARGET-MACOS? IF s" strerror_r" ELSE s" __xpg_strerror_r" THEN SLOT,
   16 FOREIGN-BLR,  0 0 32 LSLI,  0 0 32 ASRI,  0 G-PUSH ;

\ A child owns its region before any Habu code runs, and starts with no exit
\ owner, so its own exit runs the actions.
: FORK ( -- )                         \ ( -- pid|-1 )
   HB-TARGET-LINUX? IF
      LBL LBL LBL LBL LBL {: unmap:label failed:label parent:label done:label dead:label :}
      LBL LBL LBL LBL {: scan:label next:label scanned:label plain:label :}
      LBL LBL {: span:label out:label :}
      SP SP 32 SUBI,                    \ [0] the copy's RX view, [8] its RW view, [16] code end,
                                        \ [24] the region's length
      \ Delta 0 = no alias (a stripped image): the startup maps one anywhere but DBASE.
      9 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  9 plain CBZ,
      \ The region's length: the code area's end, main's cell read at DATA-VA,
      \ - DBASE.
      11 DATA-VA LIT64,  11 11 END-CELL LDR,  11 11 DBASE SUB,  11 SP 24 STR,
      \ Both views are the parent's live pages, so the child's region is a fresh
      \ shared copy, filled before the clone and unmapped by the parent after it.
      0 0 MOVZ,  3 MAP-ANON-SHARED LIT64,  failed REGION-PAIR
      9 SP 0 STR,  10 SP 8 STR,  12 10 DBASE SUB,           \ x12 = RW view - DBASE
      \ The used extent, every region byte a Habu word in the child can reach:
      \ the records below the larger of NDICT + 1 (DEF-OPEN keeps the open
      \ definition's record at NDICT) and the high-water (the records a
      \ lowering retired), within DICT-CAP; then the control-flow stack
      \ and the code up to the larger of CP and the end of every record's span
      \ below the high-water (after a rollback a retired record's code sits above
      \ CP). CP and NDICT are this thread's registers; a task's are the snapshot
      \ ACTIVATE took as it went live, and main may have published records and
      \ code past that snapshot since. The high-water is main's
      \ cell, read at DATA-VA: a task region does not hold it.
      2 DATA-VA LIT64,  2 2 NDICT-HW-CELL LDR,  3 NDICT 1 ADDI,  2 3 CMP,  2 2 3 C-HI CSEL,
      3 DICT-CAP LIT64,  2 3 CMP,  2 2 3 C-LS CSEL,
      3 DREC MOVZ,  2 2 3 MUL,  2 DBASE 2 ADD,  1 DBASE 0 ADDI,
      ALIAS-COPY,
      9 CP 0 ADDI,
      2 DATA-VA LIT64,  2 2 NDICT-HW-CELL LDR,  2 NDICT CMP,  2 2 NDICT C-HI CSEL,
      10 0 MOVZ,
      scan LBL,
         10 2 CMP,  C-CS scanned BCOND,
         11 DREC MOVZ,  11 10 11 MUL,  11 DBASE 11 ADD,
         13 11 40 LDR,  14 WL:RETIRED invert MOVN,  13 14 CMP,  C-EQ span BCOND,
         13 0 CMPI,  C-LT next BCOND,                      \ a package record, live or retired
      span LBL,
         13 11 0 LDR,  14 11 8 LDR,
         15 13 14 ADD,  15 9 CMP,  C-LS next BCOND,  9 15 0 ADDI,
      next LBL,
         10 10 1 ADDI,  scan B,
      scanned LBL,
      9 9 7 ADDI,  9 9 3 LSRI,  9 9 3 LSLI,  9 SP 16 STR,
      1 CFSTK-OFF LIT64,  1 DBASE 1 ADD,  2 9 0 ADDI,
      ALIAS-COPY,
      0 17 MOVZ,  1 0 MOVZ,  2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,
      NR-FORK SYS,
      C-CS unmap BCOND,  0 parent CBNZ,
      \ The child moves the copy's RW view to DBASE + delta, so no delta cell
      \ changes, and its RX view over the inherited one.
      12 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,
      0 SP 8 LDR,  1 SP 24 LDR,  2 SP 24 LDR,  3 MREMAP-MOVE-FIXED MOVZ,
      4 DBASE 12 ADD,  NR-MREMAP SYS,  C-CS dead BCOND,
      0 SP 0 LDR,  1 SP 24 LDR,  2 SP 24 LDR,  3 MREMAP-MOVE-FIXED MOVZ,
      4 DBASE 0 ADDI,  NR-MREMAP SYS,  C-CS dead BCOND,
      9 DATA-VA LIT64,  9 9 START-CELL LDR,  11 SP 16 LDR,  LFLUSHTO LABEL@ BL,
      0 0 MOVZ,  done B,
      dead LBL,
         S\" hb: fork: cannot map the child's own region\n" ERR-TEXT,
         0 EXIT-STATUS:SYSTEM MOVZ,  OS-EXIT,
      parent LBL,                       \ the copy is unmapped whatever munmap answers
         9 0 0 ADDI,  0 SP 0 LDR,  1 SP 24 LDR,  NR-MUNMAP SYS,
         0 SP 8 LDR,  1 SP 24 LDR,  NR-MUNMAP SYS,  0 9 0 ADDI,  done B,
      plain LBL,
         0 17 MOVZ,  1 0 MOVZ,  2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,
         NR-FORK SYS,  C-CC done BCOND,  failed B,
      unmap LBL,
         0 SP 0 LDR,  1 SP 24 LDR,  NR-MUNMAP SYS,
         0 SP 8 LDR,  1 SP 24 LDR,  NR-MUNMAP SYS,
      failed LBL,  0 0 MOVN,
      done LBL,
      0 out CBNZ,  9 DATA-VA LIT64,  0 9 EXIT-OWNER-CELL STR,
      out LBL,
      SP SP 32 ADDI,  0 G-PUSH
      exit
   THEN
   \ Darwin's libc fork reinitializes libSystem's child state (Mach reply
   \ ports): after a raw fork syscall the child's Mach VM queries fail.
   HB-TARGET-MACOS? IF
      LBL LBL LBL {: done:label dead:label out:label :}
      s" fork" SLOT,  16 FOREIGN-BLR,
      0 0 32 LSLI,  0 0 32 ASRI,        \ signed pid_t -> Habu cell
      0 done CBNZ,
      \ The child: its RX view and alias are private copies, so it replaces the
      \ alias, at the parent's address DBASE + delta, by an alias of its RX copy
      \ and makes it RW. The delta is the parent's, so every region's inherited
      \ delta cell stays true and none is rewritten.
      1 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  1 done CBZ,   \ delta 0: no alias to re-establish (a stripped image)
      1 1 DBASE ADD,
      \ x11 = the region's length: the code area's end, main's cell read at
      \ DATA-VA, - DBASE; REGION-REMAP keeps it for the mprotect.
      11 DATA-VA LIT64,  11 11 END-CELL LDR,  11 11 DBASE SUB,
      0 DBASE 0 ADDI,  16 XREG-RBASE RBASE-CELL LDR,  true dead REGION-REMAP
      0 0 DBASE ADD,  1 11 0 ADDI,  2 3 MOVZ,  NR-MPROTECT SYS,
      C-CS dead BCOND,
      0 0 MOVZ,  done B,
      dead LBL,
         S\" hb: fork: cannot map the child's region alias\n" ERR-TEXT,
         0 EXIT-STATUS:SYSTEM MOVZ,  OS-EXIT,
      done LBL,
      0 out CBNZ,  9 DATA-VA LIT64,  0 9 EXIT-OWNER-CELL STR,
      out LBL,
      0 G-PUSH
      exit
   THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

;package

package ENGINE-EMIT
: BMKDIR ( -- )
   1 G-POP  0 G-POP
   HB-TARGET-LINUX? IF
      2 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,
      NR-MKDIR SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-MKDIR SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BRMDIR ( -- )
   0 G-POP
   HB-TARGET-LINUX? IF
      1 0 0 ADDI,  0 99 MOVN,  2 $200 MOVZ,
      NR-RMDIR SYS,  FS-SYS-PUSH
      exit
   THEN
   HB-TARGET-MACOS? IF NR-RMDIR SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: LINUX-STAT-FIX ( n -- )
   STAT-BUF !
   5 STAT-BUF @ 16 LDRW,  5 STAT-BUF @ 4 STRW,
   5 STAT-BUF @ 48 LDR,   6 STAT-BUF @ 88 LDR,   7 STAT-BUF @ 96 LDR,
   8 STAT-BUF @ 104 LDR,  9 STAT-BUF @ 112 LDR,
   5 STAT-BUF @ 96 STR,   6 STAT-BUF @ 48 STR,   7 STAT-BUF @ 56 STR,
   8 STAT-BUF @ 64 STR,   9 STAT-BUF @ 72 STR, ;

: BSTAT64 ( -- )
   1 G-POP  0 G-POP
   LBL STAT-OK !
   LBL STAT-DONE !
   HB-TARGET-LINUX? IF
      2 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,  3 0 MOVZ,
      NR-STAT64 SYS,
      9 C-CS CSET,  9 STAT-OK LABEL@ CBZ,
         STAT-DONE LABEL@ B,
      STAT-OK LABEL@ LBL,
      2 LINUX-STAT-FIX  9 0 MOVZ,
      STAT-DONE LABEL@ LBL,
      FS-SYS-PUSH-FLAG
      exit
   THEN
   HB-TARGET-MACOS? IF NR-STAT64 SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BLSTAT64 ( -- )
   1 G-POP  0 G-POP  2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,  5 0 MOVZ,
   LBL STAT-OK !
   LBL STAT-DONE !
   HB-TARGET-LINUX? IF
      2 1 0 ADDI,  1 0 0 ADDI,  0 99 MOVN,  3 AT-SYMLINK-NOFOLLOW MOVZ,
      NR-LSTAT64 SYS,
      9 C-CS CSET,  9 STAT-OK LABEL@ CBZ,
         STAT-DONE LABEL@ B,
      STAT-OK LABEL@ LBL,
      2 LINUX-STAT-FIX  9 0 MOVZ,
      STAT-DONE LABEL@ LBL,
      FS-SYS-PUSH-FLAG
      exit
   THEN
   HB-TARGET-MACOS? IF NR-LSTAT64 SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

\ fstat64 ( fd buf -- 0|-1 ): Linux's struct stat made the stat64 layout, as
\ BSTAT64 makes it.
: BFSTAT64 ( -- )
   1 G-POP  0 G-POP
   LBL STAT-OK !
   LBL STAT-DONE !
   HB-TARGET-LINUX? IF
      NR-FSTAT64 SYS,
      9 C-CS CSET,  9 STAT-OK LABEL@ CBZ,
         STAT-DONE LABEL@ B,
      STAT-OK LABEL@ LBL,
      1 LINUX-STAT-FIX  9 0 MOVZ,
      STAT-DONE LABEL@ LBL,
      FS-SYS-PUSH-FLAG
      exit
   THEN
   HB-TARGET-MACOS? IF NR-FSTAT64 SYS,  FS-SYS-PUSH  exit THEN
   ENGINE-EMIT:TARGET-UNKNOWN ;

: BGETDIRENTRIES64 ( -- )
   3 G-POP  2 G-POP  1 G-POP  0 G-POP
   NR-GETDIRENTRIES64 SYS,  FS-SYS-PUSH ;

: C-FLUSH-X9-LINE ( -- )
   9 DCCVAU,  DSB-ISH,  9 ICIVAU,  DSB-ISH,  ISB, ;

: BPATCH32 ( -- )                \ ( w addr -- ): store through the alias, cache-sync
   A G-POP  B G-POP
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,  10 11 0 STRW,
   C-FLUSH-X9-LINE ;
;package

package NPUBWIN

private

\ The copy code-publish and code-place share: CP advanced past it, x9 = len and
\ x10 = dst, its frame of 48 bytes still held.
: C-CODE-COPY ( -- )
   A G-POP  B G-POP  C G-POP     \ x9 = len, x10 = dst, x11 = src
   LBL LBL LBL {: loop:label done:label atcp:label :}
   SP SP 48 SUBI,
   A SP 8 STR,  B SP 16 STR,  C SP 24 STR,
   9 SP 8 LDR,  10 SP 16 LDR,
   10 CP CMP,  C-EQ atcp BCOND,
      s" E-SEAL-VIOLATION habu: code destination is not CP:"
      EXIT-STATUS:SEAL-VIOLATION 10 DIE-LINE-VALUE,
   atcp LBL,
   9 SP 8 LDR,  10 SP 16 LDR,  11 SP 24 LDR,
   12 0 MOVZ,                                    \ x12 = byte offset into the copy
   15 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  15 10 15 ADD,   \ x15 = dst through the alias
   loop LBL,
   12 9 CMP,  C-CS done BCOND,
   13 11 12 ADD,  14 13 0 LDRW,
   13 15 12 ADD,  14 13 0 STRW,
   12 12 4 ADDI,
   loop B,
   done LBL,
   9 SP 8 LDR,  10 SP 16 LDR,
   CP 10 9 ADD, ;

public

\ code-publish ( src dst len -- ): write a whole emission into the code arena in
\ one copy. A publication is an append: dst must equal CP or it fails closed,
\ and CP advances in the same primitive, so a throw never sees CP disagree with
\ the arena. LFLUSH walks [x9, CP) once CP has advanced.
: BCODEPUBLISH ( -- )
   C-CODE-COPY
   9 10 0 ADDI,  LFLUSH LABEL@ BL,
   SP SP 48 ADDI, ;

\ code-place ( src dst len -- ): code-publish without the flush.
: BCODEPLACE ( -- )
   C-CODE-COPY
   SP SP 48 ADDI, ;

\ code-flush ( start end -- ): LFLUSHTO over [start, end).
: BCODEFLUSH ( -- )
   A G-POP  B G-POP              \ x9 = end, x10 = start
   11 9 0 ADDI,  9 10 0 ADDI,  LFLUSHTO LABEL@ BL, ;

\ xref-retarget ( start len recidx -- ): point one record at one routine. A
\ record's first two cells (entry address, CODE-SPAN length) mean something
\ only together; patch32 pokes would tear each cell across two stores, so one
\ primitive writes both whole. Length first, then the address by STLR: a
\ reader that LDARs START sees the length that belongs to it.
: BXREFRETARGET ( -- )
   LBL LBL LBL LBL LBL {: checked:label pending:label done:label bad:label badlen:label :}
   A G-POP  B G-POP  C G-POP     \ x9 = record index, x10 = len, x11 = start
   \ The index names a live record or the one pending record, record[NDICT]; one
   \ unsigned compare also rejects a negative index.
   9 NDICT CMP,  C-HI bad BCOND,
   14 CODE-SPAN:MAX LIT64,  10 14 CMP,  C-HI badlen BCOND,  10 badlen CBZ,
   checked B,
   bad LBL,
   s" E-SEAL-VIOLATION habu: xref-retarget record index above NDICT:"
   EXIT-STATUS:SEAL-VIOLATION A DIE-LINE-VALUE,
   badlen LBL,
   s" E-SEAL-VIOLATION habu: xref-retarget length 0 or above CODE-SPAN:MAX:"
   EXIT-STATUS:SEAL-VIOLATION B DIE-LINE-VALUE,
   checked LBL,
   SP SP 32 SUBI,  30 SP 0 STR,  9 SP 8 STR,  10 SP 16 STR,  11 SP 24 STR,
   9 NDICT CMP,  C-EQ pending BCOND,
   14 XREG-RBASE DEF-OCC:PTR-CELL LDR,
   15 9 3 LSLI,  14 14 15 ADD,
   15 0 MOVZ,  15 14 8 STR,
   pending LBL,
   14 DREC MOVZ,  9 9 14 MUL,  9 DBASE 9 ADD,   \ x9 = &record[idx]
   15 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  15 9 15 ADD,   \ x15 = the record through the alias
   10 15 8 STR,
   11 15 STLR,
   9 SP 8 LDR,  9 NDICT CMP,  C-EQ done BCOND,
   EM-DEF-OCC:LISSUE LABEL@ BL,
   done LBL,
   30 SP 0 LDR,  SP SP 32 ADDI, ;

;package

package ENGINE-EMIT
: BCLOSE ( -- )
   0 G-POP  NR-CLOSE SYS, ;

: BCLOSE-RC ( -- )
   0 G-POP  NR-CLOSE SYS,  SYS-PUSH ;

: BRBASE ( -- )
   9 XREG-RBASE RBASE-CELL LDR,  9 G-PUSH ;

: BCALLABLE ( -- )
   LBL {: old:label :}
   A CP CMP,  C-CC old BCOND,  ISB,
   old LBL, ;

\ A reading quotation is its record's address with bit 63 set: x4 := the
\ record, x9 := its code (cell 0); a plain one passes untouched. No code from
\ these pops to their BLR writes x4.
: BRECORD ( -- )
   LBL {: plain:label :}
   A 0 CMPI,  C-PL plain BCOND,
   4 A $7FFFFFFFFFFFFFFF ANDI,  A 4 0 LDR,
   plain LBL, ;

: BEXEC ( -- )
   A G-POP  BRECORD  BCALLABLE
   SP SP 16 SUBI,  30 SP 0 STR,  A EXEC-BLR,  30 SP 0 LDR,  SP SP 16 ADDI, ;

\ execute-floor ( xt -- flag ): run the xt, then flag whether it left XDS below
\ the base in S0-CELL, the comparison the interpreter's post-token depth floor
\ makes. Below the base, XDS is reset to the base before the flag is pushed, so
\ the push lands at the base and not in the low guard page. The FPRIM frame
\ holds the caller's x30 across the BLR.
: BEXECFLOOR ( -- )
   LBL LBL {: above:label old:label :}
   A G-POP  A CP CMP,  C-CC old BCOND,  ISB,
   old LBL,  A EXEC-BLR,
   B 0 MOVZ,
   A XREG-RBASE S0-CELL LDR,  XDS A CMP,  C-CS above BCOND,
      XDS A 0 ADDI,  B 0 MOVN,
   above LBL,
   B G-PUSH ;

public
\ Wherever a definition ends, published or abandoned, its locals, block depth
\ and raw state clear with their token marks: no later one or image holds them.
: C-CLEAR-LOCALS ( -- )
   9 0 MOVZ,
   9 XREG-RBASE LOCN-CELL STR,  9 XREG-RBASE CAPDEPTH-CELL STR,  9 XREG-RBASE RAWNEXT-CELL STR,
   9 XREG-RBASE TOKLOCN-CELL STR,  9 XREG-RBASE TOKDEPTH-CELL STR,  9 XREG-RBASE TOKRAW-CELL STR, ;

\ Definition state only: a Habu catch that survived the engine's BTHROW still owns
\ the handler, return and loop stacks that receive the error.
: EM-ABORT-COMPILE-STATE ( -- )
   9 0 MOVZ,
   9 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL STR,
   9 XREG-RBASE VSP-CELL STR,
   9 XREG-RBASE BODYLEN-CELL STR,  9 XREG-RBASE EXITH-CELL STR,
   9 XREG-RBASE PEND-CELL STR,  9 XREG-RBASE CMM-CELL STR,
   9 0 MOVZ,
   9 XREG-RBASE TSIG-A-CELL STR,   9 XREG-RBASE TSIG-U-CELL STR,
   9 XREG-RBASE TCSIG-A-CELL STR,  9 XREG-RBASE TCSIG-U-CELL STR,
   9 XREG-RBASE CRSIG-A-CELL STR,  9 XREG-RBASE CRSIG-U-CELL STR,
   9 XREG-RBASE DOESB-CELL STR,  9 XREG-RBASE CLAUSE-CELL STR,
   9 XREG-RBASE TRUSTED-CELL STR,
   C-CLEAR-LOCALS ;
private

: BHOMES-SAVE ( -- )
   ENGINE-GPR:A64-HOMES 0 do
      ENGINE-GPR:A64-HOME0 i +  dup 1+  SP  STACK-ABI:CATCH-HOMES i cells +  STP,
   2 +loop ;

: BHOMES-LOAD ( -- )
   ENGINE-GPR:A64-HOMES 0 do
      ENGINE-GPR:A64-HOME0 i +  dup 1+  11  STACK-ABI:CATCH-HOMES i cells +  LDP,
   2 +loop ;

\ catch ( xt -- exc ): a STACK-ABI:CATCH-BYTES handler frame chained through
\ HND-CELL saves the caller's execution frame: 0 prev-HND | 8 data-sp(x19) |
\ 16 machine-sp | 24 resume-pc | 32 link | 40 saved-RSP | 48 saved-LOOPSP, then
\ the STACK-ABI:CATCH-PEND cells. A return branches to CATCH-PUSH with x9 = 0; a
\ throw resumes at CATCH-RES with the code in x9, the saved PEND-CELL in x14 and
\ the frame unlinked below SP. CATCH-RES clears FAULT-MARK-CELL, as a delivered
\ memory fault ends at its catch, and abandons a definition opened since the
\ catch began, keeping one open before it. Its caller places CATCH-PUSH.
: BCATCH-RUN ( -- )
   LBL {: kept:label :}
   LBL CATCH-RES !
   LBL CATCH-PUSH !
   A G-POP  BRECORD  BCALLABLE
   SP SP STACK-ABI:CATCH-BYTES SUBI,
   30 SP 32 STR,
   11 XREG-RBASE HND-CELL LDR,  11 SP 0 STR,
   19 SP 8 STR,
   13 SP STACK-ABI:CATCH-BYTES ADDI,  13 SP 16 STR,
   12 CATCH-RES LABEL@ ADR,  12 SP 24 STR,
   11 XREG-RBASE RSP-CELL LDR,     11 SP 40 STR,
   11 XREG-RBASE LOOPSP-CELL LDR,  11 SP 48 STR,
   11 XREG-RBASE PEND-CELL LDR,  11 SP STACK-ABI:CATCH-PEND STR,
   11 XREG-RBASE STACK-ABI:BASE-CELL LDR,  11 SP STACK-ABI:CATCH-BASE STR,
   11 XREG-RBASE STACK-ABI:CAP-CELL LDR,  11 SP STACK-ABI:CATCH-CAP STR,
   11 XREG-RBASE GENIO-ABI:BUSY-CELL LDR,  11 SP STACK-ABI:CATCH-BUSY STR,
   11 XREG-RBASE GENIO-ABI:ACTIVE-CELL LDR,  11 SP STACK-ABI:CATCH-ACTIVE STR,
   ENGINE-GPR:A64-INDEX SP STACK-ABI:CATCH-IDX STR,
   ENGINE-GPR:A64-FRAME SP STACK-ABI:CATCH-FP STR,
   BHOMES-SAVE
   14 SP 0 ADDI,  14 XREG-RBASE HND-CELL STR,
   9 EXEC-BLR,
   11 SP 0 LDR,  11 XREG-RBASE HND-CELL STR,
   30 SP 32 LDR,  SP SP STACK-ABI:CATCH-BYTES ADDI,
   9 0 MOVZ,  CATCH-PUSH LABEL@ B,
   CATCH-RES LABEL@ LBL,
   31 XREG-RBASE FAULT-MARK-CELL STR,
   10 XREG-RBASE PEND-CELL LDR,  10 kept CBZ,
   10 14 CMP,  C-EQ kept BCOND,
   10 9 0 ADDI,  EM-ABORT-COMPILE-STATE  9 10 0 ADDI,   \ it clobbers x9, the code
   kept LBL, ;

private
\ The unwind of a throw whose code is in x9: to the nearest catch handler.
: BTHROW-UNWIND ( -- )
   LBL THROW-NOH !
   11 XREG-RBASE HND-CELL LDR,                                      \ x11 = nearest handler
   11 THROW-NOH LABEL@ CBZ,
   14 11 STACK-ABI:CATCH-BASE LDR,
   19 11 8 LDR,
   14 XREG-RBASE STACK-ABI:BASE-CELL STR,
   14 11 STACK-ABI:CATCH-PEND LDR,
   10 11 STACK-ABI:CATCH-CAP LDR,  10 XREG-RBASE STACK-ABI:CAP-CELL STR,
   10 11 STACK-ABI:CATCH-BUSY LDR,  10 XREG-RBASE GENIO-ABI:BUSY-CELL STR,
   10 11 STACK-ABI:CATCH-ACTIVE LDR,  10 XREG-RBASE GENIO-ABI:ACTIVE-CELL STR,
   10 11 40 LDR,  10 XREG-RBASE RSP-CELL STR,
   10 11 48 LDR,  10 XREG-RBASE LOOPSP-CELL STR,
   ENGINE-GPR:A64-INDEX 11 STACK-ABI:CATCH-IDX LDR,
   10 11 0 LDR,  10 XREG-RBASE HND-CELL STR,
   SWITCH-FP 11 STACK-ABI:CATCH-FP LDR,  SWITCH-LINK 11 32 LDR,
   SWITCH-PC 11 24 LDR,  13 11 16 LDR,
   LSWITCH LABEL@ B,
   THROW-NOH LABEL@ LBL,
     LBL THROW-NOREC-FB !  LBL THROW-NOREC-FB2 !
   10 XREG-RBASE UNCGH-CELL LDR,  10 THROW-NOREC-FB LABEL@ CBZ, \ reporter installed? branch with x9 = code
   10 BR,                                                 \ LUNCAUGHT (habu2.f): rc-map + report out-of-range codes
   THROW-NOREC-FB LABEL@ LBL,                             \ pre-install boot fallback: silent but never masked
   0 9 0 ADDI,                                            \ code in [1,255] is kernel-representable: exit(code)
   9 1 CMPI,    C-LT THROW-NOREC-FB2 LABEL@ BCOND,
   9 255 CMPI,  C-GT THROW-NOREC-FB2 LABEL@ BCOND,
   OS-EXIT,
   THROW-NOREC-FB2 LABEL@ LBL,  0 EXIT-STATUS:UNCAUGHT MOVZ,  OS-EXIT, ;

\ Adds 1 to THROWS-CELL, at each entry that begins a throw. It leaves the new
\ count in x10.
: BTHROW-COUNT ( -- )
   10 XREG-RBASE THROWS-CELL LDR,  10 10 1 ADDI,  10 XREG-RBASE THROWS-CELL STR, ;

public
\ BTHROW ( code -- ): unwind to the nearest catch handler with the code as is.
: BTHROW ( -- )  A G-POP  BTHROW-COUNT  BTHROW-UNWIND ;

\ The fault entry: the crash handler resumes a faulting thread here with the
\ code in x9, reaching it with ADR, so it sits next to the handler.
: EMIT-FAULT-REC ( -- )
   LBL {: end:label :}
   s" (LFAULTREC)" LFAULTREC LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LFAULTREC LABEL@ LBL,  BTHROW-COUNT  BTHROW-UNWIND
   end LBL, ;

\ Every throw that reaches a catch ends here, the only code that moves sp, x29
\ and x30 to the catcher's and loads x21 to x24 back; x11 is its catch frame.
\ First, while PLACE-STAMP names this throw and it has a chain (CHAIN-N >= 0),
\ it appends to the chain the return address of each frame record from x29 up
\ to the catch frame, the records the switch unwinds, before anything
\ overwrites them. A `throw` that begins a throw has its own record first, its
\ return address the place. It writes x0, x1, x16 and x17, which no catcher
\ reads.
: EMIT-THROW-SWITCH ( -- )
   LBL LBL LBL {: walk:label stop:label done:label :}
   LSWITCH LABEL@ LBL,
   16 XREG-RBASE PLACE-STAMP-CELL LDR,  17 XREG-RBASE THROWS-CELL LDR,
   16 17 CMP,  C-NE done BCOND,
   17 XREG-RBASE CHAIN-N-CELL LDR,  17 0 CMPI,  C-LT done BCOND,
   16 ENGINE-GPR:A64-FRAME 0 ADDI,
   walk LBL,
   16 11 CMP,  C-CS stop BCOND,
   0 16 8 LDR,
   1 17 CHAIN-HALF 1 - ANDI,  1 1 CHAIN-HALF ORRI,  17 CHAIN-HALF CMPI,
   1 17 1 C-LT CSEL,
   1 1 3 LSLI,  1 1 XREG-RBASE ADD,  0 1 CHAIN-CELL STR,
   17 17 1 ADDI,
   0 16 0 LDR,  0 16 CMP,  C-LS stop BCOND,
   16 0 0 ADDI,  walk B,
   stop LBL,
   17 XREG-RBASE CHAIN-N-CELL STR,
   done LBL,
   BHOMES-LOAD
   SP 13 0 ADDI,  ENGINE-GPR:A64-FRAME SWITCH-FP 0 ADDI,  30 SWITCH-LINK 0 ADDI,
   SWITCH-PC BR,
   LSWITCHED LABEL@ LBL, ;

private
\ The `throw` primitive: a code of 0 throws -9854, E-THROW-ZERO, so a catch
\ answers 0 only for a body that returned. Unless a throw on stamped this
\ throw already, it begins a chain: PLACE-STAMP := the throw's number and
\ CHAIN-N := 0, so the switch reads its frame record first, whose return
\ address into its caller is the throw's place. It writes x11.
: BTHROW-NONZERO ( -- )
   LBL LBL {: nonzero:label moved:label :}
   A G-POP  A nonzero CBNZ,  A -9854 LIT64,
   nonzero LBL,  BTHROW-COUNT
   11 XREG-RBASE PLACE-STAMP-CELL LDR,  11 10 CMP,  C-EQ moved BCOND,
   10 XREG-RBASE PLACE-STAMP-CELL STR,  31 XREG-RBASE CHAIN-N-CELL STR,
   moved LBL,  BTHROW-UNWIND ;

\ Throws on the code in x9 that a catch frame took, for a primitive that has
\ popped that frame: it keeps the throw count, so a record the code carried
\ stays with it.
: BRETHROW ( -- )  BTHROW-UNWIND ;

\ BCATCH-FORWARD sits at CATCH-RES with the code in x9. With HALT-UNWIND-CELL
\ clear the code is delivered as always. Set, a TASK:HALT is unwinding the task:
\ while a frame remains below this one (HND nonzero) this is an inner catch,
\ which rethrows the code at once and never delivers it, so no code after a
\ `catch` observes a halt; the task's root catch (HND 0) clears the cell and
\ delivers the code, so the runner ends the task.
: BCATCH-FORWARD ( -- )
   LBL LBL {: inner:label keep:label :}
   10 XREG-RBASE HALT-UNWIND-CELL LDR,  10 keep CBZ,
   10 XREG-RBASE HND-CELL LDR,  10 inner CBNZ,
   10 XREG-RBASE HALT-UNWIND-CELL STR,                 \ the root: x10 = HND = 0 clears it
   keep B,
   inner LBL,  BTHROW-UNWIND
   keep LBL, ;

\ A catch that leaves its code in x9 and does not forward a halt, for the body
\ and cleanup of finally and c2-invoke, which take the halt into their own frame
\ and resume it after their cleanup.
: BCATCH-HELD ( -- )
   BCATCH-RUN  CATCH-PUSH LABEL@ LBL, ;

public
: BCATCH ( -- )
   BCATCH-RUN  BCATCH-FORWARD  CATCH-PUSH LABEL@ LBL,  9 G-PUSH ;

private
\ `allot` hands out zeroed space. Fresh DATA pages are zero, so a positive
\ count zeroes only the part of [old DP, new DP) below the release high-water,
\ the space a lowered DP gave back; above it nothing has been handed out, and
\ the pages a large allot reserves stay untouched. A negative count raises the
\ high-water instead.
: BALLOT ( -- )
   LBL LBL LBL LBL {: grow:label zero:label store:label no-owner:label :}
   s" E-TASK-COMPILE" s" allot" B-TASK-GUARD
   A G-POP  7 XREG-RBASE 0 LDR,  7 7 A ADD,  7 DP-CHECK
   A 0 CMPI,  C-GE grow BCOND,
   RECORD-OPEN,  SP SP 16 SUBI,  7 SP 0 STR,
   CHECKER-OWNER-ABI:DP-CUT-OFF no-owner DECL-OWNER:TARGET
   9 7 XREG-RBASE SUB,  9 G-PUSH  11 BLR,
   no-owner LBL,
   7 SP 0 LDR,  SP SP 16 ADDI,  RECORD-CLOSE,
   7 10 11 DP-LOWER,  store B,
   grow LBL,
   10 7 A SUB,                                     \ x10 = old DP
   11 XREG-RBASE DPHW-CELL LDR,  11 11 XREG-RBASE ADD,  11 7 CMP,  11 11 7 C-LS CSEL,  \ x11 = min(high-water, new DP)
   zero LBL,  10 11 CMP,  C-CS store BCOND,
      31 10 0 STRB,  10 10 1 ADDI,  zero B,
   store LBL,
   7 XREG-RBASE 0 STR,
   RET, ;

\ Selection takes the exact record a resolver has already borrowed. Validate
\ its region, stride and published bound before consulting the owner mapping.
: BDEFSELECT ( -- )
   LBL LBL {: bad:label done:label :}
   9 G-POP
   9 DBASE CMP,  C-CC bad BCOND,
   10 9 DBASE SUB,  11 DREC MOVZ,
   12 10 11 UDIV,  13 12 11 MUL,
   10 13 CMP,  C-NE bad BCOND,
   12 NDICT CMP,  C-CS bad BCOND,
   14 XREG-RBASE DEF-OCC:PTR-CELL LDR,
   13 12 3 LSLI,  13 14 13 ADD,  13 13 8 LDR,
   13 bad CBZ,
   12 G-PUSH  13 G-PUSH  done B,
   bad LBL,
   9 DEF-OCC:E-SELECT LIT64,  9 G-PUSH  BTHROW
   done LBL, ;

\ A slot is a locator only. Equality with a nonzero issued occurrence is
\ checked before any byte of its record is read.
: BDEFRESOLVE ( -- )
   LBL LBL {: stale:label done:label :}
   10 G-POP  9 G-POP
   10 stale CBZ,
   9 NDICT CMP,  C-CS stale BCOND,
   11 XREG-RBASE DEF-OCC:PTR-CELL LDR,
   12 9 3 LSLI,  12 11 12 ADD,  12 12 8 LDR,
   12 10 CMP,  C-NE stale BCOND,
   11 DREC MOVZ,  9 9 11 MUL,  9 DBASE 9 ADD,
   9 G-PUSH  done B,
   stale LBL,
   9 DEF-OCC:E-STALE LIT64,  9 G-PUSH  BTHROW
   done LBL, ;

: REWIND-SAVE ( -- )
   RECORD-OPEN,  SP SP 144 SUBI,
   18 0 ?do i SP i cells STR, loop ;

\ LREWIND-CP: x9 = the CP being set. LREWIND-NDICT: x9 = the ndict being set,
\ below NDICT. Each keeps x0-x17 and x30; a zero REWIND-CELL calls nothing.
: EMIT-REWIND ( -- )
   LBL LBL LBL {: tail:label out:label end:label :}
   s" (REWIND-CP)" EM-DEF-OCC:LREWIND-CP LABEL@ LABEL>N EM-DEF-OCC:LREWIND-NDICT LABEL@ LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   s" (REWIND-NDICT)" EM-DEF-OCC:LREWIND-NDICT LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EM-DEF-OCC:LREWIND-CP LABEL@ LBL,
   REWIND-SAVE
   10 NDICT 0 ADDI,  tail B,
   EM-DEF-OCC:LREWIND-NDICT LABEL@ LBL,
   REWIND-SAVE
   10 9 0 ADDI,  9 CP 0 ADDI,
   tail LBL,
   11 PROVIDED-XT:REWIND-CELL ABI-WORD,  11 11 0 LDR,
   11 out CBZ,
   9 G-PUSH  10 G-PUSH  11 BLR,
   out LBL,
   18 0 ?do i SP i cells LDR, loop
   SP SP 144 ADDI,  RECORD-CLOSE,  RET,
   end LBL, ;

\ A permitted CP rewind can release the tail of a still published code span.
\ Retire each affected slot before those bytes are reusable. Namespace records
\ contain WIDs in their first two cells and have no code span.
: EMIT-DEF-OCC-RECLAIM ( -- )
   LBL LBL LBL LBL {: loop:label next:label span:label done:label :}
   LBL {: end:label :}
   s" (DEF-OCC-RECLAIM)" EM-DEF-OCC:LRECLAIM LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EM-DEF-OCC:LRECLAIM LABEL@ LBL,
   RECORD-OPEN,
   EM-DEF-OCC:LREWIND-CP LABEL@ BL,
   RECORD-CLOSE,
   10 0 MOVZ,
   loop LBL,
      10 NDICT CMP,  C-CS done BCOND,
      11 DREC MOVZ,  11 10 11 MUL,  11 DBASE 11 ADD,
      12 11 40 LDR,  13 WL:RETIRED invert MOVN,
      12 13 CMP,  C-EQ span BCOND,
      12 0 CMPI,  C-LT next BCOND,                          \ a package record, live or retired
   span LBL,
      13 11 0 LDR,  13 CP CMP,  C-CS next BCOND,
      14 11 8 LDR,
      15 13 14 ADD,
      15 9 CMP,  C-LS next BCOND,
      12 XREG-RBASE DEF-OCC:PTR-CELL LDR,
      14 10 3 LSLI,  12 12 14 ADD,
      14 0 MOVZ,  14 12 8 STR,
   next LBL,
      10 10 1 ADDI,  loop B,
   done LBL,  RET,
   end LBL, ;

\ Pop B-EVAL-CLOSED's frame: the text's stack (x11) back to the pool, the
\ caller's extent and cursor back in force.
: CLOSED-LEAVE ( -- )
   11 SP 24 LDR,
   12 XREG-RBASE CLOSED-FREE-CELL LDR,  12 11 0 STR,  11 XREG-RBASE CLOSED-FREE-CELL STR,
   12 SP 0 LDR,  12 XREG-RBASE STACK-ABI:BASE-CELL STR,
   12 SP 8 LDR,  12 XREG-RBASE STACK-ABI:CAP-CELL STR,
   XDS SP 16 LDR,
   SP SP 32 ADDI, ;

\ evaluate-closed ( str -- ): the text runs on a guarded stack of its own
\ from the CLOSED-FREE-CELL pool; this frame holds the caller's base, capacity
\ and cursor at [0] [8] [16] and the text's stack at [24], which CLOSED-LEAVE
\ reads. PROVIDED-XT:EVALUATE-CLOSED-CELL's word runs the text under this
\ frame's catch and rejects a text that leaves cells; the frame gives the
\ stack back, then throws what the word threw again through BRETHROW.
: B-EVAL-CLOSED ( -- )
   LBL LBL LBL {: have:label take:label done:label :}
   s" E-TASK-COMPILE" s" evaluate-closed" B-TASK-GUARD
   B G-POP  A G-POP                                  \ x10 = u, x9 = a
   SP SP 32 SUBI,
   11 XREG-RBASE STACK-ABI:BASE-CELL LDR,  11 SP 0 STR,
   12 XREG-RBASE STACK-ABI:CAP-CELL LDR,  12 SP 8 STR,
   XDS SP 16 STR,
   13 XREG-RBASE CLOSED-FREE-CELL LDR,  13 have CBNZ,
   11 9 0 ADDI,                                      \ a waits in x11: the map never writes x10 or x11
   STACK-ABI:PAGE-BYTES 13 STACK-GUARD:EMIT-MAP
   9 11 0 ADDI,
   take B,
   have LBL,
   12 13 0 LDR,  12 XREG-RBASE CLOSED-FREE-CELL STR,       \ an idle stack's first cell links the next
   take LBL,
   13 SP 24 STR,
   13 XREG-RBASE STACK-ABI:BASE-CELL STR,
   12 STACK-ABI:PAGE-BYTES LIT64,  12 XREG-RBASE STACK-ABI:CAP-CELL STR,
   XDS 13 0 ADDI,
   12 XREG-RBASE PROVIDED-XT:EVALUATE-CLOSED-CELL LDR,
   9 G-PUSH  10 G-PUSH  12 G-PUSH                    \ a u for the cell's word, under its xt
   BCATCH-RUN
   CATCH-PUSH LABEL@ LBL,                            \ x9 = the code, 0 on return
   CLOSED-LEAVE  9 done CBZ,
   BRETHROW
   done LBL, ;

\ source-file-run ( xt -- ): run a file's unit on a pool stack and rethrow
\ what it throws; the unit checks the cells the file leaves.
: B-SOURCE-FILE-RUN ( -- )
   LBL LBL LBL LBL
      {: have:label take:label caught:label done:label :}
   s" E-TASK-COMPILE" s" source-file-run" B-TASK-GUARD
   A G-POP  BCALLABLE
   \ The child uses a fresh guarded stack; retain the parent action's stack
   \ interval after the loader consumed its arguments and before that swap.
   SP SP 32 SUBI,
   11 XREG-RBASE STACK-ABI:BASE-CELL LDR,  11 SP 0 STR,
   12 XREG-RBASE STACK-ABI:CAP-CELL LDR,   12 SP 8 STR,
   XDS SP 16 STR,
   9 SP 24 STR,
   13 XREG-RBASE CLOSED-FREE-CELL LDR,  13 have CBNZ,
   STACK-ABI:PAGE-BYTES 13 STACK-GUARD:EMIT-MAP
   take B,
   have LBL,
   12 13 0 LDR,  12 XREG-RBASE CLOSED-FREE-CELL STR,
   take LBL,
   9 SP 24 LDR,  13 SP 24 STR,
   13 XREG-RBASE STACK-ABI:BASE-CELL STR,
   12 STACK-ABI:PAGE-BYTES LIT64,  12 XREG-RBASE STACK-ABI:CAP-CELL STR,
   XDS 13 0 ADDI,
   \ Same handler shape as BCATCH, `caught` clearing FAULT-MARK-CELL as
   \ CATCH-RES does, but do not push its status on the callback's stack: the
   \ clean callback may have filled that stack exactly. It reads no
   \ HALT-UNWIND-CELL: a task never reaches it, B-TASK-GUARD above exits on a
   \ task's thread.
   SP SP STACK-ABI:CATCH-BYTES SUBI,
   30 SP 32 STR,
   11 XREG-RBASE HND-CELL LDR,  11 SP 0 STR,
   19 SP 8 STR,
   13 SP STACK-ABI:CATCH-BYTES ADDI,  13 SP 16 STR,
   12 caught ADR,  12 SP 24 STR,
   11 XREG-RBASE RSP-CELL LDR,     11 SP 40 STR,
   11 XREG-RBASE LOOPSP-CELL LDR,  11 SP 48 STR,
   11 XREG-RBASE STACK-ABI:BASE-CELL LDR,  11 SP STACK-ABI:CATCH-BASE STR,
   11 XREG-RBASE STACK-ABI:CAP-CELL LDR,  11 SP STACK-ABI:CATCH-CAP STR,
   11 XREG-RBASE GENIO-ABI:BUSY-CELL LDR,  11 SP STACK-ABI:CATCH-BUSY STR,
   11 XREG-RBASE GENIO-ABI:ACTIVE-CELL LDR,  11 SP STACK-ABI:CATCH-ACTIVE STR,
   ENGINE-GPR:A64-INDEX SP STACK-ABI:CATCH-IDX STR,
   ENGINE-GPR:A64-FRAME SP STACK-ABI:CATCH-FP STR,
   BHOMES-SAVE
   14 SP 0 ADDI,  14 XREG-RBASE HND-CELL STR,
   9 EXEC-BLR,
   11 SP 0 LDR,  11 XREG-RBASE HND-CELL STR,
   30 SP 32 LDR,  SP SP STACK-ABI:CATCH-BYTES ADDI,
   9 0 MOVZ,
   caught LBL,
   31 XREG-RBASE FAULT-MARK-CELL STR,
   11 SP 24 LDR,
   12 XREG-RBASE CLOSED-FREE-CELL LDR,  12 11 0 STR,  11 XREG-RBASE CLOSED-FREE-CELL STR,
   12 SP 0 LDR,  12 XREG-RBASE STACK-ABI:BASE-CELL STR,
   12 SP 8 LDR,  12 XREG-RBASE STACK-ABI:CAP-CELL STR,
   XDS SP 16 LDR,  SP SP 32 ADDI,
   9 done CBZ,
   BRETHROW
   done LBL, ;

\ The DATA cells a hold keeps beside the code, each with its slot at off: the
\ text's span and origin, and the FAULT- cells, from which reason.f TEXT$ writes
\ a memory fault's address and word.
: HELD-EACH ( n [ n n -- ] -- ) {: off:n copy :}
   REASON-ABI:TEXT-A-OFF off copy execute
   REASON-ABI:TEXT-U-OFF off 8 + copy execute
   TEXT-ORIGIN-CELL off 16 + copy execute
   FAULT-THROW-CELL off 24 + copy execute
   FAULT-ADDRESS-CELL off 32 + copy execute
   FAULT-AT-CELL off 40 + copy execute
   FAULT-OWNER-CELL off 48 + copy execute ;

: HOLD-CELL ( n n -- ) {: cell:n at:n :}
   10 XREG-RBASE cell LDR,  10 SP at STR, ;

: GIVE-CELL ( n n -- ) {: cell:n at:n :}
   12 SP at LDR,  12 XREG-RBASE cell STR, ;

\ At the body's throw landing, code x9 and the frame's held slots at SP+off,
\ CODE then HELD-EACH's: when the throw states or carries a text of x9
\ (rejection.f NO-TEXT?'s rule), keeps the cells there and counts one more
\ hold, else zeroes the held CODE. It writes x10, x12.
: BHOLD-TEXT ( n -- ) {: off:n :}
   LBL LBL {: none:label done:label :}
   10 XREG-RBASE REASON-ABI:CODE-OFF LDR,  10 9 CMP,  C-NE none BCOND,
   9 none CBZ,
   10 XREG-RBASE TEXT-STAMP-CELL LDR,  12 XREG-RBASE THROWS-CELL LDR,
   10 12 CMP,  C-NE none BCOND,
   9 SP off STR,
   off 8 + [: HOLD-CELL ;] HELD-EACH
   10 XREG-RBASE HOLDS-CELL LDR,  10 10 1 ADDI,  10 XREG-RBASE HOLDS-CELL STR,
   done B,
   none LBL,  31 SP off STR,
   done LBL, ;

\ The body's catch, holding its throw's text at SP+off (BHOLD-TEXT); the
\ landing runs only for a throw.
: BCATCH-HOLDING ( n -- )
   BCATCH-RUN  BHOLD-TEXT  CATCH-PUSH LABEL@ LBL, ;

\ With a nonzero code x9 going on and a text held at SP+off, puts the cells back
\ with TEXT-STAMP the kept count x11 and counts one hold fewer. Its caller tests
\ x9: a halt goes on with code 0 from a frame that holds nothing. It writes x12.
: BGIVE-TEXT ( n -- ) {: off:n :}
   LBL {: done:label :}
   12 SP off LDR,  12 done CBZ,
   12 XREG-RBASE REASON-ABI:CODE-OFF STR,
   off 8 + [: GIVE-CELL ;] HELD-EACH
   11 XREG-RBASE TEXT-STAMP-CELL STR,
   12 XREG-RBASE HOLDS-CELL LDR,  12 12 1 SUBI,  12 XREG-RBASE HOLDS-CELL STR,
   done LBL, ;

\ Counts a new throw for the code to go on and moves to it each stamp that is x11,
\ the count when that code landed. It writes x10, x12.
: BFINALLY-COUNT ( -- )
   12 XREG-RBASE THROWS-CELL LDR,  12 12 1 ADDI,  12 XREG-RBASE THROWS-CELL STR,
   10 XREG-RBASE STAMP-CELL LDR,  10 11 CMP,  10 12 10 C-EQ CSEL,  10 XREG-RBASE STAMP-CELL STR,
   10 XREG-RBASE TEXT-STAMP-CELL LDR,  10 11 CMP,  10 12 10 C-EQ CSEL,
   10 XREG-RBASE TEXT-STAMP-CELL STR,
   10 XREG-RBASE PLACE-STAMP-CELL LDR,  10 11 CMP,  10 12 10 C-EQ CSEL,
   10 XREG-RBASE PLACE-STAMP-CELL STR, ;

\ finally ( body cleanup -- ). Frame: [0] cleanup | [8] the body's code | [16] the halt its throw carried, set again
\ once the cleanup ends or halts | [24] the throw count when [8] was stored | [32] the held CODE, 0 for none |
\ [40..96] HELD-EACH's cells. A cleanup's nonzero code goes to [8] only when [8] is 0: a return or a PAUSE halt,
\ and then [32] is 0. The body's throw holds its text in [32..96] (BHOLD-TEXT) while the cleanup runs, which the
\ code going on takes back (BGIVE-TEXT) before the frame pops. The code goes on as a new throw (BFINALLY-COUNT).
: BFINALLY ( -- )
   LBL LBL LBL LBL LBL {: keep:label calm:label throw:label given:label pop:label :}
   LBL FINALLY-DONE !
   A G-POP  BCALLABLE
   SP SP 96 SUBI,  9 SP 0 STR,
   32 BCATCH-HOLDING
   9 SP 8 STR,  10 XREG-RBASE THROWS-CELL LDR,  10 SP 24 STR,
   10 XREG-RBASE HALT-UNWIND-CELL LDR,  10 SP 16 STR,
   10 0 MOVZ,  10 XREG-RBASE HALT-UNWIND-CELL STR,
   9 SP 0 LDR,  9 G-PUSH  BCATCH-HELD
   9 keep CBZ,  10 SP 8 LDR,  10 keep CBNZ,
   9 SP 8 STR,  10 XREG-RBASE THROWS-CELL LDR,  10 SP 24 STR,  31 SP 32 STR,
   keep LBL,
   10 XREG-RBASE HALT-UNWIND-CELL LDR,  10 calm CBZ,
   10 SP 16 STR,
   calm LBL,
   9 SP 8 LDR,  10 SP 16 LDR,  11 SP 24 LDR,
   10 XREG-RBASE HALT-UNWIND-CELL STR,                 \ the halt taken, 0 when none
   10 throw CBNZ,
   9 pop CBZ,
   throw LBL,
   9 given CBZ,  32 BGIVE-TEXT
   given LBL,  SP SP 96 ADDI,
   BFINALLY-COUNT  BRETHROW
   pop LBL,  SP SP 96 ADDI,
   FINALLY-DONE LABEL@ LBL, ;

\ c2-invoke ( body cleanup finish -- ): both calls have independent handlers.
\ The finisher sees the selected code while the body's results are still live;
\ a nonzero code is rethrown before compiled code reloads them.
\ Frame: [0] cleanup | [8] finisher | [16] code | [24] halt | [32] the throw count
\ when [16] was stored | [40] the held CODE, 0 for none | [48..104] HELD-EACH's
\ cells | [104] unused. The cleanup's nonzero code goes to [16] only
\ when [16] is 0, and then [40] is 0. A halt is taken and resumed as BFINALLY does,
\ one begun inside the cleanup included, and the finisher runs with the cell clear.
\ The body's throw holds its text in [40..104] as BFINALLY's does, taken back
\ before the finisher runs, which can throw past this frame (TASK:HALT-UNWIND).
\ The code goes on as a new throw (BFINALLY-COUNT).
: BC2-INVOKE ( -- )
   LBL LBL LBL {: calm:label throw:label given:label :}
   LBL C2-INVOKE-DONE !
   LBL C2-INVOKE-CLEAN !
   A G-POP  10 A 0 ADDI,
   A G-POP
   SP SP 112 SUBI,  A SP 0 STR,  10 SP 8 STR,
   40 BCATCH-HOLDING
   9 SP 16 STR,  10 XREG-RBASE THROWS-CELL LDR,  10 SP 32 STR,
   10 XREG-RBASE HALT-UNWIND-CELL LDR,  10 SP 24 STR,
   10 0 MOVZ,  10 XREG-RBASE HALT-UNWIND-CELL STR,
   9 SP 0 LDR,  9 G-PUSH  BCATCH-HELD
   9 C2-INVOKE-CLEAN LABEL@ CBZ,  10 SP 16 LDR,  10 C2-INVOKE-CLEAN LABEL@ CBNZ,
   9 SP 16 STR,  10 XREG-RBASE THROWS-CELL LDR,  10 SP 32 STR,  31 SP 40 STR,
   C2-INVOKE-CLEAN LABEL@ LBL,
   10 XREG-RBASE HALT-UNWIND-CELL LDR,  10 calm CBZ,
   10 SP 24 STR,
   10 0 MOVZ,  10 XREG-RBASE HALT-UNWIND-CELL STR,
   calm LBL,
   9 SP 16 LDR,  9 given CBZ,
   11 SP 32 LDR,  40 BGIVE-TEXT
   given LBL,  9 G-PUSH
   9 SP 8 LDR,  BRECORD  BCALLABLE  9 EXEC-BLR,
   9 SP 16 LDR,  10 SP 24 LDR,  11 SP 32 LDR,  SP SP 112 ADDI,
   10 XREG-RBASE HALT-UNWIND-CELL STR,                 \ the halt taken, 0 when none
   10 throw CBNZ,
   9 C2-INVOKE-DONE LABEL@ CBZ,
   throw LBL,
   BFINALLY-COUNT  BRETHROW
   C2-INVOKE-DONE LABEL@ LBL, ;

\ (R base bound value[W] callback W bytes align frame) -> (R base bytes
\ callback) on INIT-OPEN's PENDING frame: validate all, arm LIVE, then store.
: BC2-INIT-STOW ( -- )
   LBL LBL LBL {: bad:label copy:label done:label :}
   9 G-POP   10 G-POP   11 G-POP   12 G-POP   13 G-POP
   12 0 CMPI, C-LE bad BCOND,
   11 0 CMPI, C-LE bad BCOND,
   10 8 CMPI, C-NE bad BCOND,
   15 12 3 LSLI,  11 15 CMP, C-NE bad BCOND,
   14 XDS 15 SUB,  14 14 16 SUBI,
   16 14 0 LDR,  17 14 8 LDR,
   16 0 CMPI, C-EQ bad BCOND,
   15 16 7 ANDI,  15 bad CBNZ,
   17 11 CMP, C-LT bad BCOND,
   15 9 0 LDR,  15 1 CMPI, C-NE bad BCOND,
   16 9 16 STR,  11 9 24 STR,  17 9 40 STR,
   15 2 MOVZ,  15 9 0 STR,
   copy LBL,
      14 G-POP
      15 12 1 SUBI,  15 15 3 LSLI,  15 16 15 ADD,
      14 15 0 STR,
      12 12 1 SUBI,  12 copy CBNZ,
   14 G-POP  11 G-PUSH  13 G-PUSH  done B,
   bad LBL,
   9 -6101 LIT64,  9 G-PUSH  BTHROW
   done LBL, ;

\ (R base bound count seed[W] callback W stride align frame) ->
\ (R base count callback). One frame owns and clears count * stride bytes.
: BC2-RECORDS-STOW ( -- )
   LBL LBL LBL LBL LBL LBL LBL
   {: bad:label seed:label first:label copy:label cell-copy:label done:label exit-code:label :}
   9 G-POP  10 G-POP  11 G-POP  12 G-POP  13 G-POP
   12 0 CMPI, C-LE bad BCOND,
   11 0 CMPI, C-LE bad BCOND,
   10 8 CMPI, C-NE bad BCOND,
   16 12 3 LSLI,  11 16 CMP, C-NE bad BCOND,
   14 XDS 11 SUB,  14 14 24 SUBI,
   15 14 0 LDR,  16 14 8 LDR,  17 14 16 LDR,
   15 0 CMPI, C-EQ bad BCOND,
   14 15 7 ANDI,  14 bad CBNZ,
   17 0 CMPI, C-LT bad BCOND,
   16 0 CMPI, C-LT bad BCOND,
   14 16 11 UDIV,  17 14 CMP, C-HI bad BCOND,
   14 9 0 LDR,  14 1 CMPI, C-NE bad BCOND,
   15 9 16 STR,
   14 17 11 MUL,  14 9 24 STR,
   16 9 40 STR,
   14 2 MOVZ,  14 9 0 STR,
   17 first CBNZ,
   seed LBL,
      14 G-POP
      12 12 1 SUBI,  12 seed CBNZ,
      done B,
   first LBL,
      14 G-POP
      16 12 1 SUBI,  16 16 3 LSLI,  16 15 16 ADD,
      14 16 0 STR,
      12 12 1 SUBI,  12 first CBNZ,
   17 17 1 SUBI,  17 done CBZ,
   14 15 11 ADD,
   copy LBL,
      16 15 0 ADDI,
      12 11 3 LSRI,
   cell-copy LBL,
      10 16 0 LDR,  10 14 0 STR,
      16 16 8 ADDI,  14 14 8 ADDI,
      12 12 1 SUBI,  12 cell-copy CBNZ,
      17 17 1 SUBI,  17 copy CBNZ,
   done LBL,
   17 G-POP  16 G-POP
   17 9 24 LDR,  17 17 11 UDIV,
   17 G-PUSH  13 G-PUSH  exit-code B,
   bad LBL,
   9 -6101 LIT64,  9 G-PUSH  BTHROW
   exit-code LBL, ;

: BWORDLIST ( -- )
   OVERLAY-EMIT:GUARD,
   9 XREG-RBASE WIDN-CELL LDR,  9 G-PUSH  9 9 1 ADDI,  9 XREG-RBASE WIDN-CELL STR, ;

: BGETCUR ( -- )
   9 XREG-RBASE CUR-CELL LDR,  9 G-PUSH ;

\ set-check ( xt -- ): install the checker hook. The xt must lie in
\ [DBASE, CP) (x26/x28): every real hook is a source-loaded word compiled
\ there, and a wild install (0, 1, a DATA address, a baked-primitive xt) dies
\ here with a named rc-70 diagnostic instead of at the next publish's BLR. The
\ window cannot tell a word entry from another in-range address.
: BSETCHECK ( -- )
   A64ICODE:LBL A64ICODE:LBL A64ICODE:LBL {: bad:label done:label msg:label :}
   S\" set-check: invalid checker xt\n" {: text:str :}
   A RT:G-POP                               \ x9 = candidate xt
   9 DBASE A64ICODE:CMP,  A64ASM:C-CC bad A64ICODE:BCOND,
   9 CP A64ICODE:CMP,     A64ASM:C-CS bad A64ICODE:BCOND,
   A XREG-RBASE HOOK-CELL A64ICODE:STR,
   done A64ICODE:B,
   bad A64ICODE:LBL,
      0 2 A64ICODE:MOVZ,  1 msg A64ICODE:ADR,  2 text STR:LEN A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
      0 EXIT-STATUS:REJECTED A64ICODE:MOVZ,  SYSCALL:OS-EXIT,
   msg text A64ICODE:DATA-AFTER
   done A64ICODE:LBL, ;

\ The same readiness supplies the live tick gate and the verifier's entry
\ observation. x11 is the installed query, x12 its owner, both zero if absent.
: C-TICK-QUERY ( -- )
   LBL LBL LBL {: noquery:label query:label done:label :}
   11 0 MOVZ,  12 0 MOVZ,
   \ The cold prefix installs the bridge before its seal watermark exists.
   9 XREG-RBASE SEAL-NDICT-CELL LDR,  9 noquery CBZ,
   \ A replacement target bypasses the source query.
   13 XREG-RBASE NCOMP-DISPATCH:TARGET-DECL-CELL LDR,  13 query CBZ,
   12 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,
   13 12 CMP,  C-NE noquery BCOND,
   query LBL,
   \ This is the installed code identity, independent of later name lookup.
   12 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  12 noquery CBZ,
   11 12 NCOMP-DISPATCH:DECL-TRUSTED-TICK-OFF LDR,
   11 noquery CBZ,
   done B,
   noquery LBL,  11 0 MOVZ,  12 0 MOVZ,
   done LBL, ;

public
\ Register n gets the latch the next `:` stores in COMP-LATCH-CELL.
: COMP-LATCH ( n -- ) {: r:n :}
   LBL {: done:label :}
   r XREG-RBASE NCOMP-DISPATCH:COMP-CELL LDR,  r done CBZ,
   r 1 MOVZ,
   done LBL, ;

private
\ A prospective answer at this boundary: 0 means checking first, 1 means the
\ trusted gate would run first. The verifier captures it before loading tools.
: BTICKORDER ( -- )
   LBL LBL LBL LBL {: next:label checking:label latched:label done:label :}
   9 XREG-RBASE PEND-CELL LDR,  9 next CBZ,
      9 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL LDR,
      latched B,
   next LBL,
      9 COMP-LATCH
   latched LBL,
   9 checking CBNZ,
   C-TICK-QUERY
   11 checking CBZ,
   9 1 MOVZ,  9 G-PUSH  12 G-PUSH
   done B,
   checking LBL,
   9 0 MOVZ,  9 G-PUSH  9 G-PUSH
   done LBL, ;

\ set-preflight ( xt -- ): single-assignment installer for the checker-owned
\ immediate preflight. While it is empty the checker may install one live code
\ entry, and an identical reinstall is inert. While checking stays armed, even
\ a TRUSTED: caller cannot replace the hook.
: BSETPREFLIGHT ( -- )
   LBL LBL LBL LBL LBL LBL LBL
   {: bad:label invalid:label empty:label emit:label done:label msg:label invalid-msg:label :}
   S\" set-preflight: invalid or replaced hook\n" {: text:str :}
   S\" set-preflight: invalid hook\n" {: invalid-text:str :}
   A RT:G-POP
   10 XREG-RBASE COMPILE-PREFLIGHT-CELL A64ICODE:LDR,
   10 empty A64ICODE:CBZ,
      10 A A64ICODE:CMP,  A64ASM:C-EQ done A64ICODE:BCOND,
      bad A64ICODE:B,
   empty A64ICODE:LBL,
      A invalid A64ICODE:CBZ,
      A DBASE A64ICODE:CMP,  A64ASM:C-CC invalid A64ICODE:BCOND,
      A CP A64ICODE:CMP,     A64ASM:C-CS invalid A64ICODE:BCOND,
   A XREG-RBASE COMPILE-PREFLIGHT-CELL A64ICODE:STR,
   done A64ICODE:B,
   bad A64ICODE:LBL,
      1 msg A64ICODE:ADR,  2 text STR:LEN A64ICODE:MOVZ,  emit A64ICODE:B,
   invalid A64ICODE:LBL,
      1 invalid-msg A64ICODE:ADR,  2 invalid-text STR:LEN A64ICODE:MOVZ,
   emit A64ICODE:LBL,
      0 2 A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
      0 EXIT-STATUS:REJECTED A64ICODE:MOVZ,  SYSCALL:OS-EXIT,
   msg text A64ICODE:DATA-AFTER  invalid-msg invalid-text A64ICODE:DATA-AFTER
   done A64ICODE:LBL, ;
;package

package ENGINE-EMIT
\ wide-mark ( -- ): set DNAME-WIDE on the newest record: its effect carries a
\ wider-than-cell layout value, so interpret-mode execute and tick reject it.
\ It stores through the region's RW alias: the record's own address is
\ read-only. The checker calls it at signature-record time.
: BWIDEMARK ( -- )
   9 NDICT 0 ADDI,  9 9 1 SUBI,  10 DREC MOVZ,  9 9 10 MUL,  9 DBASE 9 ADD,   \ x9 = &record[NDICT-1]
   12 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  12 9 12 ADD,   \ x12 = the record through the alias
   10 12 16 LDR,  10 10 DNAME-WIDE ORRI,  10 12 16 STR, ;

\ record-facts! ( n n -- ) offset, index: stores the facts offset in bytes 32-39
\ of a record. Its callers run on the main thread and pass an index from the
\ seal floor to NDICT.
: BRECFACTS ( -- )
   A G-POP  B G-POP                              \ x9 = record index, x10 = offset
   C DREC MOVZ,  A A C MUL,  A DBASE A ADD,      \ x9 = &record[n]
   12 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  12 A 12 ADD,   \ x12 = the record through the alias
   B 12 32 STR, ;

\ Lays the constants in a 256-byte frame on sp by immediates, two to a cell, not
\ in the code: the AOT linker decodes a copied body's every word (ERR-TEXT,).
: SHA256-K, ( -- )
   SP SP 256 SUBI,
   32 0 DO
      14  KK i 2 * cells + @  KK i 2 * 1+ cells + @ 32 lshift or  LIT64,
      14 SP i 8 * STR,
   LOOP ;

\ Passes on where AT_HWCAP (16) bit 6 states the SHA-256 instructions, else goes
\ to the label; clobbers x7, x8, x12-x14. Walking envp and the auxiliary vector
\ costs more than a block's rounds, so the process asks once.
: SHA2-PROBE, ( label -- )
   {: none:label :}
   LBL LBL {: told:label known:label :}
   8 DATA-VA LIT64,  7 8 SHA256-CELL LDR,  7 known CBNZ,
   7 SHA256-NO MOVZ,
   told 16 AUX-VALUE,  14 14 $40 ANDI,  14 told CBZ,
   7 SHA256-YES MOVZ,
   told LBL,  7 8 SHA256-CELL STR,
   known LBL,  7 SHA256-YES CMPI,  C-NE none BCOND, ;

\ Four rounds: v4-v7 hold the next 16 schedule words, x12 walks the constants.
: SHA256-QUAD, ( n -- )
   {: k:n :}
   k 4 mod 4 + {: w:n :}
   2 12 LD1V-POST,  2 2 w ADD4S,
   k 12 < IF
      w  k 1+ 4 mod 4 +  SHA256SU0,
      w  k 2 + 4 mod 4 +  k 3 + 4 mod 4 +  SHA256SU1,
   THEN
   3 0 MOVV,  0 1 2 SHA256H,  1 3 2 SHA256H2, ;

\ One block from x10 into the state at x9 and x13 = x9 + 32; sp holds the frame.
: SHA256-BLOCK, ( -- )
   0 A LD2V,  2 13 LD2V,  1 2 MOVV,                     \ v0 = a b c d, v1 = e f g h
   4 B LD1V4-POST,
   4 4 REV32V,  5 5 REV32V,  6 6 REV32V,  7 7 REV32V,   \ big-endian words
   12 SP 0 ADDI,
   16 0 DO  i SHA256-QUAD,  LOOP
   2 A LD2V,  2 2 0 ADD4S,  2 A ST2V,
   4 13 LD2V,  4 4 1 ADD4S,  4 13 ST2V, ;

\ sha256-blocks ( ^n ^u8 n -- n ) state cells, bytes, block count: runs the
\ blocks through the SHA-256 instructions and answers the count, 0 where the CPU
\ lacks them (every Apple arm64 CPU has them). A state cell holds its word in the
\ low half, so LD2 splits four cells into the words and their zero halves.
: BSHA256BLOCKS ( -- )
   LBL LBL LBL {: none:label next:label done:label :}
   C G-POP  B G-POP  A G-POP                    \ x11 = blocks, x10 = bytes, x9 = state
   C 0 CMPI,  C-LE none BCOND,
   HB-TARGET-LINUX? IF none SHA2-PROBE, THEN
   15 C 0 ADDI,  13 A 32 ADDI,
   SHA256-K,
   next LBL,  SHA256-BLOCK,  C C 1 SUBI,  C next CBNZ,
   SP SP 256 ADDI,  done B,
   none LBL,  15 0 MOVZ,
   done LBL,  15 G-PUSH ;

\ copy-forward ( ^u8 ^u8 n -- ) source, destination, count. The step is the widest of 64, 8 or 1
\ bytes not above unsigned d = dst - src, d = 0 none: a 32-byte half stores no later half's source.
: BCOPYFORWARD ( -- )
   LBL LBL LBL LBL LBL {: wide:label cells:label small:label tail:label done:label :}
   C G-POP  B G-POP  A G-POP              \ x11 = count, x10 = destination, x9 = source
   C 0 CMPI,  C-LE done BCOND,
   12 B A SUB,  12 8 CMPI,  C-CC small BCOND,
   12 64 CMPI,  C-CC cells BCOND,
   wide LBL,  C 64 CMPI,  C-CC cells BCOND,
   12 13 A 0 LDP,  14 15 A 16 LDP,  12 13 B 0 STP,  14 15 B 16 STP,
   12 13 A 32 LDP,  14 15 A 48 LDP,  12 13 B 32 STP,  14 15 B 48 STP,
   A A 64 ADDI,  B B 64 ADDI,  C C 64 SUBI,  wide B,
   cells LBL,  C 8 CMPI,  C-CC tail BCOND,
   13 A 0 LDR,  13 B 0 STR,  A A 8 ADDI,  B B 8 ADDI,  C C 8 SUBI,  cells B,
   small LBL,  12 done CBZ,
   tail LBL,  C done CBZ,
   13 A 0 LDRB,  13 B 0 STRB,  A A 1 ADDI,  B B 1 ADDI,  C C 1 SUBI,  tail B,
   done LBL, ;

\ x9's byte over the 64 bytes at x10.
: FILL-64, ( -- )  A A B 0 STP,  A A B 16 STP,  A A B 32 STP,  A A B 48 STP, ;

\ Zeroes x10's x11 bytes, 256 or more, up to the last 64-byte boundary among
\ them, by the CPU's own 64-byte cache block, and leaves the rest, under 64, in
\ x10 and x11. A CPU of another block size, or that forbids it, branches to none
\ with both as given. The first 64 bytes are stored, then the blocks from the
\ first boundary past x10.
: ZERO-BLOCKS, ( label -- )
   {: none:label :}
   LBL {: next:label :}
   $D53B00EC EMITW                        \ mrs x12, DCZID_EL0
   12 12 31 ANDI,  12 4 CMPI,  C-NE none BCOND,
   FILL-64,
   12 B 64 ADDI,  12 12 -64 ANDI,         \ the first boundary past x10
   C C B ADD,  C C 12 SUB,  B 12 0 ADDI,
   12 C 6 LSRI,  C C 63 ANDI,
   next LBL,
   $D50B742A EMITW                        \ dc zva, x10
   B B 64 ADDI,  12 12 1 SUBI,  12 next CBNZ, ;

\ fill-bytes ( u8 SPAN:span<u8> -- ) value, base, reach. Bytes up to a cell
\ boundary, a long zero fill by cache blocks, 64 bytes a step as pairs of
\ cells, cells, then the bytes left.
: BFILLBYTES ( -- )
   LBL LBL LBL LBL LBL {: head:label whole:label cells:label tail:label done:label :}
   LBL LBL {: wide:label next:label :}
   C G-POP  B G-POP  A G-POP              \ x11 = reach, x10 = base, x9 = value
   C 0 CMPI,  C-LE done BCOND,
   A A $FF ANDI,  12 $0101010101010101 LIT64,  A A 12 MUL,
   head LBL,  12 B 7 ANDI,  12 whole CBZ,
   A B 0 STRB,  B B 1 ADDI,  C C 1 SUBI,  C head CBNZ,  done B,
   whole LBL,  A wide CBNZ,  C 256 CMPI,  C-CC wide BCOND,  wide ZERO-BLOCKS,
   wide LBL,  12 C 6 LSRI,  12 cells CBZ,  C C 63 ANDI,
   next LBL,  FILL-64,  B B 64 ADDI,  12 12 1 SUBI,  12 next CBNZ,
   cells LBL,  C 8 CMPI,  C-CC tail BCOND,
   A B 0 STR,  B B 8 ADDI,  C C 8 SUBI,  cells B,
   tail LBL,  C done CBZ,
   A B 0 STRB,  B B 1 ADDI,  C C 1 SUBI,  tail B,
   done LBL, ;

: BPAGEBYTES ( -- )  PAGE-BYTES,  14 G-PUSH ;

;package

package ENGINE-EMIT
\ The hash index's key derivation is the FNV-1a hash of the folded name's
\ bytes. A two-part name hashes as one stream, so it lands in the bucket of
\ the same name spelled as one span.
: C-HIDX-STEP, ( n n n -- ) {: hr:n c3:n c4:n :}
   c3 c4 $41 SUBI,  c3 $1A CMPI,  c3 C-CC CSET,  c3 c3 5 LSLI,  c4 c4 c3 ORR,
   hr hr c4 EOR,
   c3 FNV:PRIME LIT64,
   hr hr c3 MUL, ;
: C-HIDX-SPAN, ( n n n n n n -- ) {: nr:n lr:n hr:n c3:n c4:n c7:n :}
   LBL LBL {: hl:label hd:label :}
   c7 0 MOVZ,
   hl LBL,  c7 lr CMP,  C-GE hd BCOND,
      c4 nr c7 ADD,  c4 c4 0 LDRB,  hr c3 c4 C-HIDX-STEP,
      c7 c7 1 ADDI,  hl B,
   hd LBL, ;
public
\ Emit the hash of the name at reg nr (ptr), length lr, into hr; clobbers c3
\ c4 (byte/fold scratch) and c7 (cursor).
: C-HIDX-HASH ( n n n n n n -- ) {: nr:n lr:n hr:n c3:n c4:n c7:n :}
   hr FNV:BASIS LIT64,
   nr lr hr c3 c4 c7 C-HIDX-SPAN, ;
\ C-HIDX-HASH of the name pr's first pl-1 bytes, `:`, then nr/lr; when pl is
\ 0, of nr/lr alone.
: C-HIDX-PAIR ( n n n n n n n n -- ) {: pr:n pl:n nr:n lr:n hr:n c3:n c4:n c7:n :}
   LBL LBL LBL {: hl:label hc:label hd:label :}
   hr FNV:BASIS LIT64,
   pl hd CBZ,
   c7 0 MOVZ,
   hl LBL,  c3 c7 1 ADDI,  c3 pl CMP,  C-GE hc BCOND,
      c4 pr c7 ADD,  c4 c4 0 LDRB,  hr c3 c4 C-HIDX-STEP,
      c7 c7 1 ADDI,  hl B,
   hc LBL,  c4 $3A MOVZ,  hr c3 c4 C-HIDX-STEP,
   hd LBL,  nr lr hr c3 c4 c7 C-HIDX-SPAN, ;
\ Emit dr = the first slot of hash hr's chain in wid wr; clobbers c.
: C-HIDX-SLOT, ( n n n n -- ) {: dr:n hr:n wr:n c:n :}
   dr hr wr EOR,
   c HIDX-MIX LIT64,
   dr dr c MUL,
   dr dr 64 HIDX-BITS - LSRI, ;
;package

\ WLFIND:LENTRY is the name's record in one wordlist and the whole of
\ `bare-search-wl`'s body: in x0 = name, x1 = length, x2 = wid; out x11 = the record's
\ code cell or 0, x12 = the record or 0. The AOT seed's call-site pass shares it
\ and needs the record for the sealed-WID gate. WLFIND:LPAIR looks up the
\ two-part name `first:second` without composing it: x9 = first, x10 = its
\ length (not 0), x0/x1 = second. LHASHED accepts an already folded name
\ hash in x15 for x0/x1. All keep x0, x1, x2 and x13.
\ Names compare exactly in the types wordlist and folded in every other; the
\ hash folds them everywhere, so names alike but for case share a chain.
\ The scan answers the last matching record; the hash probe, insert-once with one
\ slot per (name, wid), answers the first validated record. They agree only where
\ a wid holds one live record per name as it compares names:
\   - a real wordlist (the global wid, a package's private or public wid, a
\     package-record marker) is guarded by duplicate walls at its definers;
\   - WL:RETIRED is not a wordlist: xref.f XREF:RETIRE stamps it onto records
\     still keyed under their published wid, and retiring one name twice puts
\     two records under the key, so that wid always takes the scan.
\ The scan also answers for no table and for a chain with no empty slot. An
\ empty slot means absent: every record below NDICT is in the table and slots
\ only go empty -> occupied.
\ A miss in the global wid asks WL:PRIMITIVES by the same entry's rule and
\ answers that, with x2 restored.
package WLFIND
\ One entry's end. A frame record, and x2 in 16 bytes below it to keep sp
\ aligned, ride the machine stack across the second search.
: RETRY, ( label -- ) {: entry:label :}
   LBL {: done:label :}
   12 done CBNZ,
   4 XREG-RBASE BOOT:GLOBAL-WL-CELL LDR,  2 4 CMP,  C-NE done BCOND,
   RECORD-OPEN,  SP SP 16 SUBI,  2 SP 0 STR,
   2 WL:PRIMITIVES MOVZ,  entry BL,
   2 SP 0 LDR,  SP SP 16 ADDI,  RECORD-CLOSE,
   done LBL,  RET, ;

\ r's A-Z to lower case when x17 is 1; x17 = 0 leaves r as it is.
: FOLD, ( n -- ) {: r:n :}
   3 r $41 SUBI,  3 $1A CMPI,  3 C-CC CSET,  3 3 17 AND,  3 3 5 LSLI,  r r 3 ORR, ;

\ Record name x16 against x0/x1, or x9's first x10-1 bytes, `:`, x0/x1 (x10
\ set): exact in the types wordlist, else folded. Clobbers x3 x4 x7 x15-x17.
: SAME, ( label label -- ) {: miss:label hit:label :}
   LBL LBL LBL {: first:label colon:label second:label :}
   7 0 MOVZ,
   4 XREG-RBASE BOOT:TYPES-WL-CELL LDR,  2 4 CMP,  17 C-NE CSET,
   10 second CBZ,
   first LBL,
      15 7 1 ADDI,  15 10 CMP,  C-GE colon BCOND,
      15 16 7 ADD,  15 15 0 LDRB,  15 FOLD,
      4 9 7 ADD,  4 4 0 LDRB,  4 FOLD,
      15 4 CMP,  C-NE miss BCOND,
      7 7 1 ADDI,  first B,
   colon LBL,
      15 16 7 ADD,  15 15 0 LDRB,  15 $3A CMPI,  C-NE miss BCOND,
      16 16 10 ADD,  7 0 MOVZ,
   second LBL,
      7 1 CMP,  C-GE hit BCOND,
      15 16 7 ADD,  15 15 0 LDRB,  15 FOLD,
      4 0 7 ADD,  4 4 0 LDRB,  4 FOLD,
      15 4 CMP,  C-NE miss BCOND,
      7 7 1 ADDI,  second B, ;

\ x15 is the folded name's hash; x2 is the wordlist. The native resolver
\ records the probes it actually made, including a miss and primitive retry.
\ A compile's buffer grows through its checked owner only when full.
: OBSERVE, ( -- )
   LBL LBL LBL LBL {: again:label main:label room:label done:label :}
   again LBL,
   4 XREG-RBASE SRCLOC:READS-CELL LDR,  4 done CBZ,
   3 4 0 LDR,  3 1 CMPI,  C-NE done BCOND,
   7 XREG-RBASE TASK-TCB-CELL LDR,  7 main CBZ,
      7 2 MOVZ,  3 7 4 CASAL,  done B,
   main LBL,
   3 4 SRCLOC:READS-PROBE-SUSPENDED LDR,  3 done CBNZ,
   3 4 SRCLOC:READS-PROBE-N LDR,
   7 4 SRCLOC:READS-PROBE-CAP LDR,
   3 7 CMP,  C-CC room BCOND,
      RECORD-OPEN, SP SP 144 SUBI,
      18 0 do i i 1+ SP i cells STP, 2 +loop
      16 4 SRCLOC:READS-PROBE-XT LDR,
      16 BLR,
      18 0 do i i 1+ SP i cells LDP, 2 +loop
      SP SP 144 ADDI, RECORD-CLOSE,
      again B,
   room LBL,
      7 4 SRCLOC:READS-PROBE-MAP LDR,
      7 7 3 ADD,
      15 2 7 0 STP,
      3 3 16 ADDI,  3 4 SRCLOC:READS-PROBE-N STR,
   done LBL, ;

public
: EMIT ( -- )
   LBL SWL-LOOP !
   LBL SWL-END !
   LBL SWL-NEXT !
   LBL SWL-MATCH !
   LBL LBL LBL LBL LBL LBL LBL LBL
   {: body:label plin:label ploop:label pnext:label pinl:label pmatch:label pend:label sinl:label :}
   LBL {: end:label :}
   s" (FIND-PAIR)" LPAIR LABEL@ LABEL>N LENTRY LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FIND)" LENTRY LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LPAIR LABEL@ LBL,
   10 10 1 ADDI,  body B,
   LENTRY LABEL@ LBL,
   10 0 MOVZ,
   body LBL,
   9 10 0 1 15 4 16 7 C-HIDX-PAIR
   LBL {: probe:label :}
   probe B,
   LHASHED LABEL@ LBL,
   10 0 MOVZ,
   probe LBL,
   OBSERVE,
   11 0 MOVZ,
   12 0 MOVZ,
   \ Hash probe. x0 (name), x1 (len), x2 (wid), x9/x10 (first part) and x11
   \ (result) are preserved across it for the scan the two fallbacks reach.
   4 WL:RETIRED LIT64,  2 4 CMP,  C-EQ plin BCOND,
   14 XREG-RBASE HIDXP-CELL LDR,  14 plin CBZ,
   6 15 2 5 C-HIDX-SLOT,
   8 HIDX-SLOTS LIT64,
   ploop LBL,
      17 6 2 LSLI,  17 14 17 ADD,  3 17 0 LDRW,            \ x3 = slot value (index+1)
      3 pend CBZ,
      4 3 1 SUBI,  4 NDICT CMP,  C-GE pnext BCOND,         \ stale (truncated) index
      5 DREC MOVZ,  5 4 5 MUL,  5 DBASE 5 ADD,             \ x5 = record ptr
      16 5 40 LDR,  16 2 CMP,  C-NE pnext BCOND,           \ wid mismatch (retired / other wordlist)
      4 1 10 ADD,                                          \ x4 = the name's whole length
      16 5 16 LDR,  16 16 DNAME-FLAG-BITS LSLI,  16 16 DNAME-FLAG-BITS LSRI,  16 4 CMP,  C-NE pnext BCOND,  \ name-len mismatch
      16 5 24 ADDI,
      3 5 16 LDR,  3 3 DNAME-EXT ANDI,  3 pinl CBZ,
         16 5 24 LDR,
      pinl LBL,
      pnext pmatch SAME,
      pmatch LBL,
         11 5 0 LDR,  12 5 0 ADDI,  RET,
      pnext LBL,
         8 8 1 SUBI,  8 plin CBZ,
         6 6 1 ADDI,  5 HIDX-SLOTS 1 - LIT64,  6 6 5 AND,  ploop B,
   plin LBL,
   5 DBASE 0 ADDI,  6 NDICT 0 ADDI,
   SWL-LOOP LABEL@ LBL,  6 SWL-END LABEL@ CBZ,
      15 5 40 LDR,  15 2 CMP,  C-NE SWL-NEXT LABEL@ BCOND,
      4 1 10 ADD,
      15 5 16 LDR,  15 15 DNAME-FLAG-BITS LSLI,  15 15 DNAME-FLAG-BITS LSRI,  15 4 CMP,  C-NE SWL-NEXT LABEL@ BCOND,
      16 5 24 ADDI,
      15 5 16 LDR,  15 15 DNAME-EXT ANDI,  15 sinl CBZ,
         16 5 24 LDR,
      sinl LBL,
      SWL-NEXT LABEL@ SWL-MATCH LABEL@ SAME,
      SWL-MATCH LABEL@ LBL,  11 5 0 LDR,  12 5 0 ADDI,  SWL-NEXT LABEL@ B,
      SWL-NEXT LABEL@ LBL,  5 5 DREC ADDI,  6 6 1 SUBI,  SWL-LOOP LABEL@ B,
   SWL-END LABEL@ LBL,
   pend LBL,  body RETRY,
   end LBL, ;
;package

package ENGINE-EMIT
\ `bare-search-wl ( ^u8 n n -- n )`: the routine above, minus one wordlist.
\ Engine-helper WID records and DNAME-INT records are never raw-searchable: the
\ first are private implementation entries, and the second would otherwise let
\ `search-wl execute` bypass the interpreter/tick internal-word gate. The rejection
\ belongs to the primitive, not WLFIND; the AOT relocator uses WLFIND directly.
: BSWL ( -- )
   LBL {: done:label :}
   2 G-POP  1 G-POP  0 G-POP
   11 0 MOVZ,
   2 OWNER-API-PRI-WID CMPI,  C-EQ done BCOND,
   WLFIND:LENTRY LABEL@ BL,
   12 done CBZ,
   9 12 16 LDR,  9 9 DNAME-INT ANDI,  9 done CBZ,
   11 0 MOVZ,
   done LBL,  11 G-PUSH ;

\ xref-search-wl ( ^u8 n n -- nullable<n> ): the same lookup's record, or none.
\ DNAME-INT and its checker declarations restrict its callers;
\ NDICT checks live callee visibility after resolving namespace records.
: BCOMPILERSWL ( -- )
   2 G-POP  1 G-POP  0 G-POP
   WLFIND:LENTRY LABEL@ BL,
   12 G-PUSH ;

: BPARSE-NAME ( -- )
   LBL PARSE-NONE !
   LBL PARSE-DONE !
   LTOK LABEL@ BL,
   0 PARSE-NONE LABEL@ CBZ,
      9 XREG-RBASE TKA-CELL LDR,  9 G-PUSH
      9 XREG-RBASE TKL-CELL LDR,  9 G-PUSH
      PARSE-DONE LABEL@ B,
   PARSE-NONE LABEL@ LBL,
      9 XREG-RBASE INP-CELL LDR,  9 G-PUSH
      9 0 MOVZ,  9 G-PUSH
   PARSE-DONE LABEL@ LBL, ;
;package

package ENGINE-EMIT
: EMIT-ARITH-PRIMS ( -- )
   s" +"    ['] B+    FPRIM-L   s" -"    ['] B-    FPRIM-L   s" *"    ['] B*    FPRIM-L
   s" /"    ['] BDIV  FPRIM-L   s" mod"  ['] BMOD  FPRIM-L   s" /mod" ['] BDIVMOD FPRIM-L
   s" abs"  ['] BABS  FPRIM-L   s" min"  ['] BMIN  FPRIM-L   s" max"  ['] BMAX FPRIM-L ;

: EMIT-COMPARE-PRIMS ( -- )
   s" ="    ['] B=    FPRIM-L   s" <>"   ['] B<>   FPRIM-L   s" <"    ['] B<    FPRIM-L
   s" >"    ['] B>    FPRIM-L   s" <="   ['] B<=   FPRIM-L   s" >="   ['] B>=   FPRIM-L
   s" 0="   ['] B0=   FPRIM-L   s" 0<"   ['] B0<   FPRIM-L   s" 0<>"  ['] B0<>  FPRIM-L
   s" 1+"   ['] B1+   FPRIM-L   s" 1-"   ['] B1-   FPRIM-L
   s" and"  ['] BAND  FPRIM-L   s" or"   ['] BOR   FPRIM-L   s" xor"  ['] BXOR  FPRIM-L
   s" invert" ['] BINV FPRIM-L  s" negate" ['] BNEG FPRIM-L
   s" leading-zeros" ['] BCLZ FPRIM-L  s" trailing-zeros" ['] BCTZ FPRIM-L
   s" lshift" ['] BLSH FPRIM-L  s" rshift" ['] BRSH FPRIM-L ;

: EMIT-STACK-PRIMS ( -- )
   s" dup"  ['] BDUP  FPRIM-L   s" drop" ['] BDROP FPRIM-L   s" swap" ['] BSWAP FPRIM-L
   s" nip"  ['] BNIP  FPRIM-L   s" over" ['] BOVER FPRIM-L   s" tuck" ['] BTUCK FPRIM-L
   s" rot"  ['] BROT  FPRIM-L   s" -rot" ['] BMROT FPRIM-L
   s" 2dup" ['] B2DUP FPRIM-L   s" 2drop" ['] B2DROP FPRIM-L
   s" 2swap" ['] B2SWAP FPRIM-L  s" 2over" ['] B2OVER FPRIM-L
   s" 2>r" ['] B2TOR FPRIM-L  s" 2r>" ['] B2RFROM FPRIM-L  s" 2r@" ['] B2RFETCH FPRIM-L ;

: EMIT-MEMORY-PRIMS ( -- )
   s" @"    ['] BFETCH FPRIM-L   s" !"    ['] BSTORE FPRIM   s" ptr-field" ['] BPTRFIELD FPRIM-L
   s" byte-view" ['] BADDRESSVIEW FPRIM-L
   s" cell-view" ['] BADDRESSVIEW FPRIM-L
   s" PTR>N" ['] BADDRESSVIEW FPRIM-L
   s" >str" ['] BADDRESSVIEW FPRIM-L
   s" str>" ['] BADDRESSVIEW FPRIM-L
   s" >span" ['] BADDRESSVIEW FPRIM-L
   s" span>" ['] BADDRESSVIEW FPRIM-L
   s" data" ['] BDROP FPRIM-L  s" len" ['] BNIP FPRIM-L
   s" +!" ['] BPLUSSTORE FPRIM
   s" c@"   ['] BCFETCH FPRIM-L  s" c!"   ['] BCSTORE FPRIM
   s" u16@" ['] BHFETCH FPRIM-L  s" u16!" ['] BHSTORE FPRIM
   s" u32@" ['] BWFETCH FPRIM-L  s" u32!" ['] BWSTORE FPRIM
   s" atomic@" ['] BATFETCH FPRIM-L  s" atomic!" ['] BATSTORE FPRIM
   s" atomic-u32@" ['] BATFETCH32 FPRIM-L  s" atomic-u32!" ['] BATSTORE32 FPRIM
   s" atomic-add" ['] BATADD FPRIM  s" atomic-cas" ['] BATCAS FPRIM  s" fence" ['] BFENCE FPRIM-L
   s" cells" ['] BCELLS FPRIM-L  s" cell+" ['] BCELLPLUS FPRIM-L
   s" chars" ['] BCHARS FPRIM-L  s" char+" ['] BCHARPLUS FPRIM-L  s" count" ['] BCOUNT FPRIM-L ;

: EMIT-OUTPUT-PRIMS ( -- )
   s" ."    ['] BDOT  FPRIM-L   s" .s"   ['] B.S   FPRIM-L   s" depth" ['] BDEPTH FPRIM-L
   s" u."   ['] BU.   FPRIM-L   s" emit" ['] BEMIT FPRIM-L
   s" cr"   ['] BCR   FPRIM-L   s" space" ['] BSPACE FPRIM-L
   s" type" ['] BTYPE  FPRIM-L ;

: EMIT-DICT-PRIMS ( -- )
   s" here" ['] BHERE  FPRIM-L   s" allot" ['] BALLOT FPRIM-L
   s" align" ['] BALIGN FPRIM-L
   s" ,"    ['] BCOMMA FPRIM-L   s" c,"   ['] BCCOMMA FPRIM-L
   s" execute" ['] BEXEC FPRIM
   s" execute-floor" ['] BEXECFLOOR FPRIM
   s" create" ['] BCREATE FPRIM
   s" parse-name" ['] BPARSE-NAME FPRIM
   s" evaluate" ['] B-EVAL FPRIM-L
   s" evaluate-range" ['] B-EVAL-RANGE FPRIM-L
   s" literal" ['] B-LITERAL FPRIM-L
   s" compile," ['] B-COMPILE FPRIM-L
   s" ;" ['] B-END FPRIM-L
   s" policy-admit" ['] B-POLICY-ADMIT FPRIM-L
   s" policy-seal" ['] B-POLICY-SEAL FPRIM-L
   s" evaluate-closed" ['] B-EVAL-CLOSED FPRIM
   s" source-file-run" ['] B-SOURCE-FILE-RUN FPRIM ;

: EMIT-PROCESS-PRIMS ( -- )
   s" pipe" ['] BPIPE FPRIM-L   s" dup2" ['] BDUP2 FPRIM-L
   s" close-range" ['] BCLOSE-RANGE FPRIM-L
   s" fcntl" ['] BFCNTL FPRIM-L   s" poll" ['] BPOLL FPRIM
   s" kill" ['] BKILL FPRIM-L
   s" setpgid" ['] BSETPGID FPRIM-L
   s" getpid" ['] BGETPID FPRIM-L
   s" proc-watch-open" ['] BPROCWATCHOPEN FPRIM-L
   s" kill-errno" ['] BKILLERRNO FPRIM-L
   s" execve" ['] BEXECVE FPRIM-L
   s" spawn-io" ['] BSPAWNIO FPRIM-L
   s" spawn-argv-io" ['] BSPAWNARGVIO FPRIM-L
   s" spawn-argv-env-io" ['] BSPAWNARGVENVIO FPRIM-L
   s" spawn-argv-env-cwd-io" ['] BSPAWNARGVENVCWDIO FPRIM-L
   s" spawn-fds" ['] BSPAWNFDS FPRIM-L
   s" fork" ['] LIBC-OS:FORK FPRIM
   s" wait-status" ['] BWAITSTATUS FPRIM-L ;
;package

package ENGINE-EMIT

: BTHREADSELF ( -- )  9 CB-SELF,  9 G-PUSH ;
: BTHREADHANDLE ( -- )  9 OS-THREAD-HANDLE  9 G-PUSH ;
: BTHREADSIGNAL ( -- )  10 G-POP  9 G-POP  10 9 OS-SIGNAL-THREAD ;
: BTHREADRELEASE ( -- )  9 G-POP  9 OS-THREAD-RELEASE ;

: BTIMERAIM ( -- )  PROF-ABI:SIGALRM 9 OS-TIMER-AIM  9 G-PUSH ;
: BTIMERSET ( -- )  10 G-POP  9 G-POP  9 10 OS-TIMER-ARM ;
: BTIMERDROP ( -- )  9 G-POP  9 OS-TIMER-DROP ;

: EMIT-ENGINE-PRIMS ( -- )
   s" cp@" ['] BCPFETCH FPRIM-L   s" dbase@" ['] BDBASEFETCH FPRIM-L
   s" data-base" ['] BDATAFETCH FPRIM-L
   s" NULL-PTR" ['] BNULLPTR FPRIM-L
   s" ndict@" ['] BNDICTFETCH FPRIM-L
   s" cp!" ['] BCPSET FPRIM   s" ndict!" ['] BNDSET FPRIM
   s" ndict-append" ['] BNDAPPEND FPRIM
   s" def-occ-select" ['] BDEFSELECT FPRIM
   s" def-occ-resolve" ['] BDEFRESOLVE FPRIM
   s" wide-mark" ['] BWIDEMARK FPRIM
   s" record-facts!" ['] BRECFACTS FPRIM
   s" sha256-blocks" ['] BSHA256BLOCKS FPRIM
   s" copy-forward" ['] BCOPYFORWARD FPRIM-L
   s" fill-bytes" ['] BFILLBYTES FPRIM-L
   s" page-bytes" ['] BPAGEBYTES FPRIM-L
   s" map-align" ['] BPAGEBYTES FPRIM-L
   s" epoch-seconds" ['] BEPOCHSECONDS FPRIM-L
   s" epoch-ns" ['] BEPOCHNS FPRIM-L
   s" mono-ns" ['] BMONONS FPRIM
   s" thread-self" ['] BTHREADSELF FPRIM-L
   s" thread-handle" ['] BTHREADHANDLE FPRIM-L
   s" thread-signal" ['] BTHREADSIGNAL FPRIM-L
   s" thread-release" ['] BTHREADRELEASE FPRIM-L
   s" timer-aim" ['] BTIMERAIM FPRIM-L
   s" timer-set" ['] BTIMERSET FPRIM-L
   s" timer-drop" ['] BTIMERDROP FPRIM-L
   s" die"  ['] BDIE   FPRIM-L
   s" die-closed" ['] BDIECLOSED FPRIM ;

;package

package ENGINE-EMIT
: EMIT-FS-PRIMS ( -- )
   s" open" ['] BOPEN FPRIM-L   s" write" ['] BWRITE FPRIM-L   s" read" ['] BREAD FPRIM   s" ioctl" ['] BIOCTL FPRIM
   s" map-anon" [: ['] BMAPANON 1 PROVIDED-XT:MEM-MAP-ANON HOOKED ;] FPRIM
   s" mmap" [: ['] BMMAP 6 PROVIDED-XT:MEM-MMAP HOOKED ;] FPRIM
   s" munmap" [: ['] BMUNMAP 2 PROVIDED-XT:MEM-MUNMAP HOOKED ;] FPRIM
   s" madvise" ['] BMADVISE FPRIM-L
   s" mincore" ['] BMINCORE FPRIM-L
   s" mremap" [: ['] BMREMAP 3 PROVIDED-XT:MEM-MREMAP HOOKED ;] FPRIM
   s" env-match" ['] BENVMATCH FPRIM-L
   s" ffi-call" ['] BFFI-CALL FPRIM
   s" ffi-call-n" ['] BFFI-CALL FPRIM
   s" ffi-call-0" [: 0 BFFI-CALL-K ;] FPRIM
   s" ffi-call-1" [: 1 BFFI-CALL-K ;] FPRIM
   s" ffi-call-2" [: 2 BFFI-CALL-K ;] FPRIM
   s" ffi-call-3" [: 3 BFFI-CALL-K ;] FPRIM
   s" ffi-call-4" [: 4 BFFI-CALL-K ;] FPRIM
   s" ffi-call-5" [: 5 BFFI-CALL-K ;] FPRIM
   s" ffi-call-6" [: 6 BFFI-CALL-K ;] FPRIM
   s" ffi-call-7" [: 7 BFFI-CALL-K ;] FPRIM
   s" ffi-call-8" [: 8 BFFI-CALL-K ;] FPRIM
   s" task-entry" ['] BTASK-ENTRY FPRIM
   s" write-entry" ['] BWRITE-ENTRY FPRIM
   s" close-entry" ['] BCLOSE-ENTRY FPRIM
   s" dlopen-entry" ['] LIBC-OS:DLOPEN-ENTRY FPRIM
   s" dlsym-entry" ['] LIBC-OS:DLSYM-ENTRY FPRIM
   LBL LCALLBACKTHUNK !
   LBL LCALLBACKADDR !
   s" callback-entry" ['] BCALLBACK-ENTRY FPRIM
   EMIT-CALLBACK-THUNK
   s" ffi-call-struct" ['] BFFI-CALL-STRUCT FPRIM
   s" ffi-call-abi" ['] BFFI-CALL-ABI FPRIM
   s" ffi-call-abi-r" ['] BFFI-CALL-ABI-R FPRIM
   s" open-rd" ['] BOPENRD FPRIM-L
   s" open-dir" ['] BOPENDIR FPRIM-L   s" open-nowait" ['] BOPENNOWAIT FPRIM-L
   s" access" ['] BACCESS FPRIM-L
   s" unlink" ['] BUNLINK FPRIM-L   s" rename" ['] BRENAME FPRIM-L   s" chmod" ['] BCHMOD FPRIM-L
   s" symlink" ['] BSYMLINK FPRIM-L   s" readlink" ['] BREADLINK FPRIM
   s" realpath" ['] LIBC-OS:REALPATH FPRIM
   s" errno-cell" ['] LIBC-OS:ERRNO-CELL FPRIM
   s" strerror-r" ['] LIBC-OS:STRERROR-R FPRIM
   s" calloc" [: ['] LIBC-OS:CALLOC 2 PROVIDED-XT:MEM-CALLOC HOOKED ;] FPRIM
   s" realloc" [: ['] LIBC-OS:REALLOC 2 PROVIDED-XT:MEM-REALLOC HOOKED ;] FPRIM
   s" free" [: ['] LIBC-OS:FREE 1 PROVIDED-XT:MEM-FREE HOOKED ;] FPRIM
   s" block-note" [: ['] B2DROP 2 PROVIDED-XT:MEM-BLOCK HOOKED ;] FPRIM
   s" mkdir" ['] BMKDIR FPRIM-L     s" rmdir" ['] BRMDIR FPRIM-L
   s" stat64" ['] BSTAT64 FPRIM   s" lstat64" ['] BLSTAT64 FPRIM
   s" fstat64" ['] BFSTAT64 FPRIM
   s" getdirentries64" ['] BGETDIRENTRIES64 FPRIM
   s" patch32" ['] BPATCH32 FPRIM
   s" code-publish" ['] NPUBWIN:BCODEPUBLISH FPRIM
   s" code-place" ['] NPUBWIN:BCODEPLACE FPRIM
   s" code-flush" ['] NPUBWIN:BCODEFLUSH FPRIM
   s" xref-retarget" ['] NPUBWIN:BXREFRETARGET FPRIM
   s" close" ['] BCLOSE FPRIM-L
   s" close-rc" ['] BCLOSE-RC FPRIM-L
   s" rbase" ['] BRBASE FPRIM-L ;

: EMIT-CHECKER-PRIMS ( -- )
   s" catch" ['] BCATCH FPRIM   s" throw" ['] BTHROW-NONZERO FPRIM
   s" halt-throw" ['] BTHROW FPRIM
   s" finally" ['] BFINALLY FPRIM
   s" c2-invoke" ['] BC2-INVOKE FPRIM
   s" c2-init-stow" ['] BC2-INIT-STOW FPRIM
   s" c2-records-stow" ['] BC2-RECORDS-STOW FPRIM
   s" wordlist" ['] BWORDLIST FPRIM-L   s" get-current" ['] BGETCUR FPRIM-L
   s" bare-search-wl" ['] BSWL FPRIM
   s" xref-search-wl" ['] BCOMPILERSWL FPRIM
   s" set-check" ['] BSETCHECK FPRIM
   s" check@" ['] BCHECKFETCH FPRIM-L
   s" tick-order@" ['] BTICKORDER FPRIM-L
   s" set-preflight" ['] BSETPREFLIGHT FPRIM ;
;package

package ENGINE-EMIT

: EMIT-PRIMS ( -- )
   EMIT-ARITH-PRIMS  EMIT-COMPARE-PRIMS  EMIT-STACK-PRIMS
   EMIT-MEMORY-PRIMS  EMIT-OUTPUT-PRIMS  EMIT-DICT-PRIMS
   EMIT-PROCESS-PRIMS  EMIT-ENGINE-PRIMS  EMIT-FS-PRIMS
   EMIT-CHECKER-PRIMS ;

;package

package ENGINE-EMIT
\ FP: doubles as raw IEEE754 bit-cells on the data stack. Each compare's
\ condition is false on fcmp's unordered flags, NZCV 0011.
: BF+ ( -- )
   B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  0 0 1 FADD,  A 0 FMOVDX,  A G-PUSH ;

: BF- ( -- )
   B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  0 0 1 FSUB,  A 0 FMOVDX,  A G-PUSH ;

: BF* ( -- )
   B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  0 0 1 FMUL,  A 0 FMOVDX,  A G-PUSH ;

: BF/ ( -- )
   B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  0 0 1 FDIV,  A 0 FMOVDX,  A G-PUSH ;

: BFNEG ( -- )
   A G-POP  0 A FMOVXD,  0 0 FNEG,   A 0 FMOVDX,  A G-PUSH ;

: BFABS ( -- )
   A G-POP  0 A FMOVXD,  0 0 FABS,   A 0 FMOVDX,  A G-PUSH ;

: BFSQRT ( -- )
   A G-POP  0 A FMOVXD,  0 0 FSQRT,  A 0 FMOVDX,  A G-PUSH ;

: BFMA ( -- )
   C G-POP  B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  2 C FMOVXD,
   0 0 1 2 FMADD,  A 0 FMOVDX,  A G-PUSH ;

: (FCMP) ( n -- )
   FP-COND !
   B G-POP  A G-POP  0 A FMOVXD,  1 B FMOVXD,  0 1 FCMP,
   A FP-COND @ CSET,  A SP A SUB,  A G-PUSH ;

: BF< ( -- )
   C-MI (FCMP) ;

: BF> ( -- )
   C-GT (FCMP) ;

: BF= ( -- )
   C-EQ (FCMP) ;

: BF<= ( -- )
   C-LS (FCMP) ;

: BF>= ( -- )
   C-GE (FCMP) ;

: (FCMP0) ( n -- )
   FP-COND !  A G-POP  0 A FMOVXD,  0 FCMP0,
   A FP-COND @ CSET,  A SP A SUB,  A G-PUSH ;

: BF0< ( -- )
   C-MI (FCMP0) ;

: BF0= ( -- )
   C-EQ (FCMP0) ;

: BS>F ( -- )
   A G-POP  0 A SCVTF,   A 0 FMOVDX,  A G-PUSH ;

: BF>S ( -- )
   A G-POP  0 A FMOVXD,  A 0 FCVTZS,  A G-PUSH ;

\ F32's widen and narrow: widen's fcvt reads only s0, the cell's low 32 bits;
\ narrow's writes s0, which zeroes d0's upper 32.
: BWIDEN ( -- )
   A G-POP  0 A FMOVXD,  0 0 FCVTSD,  A 0 FMOVDX,  A G-PUSH ;

: BNARROW ( -- )
   A G-POP  0 A FMOVXD,  0 0 FCVTDS,  A 0 FMOVDX,  A G-PUSH ;

\ f.: `nan` for any NaN, whatever its sign (the sign of a NaN an operation
\ makes is the target's), `inf` or `-inf` for an infinity; else `-` when bit 63
\ is set, the decimal of I = fcvtzs(|x|), `.` and the six low digits of
\ fcvtzs((|x| - I) * 1e6). Then a newline, in one write.
: BFDOT ( -- )
   LBL FD-FRAC !
   LBL FD-INT !
   LBL FD-SIGN !
   LBL FD-NAN !
   LBL FD-INF !
   LBL FD-TAIL !
   A G-POP  15 A 0 ADDI,
   SP SP 48 SUBI,
   12 SP 48 ADDI,
   13 10 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,           \ newline
   0 15 FMOVXD,  1 0 FABS,
   1 1 FCMP,  C-VS FD-NAN LABEL@ BCOND,
   14 $7FF0000000000000 LIT64,  2 14 FMOVXD,
   1 2 FCMP,  C-EQ FD-INF LABEL@ BCOND,
   9 1 FCVTZS,
   2 9 SCVTF,  3 1 2 FSUB,
   14 $F4240 LIT64,  2 14 SCVTF,  3 3 2 FMUL,
   14 3 FCVTZS,                                        \ x14 = frac * 1e6
   10 10 MOVZ,  5 6 MOVZ,
   FD-FRAC LABEL@ LBL,
     11 14 10 SDIV,  13 11 10 MUL,  13 14 13 SUB,
     13 13 48 ADDI,  12 12 1 SUBI,  13 12 0 STRB,
     14 11 0 ADDI,  5 5 1 SUBI,  5 FD-FRAC LABEL@ CBNZ,
   13 46 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,           \ '.'
   FD-INT LABEL@ LBL,
     11 9 10 SDIV,  13 11 10 MUL,  13 9 13 SUB,
     13 13 48 ADDI,  12 12 1 SUBI,  13 12 0 STRB,
     9 11 0 ADDI,  9 FD-INT LABEL@ CBNZ,
   FD-TAIL LABEL@ B,
   FD-NAN LABEL@ LBL,                                  \ "nan", no sign
     13 110 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
     13 97 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
     13 110 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
     FD-SIGN LABEL@ B,
   FD-INF LABEL@ LBL,                                  \ "inf"
     13 102 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
     13 110 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
     13 105 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,
   FD-TAIL LABEL@ LBL,
   15 15 63 LSRI,  15 FD-SIGN LABEL@ CBZ,
     13 45 MOVZ,  12 12 1 SUBI,  13 12 0 STRB,         \ '-'
   FD-SIGN LABEL@ LBL,
   1 12 0 ADDI,  2 SP 48 ADDI,  2 2 12 SUB,
   G-OUT
   SP SP 48 ADDI, ;

: EMIT-FP-PRIMS ( -- )
   s" f+" ['] BF+ FPRIM-L   s" f-" ['] BF- FPRIM-L   s" f*" ['] BF* FPRIM-L
   s" f/" ['] BF/ FPRIM-L   s" fnegate" ['] BFNEG FPRIM-L
   s" fabs" ['] BFABS FPRIM-L  s" fsqrt" ['] BFSQRT FPRIM-L
   s" fma" ['] BFMA FPRIM-L
   s" f<" ['] BF< FPRIM-L   s" f>" ['] BF> FPRIM-L   s" f=" ['] BF= FPRIM-L
   s" f<=" ['] BF<= FPRIM-L  s" f>=" ['] BF>= FPRIM-L
   s" f0<" ['] BF0< FPRIM-L  s" f0=" ['] BF0= FPRIM-L
   s" s>f" ['] BS>F FPRIM-L  s" f>s" ['] BF>S FPRIM-L
   s" widen" ['] BWIDEN FPRIM-L  s" narrow" ['] BNARROW FPRIM-L
   s" f." ['] BFDOT FPRIM-L ;

\ EMIT-BCAP's grow routine at gsub ( x16 = the text length needed -- x16 = 0, or
\ the capacity a failed map tried ). A capacity at 2^59, whose block's size
\ would pass 2^63, is rejected as a map is. It keeps every register but x16, the
\ syscall's included: LBCS's callers hold x6-x10 live, and the capture then
\ reads x11, x12, x14 and x17. A failed map leaves the handle as it was.
: BCAP-GROW ( label -- ) {: gsub:label :}
   LBL LBL LBL LBL LBL {: dbl:label fits:label fail:label done:label fresh:label :}
   LBL LBL LBL LBL LBL {: tloop:label tdone:label rloop:label rdone:label kept:label :}
   LBL {: back:label :}
   gsub LBL,
   SP SP 144 SUBI,
   0 SP 0 STR,    1 SP 8 STR,    2 SP 16 STR,   3 SP 24 STR,   4 SP 32 STR,
   5 SP 40 STR,   6 SP 48 STR,   7 SP 56 STR,   8 SP 64 STR,   9 SP 72 STR,
   10 SP 80 STR,  11 SP 88 STR,  12 SP 96 STR,  13 SP 104 STR, 14 SP 112 STR,
   15 SP 120 STR, 17 SP 128 STR,
   9 16 0 ADDI,
   10 BODY-TEXT:FIRST-CAP LIT64,
   11 1 MOVZ,  11 11 59 LSLI,
   dbl LBL,
      10 9 CMP,  C-CS fits BCOND,
      10 10 1 LSLI,
      10 11 CMP,  C-CC dbl BCOND,
   fail B,
   fits LBL,
   0 0 MOVZ,  1 10 4 LSLI,  1 1 10 ADD,  2 3 MOVZ,
   3 MAP-ANON-PRIVATE LIT64,  4 0 MOVN,  5 0 MOVZ,  NR-MMAP SYS,
   C-CS fail BCOND,
   11 0 0 ADDI,
   12 XREG-RBASE BODY-TEXT:BASE-CELL LDR,
   13 XREG-RBASE BODY-TEXT:CAP-CELL LDR,
   12 fresh CBZ,
   14 XREG-RBASE BODYLEN-CELL LDR,  14 13 CMP,  C-LS kept BCOND,  14 13 0 ADDI,
   kept LBL,
   15 0 MOVZ,
   tloop LBL,
      15 14 CMP,  C-CS tdone BCOND,
      5 12 15 ADD,  5 5 0 LDRB,  6 11 15 ADD,  5 6 0 STRB,
      15 15 1 ADDI,  tloop B,
   tdone LBL,
   7 XREG-RBASE BODY-TEXT:COUNT-CELL LDR,  7 7 4 LSLI,
   15 0 MOVZ,
   rloop LBL,
      15 7 CMP,  C-CS rdone BCOND,
      5 12 13 ADD,  5 5 15 ADD,  5 5 0 LDR,
      6 11 10 ADD,  6 6 15 ADD,  5 6 0 STR,
      15 15 8 ADDI,  rloop B,
   rdone LBL,
   \ TCSIG-A into the old text moves with it: unsigned, x6 < old cap covers both ends
   5 XREG-RBASE TCSIG-A-CELL LDR,  6 5 12 SUB,  6 13 CMP,  C-CS done BCOND,
      5 5 11 ADD,  5 5 12 SUB,  5 XREG-RBASE TCSIG-A-CELL STR,
   done LBL,
   0 12 0 ADDI,  1 XREG-RBASE BODY-TEXT:SIZE-CELL LDR,  SPAN-RELEASE,
   fresh LBL,
   11 XREG-RBASE BODY-TEXT:BASE-CELL STR,  10 XREG-RBASE BODY-TEXT:CAP-CELL STR,
   1 10 4 LSLI,  1 1 10 ADD,  1 XREG-RBASE BODY-TEXT:SIZE-CELL STR,
   16 0 MOVZ,
   back B,
   fail LBL,
   16 10 0 ADDI,
   back LBL,
   0 SP 0 LDR,    1 SP 8 LDR,    2 SP 16 LDR,   3 SP 24 LDR,   4 SP 32 LDR,
   5 SP 40 LDR,   6 SP 48 LDR,   7 SP 56 LDR,   8 SP 64 LDR,   9 SP 72 LDR,
   10 SP 80 LDR,  11 SP 88 LDR,  12 SP 96 LDR,  13 SP 104 LDR, 14 SP 112 LDR,
   15 SP 120 LDR, 17 SP 128 LDR,
   SP SP 144 ADDI,  RET, ;

\ LBCS ( x11=a x12=u ) appends a run and a space to the body text, with a
\ BODY-SOURCE entry at base + cap. A map that fails throws E-BODY-TEXT at
\ LBGROWFAIL before anything is stored.
: EMIT-BCAP ( -- )
   LBL LBL LBL LBL LBL LBL {: pop put seed none src rowed :}
   LBL LBL LBL {: grow:label gsub:label end:label :}
   s" (BCS)" LBCS LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LBCS LABEL@ LBL,
   LBL BCAP-OK !
   LBL BCAP-CP !
   LBL BCAP-CD !
   17 12 0 ADDI,                  \ len in x17: callers keep x6-x8
   14 XREG-RBASE BODYLEN-CELL LDR,
   16 14 17 ADD,  16 16 1 ADDI,
   5 XREG-RBASE BODY-TEXT:BASE-CELL LDR,  5 grow CBZ,
   5 XREG-RBASE BODY-TEXT:CAP-CELL LDR,  16 5 CMP,  C-LS BCAP-OK LABEL@ BCOND,
   grow LBL,
      RECORD-OPEN,
      gsub BL,
      RECORD-CLOSE,
      16 BCAP-OK LABEL@ CBZ,
      LBGROWFAIL LABEL@ B,
   BCAP-OK LABEL@ LBL,
   17 rowed CBZ,
   15 XREG-RBASE BODY-TEXT:BASE-CELL LDR,  13 XREG-RBASE BODY-TEXT:CAP-CELL LDR,  15 15 13 ADD,
   16 XREG-RBASE BODY-TEXT:COUNT-CELL LDR,
   pop LBL,  16 put CBZ,
      13 16 1 SUBI,  13 13 4 LSLI,  13 15 13 ADD,  5 13 0 LDR,
      5 14 CMP,  C-CC put BCOND,
      16 16 1 SUBI,  pop B,
   put LBL,
   13 16 4 LSLI,  13 15 13 ADD,  14 13 0 STR,
   16 16 1 ADDI,  16 XREG-RBASE BODY-TEXT:COUNT-CELL STR,
   15 XREG-RBASE SRCLOC:INB-CELL LDR,  5 XREG-RBASE INE-CELL LDR,
   \ The name and the run lie in [INB, INE); the first run is the name, seeded
   \ before PENDTKA-CELL is set.
   14 seed CBZ,
   16 XREG-RBASE PENDTKA-CELL LDR,
   16 15 CMP,  C-CC none BCOND,  16 5 CMP,  C-CS none BCOND,
   seed LBL,
   11 15 CMP,  C-CC none BCOND,  11 5 CMP,  C-CS none BCOND,
   16 11 15 SUB,  src B,
   none LBL,  16 BODY-SOURCE:NONE LIT64,
   src LBL,  16 13 8 STR,
   rowed LBL,
   15 XREG-RBASE BODY-TEXT:BASE-CELL LDR,  15 15 14 ADD,
   BCAP-CP LABEL@ LBL,  12 BCAP-CD LABEL@ CBZ,  13 11 0 LDRB,  13 15 0 STRB,
      15 15 1 ADDI,  11 11 1 ADDI,  12 12 1 SUBI,  BCAP-CP LABEL@ B,
   BCAP-CD LABEL@ LBL,  13 32 MOVZ,  13 15 0 STRB,
   14 14 17 ADD,  14 14 1 ADDI,  14 XREG-RBASE BODYLEN-CELL STR,
   RET,
   gsub BCAP-GROW
   end LBL, ;

: EMIT-TOK ( -- )
   LBL {: end:label :}
   s" (TOK)" LTOK LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LTOK LABEL@ LBL,
   LBL TOK-SKIP !
   LBL TOK-HAS !
   LBL TOK-SCAN !
   LBL TOK-GOT !
   LBL TOK-NONE !
   11 XREG-RBASE INP-CELL LDR,  12 XREG-RBASE INE-CELL LDR,
   TOK-SKIP LABEL@ LBL,
      11 12 CMP,  C-GE TOK-NONE LABEL@ BCOND,
      9 11 0 LDRB,  9 32 CMPI,  C-HI TOK-HAS LABEL@ BCOND,
      11 11 1 ADDI,  TOK-SKIP LABEL@ B,
   TOK-HAS LABEL@ LBL,  11 XREG-RBASE TKA-CELL STR,
   TOK-SCAN LABEL@ LBL,
      11 12 CMP,  C-GE TOK-GOT LABEL@ BCOND,
      9 11 0 LDRB,  9 32 CMPI,  C-LS TOK-GOT LABEL@ BCOND,
      11 11 1 ADDI,  TOK-SCAN LABEL@ B,
   TOK-GOT LABEL@ LBL,  9 XREG-RBASE TKA-CELL LDR,  9 11 9 SUB,  9 XREG-RBASE TKL-CELL STR,
      9 XREG-RBASE TOKENS-CELL LDR,  9 9 1 ADDI,  9 XREG-RBASE TOKENS-CELL STR,
      11 XREG-RBASE INP-CELL STR,  0 1 MOVZ,  RET,
   TOK-NONE LABEL@ LBL,  11 XREG-RBASE INP-CELL STR,  0 0 MOVZ,  RET,
   end LBL, ;
;package

package ENGINE-EMIT
\ LFLUSH makes the code in [x9, CP) visible to instruction fetch; LFLUSHTO takes
\ the end in x11 instead, for code that stands above CP. Clobbers x10..x13.
\ macOS steps by 64 bytes: XNU leaves SCTLR_EL1.UCT clear, so a user-mode
\ CTR_EL0 read traps.
\ LFLUSHTO is registered as the sealed (FLUSHTO) engine helper: the fork
\ primitive's Linux child branches to it directly.
: EMIT-FLUSH ( -- )
   LBL {: end:label :}
   s" (FLUSH)" LFLUSH LABEL@ LABEL>N LFLUSHTO LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FLUSHTO)" LFLUSHTO LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LFLUSH LABEL@ LBL,
   11 CP 0 ADDI,
   LFLUSHTO LABEL@ LBL,
   LBL FL-DL !
   LBL FL-DD !
   LBL FL-IL !
   LBL FL-ID !
   HB-TARGET-MACOS? IF  13 64 MOVZ,
   ELSE
      $D53B002D EMITW                                       \ mrs x13, CTR_EL0
      12 13 15 ANDI,
      13 13 16 LSRI,  13 13 15 ANDI,  10 4 MOVZ,  13 10 13 LSLV,   \ x13 = 4 << DminLine
   THEN
   10 31 13 SUB,  10 9 10 AND,        \ x9 down to its line, or the last line is skipped
   FL-DL LABEL@ LBL,  10 11 CMP,  C-GE FL-DD LABEL@ BCOND,  10 DCCVAU,  10 10 13 ADD,  FL-DL LABEL@ B,
   FL-DD LABEL@ LBL,  DSB-ISH,
   HB-TARGET-MACOS? 0= IF
      10 4 MOVZ,  13 10 12 LSLV,                                   \ x13 = 4 << IminLine
   THEN
   10 31 13 SUB,  10 9 10 AND,
   FL-IL LABEL@ LBL,  10 11 CMP,  C-GE FL-ID LABEL@ BCOND,  10 ICIVAU,  10 10 13 ADD,  FL-IL LABEL@ B,
   FL-ID LABEL@ LBL,  DSB-ISH,  ISB,  RET,
   end LBL, ;

public
variable LHIDXBUILD

private
\ Emit: x6 = the first slot of record x3's key, its folded name and wid cell;
\ x8 = HIDX-SLOTS, a walk's most slots. Clobbers x2 x4 x5 x7 x15 x16.
: C-HIDX-CHAIN ( -- )
   LBL {: rinl:label :}
   5 DREC MOVZ,  5 3 5 MUL,  5 DBASE 5 ADD,
   2 5 40 LDR,
   16 5 24 ADDI,
   15 5 16 LDR,  15 15 DNAME-FLAG-BITS LSLI,  15 15 DNAME-FLAG-BITS LSRI,
   4 5 16 LDR,  4 4 DNAME-EXT ANDI,  4 rinl CBZ,
      16 5 24 LDR,
   rinl LBL,
   16 15 6 4 5 7 C-HIDX-HASH
   6 6 2 5 C-HIDX-SLOT,
   8 HIDX-SLOTS LIT64, ;

\ Emit: index record x3 in table x14 at its chain's first empty or stale slot;
\ meeting x3 before either writes nothing, and a walk of every slot dies.
\ Clobbers x2 x4 x5 x6 x7 x8 x15 x16 x17.
: C-HIDX-INS ( -- )
   LBL LBL LBL LBL {: iloop:label iempty:label iput:label idone:label :}
   C-HIDX-CHAIN
   iloop LBL,
      17 6 2 LSLI,  17 14 17 ADD,  4 17 0 LDRW,
      4 iempty CBZ,
      4 4 1 SUBI,  4 3 CMP,  C-EQ idone BCOND,
      4 NDICT CMP,  C-GE iput BCOND,
      8 8 1 SUBI,  8 HIDX-EMIT:LFULL LABEL@ CBZ,
      6 6 1 ADDI,  5 HIDX-SLOTS 1 - LIT64,  6 6 5 AND,  iloop B,
   iempty LBL,
      4 XREG-RBASE HIDX:CLAIMS LDR,  4 4 1 ADDI,  4 XREG-RBASE HIDX:CLAIMS STR,
   iput LBL,
      4 3 1 ADDI,  4 17 0 STRW,
   idone LBL, ;

\ Emit: branch to `held` when record x3's chain in table x14 holds x3 before
\ its first empty slot, the stretch every probe for the record's key walks;
\ else fall through. Clobbers x2 x4 x5 x6 x7 x8 x15 x16 x17.
: C-HIDX-HELD? ( label -- ) {: held:label :}
   LBL LBL {: hloop:label hnone:label :}
   C-HIDX-CHAIN
   hloop LBL,
      17 6 2 LSLI,  17 14 17 ADD,  4 17 0 LDRW,
      4 hnone CBZ,
      4 4 1 SUBI,  4 3 CMP,  C-EQ held BCOND,
      8 8 1 SUBI,  8 hnone CBZ,
      6 6 1 ADDI,  5 HIDX-SLOTS 1 - LIT64,  6 6 5 AND,  hloop B,
   hnone LBL, ;

\ LHIDXADD's and HIDX-EMIT:LREKEY's frame: a record, then every register their
\ walks, insert and load bound clobber; EMIT-HIDX's aret closes it.
: HIDX-SAVE, ( -- )
   RECORD-OPEN,  SP SP 96 SUBI,
   2 SP 0 STR,  3 SP 8 STR,  4 SP 16 STR,  5 SP 24 STR,
   6 SP 32 STR,  7 SP 40 STR,  14 SP 48 STR,  15 SP 56 STR,  16 SP 64 STR,  17 SP 72 STR,
   8 SP 80 STR, ;

\ LHIDXADD inserts record NDICT-1 mid-publish, saving its whole clobber set, and
\ compacts the table when HIDX:CLAIMS crosses HIDX:LOAD-MAX, sweeping the stale
\ slots rollback leaves. HIDX-EMIT:LREBUILD zeroes the table and HIDX:CLAIMS and
\ re-inserts [0,NDICT): the only operation that lowers HIDX:CLAIMS.
\ HIDX-EMIT:LFULL is the loud exit for the unreachable full wrap.
\ HIDX-EMIT:LREKEY (x3 = record index) re-indexes a record under its current wid
\ cell unless its chain already holds it, register-transparent.
\ A writer of a published record's wid cell calls it after the store: a rebuild
\ keys a record under the cell it holds then.
: EMIT-HIDX ( -- )
   LBL LBL LBL LBL LBL LBL LBL
   {: aret:label bfail:label floop:label fdone:label rret:label zloop:label
      zdone:label :}
   LBL LBL LBL {: bhave:label ains:label end:label :}
   s" (ADD)" LHIDXADD LABEL@ LABEL>N HIDX-EMIT:LREKEY LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (REKEY)" HIDX-EMIT:LREKEY LABEL@ LABEL>N LHIDXBUILD LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (BUILD)" LHIDXBUILD LABEL@ LABEL>N HIDX-EMIT:LREBUILD LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (REBUILD)" HIDX-EMIT:LREBUILD LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LHIDXADD LABEL@ LBL,
      HIDX-SAVE,
      14 XREG-RBASE HIDXP-CELL LDR,  14 aret CBZ,
      3 NDICT 0 ADDI,  3 3 1 SUBI,
      ains LBL,
      C-HIDX-INS
      \ the load bound: compact before chains can approach a full wrap
      4 XREG-RBASE HIDX:CLAIMS LDR,  5 HIDX:LOAD-MAX LIT64,  4 5 CMP,  C-LT aret BCOND,
      HIDX-EMIT:LREBUILD LABEL@ BL,
      aret LBL,
      2 SP 0 LDR,  3 SP 8 LDR,  4 SP 16 LDR,  5 SP 24 LDR,
      6 SP 32 LDR,  7 SP 40 LDR,  14 SP 48 LDR,  15 SP 56 LDR,  16 SP 64 LDR,  17 SP 72 LDR,
      8 SP 80 LDR,
      SP SP 96 ADDI,  RECORD-CLOSE,  RET,
   HIDX-EMIT:LREKEY LABEL@ LBL,
      HIDX-SAVE,
      14 XREG-RBASE HIDXP-CELL LDR,  14 aret CBZ,
      aret C-HIDX-HELD?
      ains B,
   LHIDXBUILD LABEL@ LBL,
      \ Startup BLs here between source setup and the interpret loop: save all
      \ it and the mmap syscall touch. A seeded start builds before the seed
      \ registers and the runtime-state pass reaches here again: an existing
      \ table is refilled in place, never mapped twice.
      RECORD-OPEN,  SP SP 112 SUBI,
      0 SP 0 STR,   1 SP 8 STR,   2 SP 16 STR,  3 SP 24 STR,
      4 SP 32 STR,   5 SP 40 STR,  6 SP 48 STR,  7 SP 56 STR,  8 SP 64 STR,
      13 SP 72 STR,  14 SP 80 STR, 15 SP 88 STR, 16 SP 96 STR, 17 SP 104 STR,
      14 XREG-RBASE HIDXP-CELL LDR,  14 bhave CBNZ,
      0 0 MOVZ,  1 HIDX-BYTES LIT64,  2 3 MOVZ,
      3 MAP-ANON-PRIVATE LIT64,  4 0 MOVN,  5 0 MOVZ,  NR-MMAP SYS,
      4 C-CS CSET,  4 bfail CBNZ,
      14 0 0 ADDI,  14 XREG-RBASE HIDXP-CELL STR,
      4 0 MOVZ,  4 XREG-RBASE HIDX:CLAIMS STR,             \ fresh pages hold no claims
      bhave LBL,
      HIDX-EMIT:LREBUILD LABEL@ BL,
      0 SP 0 LDR,   1 SP 8 LDR,   2 SP 16 LDR,  3 SP 24 LDR,
      4 SP 32 LDR,   5 SP 40 LDR,  6 SP 48 LDR,  7 SP 56 LDR,  8 SP 64 LDR,
      13 SP 72 LDR,  14 SP 80 LDR, 15 SP 88 LDR, 16 SP 96 LDR, 17 SP 104 LDR,
      SP SP 112 ADDI,  RECORD-CLOSE,  RET,
      bfail LBL,
         3 HIDX-BYTES LIT64,
         s" hb: mapping the dictionary index failed; raise the address-space limit (ulimit -v) above its size in bytes:"
         EXIT-STATUS:SYSTEM 3 DIE-LINE-VALUE,
   HIDX-EMIT:LREBUILD LABEL@ LBL,
      \ register-transparent: LHIDXADD and LHIDXBUILD call it mid-primitive
      \ with caller state live.
      SP SP 160 SUBI,
      30 SP 0 STR,   2 SP 8 STR,   3 SP 16 STR,  4 SP 24 STR,  5 SP 32 STR,
      6 SP 40 STR,   7 SP 48 STR,  8 SP 56 STR,  13 SP 64 STR, 14 SP 72 STR,
      15 SP 80 STR,  16 SP 88 STR, 17 SP 96 STR,
      14 XREG-RBASE HIDXP-CELL LDR,  14 rret CBZ,          \ pre-build window: nothing to compact
      \ NDICT <= DICT-CAP < HIDX:LOAD-MAX: the rebuilt table stays under the bound
      13 0 A64ICODE:MOVZ,  4 0 A64ICODE:MOVZ,  15 HIDX-BYTES A64ICODE:LIT64,
      zloop A64ICODE:LBL,
         13 15 A64ICODE:CMP,  A64ASM:C-GE zdone A64ICODE:BCOND,
         17 14 13 A64ICODE:ADD,  4 17 0 A64ICODE:STR,
         13 13 8 A64ICODE:ADDI,  zloop A64ICODE:B,
      zdone A64ICODE:LBL,
      4 XREG-RBASE HIDX:CLAIMS A64ICODE:STR,
      13 0 A64ICODE:MOVZ,
      floop A64ICODE:LBL,  13 NDICT A64ICODE:CMP,  A64ASM:C-GE fdone A64ICODE:BCOND,
         3 13 0 A64ICODE:ADDI,  C-HIDX-INS
         13 13 1 A64ICODE:ADDI,  floop A64ICODE:B,
      fdone A64ICODE:LBL,
      rret A64ICODE:LBL,
      30 A64ICODE:SP 0 A64ICODE:LDR,   2 A64ICODE:SP 8 A64ICODE:LDR,   3 A64ICODE:SP 16 A64ICODE:LDR,  4 A64ICODE:SP 24 A64ICODE:LDR,  5 A64ICODE:SP 32 A64ICODE:LDR,
      6 A64ICODE:SP 40 A64ICODE:LDR,   7 A64ICODE:SP 48 A64ICODE:LDR,  8 A64ICODE:SP 56 A64ICODE:LDR,  13 A64ICODE:SP 64 A64ICODE:LDR, 14 A64ICODE:SP 72 A64ICODE:LDR,
      15 A64ICODE:SP 80 A64ICODE:LDR,  16 A64ICODE:SP 88 A64ICODE:LDR, 17 A64ICODE:SP 96 A64ICODE:LDR,
      A64ICODE:SP A64ICODE:SP 160 A64ICODE:ADDI,  A64ICODE:RET,
   HIDX-EMIT:LFULL A64ICODE:LABEL@ A64ICODE:LBL,
      s" E-DICT-INDEX habu: dictionary index exhausted" EXIT-STATUS:INTERNAL CRASH:DIE-LINE,
   end A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

\ A dictionary slot's occurrence is owned by one anonymous mapping. The first
\ cell is the last issued number; the remaining DICT-CAP cells are indexed by
\ slot. None of these cells are in the rewindable DATA heap or captured image.
\ The last issued number rises by one per issue: 64 bits never run out.
: EMIT-DEF-OCC ( -- )
   LBL LBL LBL LBL LBL LBL
   {: lower:label raise:label loop:label raised:label
      done:label clear-loop:label :}
   LBL LBL LBL
   {: init-bad:label append-done:label end:label :}
   s" (DEF-OCC-ISSUE)" EM-DEF-OCC:LISSUE LABEL@ LABEL>N EM-DEF-OCC:LCOUNT LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DEF-OCC-COUNT)" EM-DEF-OCC:LCOUNT LABEL@ LABEL>N EM-DEF-OCC:LAPPEND LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DEF-OCC-APPEND)" EM-DEF-OCC:LAPPEND LABEL@ LABEL>N EM-DEF-OCC:LINIT LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DEF-OCC-INIT)" EM-DEF-OCC:LINIT LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EM-DEF-OCC:LISSUE LABEL@ LBL,
      SP SP 32 SUBI,
      9 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,  12 SP 24 STR,
      10 XREG-RBASE DEF-OCC:PTR-CELL LDR,  11 10 0 LDR,
      11 11 1 ADDI,  11 10 0 STR,
      12 9 3 LSLI,  12 10 12 ADD,  11 12 8 STR,
      9 SP 0 LDR,  10 SP 8 LDR,  11 SP 16 LDR,  12 SP 24 LDR,
      SP SP 32 ADDI,  RET,
   EM-DEF-OCC:LCOUNT LABEL@ LBL,
      RECORD-OPEN,  SP SP 64 SUBI,
      9 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,
      12 SP 24 STR,  13 SP 32 STR,  14 SP 40 STR,  15 SP 48 STR,
      10 NDICT 0 ADDI,
      9 10 CMP,  C-LT lower BCOND,  C-GT raise BCOND,
       done B,
       raise LBL,
         11 XREG-RBASE DEF-OCC:PTR-CELL LDR,  13 11 0 LDR,
      loop LBL,
         10 9 CMP,  C-CS raised BCOND,
         13 13 1 ADDI,
         12 10 3 LSLI,  12 11 12 ADD,  13 12 8 STR,
         10 10 1 ADDI,  loop B,
      raised LBL,
         13 11 0 STR,
         done B,
      lower LBL,
         EM-DEF-OCC:LREWIND-NDICT LABEL@ BL,
         12 XREG-RBASE NDICT-HW-CELL LDR,  12 NDICT CMP,  12 12 NDICT C-HI CSEL,
         12 XREG-RBASE NDICT-HW-CELL STR,
         12 XREG-RBASE DICT-CHANGES-CELL LDR,  12 12 1 ADDI,  12 XREG-RBASE DICT-CHANGES-CELL STR,
         11 XREG-RBASE DEF-OCC:PTR-CELL LDR,  10 9 0 ADDI,
      clear-loop LBL,
         10 NDICT CMP,  C-CS done BCOND,
         12 10 3 LSLI,  12 11 12 ADD,
         13 0 MOVZ,  13 12 8 STR,
         10 10 1 ADDI,  clear-loop B,
      done LBL,
      NDICT 9 0 ADDI,
      9 SP 0 LDR,  10 SP 8 LDR,  11 SP 16 LDR,
      12 SP 24 LDR,  13 SP 32 LDR,  14 SP 40 LDR,  15 SP 48 LDR,
      SP SP 64 ADDI,  RECORD-CLOSE,  RET,
   EM-DEF-OCC:LAPPEND LABEL@ LBL,
      RECORD-OPEN,  SP SP 80 SUBI,
      9 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,
      12 SP 24 STR,  13 SP 32 STR,  14 SP 40 STR,  15 SP 48 STR,
      16 SP 56 STR,  17 SP 64 STR,
      9 NDICT 1 ADDI,  EM-DEF-OCC:LCOUNT LABEL@ BL,
      \ Only APPEND publishes a new record. COUNT also restores old records.
      11 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,
      11 append-done CBZ,
      12 11 CHECKER-OWNER-ABI:HEADER-BYTES SUBI,
      13 12 0 LDR,  14 CHECKER-OWNER-ABI:MAGIC LIT64,
      13 14 CMP,  C-NE append-done BCOND,
      13 12 8 LDR,  14 CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF CELL + LIT64,
      13 14 CMP,  C-LT append-done BCOND,
      11 11 CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF LDR,  11 append-done CBZ,
         9 NDICT 1 SUBI,  9 G-PUSH  11 BLR,
      append-done LBL,
      9 SP 0 LDR,  10 SP 8 LDR,  11 SP 16 LDR,
      12 SP 24 LDR,  13 SP 32 LDR,  14 SP 40 LDR,  15 SP 48 LDR,
      16 SP 56 LDR,  17 SP 64 LDR,  SP SP 80 ADDI,  RECORD-CLOSE,  RET,
   \ Fresh process installation. Seed records already occupy [0,NDICT).
   EM-DEF-OCC:LINIT LABEL@ LBL,
      RECORD-OPEN,  SP SP 32 SUBI,  13 SP 0 STR,  14 SP 8 STR,  15 SP 16 STR,
      0 0 MOVZ,  1 DEF-OCC:STATE-BYTES LIT64,  2 3 MOVZ,
      3 MAP-ANON-PRIVATE LIT64,  4 0 MOVN,  5 0 MOVZ,
      NR-MMAP SYS,  C-CS init-bad BCOND,
      0 XREG-RBASE DEF-OCC:PTR-CELL STR,
      9 NDICT 0 ADDI,  NDICT 0 MOVZ,  EM-DEF-OCC:LCOUNT LABEL@ BL,
      13 SP 0 LDR,  14 SP 8 LDR,  15 SP 16 LDR,
      SP SP 32 ADDI,  RECORD-CLOSE,  RET,
   init-bad LBL,
      3 DEF-OCC:STATE-BYTES LIT64,
      s" hb: mapping the definition occurrence table failed; raise the address-space limit (ulimit -v) above its size in bytes:"
      EXIT-STATUS:SYSTEM 3 CRASH:DIE-LINE-VALUE,
   end A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

\ x9 names the four-byte patch (zero for an effect-only change); x10 names the
\ created record. Every record covering changed bytes is replaced separately.
\ Only the created record, its aliases and later records can cover them: an
\ older span reaching the created code lost its occurrence when CP was rewound
\ below its end (EMIT-DEF-OCC-RECLAIM), so both scans start at x10's slot.
: EMIT-DEF-OCC-OVERLAP ( -- )
   LBL LBL LBL LBL {: hit:label miss:label span:label end:label :}
   LBL LBL LBL LBL LBL LBL {: clear-loop:label clear-next:label cleared:label
      issue-loop:label issue-next:label issued:label :}
   s" (DEF-OCC-MATCH)" EM-DEF-OCC:LMATCH LABEL@ LABEL>N EM-DEF-OCC:LBEFORE LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DEF-OCC-BEFORE)" EM-DEF-OCC:LBEFORE LABEL@ LABEL>N EM-DEF-OCC:LAFTER LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DEF-OCC-AFTER)" EM-DEF-OCC:LAFTER LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EM-DEF-OCC:LMATCH LABEL@ LBL,
      12 0 MOVZ,
      11 10 CMP,  C-EQ hit BCOND,
      9 miss CBZ,
      15 11 40 LDR,  16 WL:RETIRED invert MOVN,
      15 16 CMP,  C-EQ span BCOND,
      15 0 CMPI,  C-LT miss BCOND,                          \ a package record, live or retired
   span LBL,
      15 11 0 LDR,  15 9 CMP,  C-HI miss BCOND,
      16 11 8 LDR,
      15 15 16 ADD,  15 9 CMP,  C-LS miss BCOND,
   hit LBL,
      12 1 MOVZ,  RET,
   miss LBL,
      12 0 MOVZ,  RET,
   EM-DEF-OCC:LBEFORE LABEL@ LBL,
      RECORD-OPEN,  SP SP 80 SUBI,
      9 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,
      12 SP 24 STR,  13 SP 32 STR,  14 SP 40 STR,  15 SP 48 STR,
      16 SP 56 STR,  17 SP 64 STR,
      13 10 DBASE SUB,  11 DREC MOVZ,  13 13 11 UDIV,
   clear-loop LBL,
      13 NDICT CMP,  C-CS cleared BCOND,
      11 DREC MOVZ,  11 13 11 MUL,  11 DBASE 11 ADD,
      EM-DEF-OCC:LMATCH LABEL@ BL,
      12 clear-next CBZ,
      15 XREG-RBASE DEF-OCC:PTR-CELL LDR,
      16 13 3 LSLI,  15 15 16 ADD,
      16 0 MOVZ,  16 15 8 STR,
   clear-next LBL,
      13 13 1 ADDI,  clear-loop B,
   cleared LBL,
      9 SP 0 LDR,  10 SP 8 LDR,  11 SP 16 LDR,
      12 SP 24 LDR,  13 SP 32 LDR,  14 SP 40 LDR,  15 SP 48 LDR,
      16 SP 56 LDR,  17 SP 64 LDR,
      SP SP 80 ADDI,  RECORD-CLOSE,  RET,
   EM-DEF-OCC:LAFTER LABEL@ LBL,
      RECORD-OPEN,  SP SP 80 SUBI,
      9 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,
      12 SP 24 STR,  13 SP 32 STR,  14 SP 40 STR,  15 SP 48 STR,
      16 SP 56 STR,  17 SP 64 STR,
      13 10 DBASE SUB,  11 DREC MOVZ,  13 13 11 UDIV,
   issue-loop LBL,
      13 NDICT CMP,  C-CS issued BCOND,
      11 DREC MOVZ,  11 13 11 MUL,  11 DBASE 11 ADD,
      EM-DEF-OCC:LMATCH LABEL@ BL,
      12 issue-next CBZ,
      9 13 0 ADDI,  EM-DEF-OCC:LISSUE LABEL@ BL,
      9 SP 0 LDR,
   issue-next LBL,
      13 13 1 ADDI,  issue-loop B,
   issued LBL,
      9 SP 0 LDR,  10 SP 8 LDR,  11 SP 16 LDR,
      12 SP 24 LDR,  13 SP 32 LDR,  14 SP 40 LDR,  15 SP 48 LDR,
      16 SP 56 LDR,  17 SP 64 LDR,
      SP SP 80 ADDI,  RECORD-CLOSE,  RET,
   end LBL, ;


public
\ LHEADREC: the package record a qualifier's head names, read by LFIND, a
\ qualified definition and `using`. Inside package A, or a part of it, the
\ head names A's part `A:head` first, then a top-level package. In: x9 =
\ head, x17 = its length. Out: x12 = the record or 0. It preserves x0, x1, x9,
\ x10, x13 and x17 and clobbers x2-x8, x11, x14-x16.
variable LHEADREC
private
: EMIT-HEAD-REC ( -- )
   LBL LBL LBL LBL LBL
   {: top:label inline:label bare:label done:label end:label :}
   s" (HEAD-ROW)" LHEADREC LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LHEADREC LABEL@ LBL,
   RECORD-OPEN,  SP SP 48 SUBI,
   0 SP 0 STR,  1 SP 8 STR,  9 SP 16 STR,
   10 SP 24 STR,  13 SP 32 STR,  17 SP 40 STR,
   0 9 0 ADDI,  1 17 0 ADDI,
   2 XREG-RBASE BOOT:NAMESPACE-WL-CELL LDR,
   5 XREG-RBASE ENCLOSING:REC LDR,  5 top CBNZ,
   5 XREG-RBASE PKG-REC-CELL LDR,  5 bare CBZ,
   top LBL,
   10 5 16 LDR,  10 10 DNAME-FLAG-BITS LSLI,  10 10 DNAME-FLAG-BITS LSRI,
   9 5 24 ADDI,
   14 5 16 LDR,  14 14 DNAME-EXT ANDI,  14 inline CBZ,
      9 5 24 LDR,
   inline LBL,
   WLFIND:LPAIR LABEL@ BL,
   12 done CBNZ,
   bare LBL,
   WLFIND:LENTRY LABEL@ BL,
   done LBL,
   0 SP 0 LDR,  1 SP 8 LDR,  9 SP 16 LDR,
   10 SP 24 LDR,  13 SP 32 LDR,  17 SP 40 LDR,
   SP SP 48 ADDI,  RECORD-CLOSE,  RET,
   end LBL, ;

\ LFIND's register ABI. In: x9 = name address, x10 = name length. Out:
\ x13 = 0 when the name is not in scope, else 1 | the folded record flags
\ (bit 1 immediate, bit 3 wide-effect, bit 4 internal); on a hit x11 = the record's code cell [0], x12 = its length cell [8],
\ and x5 = the matched record, zero on a miss. It clobbers x2-x17 and
\ preserves XDS (x19) and XREG-RBASE (x20).
\ x5 is the only way to read another cell of the record the name resolved to
\ (the sealed-WID gate reads [40]): an xt does not name a record, because
\ `EXPORT` publishes one body under several records and wids. WLFIND owns
\ the one-wordlist search, including exact matching and primitive fallback.
: EMIT-FIND ( -- )
   LBL LBL LBL LBL LBL LBL LBL
   LBL LBL LBL LBL LBL LBL LBL
   {: scan:label bare:label tail:label tail-scan:label qualified:label start:label miss:label
      hit:label open-pub:label enclosing-pri:label enclosing-pub:label global:label finish:label end:label :}
   s" (LFIND)" LFIND LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LFIND LABEL@ LBL,
   RECORD-OPEN, SP SP 48 SUBI,
   0 SP 0 STR,  1 SP 8 STR,
   17 0 MOVZ,
   scan LBL,
      17 10 CMP,  C-GE bare BCOND,
      14 9 17 ADD,  14 14 0 LDRB,  14 $3A CMPI,  C-EQ tail BCOND,
      17 17 1 ADDI,  scan B,
   tail LBL,
      17 0 CMPI,  C-EQ bare BCOND,
      14 17 1 ADDI,  14 10 CMP,  C-GE bare BCOND,
   tail-scan LBL,
      14 10 CMP,  C-GE qualified BCOND,
      15 9 14 ADD,  15 15 0 LDRB,  15 $3A CMPI,  C-EQ miss BCOND,
      14 14 1 ADDI,  tail-scan B,
   qualified LBL,
      LHEADREC LABEL@ BL,
      12 miss CBZ,
      2 12 0 LDR,  11 1 MOVZ,
      9 9 17 ADD,  9 9 1 ADDI,
      10 10 17 SUB,  10 10 1 SUBI,
      start B,
   bare LBL,
      11 0 MOVZ,  2 XREG-RBASE PKG-PRI-CELL LDR,
   start LBL,
      14 XREG-RBASE BOOT:GLOBAL-WL-CELL LDR,  2 0 CMPI,  2 14 2 C-EQ CSEL,
      9 SP 16 STR,  10 SP 24 STR,
      11 SP 32 STR,
      0 9 0 ADDI,  1 10 0 ADDI,
      WLFIND:LENTRY LABEL@ BL,
      12 hit CBNZ,
      9 SP 16 LDR,  10 SP 24 LDR,  11 SP 32 LDR,
      14 XREG-RBASE BOOT:GLOBAL-WL-CELL LDR,  2 14 CMP,  C-EQ miss BCOND,
      14 XREG-RBASE PKG-PRI-CELL LDR,  14 2 CMP,  C-NE open-pub BCOND,
         2 XREG-RBASE PKG-PUB-CELL LDR,  start B,
      open-pub LBL,
      14 XREG-RBASE PKG-PUB-CELL LDR,  14 2 CMP,  C-NE enclosing-pri BCOND,
         11 global CBNZ,
         2 XREG-RBASE ENCLOSING:PRI LDR,  start B,
      enclosing-pri LBL,
      11 miss CBNZ,
      14 XREG-RBASE ENCLOSING:PRI LDR,  14 2 CMP,  C-NE enclosing-pub BCOND,
         2 XREG-RBASE ENCLOSING:PUB LDR,  start B,
      enclosing-pub LBL,
      14 XREG-RBASE ENCLOSING:PUB LDR,  14 2 CMP,  C-NE miss BCOND,
      global LBL,
         2 0 MOVZ,  start B,
   hit LBL,
      5 12 0 ADDI,
      12 5 8 LDR,
      14 5 16 LDR,
      15 14 DNAME-WIDE ANDI,  15 15 59 LSRI,
      16 14 DNAME-INT ANDI,  16 16 59 LSRI,
      15 15 16 ORR,
      14 14 DNAME-IMM ANDI,  14 14 59 LSRI,
      14 14 15 ORR,
      13 1 MOVZ,  13 13 14 ORR,
      finish B,
   miss LBL,
      5 0 MOVZ,  13 0 MOVZ,
   finish LBL,
      0 SP 0 LDR,  1 SP 8 LDR,
      SP SP 48 ADDI, RECORD-CLOSE, RET,
   end LBL, ;
;package

package ENGINE-EMIT
using ENGINE-PRIMS

\ A name of at most DNAME-INL bytes as one little-endian cell, zero past its end.
: NAME-CELL ( str -- n ) {: s:str :}
   0  s STR:LEN 0 ?do  s STR:DATA i + c@  i 8 * lshift or  loop ;

\ The out-of-line names, then the primitive table as one data span: the count
\ at LNCOUNT, then each primitive's record from LDICT. An inline name is laid
\ as cells, since a BYTES, span inside the table's would overlap it.
: EMIT-DICT ( -- )
   ENGINE-PRIMS:DISTINCT
   0 BEGIN dup ENGINE-PRIMS:COUNT < WHILE
      dup NAME-LEN DNAME-INL > IF
         LBL over NAME-LABEL!
         dup NAME-LABEL LBL,
         dup NAME$ BYTES,
      ELSE
         -1 >LABEL over NAME-LABEL!
      THEN
      1 + REPEAT drop
   ASM-CP @
   LNCOUNT LABEL@ LBL,  ENGINE-PRIMS:COUNT DCQ,
   LDICT LABEL@ LBL,
   0 BEGIN dup ENGINE-PRIMS:COUNT < WHILE
      dup FIRST-LABEL DLBL,
      dup LAST-LABEL DLBL,
      dup NAME-LEN DNAME-INL > IF
         dup DNAME DNAME-EXT or DCQ,
         dup NAME-LABEL DLBL,
         0 DCQ,
      ELSE
         dup ENGINE-PRIMS:DNAME A64ICODE:DCQ,
         dup ENGINE-PRIMS:NAME$ NAME-CELL DCQ,
         0 DCQ,
      THEN
      dup HELPER-WID DCQ,
      1 + REPEAT drop
   ASM-CP @ DATA-SPAN+ ;

;package

;using
;using
;using
;using
;using
;using
