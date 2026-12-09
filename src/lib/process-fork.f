\ process-fork.f - checked fork wrappers (package PROC-FORK).
\ CHECKED is not named FORK: that tail would case-insensitively shadow the core
\ `fork`, which RAW reaches.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/core/compile-reads.f
require src/lib/task.f                       \ TASK:CHILD-RESET, registered below
require src/core/dynamic-storage.f
require src/habu/address-cells.f
require src/habu/profiler.f                 \ PROFILER:CHILD-RESET, registered below, and ACROSS-FORK
require src/lib/process.f
require src/lib/os-file.f                    \ OS-FILE:ACROSS-FORK, held around the fork
require src/lib/fd-lock.f                    \ FD-LOCK:WITH, held around the fork
require src/lib/fs-mutate.f                  \ FS:CLEANUP-RESET, registered below
require src/lib/at-exit.f                    \ AT-EXIT:CHILD-RESET, registered below
require src/lib/process-tree.f               \ PROC-TREE:CHILD-RESET, registered below
require src/lib/fork-child.f                 \ the resets RAW runs in the child
require src/lib/memory.f                     \ MEM:WITH-BYTES holds RAW's two masks
require src/lib/ffi-abi.f                    \ pthread_sigmask is declared here, not assumed

package PROC-FORK

private

\ An engine or AOT linker closure module never requires fork-child.f (no claim
\ owns its cells), so the one fork registers its resets here.
: REGISTER-RESETS ( -- )
   [: TASK:CHILD-RESET ;] FORK-CHILD:REGISTER
   [: FS:CLEANUP-RESET ;] FORK-CHILD:REGISTER
   [: PROC-TREE:CHILD-RESET ;] FORK-CHILD:REGISTER
   [: AT-EXIT:CHILD-RESET ;] FORK-CHILD:REGISTER
   [: PROFILER:CHILD-RESET ;] FORK-CHILD:REGISTER ;
REGISTER-RESETS

\ Only ACROSS-FORK runs a caller's word under the address-cell registry's lock
\ or the remap lock, so the thread forking here holds neither already.
: FORK-REGISTRIES-HELD ( -- n )
   [: [: fork ;] DYNAMIC-STORAGE:ACROSS-FORK ;] ADDRESS-CELLS:ACROSS-FORK ;

\ FD-LOCK, then the SIGPIPE lock, the profiler's lock, the address-cell
\ registry's and the remap lock: a holder of one takes only locks after it.
: FORK-HELD ( -- n )
   [: [: [: FORK-REGISTRIES-HELD ;] PROFILER:ACROSS-FORK ;]
      OS-FILE:ACROSS-FORK ;] FD-LOCK:WITH ;

\ glibc's sigset_t is 128 bytes and macOS's 4: the larger holds either.
128 constant SIGSET-BYTES

\ SIGSEGV, SIGILL, SIGFPE and SIGTRAP carry the same number on both hosts;
\ SIGBUS and the two `how` values do not.
11 constant SIGSEGV
4 constant SIGILL
8 constant SIGFPE
5 constant SIGTRAP

: SIGBUS ( -- n )
   HB-TARGET-LINUX? if 7 else 10 then ;

: SIG-BLOCK ( -- n )
   HB-TARGET-LINUX? if 0 else 1 then ;

: SIG-SETMASK ( -- n )
   HB-TARGET-LINUX? if 2 else 3 then ;

PROCESS-SYMBOLS

FUNCTION: SIGMASK-CALL pthread_sigmask ( n ^u8 ^u8 -- i32 )
;FUNCTION

FUNCTION: SIGFILL-CALL sigfillset ( ^u8 -- i32 )
;FUNCTION

FUNCTION: SIGDEL-CALL sigdelset ( ^u8 n -- i32 )
;FUNCTION

: MASK-OK ( n -- )
   0 <> if E-PROC-SPAWN throw then ;

: UNBLOCK ( ^u8 n -- )
   SIGDEL-CALL MASK-OK ;

\ The engine's crash and breakpoint handlers stay reachable: a fault raised
\ while blocked kills the process on Linux and refaults for ever on macOS.
: ASYNC-SET ( ^u8 -- ) {: set:^ :}
   set SIGFILL-CALL MASK-OK
   set SIGSEGV UNBLOCK
   set SIGBUS UNBLOCK
   set SIGILL UNBLOCK
   set SIGFPE UNBLOCK
   set SIGTRAP UNBLOCK ;

\ The thread's old mask follows the set in RAW's buffer.
: OLD-MASK ( ^u8 -- ^u8 )
   SIGSET-BYTES + ;

: BLOCK-ASYNC ( ^u8 -- ) {: set:^ :}
   set ASYNC-SET
   SIG-BLOCK set set OLD-MASK SIGMASK-CALL MASK-OK ;

\ The answer is dropped: the call cannot fail once BLOCK-ASYNC's did not, and
\ the child runs this before RAW has returned.
: RESTORE-MASK ( ^u8 -- ) {: set:^ :}
   SIG-SETMASK set OLD-MASK set SIGMASK-CALL drop ;

: FORK-MASKED ( ^u8 -- pid ) {: set:^ :}
   set BLOCK-ASYNC
   [: FORK-HELD >PID dup PID>N 0= if FORK-CHILD:RESET then ;]
   [: set RESTORE-MASK ;] finally ;

public

\ A caught stop signal reaches the child after its resets, under the default
\ action. A rejection throws before the fork, but a failed fork answers pid < 0.
: RAW ( -- pid )
   COMPILE-READS:MISS
   SIGSET-BYTES 2 * MEM:BYTES-ALLOC-LEN
   [: drop FORK-MASKED ;] MEM:WITH-BYTES ;

: CHECKED ( -- pid )
   RAW {: pid:pid :}
   pid PID>N 0 < if E-PROC-SPAWN throw then
   pid ;

\ Closes every descriptor from n up but fd; a last of -1 means all, so the
\ range below fd is skipped when fd is n.
: CLOSE-EXCEPT ( n fd -- )
   FD>N {: first:n keep:n :}
   keep first > if first keep 1 - close-range drop then
   keep 1 + first max -1 close-range drop ;

;package
