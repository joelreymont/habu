\ os-task/posix.f - OS-TASK on macOS and Linux: pthreads, POSIX semaphores on
\ Linux and Mach semaphores on macOS, nanosleep, sched_yield, munmap, the
\ guarded stacks' and a remap's mmap, and on Linux the task queue, an epoll
\ descriptor with an eventfd that wakes it.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/memory.f
require src/habu/layout.f
require src/habu/task-abi.f
require src/lib/time.f
require src/core/exit-status.f
require src/lib/string-option.f
require src/lib/fmt.f

package OS-TASK
EXPORT BOOT:data-base
EXPORT TASK:task-entry

$04 constant EINTR
$0B constant EAGAIN
$6E constant ETIMEDOUT                   \ Linux
1 constant CLOCK-MONOTONIC               \ Linux clockid_t
\ The latest mono-ns deadline a cell holds.
$7FFFFFFFFFFFFFFF constant NS-MAX

\ sem_wait blocks inside the call; that is safe because the generated body
\ passes its arguments from the calling task's own data stack.
PROCESS-SYMBOLS

FUNCTION: SEM-INIT-CALL sem_init ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: SEM-WAIT-CALL sem_wait ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SEM-POST-CALL sem_post ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SEM-DESTROY-CALL sem_destroy ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: SEM-TRYWAIT-CALL sem_trywait ( ^u8 -- i32 ) ;FUNCTION

\ sem_clockwait (glibc 2.30) takes an absolute deadline on the named clock.
FUNCTION: SEM-CLOCKWAIT-CALL sem_clockwait ( ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CLOCK-GETTIME-CALL clock_gettime ( n ^u8 -- i32 ) ;FUNCTION

\ Darwin's unnamed POSIX semaphore entry points are ENOSYS stubs. A Mach
\ semaphore is a process-owned port name stored in the same record. Its wait
\ result is a kernel return code, never errno. semaphore_timedwait takes a
\ relative mach_timespec_t { unsigned tv_sec; int tv_nsec } by value, one
\ register with tv_sec in the low half; a zero timespec tries once.
14 constant MACH-ABORTED
49 constant MACH-TIMED-OUT
0 constant MACH-FIFO
$FFFFFFFF constant MACH-SEC-MAX
FUNCTION: MACH-SEM-CREATE semaphore_create ( n ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: MACH-SEM-DESTROY semaphore_destroy ( n n -- i32 ) ;FUNCTION
FUNCTION: MACH-SEM-WAIT semaphore_wait ( n -- i32 ) ;FUNCTION
FUNCTION: MACH-SEM-SIGNAL semaphore_signal ( n -- i32 ) ;FUNCTION
FUNCTION: MACH-SEM-TIMEDWAIT semaphore_timedwait ( n n -- i32 ) ;FUNCTION

FUNCTION: NANOSLEEP-CALL nanosleep ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: SCHED-YIELD-CALL sched_yield ( -- i32 ) ;FUNCTION
FUNCTION: MUNMAP-CALL munmap ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: MADVISE-CALL madvise ( ^u8 n i32 -- i32 ) ;FUNCTION
4 constant MADV-DONTNEED   \ Linux's, include/uapi/asm-generic/mman-common.h

\ pthread_create writes the pthread_t into the TCB's THREAD cell and passes the
\ TCB to the entry (TASK-ABI's code address, null attribute); pthread_join
\ writes the thread's exit value into the TCB's RET cell.
FUNCTION: PTHREAD-CREATE-CALL pthread_create ( ^u8 n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: PTHREAD-JOIN-CALL pthread_join ( n ^u8 -- i32 ) ;FUNCTION

FUNCTION: MUTEX-LOCK-CALL pthread_mutex_lock ( ^u8 -- i32 ) ;FUNCTION

\ pthread_key_create writes the key into the cell, 8 bytes on macOS and 4 on
\ Linux; the second argument is the destructor, 0 for none.
FUNCTION: KEY-CREATE-CALL pthread_key_create ( ^u8 n -- i32 ) ;FUNCTION

public
PROCESS-SYMBOLS
FUNCTION: UNLOCK pthread_mutex_unlock ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: KEY-FREE pthread_key_delete ( n -- i32 ) ;FUNCTION
FUNCTION: KEY! pthread_setspecific ( n n -- i32 ) ;FUNCTION
FUNCTION: KEY@ pthread_getspecific ( n -- n ) ;FUNCTION

private
\ A failed libc call's cause: errno, -1 when it is 0.
: LIBC-ERR ( -- n )
   FFI:ERRNO dup 0= if drop -1 then ;

\ A libc call that answers -1 and sets errno.
: LIBC-RC ( n -- n )
   0= if 0 exit then
   LIBC-ERR ;

\ A Mach call, whose kern_return_t is no errno.
: MACH-RC ( n -- n )
   0<> if -1 exit then
   0 ;

\ libSystem's mach_task_self_ holds the task port name the process already
\ owns, where each task_self_trap call adds a reference its caller must give
\ back. The global's address, 0 until this process finds it; a call reads the
\ name through it, since libSystem resets the global in a forked child.
SCRATCH-VARIABLE TASK-PORT-ADDR

CAST: GLOBAL>PTR ( n -- ^u8 )

\ mach_task_self_'s address, 0 when the process has none.
: TASK-PORT-FIND ( -- n )
   TASK-PORT-ADDR atomic@ {: held:n :}
   held 0<> if held exit then
   FFI:PROCESS-HANDLE s\" mach_task_self_\z" STR:DATA FFI:DLSYM {: addr:n :}
   addr 0= if 0 exit then
   0 addr TASK-PORT-ADDR atomic-cas drop
   addr ;

\ The task port name; 0, no port, when the process has no mach_task_self_.
: TASK-PORT ( -- n )
   TASK-PORT-FIND {: addr:n :}
   addr 0= if 0 exit then
   addr GLOBAL>PTR LE:U32@ ;

\ Sets the cause FS:ERRNO answers after the E-TASK-THREAD it throws.
: FAIL ( n -- )
   data-base FS-ABI:ERRNO-OFF + !
   E-TASK-THREAD throw ;

public
\ For a call that fails only when its primitive is broken, which no caller
\ can recover from: the process ends, naming the call and its cause n.
: DIE-ERRNO ( n str -- ) {: rc:n why:str :}
   SB-RESET why SB-APPEND s" : errno " SB-APPEND rc FMT:SB-INT
   SB$ EXIT-STATUS:SYSTEM die ;
private

\ Past a timeout, a zero count, a signal or a Mach abort, a wait fails only
\ on a broken semaphore or clock, which no caller recovers from.
: TIMED-WAIT$ ( -- str )
   s" os-task: a timed semaphore wait failed" ;

: TRY-WAIT$ ( -- str )
   s" os-task: a semaphore try-wait failed" ;

\ The task's timespecs, struct timespec on an LP64 host: a sleep's request
\ and remainder; a timed wait's deadline in the request, since a task is in
\ SLEEP-NS or SEM-WAIT-NS, never both.
: REQ ( -- ^n )
   data-base OS-TASK-ABI:REQ-OFF + ;

: REM ( -- ^n )
   data-base OS-TASK-ABI:REM-OFF + ;

: SPEC! ( n ^n -- ) {: ns:n spec:^ :}
   ns TIME:NS-PER-S /   spec !
   ns TIME:NS-PER-S mod spec 1 cells + ! ;

: SPEC@ ( ^n -- n ) {: spec:^ :}
   spec @ TIME:NS-PER-S *
   spec 1 cells + @ + ;

: LEFT-NS ( n -- n ) {: deadline:n :}
   mono-ns {: now:n :}
   deadline now <= if 0 exit then
   deadline now - ;

\ PTHREAD_MUTEX_INITIALIZER's Darwin signature.
$32AAABA7 constant DARWIN-MUTEX-SIG

public
\ A lock's bytes: room for a pthread_mutex_t on either host.
$80 constant LOCK-BYTES

\ PTHREAD_MUTEX_INITIALIZER: Darwin's _PTHREAD_MUTEX_SIG_init then zeros,
\ glibc's zeros.
: LOCK-INIT ( ^u8 -- )
   CELL-VIEW {: m:^ :}
   LOCK-BYTES 1 cells / 0 ?do 0 m i cells + ! loop
   HB-TARGET-MACOS? if DARWIN-MUTEX-SIG m ! then ;

\ A zero Darwin signature is no mutex: set the initializer's from 0 only, so a
\ lost race, or a signature a lock already wrote, leaves a held mutex alone.
: LOCK ( ^u8 -- n ) {: m:^ :}
   HB-TARGET-MACOS? if 0 DARWIN-MUTEX-SIG m CELL-VIEW atomic-cas drop then
   m MUTEX-LOCK-CALL ;

: KEY-NEW ( ^u8 -- n )
   0 KEY-CREATE-CALL ;

\ pthread_getspecific's address, 0 when the process has none.
: KEY-GETTER ( -- n )
   FFI:PROCESS-HANDLE s\" pthread_getspecific\z" STR:DATA FFI:DLSYM ;

: THREAD-START ( ^n -- n ) {: tcb:^ :}
   tcb TASK-ABI:TCB.THREAD BYTE-VIEW 0 task-entry tcb BYTE-VIEW
   PTHREAD-CREATE-CALL ;

: THREAD-JOIN ( ^n -- n ) {: tcb:^ :}
   tcb TASK-ABI:TCB.THREAD @ tcb TASK-ABI:TCB.RET BYTE-VIEW
   PTHREAD-JOIN-CALL ;

\ sched_yield never fails on Linux or macOS.
: YIELD ( -- )
   SCHED-YIELD-CALL drop ;

: UNMAP ( str -- n )
   dup STR:DATA swap STR:LEN MUNMAP-CALL LIBC-RC ;

\ Gives back the pages of the span at its address and length, so they read as
\ zero at their next touch; a failure answers -1. On Linux madvise
\ MADV_DONTNEED drops them and they stay mapped: a failure leaves the mapping
\ whole. macOS's MADV_DONTNEED need not zero them, so there fresh anonymous
\ read-write pages are mapped over the span; the engine's mmap keeps no cause.
: REMAP ( str -- n )
   HB-TARGET-LINUX? if
      dup STR:DATA swap STR:LEN MADV-DONTNEED MADVISE-CALL 0= if 0 exit then
      -1 exit
   then
   dup STR:DATA PTR>N swap STR:LEN {: at:n len:n :}
   at len MEM-PROT-RW MEM-MAP-PRIVATE-ANON-FIXED MEM-ANON-FD MEM-OFF-ZERO mmap
   at = if 0 exit then
   -1 ;

\ Nothing: the kernel backs a page when code first touches it.
: COMMIT ( str -- ) drop ;

\ nanosleep reports EINTR with the time it did not serve: the retry asks for
\ exactly that remainder, so no signal can shorten the sleep. The remainder is
\ capped by what is left of an absolute deadline taken before the first call,
\ so no storm of signals can stretch the total either.
: SLEEP-NS ( n -- n ) {: ns:n :}
   mono-ns {: now:n :}
   ns NS-MAX now - min now + {: deadline:n :}
   ns REQ SPEC!
   begin
      REQ BYTE-VIEW REM BYTE-VIEW NANOSLEEP-CALL 0= if 0 exit then
      FFI:ERRNO dup EINTR <> if exit then drop
      REM SPEC@ deadline LEFT-NS min {: next:n :}
      next 0 <= if 0 exit then
      next REQ SPEC!
   again ;

: SEM-INIT ( ^u8 n -- n ) {: obj:^ value:n :}
   HB-TARGET-MACOS? if
      TASK-PORT dup 0= if drop -1 exit then
      obj MACH-FIFO value MACH-SEM-CREATE MACH-RC exit
   then
   obj 0 value SEM-INIT-CALL LIBC-RC ;

\ The Mach port name is cleared once the semaphore is gone.
: SEM-DESTROY ( ^u8 -- n ) {: obj:^ :}
   HB-TARGET-MACOS? if
      TASK-PORT dup 0= if drop -1 exit then
      obj LE:U32@ MACH-SEM-DESTROY MACH-RC
      dup 0= if 0 obj LE:U32! then
      exit
   then
   obj SEM-DESTROY-CALL LIBC-RC ;

: SEM-POST ( ^u8 -- n ) {: obj:^ :}
   HB-TARGET-MACOS? if obj LE:U32@ MACH-SEM-SIGNAL MACH-RC exit then
   obj SEM-POST-CALL LIBC-RC ;

private
\ A signal interrupts the wait without consuming a count, so an aborted wait
\ retries.
: MACH-WAIT ( ^u8 -- n ) {: obj:^ :}
   begin
      obj LE:U32@ MACH-SEM-WAIT
      dup 0= if exit then
      MACH-ABORTED <> if -1 exit then
   again ;

\ Ends the process for a Mach call that failed, naming its kern_return_t.
: MACH-DIE ( n str -- ) {: kr:n why:str :}
   SB-RESET why SB-APPEND s" : kern_return " SB-APPEND kr FMT:SB-INT
   SB$ EXIT-STATUS:SYSTEM die ;

\ True when it took a count. A timeout means the count was zero; an aborted
\ wait retries as MACH-WAIT does.
: MACH-TRY-WAIT ( ^u8 -- bool ) {: obj:^ :}
   begin
      obj LE:U32@ 0 MACH-SEM-TIMEDWAIT
      dup 0= if drop true exit then
      dup MACH-TIMED-OUT = if drop false exit then
      dup MACH-ABORTED <> if TRY-WAIT$ MACH-DIE then
      drop
   again ;

\ A wait longer than tv_sec can hold asks for the most it can and leaves the
\ rest to the caller's next turn.
: MACH-SPEC ( n -- n ) {: ns:n :}
   ns TIME:NS-PER-S / MACH-SEC-MAX > if MACH-SEC-MAX exit then
   ns TIME:NS-PER-S /   ns TIME:NS-PER-S mod 32 lshift or ;

: MACH-WAIT-NS ( n ^u8 -- bool ) {: ns:n obj:^ :}
   obj LE:U32@ ns MACH-SPEC MACH-SEM-TIMEDWAIT
   dup 0= if drop true exit then
   dup MACH-TIMED-OUT = over MACH-ABORTED = or if drop false exit then
   TIMED-WAIT$ MACH-DIE ;

\ The deadline is CLOCK_MONOTONIC's own now plus ns. The caller measured ns
\ against its own mono-ns, so now plus ns may pass NS-MAX and is clamped
\ there; the caller judges its deadline by mono-ns and waits again if the
\ clamped wait ends before it.
: POSIX-WAIT-NS ( n ^u8 -- bool ) {: ns:n obj:^ :}
   CLOCK-MONOTONIC REQ BYTE-VIEW CLOCK-GETTIME-CALL 0<> if
      LIBC-ERR s" os-task: reading CLOCK_MONOTONIC failed" DIE-ERRNO
   then
   REQ SPEC@ {: now:n :}
   ns NS-MAX now - min now + REQ SPEC!
   obj CLOCK-MONOTONIC REQ BYTE-VIEW SEM-CLOCKWAIT-CALL
   0= if true exit then
   FFI:ERRNO dup ETIMEDOUT = swap EINTR = or if false exit then
   LIBC-ERR TIMED-WAIT$ DIE-ERRNO ;

public
: SEM-WAIT ( ^u8 -- n ) {: obj:^ :}
   HB-TARGET-MACOS? if obj MACH-WAIT exit then
   begin
      obj SEM-WAIT-CALL 0= if 0 exit then
      FFI:ERRNO EINTR <> if LIBC-ERR exit then
   again ;

\ True when it took a count.
: SEM-TRY-WAIT ( ^u8 -- bool ) {: obj:^ :}
   HB-TARGET-MACOS? if obj MACH-TRY-WAIT exit then
   begin
      obj SEM-TRYWAIT-CALL 0= if true exit then
      FFI:ERRNO EAGAIN = if false exit then
      FFI:ERRNO EINTR <> if LIBC-ERR TRY-WAIT$ DIE-ERRNO then
   again ;

\ One bounded wait: true when it took a count, false when the time ran out
\ or a signal cut the wait short.
: SEM-WAIT-NS ( n ^u8 -- bool )
   HB-TARGET-MACOS? if MACH-WAIT-NS exit then
   POSIX-WAIT-NS ;

private
HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: EPOLL-CREATE-CALL epoll_create1 ( n -- i32 ) ;FUNCTION
FUNCTION: EPOLL-CTL-CALL epoll_ctl ( n n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: EVENTFD-CALL eventfd ( n n -- i32 ) ;FUNCTION
FUNCTION: EVENTFD-WRITE-CALL eventfd_write ( n n -- i32 ) ;FUNCTION
FUNCTION: CLOSE-CALL close ( n -- i32 ) ;FUNCTION

$80000 constant EPOLL-CLOEXEC            \ also EFD_CLOEXEC
$800 constant EFD-NONBLOCK
1 constant EPOLL-CTL-ADD

\ epoll_event { u32 events; u64 data }, data at 4 on x86-64 (packed) and at 8
\ on arm64: EPOLLIN|EPOLLET under data 0 in either layout.
create QUEUE-EVENT $80000001 , 0 ,

: CLOSE-FD ( n -- )
   dup 0 < if drop exit then
   CLOSE-CALL drop ;

\ Keeps the failed call's errno, then closes what was made (-1 for none).
: QUEUE-REJECT ( n n -- ) {: ep:n ev:n :}
   FFI:ERRNO
   ep CLOSE-FD  ev CLOSE-FD
   FAIL ;

: QUEUE-EPOLL ( -- n )
   EPOLL-CLOEXEC EPOLL-CREATE-CALL
   dup 0 < if -1 QUEUE-REJECT then ;

: QUEUE-EVENTFD ( n -- n ) {: ep:n :}
   0 EPOLL-CLOEXEC EFD-NONBLOCK or EVENTFD-CALL
   dup 0 < if drop ep -1 QUEUE-REJECT then ;

\ Edge-triggered, so the eventfd is never read.
: QUEUE-ADD ( n n -- ) {: ep:n ev:n :}
   ep EPOLL-CTL-ADD ev QUEUE-EVENT EPOLL-CTL-CALL
   0 <> if ep ev QUEUE-REJECT then ;

public
\ A task's queue: its epoll descriptor in the low 32 bits, the eventfd that
\ wakes it, registered under event data 0, in the high 32; never 0.
: QUEUE-OPEN ( -- n )
   QUEUE-EPOLL dup QUEUE-EVENTFD {: ep:n ev:n :}
   ep ev QUEUE-ADD
   ev 32 lshift ep or ;

: QUEUE-WAKE ( n -- n )
   32 rshift 1 EVENTFD-WRITE-CALL LIBC-RC ;

\ Closes both descriptors of a queue QUEUE-OPEN made.
: QUEUE-CLOSE ( n -- )
   dup $FFFFFFFF and CLOSE-FD  32 rshift CLOSE-FD ;
[then]

HB-TARGET-MACOS? [if]
public
\ macOS opens no queue, so it has none to wake.
: QUEUE-WAKE ( n -- n )
   drop 0 ;
[then]

private

\ A task's data, return and loop stacks, each between two inaccessible pages.

\ The address a raw mmap returned, as the byte pointer of the mapping the
\ word below just made.
CAST: MAPPED>PTR ( n -- ^u8 )

: GUARDED-SPAN-BYTES ( n -- n ) {: cap:n :}
   cap STACK-ABI:PAGE-BYTES 3 * + ;

: GUARDED-BASE ( n n -- n ) {: span:n cap:n :}
   span STACK-ABI:PAGE-BYTES 2 * + 1 - STACK-ABI:PAGE-BYTES negate and ;

: UNMAP-SLIVER ( n n -- ) {: at:n bytes:n :}
   bytes 0 = if exit then
   at MAPPED>PTR bytes munmap 0 <> if E-MEM-UNMAP throw then ;

public

\ The kernel hands back a span on its own granule, so the page-aligned base
\ lands up to one page into it. The head and tail slivers outside
\ [base - PAGE, base + cap + PAGE) are unmapped right away, so the extent that
\ stays mapped is exactly the two guard pages around the capacity and the
\ release below unmaps exactly that. A release computed from the span would
\ reach past its end into whatever the kernel mapped next (a task's DATA
\ region).
: ALLOC-GUARDED ( n -- ^u8 n ) {: cap:n :}
   cap GUARDED-SPAN-BYTES {: span-bytes:n :}
   MEM-ADDR-ANY span-bytes MEM-PROT-NONE MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap {: span:n :}
   span 0 < if span-bytes s" a guarded stack" REJECTION:MAP-PASS then
   span cap GUARDED-BASE {: base:n :}
   base STACK-ABI:PAGE-BYTES - {: lo:n :}
   base cap + STACK-ABI:PAGE-BYTES + {: hi:n :}
   span lo span - UNMAP-SLIVER
   hi span span-bytes + hi - UNMAP-SLIVER
   base cap MEM-PROT-RW MEM-MAP-PRIVATE-ANON-FIXED MEM-ANON-FD MEM-OFF-ZERO mmap base <> if
      \ The reserve still owns [lo, hi) when the fixed writable remap fails.
      \ Report a rejecting cleanup rather than losing that mapping too.
      lo cap STACK-ABI:PAGE-BYTES 2 * + UNMAP-SLIVER
      cap s" a guarded stack" REJECTION:MAP-PASS
   then
   base MAPPED>PTR cap ;

\ Unmaps exactly the extent ALLOC-GUARDED kept, never the inside of one
\ mapping, so munmap fails only on a broken address: the process ends.
: RELEASE-GUARDED ( ^u8 n -- ) {: base:^ cap:n :}
   base STACK-ABI:PAGE-BYTES - cap STACK-ABI:PAGE-BYTES 2 * + >str UNMAP
   dup 0= if drop exit then
   s" os-task: releasing a guarded stack failed" DIE-ERRNO ;
;package
