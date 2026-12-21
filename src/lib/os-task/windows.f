\ os-task/windows.f - OS-TASK on Windows over KERNEL32: semaphores, threads, SRW
\ locks, TLS slots, Sleep, SwitchToThread, VirtualAlloc, VirtualFree and events.
\ A failure's cause is GetLastError in Linux's errno numbers
\ (OS-FILE:WIN>ERRNO), -1 when the host gave none. A semaphore record holds its
\ HANDLE in its first cell, a lock is one SRWLOCK cell, and a TCB's THREAD cell
\ holds the thread's HANDLE. A timed wait or sleep rounds up to whole
\ milliseconds; the timer's tick may end it up to one tick late.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/os-file.f
require src/lib/memory.f
require src/habu/layout.f
require src/habu/task-abi.f
require src/core/exit-status.f
require src/lib/string-option.f
require src/lib/fmt.f

package OS-TASK
EXPORT BOOT:data-base
EXPORT TASK:task-entry

1000000 constant NS-PER-MS
$FFFFFFFF constant INFINITE
\ The longest finite wait, one millisecond short of INFINITE.
$FFFFFFFE constant MS-MAX
258 constant WAIT-TIMEOUT
$7FFFFFFF constant SEM-MAX               \ SEM_VALUE_MAX
$1000 constant MEM-COMMIT
$2000 constant MEM-RESERVE
$4000 constant MEM-DECOMMIT
$8000 constant MEM-RELEASE
1 constant PAGE-NOACCESS
4 constant PAGE-READWRITE
$FFFFFFFF constant TLS-OUT-OF-INDEXES

LIBRARY KERNEL32.dll
FUNCTION: CREATE-SEMAPHORE CreateSemaphoreW ( n n n n -- n ) ;FUNCTION
FUNCTION: RELEASE-SEMAPHORE ReleaseSemaphore ( n n n -- i32 ) ;FUNCTION
FUNCTION: WAIT-ONE WaitForSingleObject ( n n -- u32 ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
\ CreateThread passes the TCB to the entry (TASK-ABI's code address) with the
\ default security, stack size and flags; GetExitCodeThread writes a DWORD.
FUNCTION: CREATE-THREAD CreateThread ( n n n ^u8 n n -- n ) ;FUNCTION
FUNCTION: EXIT-CODE GetExitCodeThread ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SRW-LOCK AcquireSRWLockExclusive ( ^u8 -- ) ;FUNCTION
FUNCTION: SRW-UNLOCK ReleaseSRWLockExclusive ( ^u8 -- ) ;FUNCTION
FUNCTION: TLS-ALLOC TlsAlloc ( -- u32 ) ;FUNCTION
FUNCTION: TLS-FREE TlsFree ( n -- i32 ) ;FUNCTION
FUNCTION: TLS-SET TlsSetValue ( n n -- i32 ) ;FUNCTION
FUNCTION: SLEEP-MS Sleep ( n -- ) ;FUNCTION
FUNCTION: SWITCH-THREAD SwitchToThread ( -- i32 ) ;FUNCTION
FUNCTION: VIRTUAL-ALLOC VirtualAlloc ( n n n n -- n ) ;FUNCTION
FUNCTION: VIRTUAL-FREE VirtualFree ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: CREATE-EVENT CreateEventW ( n n n n -- n ) ;FUNCTION
FUNCTION: SET-EVENT SetEvent ( n -- i32 ) ;FUNCTION

public
LIBRARY KERNEL32.dll
FUNCTION: KEY@ TlsGetValue ( n -- n ) ;FUNCTION

private
\ The last call's cause: its errno, -1 when GetLastError is 0.
: WIN-ERR ( -- n )
   FFI:ERRNO dup 0= if drop -1 exit then
   OS-FILE:WIN>ERRNO ;

\ A BOOL call's answer: 0, else the cause.
: BOOL-RC ( n -- n )
   0<> if 0 exit then
   WIN-ERR ;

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

\ ns as a wait's milliseconds, rounded up and capped at MS-MAX.
: NS>MS ( n -- n )
   {: ns:n :}
   ns 0 <= if 0 exit then
   ns NS-PER-MS /  ns NS-PER-MS mod 0<> if 1+ then
   MS-MAX min ;

: HANDLE@ ( ^u8 -- n )
   CELL-VIEW @ ;

public
\ A lock's bytes: one SRWLOCK.
1 cells constant LOCK-BYTES

\ SRWLOCK_INIT.
: LOCK-INIT ( ^u8 -- )
   0 swap CELL-VIEW ! ;

: LOCK ( ^u8 -- n )
   SRW-LOCK 0 ;

: UNLOCK ( ^u8 -- n )
   SRW-UNLOCK 0 ;

: KEY-NEW ( ^u8 -- n )
   {: cell:^ :}
   TLS-ALLOC {: idx:n :}
   idx TLS-OUT-OF-INDEXES = if WIN-ERR exit then
   idx cell CELL-VIEW !
   0 ;

: KEY-FREE ( n -- n )
   TLS-FREE BOOL-RC ;

: KEY! ( n n -- n )
   TLS-SET BOOL-RC ;

\ TlsGetValue's address, 0 when KERNEL32 does not give it.
: KEY-GETTER ( -- n )
   s\" KERNEL32.dll\z" STR:DATA 0 FFI:DLOPEN
   s\" TlsGetValue\z" STR:DATA FFI:DLSYM ;

: THREAD-START ( ^n -- n )
   {: tcb:^ :}
   0 0 task-entry tcb BYTE-VIEW 0 0 CREATE-THREAD {: h:n :}
   h 0= if WIN-ERR exit then
   h tcb TASK-ABI:TCB.THREAD !
   0 ;

\ The exit code, a DWORD, lands in the RET cell's low half over a zero cell.
: THREAD-JOIN ( ^n -- n )
   {: tcb:^ :}
   tcb TASK-ABI:TCB.THREAD @ {: h:n :}
   h INFINITE WAIT-ONE 0<> if WIN-ERR exit then
   0 tcb TASK-ABI:TCB.RET !
   h tcb TASK-ABI:TCB.RET BYTE-VIEW EXIT-CODE 0= if WIN-ERR exit then
   h CLOSE-HANDLE BOOL-RC ;

\ SwitchToThread answers whether another thread ran; neither is a failure.
: YIELD ( -- )
   SWITCH-THREAD drop ;

: UNMAP ( str -- n )
   STR:DATA 0 MEM-RELEASE VIRTUAL-FREE BOOL-RC ;

\ Decommits the span's pages, which hands them back, and commits them again
\ read-write in the same reservation: they keep their address and read as zero.
: REMAP ( str -- n )
   dup STR:DATA swap STR:LEN {: at:^ len:n :}
   at len MEM-DECOMMIT VIRTUAL-FREE BOOL-RC {: rc:n :}
   rc 0<> if rc exit then
   at PTR>N len MEM-COMMIT PAGE-READWRITE VIRTUAL-ALLOC 0= if WIN-ERR exit then
   0 ;

\ Commits the span's pages read-write in their reservation, so a KERNEL32 call
\ may write into them before code touches them.
: COMMIT ( str -- )
   dup STR:DATA swap STR:LEN {: at:^ len:n :}
   at PTR>N len MEM-COMMIT PAGE-READWRITE VIRTUAL-ALLOC 0= if
      len s" task variables" REJECTION:MAP-PASS
   then ;

\ Each call sleeps at most MS-MAX of the ms left.
: SLEEP-MS-LEFT ( n -- )
   begin dup 0 > while
      dup MS-MAX min dup SLEEP-MS -
   repeat drop ;

: SLEEP-NS ( n -- n )
   {: ns:n :}
   ns 0 < if OS-FILE:EINVAL exit then
   ns NS-PER-MS /  ns NS-PER-MS mod 0<> if 1+ then
   SLEEP-MS-LEFT 0 ;

: SEM-INIT ( ^u8 n -- n )
   {: obj:^ value:n :}
   0 value SEM-MAX 0 CREATE-SEMAPHORE {: h:n :}
   h 0= if WIN-ERR exit then
   h obj CELL-VIEW !
   0 ;

\ The HANDLE is cleared once the semaphore is gone.
: SEM-DESTROY ( ^u8 -- n )
   {: obj:^ :}
   obj HANDLE@ CLOSE-HANDLE BOOL-RC
   dup 0= if 0 obj CELL-VIEW ! then ;

: SEM-POST ( ^u8 -- n )
   HANDLE@ 1 0 RELEASE-SEMAPHORE BOOL-RC ;

: SEM-WAIT ( ^u8 -- n )
   HANDLE@ INFINITE WAIT-ONE 0<> if WIN-ERR exit then
   0 ;

private
\ True on a count, false on a timeout. A semaphore is never abandoned, so any
\ other answer is WAIT_FAILED, a broken handle: the process ends.
: WAIT-MS ( n ^u8 -- bool )
   HANDLE@ swap WAIT-ONE
   dup 0= if drop true exit then
   WAIT-TIMEOUT = if false exit then
   WIN-ERR s" os-task: a semaphore wait failed" DIE-ERRNO ;

public
\ True when it took a count.
: SEM-TRY-WAIT ( ^u8 -- bool )
   0 swap WAIT-MS ;

\ One bounded wait: true when it took a count, false when the time ran out.
\ The caller judges its deadline by mono-ns and waits again if this one ends
\ before it.
: SEM-WAIT-NS ( n ^u8 -- bool )
   swap NS>MS swap WAIT-MS ;

private

\ The address VirtualAlloc returned, as the byte pointer of the mapping just
\ made; the only place in this file a bare address becomes a pointer.
CAST: MAPPED>PTR ( n -- ^u8 )

\ VirtualFree of a whole reservation fails only on a broken address: the
\ process ends.
: RELEASE-AT ( ^u8 -- )
   0 MEM-RELEASE VIRTUAL-FREE BOOL-RC
   dup 0= if drop exit then
   s" os-task: releasing a guarded stack failed" DIE-ERRNO ;

public

\ A task's data, return and loop stacks: a reservation of exactly the capacity
\ and a guard page each side, its middle committed, so the base less a page
\ is the reservation the release frees whole.
: ALLOC-GUARDED ( n -- ^u8 n )
   {: cap:n :}
   cap STACK-ABI:PAGE-BYTES 2 * + {: span-bytes:n :}
   0 span-bytes MEM-RESERVE PAGE-NOACCESS VIRTUAL-ALLOC {: span:n :}
   span 0= if span-bytes s" a guarded stack" REJECTION:MAP-PASS then
   span STACK-ABI:PAGE-BYTES + {: base:n :}
   base cap MEM-COMMIT PAGE-READWRITE VIRTUAL-ALLOC base <> if
      span MAPPED>PTR RELEASE-AT
      cap s" a guarded stack" REJECTION:MAP-PASS
   then
   base MAPPED>PTR cap ;

: RELEASE-GUARDED ( ^u8 n -- )
   drop STACK-ABI:PAGE-BYTES - RELEASE-AT ;

\ A task's queue: an unnamed auto-reset event, unsignalled; never 0. A HANDLE
\ keeps its value in the low 32 bits TASK:QUEUE answers.
: QUEUE-OPEN ( -- n )
   0 0 0 0 CREATE-EVENT dup 0= if WIN-ERR FAIL then ;

: QUEUE-WAKE ( n -- n )
   SET-EVENT BOOL-RC ;

\ Closes the event of a queue QUEUE-OPEN made.
: QUEUE-CLOSE ( n -- )
   $FFFFFFFF and CLOSE-HANDLE drop ;

;package
