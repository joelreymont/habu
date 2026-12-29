\ wait.f - a test's own waits; none has a deadline, so a hang shows as the
\ test's WAIT line. EXPIRED names a library call's own timeout no case expects:
\ it throws E-PROC-TIMEOUT, so the test ends as a timeout and not as a FAIL.
\
\ STORAGE CLASS. PROCESS-WIDE: the buffers WAIT-BLOCKED, FUTEX-BLOCKED,
\ FLOCK-BLOCKED, FUTEX-WAITERS and the MAIN- words share (Linux's path and
\ text, Windows's thread entry and query answers), and their count, call
\ number, futex word range and start address, so one task at a time reads.

require src/lib/error.f
require src/lib/task.f
HB-TARGET-LINUX? [if]
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/string-option.f
[then]
HB-TARGET-WINDOWS? [if]
require src/core/exit-status.f
require src/lib/ffi-abi.f
require src/lib/le.f
[then]

package TEST-WAIT

public

\ No assertion counter and no test label is read or changed.
: EXPIRED ( str -- )
   type s" : a deadline expired" type cr
   E-PROC-TIMEOUT throw ;

private

\ A wait yields for its first millisecond, so a quick hand-off costs no sleep,
\ then parks 1 ms between asks, so a long one holds no CPU.
1000000 constant YIELD-NS

public

\ Asks the predicate until it answers true. The predicate's own throws pass
\ through untouched.
: POLL ( R [ R -- R bool ] -- R )
   {: q :}
   mono-ns {: start:n :}
   begin
      q execute 0= while
      \ Either branch serves a pending TASK:HALT: PAUSE does it itself.
      mono-ns start - YIELD-NS < if
         TASK:PAUSE
      else
         0 TASK:HALT-UNWIND  1 >MS TASK:SLEEP
      then
   repeat ;

private

: ENDED-THROW ( bool ^n -- )
   swap if
      TASK:THROW@ dup 0= if drop E-TASK-NO-RESULT then
      throw
   then
   drop ;

: CELL-REACHED? ( ^n n ^n -- ^n n ^n bool )
   {: cell:^ want:n tcb:^ :}
   cell want tcb
   tcb TASK:DONE?
   cell atomic@ want < 0= if drop true exit then
   tcb ENDED-THROW false ;

public

\ Waits until the cell holds at least want. The task is the cell's setter. DONE?
\ is read before the cell, so a store it made before ending is seen; ending
\ without it throws the task's code here.
: FOR-CELL ( ^n n ^n -- )
   ['] CELL-REACHED? POLL drop 2drop ;

HB-TARGET-LINUX? [if]
private

\ A thread's syscall file holds "running", or the number of the syscall the
\ thread is blocked in and that call's arguments in hex. A wait with a time
\ limit that a stop, a debugger's attach or a freeze interrupted goes on as
\ restart_syscall(2): its number, before the interrupted call's own arguments.
$100 constant SYSCALL-CAP
PATH-CAP BUFFER: TID-DIR-BUF
PATH-CAP BUFFER: SYSCALL-PATH-BUF
SYSCALL-CAP BUFFER: SYSCALL-BUF
variable BLOCKED-N
variable BLOCKED-NR   \ the syscall a count looks for
variable WORD-AT      \ the futex word's address a count looks for, from
variable WORD-END     \ WORD-AT to before WORD-END; any while WORD-END is 0

\ The syscall epoll_wait(3) enters: arm64 has only epoll_pwait.
: EPOLL-NR ( -- n )
   HB-TARGET-X86-64? if 232 else 22 then ;

\ The syscall a thread parked in TASK:WAIT or on a lock is blocked in.
: FUTEX-NR ( -- n )
   HB-TARGET-X86-64? if 202 else 98 then ;

\ The syscall clock_nanosleep(2), which nanosleep(3) enters.
: SLEEP-NR ( -- n )
   HB-TARGET-X86-64? if 230 else 115 then ;

\ The syscall restart_syscall(2).
: RESTART-NR ( -- n )
   HB-TARGET-X86-64? if 219 else 128 then ;

\ The syscall a writer waiting for a store's lock (FS-LOCK:WAIT) is blocked in.
: FLOCK-NR ( -- n )
   HB-TARGET-X86-64? if 73 else 32 then ;

: SYSCALL-PATH ( str -- str ) {: tid:str :}
   s" /proc/self/task" tid TID-DIR-BUF FS:JOIN-PATH {: n:n :}
   TID-DIR-BUF n >str s" syscall" SYSCALL-PATH-BUF FS:JOIN-PATH {: m:n :}
   SYSCALL-PATH-BUF m >str ;

\ The number a field of the text spells in decimal, -1 for "running".
: CALL-NR ( str -- n )
   STR:>NUMBER? MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH ;

\ The argument a field of the text spells in hex after 0x, -1 for none.
: CALL-ARG ( str -- n ) {: arg:str :}
   arg s" 0x" STR:STARTS-WITH? 0= if -1 exit then
   arg 2 arg STR:LEN 2 - STR:SLICE STR:HEX>NUMBER? MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH ;

\ Whether futex(2)'s second argument is a wait that restarts: FUTEX_WAIT_BITSET
\ under any flags, or FUTEX_WAIT with FUTEX_PRIVATE_FLAG alone.
: FUTEX-WAIT-OP? ( n -- bool ) {: op:n :}
   op $7F and 9 =  op $80 = or ;

\ Whether a restarted call's first two arguments are those of the call a count
\ looks for. A sleep's are its clock, 0 from nanosleep(3), and its flags, 0
\ for a relative time, the only kind that restarts.
: RESTARTED? ( n n -- bool ) {: first:n second:n :}
   BLOCKED-NR @ FUTEX-NR = if second FUTEX-WAIT-OP? exit then
   BLOCKED-NR @ SLEEP-NR = if first 0= second 0= and exit then
   false ;

: SAME-CALL? ( n n n -- bool ) {: nr:n first:n second:n :}
   nr RESTART-NR = if first second RESTARTED? exit then
   nr BLOCKED-NR @ = ;

\ Whether the address lies in the word range.
: WORD-IN? ( n -- bool ) {: at:n :}
   at WORD-AT @ >=  at WORD-END @ < and ;

\ Whether the syscall file's text names the call a count looks for and, with
\ a word range, a first argument in it: futex(2)'s first is its word.
: IN-CALL? ( str -- bool ) {: line:str :}
   line STR:SPACE 0 STR:SPLIT-NEXT drop {: nr:str at1:n :}
   line STR:SPACE at1 STR:SPLIT-NEXT drop {: arg1:str at2:n :}
   line STR:SPACE at2 STR:SPLIT-NEXT 2drop {: arg2:str :}
   arg1 CALL-ARG {: first:n :}
   nr CALL-NR first arg2 CALL-ARG SAME-CALL? 0= if false exit then
   WORD-END @ 0= if true exit then
   first WORD-IN? ;

: TID-COUNT ( str -- )
   SYSCALL-PATH SYSCALL-BUF SYSCALL-CAP FS:READ-ALL {: len:n :}
   SYSCALL-BUF len >str IN-CALL? if 1 BLOCKED-N +! then ;

\ A thread that ended after the listing has no syscall file to open or read.
: TID-SEEN ( str -- ) {: tid:str :}
   [: tid TID-COUNT ;] catch {: rc:n :}
   rc 0= rc E-FS-OPEN = or rc E-FS-IO = or if exit then
   rc throw ;

\ How many of the process's threads are blocked in the syscall n, within
\ the word range when it has one.
: COUNT-CALL ( n -- n )
   BLOCKED-NR !  0 BLOCKED-N !
   s" /proc/self/task" [: TID-SEEN ;] FS-LIST:EACH
   BLOCKED-N @ ;

\ How many of the process's threads are blocked in the syscall n.
: BLOCKED-IN ( n -- n )
   0 WORD-END !  COUNT-CALL ;

public

\ How many of the process's threads are blocked in epoll_wait(3), AIO's host
\ wait on Linux.
: WAIT-BLOCKED ( -- n ) EPOLL-NR BLOCKED-IN ;

\ How many of the process's threads are blocked in futex(2), where a
\ TASK:WAIT parks and a contended lock waits.
: FUTEX-BLOCKED ( -- n ) FUTEX-NR BLOCKED-IN ;

\ How many of the process's threads are blocked in flock(2), where
\ FS-LOCK:WAIT waits for a lock another holder has. Linux only.
: FLOCK-BLOCKED ( -- n ) FLOCK-NR BLOCKED-IN ;

\ How many of the process's threads are blocked in futex(2) on a word in the
\ n bytes at the address: the waiters of the lock those bytes hold, such as a
\ TASK:FACILITY's record, whatever else parks meanwhile.
: FUTEX-WAITERS ( ^u8 n -- n ) {: at:^u8 n:n :}
   at NULL-PTR - {: a:n :}
   a WORD-AT !  a n + WORD-END !
   FUTEX-NR COUNT-CALL ;
[then]

HB-TARGET-WINDOWS? [if]
private

LIBRARY KERNEL32.dll
FUNCTION: TOOLHELP-SNAPSHOT CreateToolhelp32Snapshot ( u32 u32 -- n )
;FUNCTION
FUNCTION: FIRST-THREAD Thread32First ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NEXT-THREAD Thread32Next ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: OPEN-THREAD OpenThread ( u32 i32 u32 -- n ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: PROCESS-ID GetCurrentProcessId ( -- u32 ) ;FUNCTION
FUNCTION: THREAD-ID GetCurrentThreadId ( -- u32 ) ;FUNCTION
FUNCTION: MODULE-HANDLE GetModuleHandleA ( ^u8 -- n ) ;FUNCTION
\ With 0, the program's own image: its base address.
FUNCTION: IMAGE-BASE GetModuleHandleW ( n -- ^u8 ) ;FUNCTION
FUNCTION: PROC-ADDRESS GetProcAddress ( n ^u8 -- ^u8 ) ;FUNCTION
LIBRARY ntdll.dll
\ The thread, the class, the buffer, its size and where the size written
\ lands; an NTSTATUS.
FUNCTION: QUERY-THREAD NtQueryInformationThread ( n n ^u8 n ^u8 -- i32 )
;FUNCTION

4 constant SNAP-THREAD                  \ TH32CS_SNAPTHREAD
28 constant ENTRY-BYTES                 \ THREADENTRY32
8 constant ENTRY-ID-AT                  \ th32ThreadID
12 constant ENTRY-OWNER-AT              \ th32OwnerProcessID
\ THREAD_GET_CONTEXT, which ThreadLastSystemCall needs (THREAD_QUERY_INFORMATION
\ alone is STATUS_ACCESS_DENIED), and THREAD_QUERY_INFORMATION.
$48 constant THREAD-ACCESS
87 constant ERROR-INVALID-PARAMETER
9 constant START-CLASS                  \ ThreadQuerySetWin32StartAddress
21 constant LAST-SYSCALL                \ ThreadLastSystemCall
24 constant SYSCALL-INFO-BYTES          \ THREAD_LAST_SYSCALL_INFORMATION
8 constant SYSCALL-NR-AT                \ its SystemCallNumber, a USHORT
$C0000001 constant STATUS-UNSUCCESSFUL
$B8D18B4C constant STUB-HEAD            \ mov r10, rcx; mov eax, imm32
$3C constant PE-AT                      \ e_lfanew
$28 constant ENTRY-RVA-AT               \ AddressOfEntryPoint, from "PE\0\0"
ENTRY-BYTES BUFFER: ENTRY
SYSCALL-INFO-BYTES BUFFER: SYSCALL-INFO
8 BUFFER: START-INFO
8 BUFFER: INFO-LEN
variable BLOCKED-N
variable WANT-NR
variable MAIN-START

: FAILED ( str -- ) EXIT-STATUS:SYSTEM die ;

\ The kernel's number for the named ntdll call, its name zero-terminated: the
\ imm32 its x86-64 stub loads into eax, which changes between Windows builds.
: STUB-NR ( str -- n ) {: name:str :}
   s\" ntdll.dll\z" STR:DATA MODULE-HANDLE name STR:DATA PROC-ADDRESS {: stub:^ :}
   stub NULL-PTR - 0= if s" wait: ntdll lacks a system call" FAILED then
   stub LE:U32@ STUB-HEAD <> if s" wait: not a system call stub" FAILED then
   stub 4 + LE:U32@ ;

\ The number of the last system call of a thread in a kernel wait, -1 for one
\ not waiting, which ThreadLastSystemCall answers STATUS_UNSUCCESSFUL.
: THREAD-CALL ( n -- n ) {: h:n :}
   h LAST-SYSCALL SYSCALL-INFO SYSCALL-INFO-BYTES INFO-LEN QUERY-THREAD
   $FFFFFFFF and {: status:n :}
   status 0= if SYSCALL-INFO SYSCALL-NR-AT + LE:U16@ exit then
   status STATUS-UNSUCCESSFUL = if -1 exit then
   s" wait: NtQueryInformationThread failed" FAILED ;

\ The address the thread started at: the image's entry point for the main
\ thread, which the kernel starts there.
: START-ADDRESS ( n -- n ) {: h:n :}
   h START-CLASS START-INFO 8 INFO-LEN QUERY-THREAD 0<> if
      s" wait: NtQueryInformationThread failed" FAILED
   then
   START-INFO LE:U64@ ;

\ The program's entry point, from its image's PE header.
: IMAGE-ENTRY ( -- n )
   0 IMAGE-BASE {: base:^ :}
   base PE-AT + LE:U32@ {: pe:n :}
   base NULL-PTR - base pe + ENTRY-RVA-AT + LE:U32@ + ;

\ Runs the quotation on the entry's thread when it is this process's, but not
\ on the caller: ThreadLastSystemCall answers it STATUS_INVALID_PARAMETER.
: OWN-EACH ( [ n -- ] -- ) {: q :}
   ENTRY ENTRY-OWNER-AT + LE:U32@ PROCESS-ID <> if exit then
   ENTRY ENTRY-ID-AT + LE:U32@ >U32 {: id:u32 :}
   id THREAD-ID = if exit then
   THREAD-ACCESS 0 id OPEN-THREAD {: h:n :}
   h 0= if
      \ OpenThread answers ERROR_INVALID_PARAMETER for a thread since ended.
      FFI:ERRNO ERROR-INVALID-PARAMETER = if exit then
      s" wait: OpenThread failed" FAILED
   then
   h q execute
   h CLOSE-HANDLE drop ;

\ The snapshot lists every thread on the host with its process's id.
: THREADS-EACH ( [ n -- ] -- ) {: q :}
   SNAP-THREAD 0 TOOLHELP-SNAPSHOT {: snap:n :}
   snap -1 = if s" wait: CreateToolhelp32Snapshot failed" FAILED then
   ENTRY-BYTES ENTRY LE:U32!
   snap ENTRY FIRST-THREAD
   begin 0<> while q OWN-EACH snap ENTRY NEXT-THREAD repeat
   snap CLOSE-HANDLE drop ;

\ Counts the thread when it waits in the call WANT-NR names.
: COUNT-IN ( n -- )
   THREAD-CALL WANT-NR @ = if 1 BLOCKED-N +! then ;

\ Counts the thread when it is the main thread, which started at MAIN-START,
\ and waits in the call WANT-NR names.
: COUNT-MAIN-IN ( n -- ) {: h:n :}
   h START-ADDRESS MAIN-START @ <> if exit then
   h COUNT-IN ;

public

\ How many of the process's threads the kernel reports waiting in
\ NtWaitForMultipleObjects, AIO's host wait on Windows.
: WAIT-BLOCKED ( -- n )
   s\" NtWaitForMultipleObjects\z" STUB-NR WANT-NR !
   0 BLOCKED-N !
   ['] COUNT-IN THREADS-EACH
   BLOCKED-N @ ;

\ Whether the main thread waits in WaitForSingleObject, where a TASK:WAIT,
\ a timed park or a join parks it.
: MAIN-PARKED? ( -- bool )
   s\" NtWaitForSingleObject\z" STUB-NR WANT-NR !
   IMAGE-ENTRY MAIN-START !
   0 BLOCKED-N !
   ['] COUNT-MAIN-IN THREADS-EACH
   BLOCKED-N @ 0<> ;
[then]

HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
private

: WAIT-REACHED? ( n ^n -- n ^n bool )
   {: want:n tcb:^ :}
   want tcb
   tcb TASK:DONE?
   WAIT-BLOCKED want < 0= if drop true exit then
   tcb ENDED-THROW false ;

public

\ Waits until WAIT-BLOCKED reaches n, one of them the task's. DONE? is read
\ first: a task that ends throws its code here, or E-TASK-NO-RESULT.
: FOR-WAIT-BLOCKED ( n ^n -- )
   ['] WAIT-REACHED? POLL 2drop ;
[then]

HB-TARGET-LINUX? [if]
private

\ The syscall the engine's poll primitive enters: ppoll on both targets
\ (src/os/linux-x86-64/sys.f NR-POLL; arm64 has only ppoll).
: POLL-NR ( -- n )
   HB-TARGET-X86-64? if 271 else 73 then ;

\ Whether the main thread, its tid the pid, is blocked in the syscall n.
: MAIN-IN? ( n -- bool )
   BLOCKED-NR !  0 WORD-END !
   getpid FMT:INT$ SYSCALL-PATH SYSCALL-BUF SYSCALL-CAP FS:READ-ALL {: len:n :}
   SYSCALL-BUF len >str IN-CALL? ;

public

: MAIN-PARKED? ( -- bool ) FUTEX-NR MAIN-IN? ;

\ Whether the main thread is inside a TASK:SLEEP.
: MAIN-ASLEEP? ( -- bool ) SLEEP-NR MAIN-IN? ;

: MAIN-POLLING? ( -- bool ) POLL-NR MAIN-IN? ;
[then]

\ Returns, in a task, once the main thread is parked in its wait; a wake posted
\ sooner stays pending, so the park still takes it.
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or [if]
public
: MAIN-PARKS ( -- )
   [: MAIN-PARKED? ;] POLL ;
[then]
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or 0= [if]
private
\ No reader of the call a thread is blocked in: a sleep stands in for it.
800 constant WAKE-MS
public
: MAIN-PARKS ( -- )
   WAKE-MS >MS TASK:SLEEP ;
[then]

;package
