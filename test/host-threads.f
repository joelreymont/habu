\ Observe OS thread identities independently of Habu's task registry.
require src/core/exit-status.f
require src/lib/ffi-abi.f
require src/lib/fs-list.f
require src/lib/le.f
require src/lib/string.f

package TEST-HOST
512 constant THREAD-CAP
8 constant THREAD-ID-BYTES
THREAD-CAP THREAD-ID-BYTES * constant THREAD-BYTES
THREAD-BYTES BUFFER: BASE-IDS
THREAD-BYTES BUFFER: NOW-IDS
TYPED-VARIABLE OUT-IDS ^u8
variable BASE-N
variable THREAD-N

: ADD-ID ( n -- ) {: id:n :}
   THREAD-N @ THREAD-CAP >= if s" thread snapshot: capacity exceeded" EXIT-STATUS:FAILURE die then
   id OUT-IDS @ THREAD-N @ THREAD-ID-BYTES * + LE:U64!
   1 THREAD-N +! ;

: ADD-NAME ( str -- )
   STR:>NUMBER? MATCH option
      some OF ADD-ID ENDOF
      none OF s" thread snapshot: invalid task name" EXIT-STATUS:FAILURE die ENDOF
   ;MATCH ;

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: PID-THREADS proc_pidinfo ( n n n ^u8 n -- i32 )
;FUNCTION

\ Flavor 28 (PROC_PIDLISTTHREADIDS) lists each thread's unique id. Flavor 6
\ lists pthread_t addresses, and a thread created after a joined one gets its
\ address, so a snapshot would count the new thread as old.
: COLLECT ( ^u8 -- n ) {: out:^ :}
   HB-TARGET-MACOS? if
      getpid 28 0 out THREAD-BYTES PID-THREADS {: bytes:n :}
      bytes 0 <= bytes THREAD-BYTES >= or
      bytes THREAD-ID-BYTES mod 0<> or if
         s" thread snapshot: proc_pidinfo failed or overflowed" EXIT-STATUS:SYSTEM die
      then
      bytes THREAD-ID-BYTES / exit
   then
   out OUT-IDS !
   0 THREAD-N !
   s" /proc/self/task" [: ADD-NAME ;] FS-LIST:EACH
   THREAD-N @ ;

: PIN-BASE ( -- ) ;
[then]

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: TOOLHELP-SNAPSHOT CreateToolhelp32Snapshot ( u32 u32 -- n )
;FUNCTION
FUNCTION: FIRST-THREAD Thread32First ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: NEXT-THREAD Thread32Next ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: OPEN-THREAD OpenThread ( u32 i32 u32 -- n ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: PROCESS-ID GetCurrentProcessId ( -- u32 ) ;FUNCTION

4 constant SNAP-THREAD                  \ TH32CS_SNAPTHREAD
$800 constant QUERY-LIMITED             \ THREAD_QUERY_LIMITED_INFORMATION
28 constant ENTRY-BYTES                 \ THREADENTRY32
8 constant ENTRY-ID-AT                  \ th32ThreadID
12 constant ENTRY-OWNER-AT              \ th32OwnerProcessID
ENTRY-BYTES BUFFER: ENTRY
THREAD-CAP cells BUFFER: PINS
variable PIN-N

: ADD-OWN ( -- )
   ENTRY ENTRY-OWNER-AT + LE:U32@ PROCESS-ID <> if exit then
   ENTRY ENTRY-ID-AT + LE:U32@ ADD-ID ;

\ The snapshot lists every thread on the host with its process's id.
: COLLECT ( ^u8 -- n ) {: out:^ :}
   out OUT-IDS !
   0 THREAD-N !
   SNAP-THREAD 0 TOOLHELP-SNAPSHOT {: snap:n :}
   snap -1 = if
      s" thread snapshot: CreateToolhelp32Snapshot failed" EXIT-STATUS:SYSTEM die
   then
   ENTRY-BYTES ENTRY LE:U32!
   snap ENTRY FIRST-THREAD
   begin 0<> while ADD-OWN snap ENTRY NEXT-THREAD repeat
   snap CLOSE-HANDLE drop
   THREAD-N @ ;

: UNPIN ( -- )
   PIN-N @ 0 ?do PINS i cells + LE:U64@ CLOSE-HANDLE drop loop
   0 PIN-N ! ;

: PIN ( u32 -- ) {: id:u32 :}
   QUERY-LIMITED 0 id OPEN-THREAD {: handle:n :}
   handle 0= if exit then
   handle PINS PIN-N @ cells + LE:U64!
   1 PIN-N +! ;

\ Windows gives a thread's id to a new thread once no handle holds the old
\ one, so the snapshot holds a handle on each thread it lists.
: PIN-BASE ( -- )
   UNPIN
   BASE-N @ 0 ?do BASE-IDS i THREAD-ID-BYTES * + LE:U32@ >U32 PIN loop ;
[then]

: IN-BASE? ( n -- bool ) {: id:n :}
   BASE-N @ 0 ?do
      BASE-IDS i THREAD-ID-BYTES * + LE:U64@ id = if true unloop exit then
   loop
   false ;

public
: THREADS ( -- n ) NOW-IDS COLLECT ;

: SNAPSHOT ( -- ) BASE-IDS COLLECT BASE-N ! PIN-BASE ;

: NEW-THREADS ( -- n )
   NOW-IDS COLLECT {: count:n :}
   0 count 0 ?do
      NOW-IDS i THREAD-ID-BYTES * + LE:U64@ IN-BASE? 0= if 1+ then
   loop ;
;package
