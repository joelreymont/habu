\ os-process/posix.f - OS-PROCESS on macOS and Linux: the process rows,
\ libc's process calls and src/lib/process-tree.f's walks.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/process-tree.f

package OS-PROCESS

public
\ Linux answers for the executable mapping: its pathname now, after a rename
\ too, with " (deleted)" appended once the file is unlinked.
create PROC-SELF-EXE
   char / c, char p c, char r c, char o c, char c c, char / c,
   char s c, char e c, char l c, char f c, char / c,
   char e c, char x c, char e c, 0 c,

private
\ waitpid's flag, the same on Linux and macOS.
1 constant WNOHANG

PROCESS-SYMBOLS
FUNCTION: WAITPID waitpid ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: SELF-PATH proc_pidpath ( n ^u8 n -- n ) ;FUNCTION

public
PROCESS-SYMBOLS
\ dyld image 0 is the first inserted library when DYLD_INSERT_LIBRARIES names one.
FUNCTION: MAIN-HEADER _NSGetMachExecuteHeader ( -- n ) ;FUNCTION
FUNCTION: MAPPED-INFO proc_pidinfo ( n n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: OPENED-INFO proc_pidfdinfo ( n n n ^u8 n -- i32 ) ;FUNCTION

\ The row spawn-fds over a SPAWN-ABI request: the pid, or the negated errno.
: SPAWN ( ^n -- n ) spawn-fds ;

\ The row wait-status: the child's wait status, negative on failure.
: WAIT-STATUS ( n -- n ) wait-status ;

\ waitpid(pid, status, WNOHANG): the pid once it ended, 0 while it runs, or
\ the cause negated.
: TRY-STATUS ( n ^u8 -- n )
   WNOHANG WAITPID {: got :}
   got 0< if FFI:ERRNO negate exit then
   got ;

\ The row kill: pid, signal.
: KILL ( n n -- n ) kill ;

\ The row kill-errno with signal 0: 0 while the pid names a process, else the
\ negated errno.
: ALIVE? ( n -- n ) 0 kill-errno ;

\ The row proc-watch-open: a descriptor that reads ready once the pid ends, or
\ the negated errno.
: WATCH ( n -- n ) proc-watch-open ;

\ PROC-TREE:KILL-TREE of the pid: 0, or the code its walk threw.
: KILL-TREE ( n -- n )
   >PID [: dup PROC-TREE:KILL-TREE ;] catch nip ;

\ PROC-TREE:CATCHES?: whether the pid runs a handler for the signal.
: CATCHES? ( n n -- bool )
   {: pid sig :}
   pid >PID sig PROC-TREE:CATCHES? ;

\ The kernel's byte count for the running program's pathname in the buffer of
\ the given capacity; zero or negative when it rejects.
: OWN-PATH ( ^u8 n -- n ) {: buf:^ cap :}
   HB-TARGET-MACOS? if getpid buf cap SELF-PATH exit then
   PROC-SELF-EXE buf cap SPAN:MAKE readlink ;

;package
