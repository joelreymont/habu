\ spawn-abi.f - the request record spawn-fds reads, shared by its engine bodies
\ and the code that builds one.
package SPAWN-ABI
public

\ One cell each. PATH, CWD: NUL-terminated paths; CWD 0 stays. ARGV, ENVP:
\ NULL-terminated arrays of NUL-terminated strings. FDS: NFDS cells, -1 for a
\ closed slot: on POSIX the child's fd i is the parent's fd FDS[i]; on Windows
\ slots 0 to 2 are the child's standard handles and a slot past 2 a handle it
\ inherits at its own value. Child fds at or above NFDS are closed. PGROUP: 0
\ leaves the child's group to PLACE; else the child joins what it names: on
\ POSIX the group whose id it is, on Windows the job whose HANDLE it is. PLACE:
\ one of the three values below. DATA-LIMIT: the child's RLIMIT_DATA in bytes,
\ soft and hard, on Linux; 0 sets none. OPEN-FILES: the child's soft
\ RLIMIT_NOFILE, at most its hard one, which it keeps, on Linux; 0 sets none.
\ REPORT: -1 once spawn-fds returns: spawn-fds itself answers the -errno of a
\ child that failed before its exec. LISTEN-PID: 0, or on Linux room in an
\ environment entry where the child writes its pid's decimal digits and a NUL
\ before its exec (PROCESS:SOCKET-ACTIVATED).
0 constant PATH
8 constant ARGV
16 constant ENVP
24 constant CWD
32 constant FDS
40 constant NFDS
48 constant PGROUP
56 constant BLOCKED                \ signals the child blocks before exec, bit n-1 for signal n
64 constant PLACE
72 constant DATA-LIMIT
80 constant OPEN-FILES
88 constant REPORT
96 constant LISTEN-PID
104 constant BYTES

\ The bytes of the child's errno, a u32, that an engine before the CLONE_VFORK
\ spawn wrote to the error pipe it handed back in REPORT (os-process/posix.f
\ STARTED).
4 constant ERRNO-BYTES

\ A process group of its own, whose id is its pid.
0 constant OWN-GROUP
\ The caller's process group, on POSIX while PGROUP is 0; on Windows the
\ caller's console group.
1 constant CALLER-GROUP
\ On POSIX, while PGROUP is 0, a session and a group of its own, each with the
\ child's pid as its id; on Windows no console and no job of its own.
2 constant DETACHED

;package
