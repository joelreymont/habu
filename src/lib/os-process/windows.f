\ os-process/windows.f - OS-PROCESS on Windows over KERNEL32 and ntdll. A pid
\ is the child's process HANDLE, which WAIT-STATUS, REAP-STATUS and a
\ TRY-STATUS that sees the end close. A wait status is POSIX's in a cell: a
\ child an exception or a kill ended reads as killed by a signal, any other as
\ exited with GetExitCodeProcess's whole 32-bit code, not its low byte.
\ Each child SPAWN makes but a DETACHED one runs in a job of its own: made
\ suspended and resumed once in the job, so every process it starts is in the
\ job too, since the job allows no breakaway. A DETACHED child has no console
\ and no job of its own: it is made with CREATE_BREAKAWAY_FROM_JOB, and again
\ without it, staying in this process's jobs, when one forbids breakaway.
\ A failure's cause is GetLastError in Linux's errno numbers.
\ SPAWN reads a SPAWN-ABI request. A slot of 0, 1 or 2 names this process's
\ GetStdHandle of that number, any other value the handle itself, and a
\ negative one leaves the child's slot closed. The child inherits an
\ inheritable duplicate of the handle of each of slots 0 to 2, as its standard
\ handles, and the handle of each slot past 2 itself, which must be
\ inheritable (INHERITABLE makes one). An inherited handle has the value in
\ the child it has here, so a slot past 2 sets no number.
\ PROC_THREAD_ATTRIBUTE_HANDLE_LIST names these handles, and the child
\ inherits no other. A child of PLACE OWN-GROUP starts a process group of its
\ own, one of CALLER-GROUP stays in this process's, and a PGROUP that is not 0
\ names a reaper's job, which the child joins before its own job nests inside
\ it.
\ BLOCKED has no Windows meaning.
\ The command line joins argv under CommandLineToArgvW's rules: an argument
\ that is empty or holds a space, tab, newline, vertical tab or quote is
\ quoted, a quote in it is escaped by a backslash, and the backslashes before
\ a quote or the closing quote are doubled. argv[0] is its bytes between two
\ quotes, since the program name runs to the next quote with no backslash
\ rule, and one holding a quote answers EINVAL. Each / in argv[0] is written
\ as \, since cmd.exe reads a / anywhere in its line, quotes included, as a
\ switch. A PATH ending in .bat or .cmd, any case, past trailing dots and
\ spaces, answers EINVAL: CreateProcessW runs it through cmd.exe, whose
\ parsing lets an argument run a command. The environment is one UTF-16
\ block, its rows sorted by name, ordinal and ignoring case, as CreateProcessW
\ requires.
\ STORAGE CLASS. PROCESS-WIDE: the FUNCTION: rows, the job table under
\ JOB-LOCK, and the scratch flags HANDLER-ON and CTRL-C-OFF; CALLER-OWNED:
\ every request and buffer a word takes; SCOPE-OWNED: the MEM:WITH-BYTES area
\ each call of SPAWN, WAIT-STATUS, WATCH, INHERITABLE, OWN-PATH and NEW-REAPER
\ makes.

HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/os-file.f
require src/lib/memory.f
require src/lib/le.f
require src/habu/spawn-abi.f
require src/lib/task.f

package OS-PROCESS

LIBRARY KERNEL32.dll
\ CreateProcessW: application, command line, two security attributes,
\ inherit, flags, environment, directory, STARTUPINFOEXW,
\ PROCESS_INFORMATION.
FUNCTION: CREATE-PROCESS CreateProcessW ( ^u8 ^u8 n n n n ^u8 n ^u8 ^u8 -- i32 )
;FUNCTION
FUNCTION: WAIT-ONE WaitForSingleObject ( n n -- u32 ) ;FUNCTION
FUNCTION: EXIT-CODE GetExitCodeProcess ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CLOSE-HANDLE CloseHandle ( n -- i32 ) ;FUNCTION
FUNCTION: SELF GetCurrentProcess ( -- n ) ;FUNCTION
FUNCTION: DUPLICATE DuplicateHandle ( n n n ^u8 n n n -- i32 ) ;FUNCTION
FUNCTION: LIST-INIT InitializeProcThreadAttributeList ( n n n ^u8 -- i32 )
;FUNCTION
FUNCTION: LIST-SET UpdateProcThreadAttribute ( ^u8 n n ^u8 n n n -- i32 )
;FUNCTION
FUNCTION: LIST-DELETE DeleteProcThreadAttributeList ( ^u8 -- ) ;FUNCTION
FUNCTION: NAME-ORDER CompareStringOrdinal ( ^u8 n ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: PROCESS-ID GetProcessId ( n -- u32 ) ;FUNCTION

private
FUNCTION: NEW-JOB CreateJobObjectW ( n n -- n ) ;FUNCTION
FUNCTION: SET-JOB SetInformationJobObject ( n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: JOIN-JOB AssignProcessToJobObject ( n n -- i32 ) ;FUNCTION
FUNCTION: END-JOB TerminateJobObject ( n n -- i32 ) ;FUNCTION
FUNCTION: END-PROCESS TerminateProcess ( n n -- i32 ) ;FUNCTION
FUNCTION: PROCESS-TIMES GetProcessTimes ( n ^u8 ^u8 ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: MEMORY-INFO K32GetProcessMemoryInfo ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: RESUME ResumeThread ( n -- u32 ) ;FUNCTION
FUNCTION: CTRL-HANDLER SetConsoleCtrlHandler ( n n -- i32 ) ;FUNCTION
FUNCTION: EXIT-PROCESS ExitProcess ( n -- ) ;FUNCTION
FUNCTION: LAST-ERROR! SetLastError ( n -- ) ;FUNCTION
FUNCTION: FILE-ATTRS GetFileAttributesW ( ^u8 -- i32 ) ;FUNCTION
FUNCTION: MODULE-BASE GetModuleHandleW ( n -- ^u8 ) ;FUNCTION
\ The image's current pathname: process, flags, the name, its size in and out
\ in UTF-16 units.
FUNCTION: IMAGE-NAME QueryFullProcessImageNameW ( n n ^u8 ^u8 -- i32 )
;FUNCTION

LIBRARY ntdll.dll
\ STATUS_SUCCESS, 0, when the view at the second address is of the file whose
\ image is mapped at the first.
FUNCTION: SAME-FILES NtAreMappedFilesTheSame ( ^u8 ^u8 -- i32 ) ;FUNCTION

$FFFFFFFF constant INFINITE
258 constant WAIT-TIMEOUT
6 constant ERROR-INVALID-HANDLE
5 constant ERROR-ACCESS-DENIED
267 constant ERROR-DIRECTORY
2 constant SIGINT
4 constant SIGILL
5 constant SIGTRAP
6 constant SIGABRT
7 constant SIGBUS
8 constant SIGFPE
9 constant SIGKILL
11 constant SIGSEGV
2 constant SAME-ACCESS                  \ DUPLICATE_SAME_ACCESS
1 constant LESS-THAN                    \ CSTR_LESS_THAN
$20002 constant HANDLE-LIST             \ PROC_THREAD_ATTRIBUTE_HANDLE_LIST
$4 constant SUSPENDED                   \ CREATE_SUSPENDED
$200 constant NEW-GROUP                 \ CREATE_NEW_PROCESS_GROUP
$400 constant UNICODE-ENV               \ CREATE_UNICODE_ENVIRONMENT
$8 constant NO-CONSOLE                  \ DETACHED_PROCESS
$1000000 constant BREAKAWAY             \ CREATE_BREAKAWAY_FROM_JOB
$80000 constant EXTENDED-INFO           \ EXTENDED_STARTUPINFO_PRESENT
$100 constant USE-STD-HANDLES           \ STARTF_USESTDHANDLES

\ NTSTATUS exception codes (ntstatus.h) an exception's ending leaves as the
\ exit code; ERROR-SEVERITY's two top bits mark an error code.
$C0000005 constant ACCESS-VIOLATION
$C0000006 constant IN-PAGE-ERROR
$C000001D constant ILLEGAL-INSTRUCTION
$C000008D constant ARITHMETIC-FIRST      \ STATUS_FLOAT_DENORMAL_OPERAND
$C0000095 constant ARITHMETIC-LAST       \ STATUS_INTEGER_OVERFLOW
$C0000096 constant PRIVILEGED-INSTRUCTION
$C00000FD constant STACK-OVERFLOW
$C000013A constant CONTROL-C-EXIT
$80000003 constant BREAKPOINT
$80000004 constant SINGLE-STEP
$C0000000 constant ERROR-SEVERITY
$10000000 constant NTSTATUS-RESERVED
\ An end meant as signal n, 1 to 126, exits KILL-CODE + n: error severity
\ with the customer bit, which no ntstatus.h code sets.
$E0000000 constant KILL-CODE

\ STARTUPINFOEXW (winbase.h, x64): cb at 0, dwFlags at 60, the
\ three standard handles from 80, lpAttributeList at 104.
112 constant SI-BYTES
60 constant SI-FLAGS
80 constant SI-STDIN
104 constant SI-LIST

\ SPAWN's area as the offsets below lay it out; PROCESS_INFORMATION holds the
\ process HANDLE at 0 and the thread's at 8.
SI-BYTES constant PI-AT
PI-AT 24 + constant DUPS-AT
DUPS-AT 3 cells + constant SIZE-AT
SIZE-AT 1 cells + constant LIST-AT
\ A one-attribute list takes 48 bytes on x64.
128 constant LIST-CAP
LIST-AT LIST-CAP + constant PARTS-AT

\ The last call's cause, negated.
: FAILED ( -- n ) FFI:ERRNO OS-FILE:WIN>ERRNO negate ;

: PATH@ ( ^n -- ^u8 ) SPAWN-ABI:PATH 1 cells / ptr-field @ ;
: ARGV@ ( ^n -- ^^u8 ) SPAWN-ABI:ARGV 1 cells / ptr-field @ ;
: ENVP@ ( ^n -- ^^u8 ) SPAWN-ABI:ENVP 1 cells / ptr-field @ ;
\ The request's directory cell, none for the caller's directory.
CAST: >CWD-CELL ( ^n -- ^nullable<u8> )
: CWD@ ( ^n -- nullable<u8> ) SPAWN-ABI:CWD + >CWD-CELL @ ;

: DIR-SET? ( ^n -- bool )
   CWD@ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
: FDS@ ( ^n -- ^n ) SPAWN-ABI:FDS 1 cells / ptr-field @ ;
: NFDS@ ( ^n -- n ) SPAWN-ABI:NFDS + @ ;
: PGROUP@ ( ^n -- n ) SPAWN-ABI:PGROUP + @ ;
: PLACE@ ( ^n -- n ) SPAWN-ABI:PLACE + @ ;

\ The rows before the NULL that ends a row array.
: ROWS ( ^^u8 -- n ) {: rows:^ :}
   0 begin rows over cells + @ NULL-PTR <> while 1+ repeat ;

\ At most the bytes of UTF-16, NUL included, that n bytes of WTF-8 become.
: WIDE-BYTES ( n -- n ) 1+ 2 * ;

\ ---- the command line ----------------------------------------------------------

: PUT ( n u8 ^u8 -- n ) {: at b:u8 dst:^ :} b dst at + c! at 1+ ;

\ k backslashes from at.
: SLASHES ( n n ^u8 -- n ) {: at k dst:^ :}
   k 0 ?do 92 dst at i + + c! loop at k + ;

: SPECIAL? ( n -- bool ) {: b :}
   b 32 = b 9 = or b 10 = or b 11 = or b 34 = or ;

\ Whether the argument goes on the line as it is.
: PLAIN? ( ^u8 -- bool ) {: arg:^ :}
   arg c@ 0= if false exit then
   0 begin arg over + c@ dup 0<> while
      SPECIAL? if drop false exit then 1+
   repeat 2drop true ;

\ The backslashes from byte i of arg.
: BACKSLASHES ( ^u8 n -- n ) {: arg:^ i :}
   0 begin arg over + i + c@ 92 = while 1+ repeat ;

\ The backslashes from byte i and the byte after them, quoted, from at: the
\ next i and at.
: QUOTE-STEP ( n n ^u8 ^u8 -- n n ) {: i at arg:^ dst:^ :}
   arg i BACKSLASHES {: k :}
   arg i + k + c@ {: b:u8 :}
   i k +
   b 0= if at k 2 * dst SLASHES exit then
   at  b 34 = if k 2 * 1+ else k then  dst SLASHES
   b dst PUT  swap 1+ swap ;

: QUOTED ( ^u8 n ^u8 -- n ) {: arg:^ at dst:^ :}
   0 at 34 dst PUT
   begin over arg swap + c@ 0<> while arg dst QUOTE-STEP repeat
   nip 34 dst PUT ;

: ARG+ ( ^u8 n ^u8 -- n ) {: arg:^ at dst:^ :}
   arg PLAIN? 0= if arg at dst QUOTED exit then
   arg ZLEN {: len :}
   arg dst at + len BYTE-COPY  at len + ;

\ argv[0] between quotes from 0.
: PROGRAM+ ( ^u8 ^u8 -- n ) {: arg:^ dst:^ :}
   0 34 dst PUT
   arg ZLEN 0 ?do
      arg i + c@ dup 47 = if drop 92 >U8 then dst PUT
   loop
   34 dst PUT ;

\ Row i of argv from at, after a space unless it is the first.
: ROW+ ( n n ^^u8 ^u8 -- n ) {: i at argv:^ dst:^ :}
   i 0= if argv @ dst PROGRAM+ exit then
   argv i cells + @  at 32 dst PUT  dst ARG+ ;

\ The command line into dst, NUL-terminated.
: COMMAND ( ^^u8 ^u8 -- ) {: argv:^ dst:^ :}
   0 0 begin over argv swap cells + @ NULL-PTR <> while
      over swap argv dst ROW+ swap 1+ swap
   repeat nip dst swap + 0 swap c! ;

\ The most bytes COMMAND writes: each byte at most twice, two quotes and a
\ space per argument, and the NUL.
: COMMAND-BYTES ( ^^u8 -- n ) {: argv:^ :}
   1 argv ROWS 0 ?do argv i cells + @ ZLEN 2 * 3 + + loop ;

\ ---- the environment -----------------------------------------------------------

\ The units before the NUL.
: WLEN ( ^u8 -- n ) {: w:^ :}
   0 begin w over 2 * + LE:U16@ 0<> while 1+ repeat ;

\ The name's units: those before the first `=` past the first unit.
: NAME-UNITS ( ^u8 -- n ) {: w:^ :}
   1 begin w over 2 * + LE:U16@ dup 0<> swap 61 <> and while 1+ repeat ;

\ At most the block's units: each row's bytes and its NUL, the NUL that ends
\ the block, and one more for an empty block.
: ENV-UNITS ( ^^u8 -- n ) {: envp:^ :}
   2 envp ROWS 0 ?do envp i cells + @ ZLEN 1+ + loop ;

\ Row i of envp as UTF-16 at unit at of blk's cap units, its offset into
\ offs: the next at, and 0 or the errno.
: ROW>WIDE ( n n ^^u8 ^u8 ^n n -- n n ) {: i at envp:^ blk:^ offs:^ cap :}
   at offs i cells + !
   envp i cells + @ blk at 2 * + cap at - OS-FILE:>WIDE-CAP {: e :}
   e 0<> if at e exit then
   at blk at 2 * + WLEN 1+ + 0 ;

\ Each row as UTF-16 into blk, its unit offset into offs: 0 or the errno,
\ EINVAL for an empty row, which a block cannot hold.
: ROWS>WIDE ( ^^u8 ^u8 ^n n -- n ) {: envp:^ blk:^ offs:^ cap :}
   0 envp ROWS 0 ?do
      envp i cells + @ c@ 0= if drop OS-FILE:EINVAL unloop exit then
      i swap envp blk offs cap ROW>WIDE
      dup 0<> if nip unloop exit then drop
   loop drop 0 ;

: ROW-AT ( ^u8 ^n n -- ^u8 ) cells + @ 2 * + ;

\ Whether the row at unit a sorts before the one at unit b.
: BEFORE? ( n n ^u8 -- bool ) {: a b blk:^ :}
   blk a 2 * + {: x:^ :}
   blk b 2 * + {: y:^ :}
   x x NAME-UNITS y y NAME-UNITS 1 NAME-ORDER LESS-THAN = ;

: OFF@ ( ^n n -- n ) cells + @ ;

\ Moves offset i down past the offsets before it whose names sort after it.
: SINK ( ^n n ^u8 -- ) {: offs:^ i blk:^ :}
   offs i OFF@ {: key :}
   i begin
      dup 0 > if dup 1- offs swap OFF@ key swap blk BEFORE? else false then
   while
      dup 1- offs swap OFF@ over offs swap cells + ! 1-
   repeat
   key swap offs swap cells + ! ;

\ Insertion sort of the n offsets by name.
: SORT ( ^n n ^u8 -- ) {: offs:^ n blk:^ :}
   n 1 ?do offs i blk SINK loop ;

\ The row from unit at of out: the next at.
: COPY-ROW ( n ^u8 ^u8 -- n ) {: at row:^ out:^ :}
   row WLEN 1+ {: units :}
   row out at 2 * + units 2 * BYTE-COPY  at units + ;

\ The rows in the offsets' order into out, the block's NULs after them.
: SORTED ( ^u8 ^n n ^u8 -- ) {: blk:^ offs:^ n out:^ :}
   0 n 0 ?do blk offs i ROW-AT out COPY-ROW loop
   out over 2 * + 0 swap LE:U16!
   n 0= if out swap 1+ 2 * + 0 swap LE:U16! else drop then ;

\ ---- the standard handles ------------------------------------------------------

\ The handle slot value v names in this process, 0 for none.
: HANDLE-OF ( n -- n ) dup 0 < if drop 0 exit then OS-FILE:HANDLE-OF ;

\ Slot i's value: past NFDS the slot is closed.
: SLOT@ ( ^n n -- n ) {: req:^ i :}
   i req NFDS@ < if req FDS@ i cells + @ else -1 then ;

\ An inheritable duplicate of slot i's handle into the area: 0 or the cause
\ negated.
: DUP-SLOT ( ^n ^u8 n -- n ) {: req:^ area:^ i :}
   area DUPS-AT + i cells + {: cell:^ :}
   req i SLOT@ HANDLE-OF {: src :}
   src 0= if 0 exit then
   SELF src SELF cell 0 1 SAME-ACCESS DUPLICATE 0= if FAILED exit then
   0 ;

: DUP@ ( ^u8 n -- n ) cells + DUPS-AT + LE:U64@ ;

: CLOSE-DUPS ( ^u8 -- ) {: area:^ :}
   3 0 do area i DUP@ dup 0<> if CLOSE-HANDLE drop else drop then loop ;

\ Each slot's duplicate: 0, or the cause negated with every duplicate closed.
: DUP-SLOTS ( ^n ^u8 -- n ) {: req:^ area:^ :}
   3 0 do
      req area i DUP-SLOT dup 0<> if area CLOSE-DUPS unloop exit then drop
   loop 0 ;

\ ---- the jobs ------------------------------------------------------------------

\ Each child's HANDLE and its job's, until the child is reaped.
DYNAMIC-BUFFER CHILDREN n
DYNAMIC-BUFFER JOBS n
variable JOB-COUNT
TASK:FACILITY JOB-LOCK
JOB-LOCK TASK:FACILITY-INIT

: LOCKED ( R [ R -- S ] -- S )
   JOB-LOCK TASK:GET [: JOB-LOCK TASK:RELEASE ;] finally ;

\ The child's row in the table, or -1.
: JOB-AT ( n -- n ) {: h :}
   JOB-COUNT @ 0 ?do i CHILDREN @ h = if i unloop exit then loop -1 ;

: RECORD-JOB ( n n -- ) {: h job :}
   JOB-COUNT @ {: at :}
   at 1+ CHILDREN-RESERVE  at 1+ JOBS-RESERVE
   h at CHILDREN !  job at JOBS !
   at 1+ JOB-COUNT ! ;

\ Closes the child's job and drops its row, the last row taking its place.
: FORGET-JOB ( n -- ) JOB-AT {: at :}
   at 0 < if exit then
   at JOBS @ CLOSE-HANDLE drop
   JOB-COUNT @ 1- {: last :}
   last CHILDREN @ at CHILDREN !  last JOBS @ at JOBS !
   last JOB-COUNT ! ;

: CLOSE-CHILD ( n -- )
   dup [: FORGET-JOB ;] LOCKED  CLOSE-HANDLE drop ;

\ Ends the child's job, or the child if it has no job or the job will not end,
\ with the exit code: 0, or the cause negated.
: TERMINATE ( n n -- n ) {: h code :}
   h JOB-AT {: at :}
   at 0 < if
      h code END-PROCESS 0<> if 0 exit then
      FAILED exit
   then
   at JOBS @ code END-JOB 0<> if 0 exit then
   FAILED  h code END-PROCESS drop ;

\ Assigns the suspended child to its own job and resumes it: 0, or the cause
\ negated.
: JOINED ( n n n -- n ) {: h thread job :}
   job h JOIN-JOB 0= if FAILED exit then
   thread RESUME $FFFFFFFF = if FAILED exit then
   0 ;

\ The suspended child in the reaper's job, unless reaper is 0: 0, or the
\ cause negated.
: ENLIST ( n n -- n ) {: h reaper :}
   reaper 0= if 0 exit then
   reaper h JOIN-JOB 0= if FAILED exit then
   0 ;

\ The suspended child in the reaper's job, if any, then, unless DETACHED, in a
\ job of its own, resumed: 0 and the job or 0 for none, or the cause negated
\ and 0.
: JOB-FOR ( n n n n -- n n ) {: h thread reaper place :}
   h reaper ENLIST dup 0<> if 0 exit then drop
   place SPAWN-ABI:DETACHED = if
      thread RESUME $FFFFFFFF = if FAILED 0 exit then
      0 0 exit
   then
   0 0 NEW-JOB {: job :}
   job 0= if FAILED 0 exit then
   h thread job JOINED {: e :}
   e 0<> if job CLOSE-HANDLE drop e 0 exit then
   0 job ;

\ The child CreateProcessW made suspended, in its jobs and running: its
\ HANDLE, or the cause negated with the child, which never ran, ended and
\ closed. The thread's HANDLE is closed.
: ADOPT ( n n n n -- n ) {: h thread reaper place :}
   h thread reaper place JOB-FOR {: e job :}
   thread CLOSE-HANDLE drop
   e 0<> if h 1 END-PROCESS drop  h CLOSE-HANDLE drop  e exit then
   job 0= if h exit then
   h job [: RECORD-JOB ;] LOCKED  h ;

\ ---- the spawn -----------------------------------------------------------------

\ The attribute list naming the count handles at list: 0 or the cause negated.
: ATTRS ( ^u8 ^u8 n -- n ) {: area:^ list:^ count :}
   0 1 0 area SIZE-AT + LIST-INIT drop
   area SIZE-AT + LE:U64@ LIST-CAP > if OS-FILE:ENOMEM negate exit then
   area LIST-AT + PTR>N 1 0 area SIZE-AT + LIST-INIT 0= if FAILED exit then
   area LIST-AT + 0 HANDLE-LIST list count cells 0 0
   LIST-SET 0= if FAILED area LIST-AT + LIST-DELETE exit then
   0 ;

\ STARTUPINFOEXW with the duplicates as the standard handles.
: STARTUP ( ^u8 -- ) {: area:^ :}
   SI-BYTES area LE:U32!
   USE-STD-HANDLES area SI-FLAGS + LE:U32!
   3 0 do area i DUP@ area SI-STDIN + i cells + LE:U64! loop ;

: OFFS-BYTES ( ^n -- n ) ENVP@ ROWS cells ;
: PATH-BYTES ( ^n -- n ) PATH@ ZLEN WIDE-BYTES ;
: CWD-BYTES ( ^n -- n )
   CWD@ MATCH nullable
      none OF 0 ENDOF
      some OF ZLEN WIDE-BYTES ENDOF
   ;MATCH ;
: CMD-W-BYTES ( ^n -- n ) ARGV@ COMMAND-BYTES 2 * ;
: ENV-BYTES ( ^n -- n ) ENVP@ ENV-UNITS 2 * ;

\ The handle list's room: one handle a slot, at least the three standard ones.
: LIST-BYTES ( ^n -- n ) NFDS@ 3 max cells ;

\ The parts after the head, in order: the environment's offsets, the handle
\ list, the path, the directory, the command line in UTF-16, the two
\ environment blocks and the command line's bytes.
: OFFS ( ^u8 -- ^n ) PARTS-AT + CELL-VIEW ;
: HANDLES ( ^n ^u8 -- ^u8 ) PARTS-AT + swap OFFS-BYTES + ;
: PATH-W ( ^n ^u8 -- ^u8 ) over swap HANDLES swap LIST-BYTES + ;
: CWD-W ( ^n ^u8 -- ^u8 ) over swap PATH-W swap PATH-BYTES + ;
: CMD-W ( ^n ^u8 -- ^u8 ) over swap CWD-W swap CWD-BYTES + ;
: ENV-W ( ^n ^u8 -- ^u8 ) over swap CMD-W swap CMD-W-BYTES + ;
: SORTED-W ( ^n ^u8 -- ^u8 ) over swap ENV-W swap ENV-BYTES + ;
: CMD ( ^n ^u8 -- ^u8 ) over swap SORTED-W swap ENV-BYTES + ;

: AREA-BYTES ( ^n -- n ) {: req:^ :}
   PARTS-AT req OFFS-BYTES + req LIST-BYTES + req PATH-BYTES + req CWD-BYTES +
   req CMD-W-BYTES + req ENV-BYTES 2 * + req ARGV@ COMMAND-BYTES + ;

\ The command line, then the path, command line and directory in UTF-16: 0
\ or the errno.
: WIDEN ( ^n ^u8 -- n ) {: req:^ area:^ :}
   req ARGV@ req area CMD COMMAND
   req PATH@ req area PATH-W over ZLEN 1+ OS-FILE:>WIDE-CAP
   dup 0<> if exit then drop
   req area CMD req area CMD-W over ZLEN 1+ OS-FILE:>WIDE-CAP
   dup 0<> if exit then drop
   req CWD@ MATCH nullable
      none OF 0 ENDOF
      some OF req area CWD-W over ZLEN 1+ OS-FILE:>WIDE-CAP ENDOF
   ;MATCH ;

\ The sorted environment block: 0 or the errno.
: ENVIRON ( ^n ^u8 -- n ) {: req:^ area:^ :}
   req ENVP@ {: envp:^ :}
   envp req area ENV-W area OFFS envp ENV-UNITS ROWS>WIDE
   dup 0<> if exit then drop
   area OFFS envp ROWS req area ENV-W SORT
   req area ENV-W area OFFS envp ROWS req area SORTED-W SORTED 0 ;

: DIRECTORY ( ^n ^u8 -- n ) {: req:^ area:^ :}
   req DIR-SET? if req area CWD-W PTR>N else 0 then ;

: PLACE-FLAGS ( n -- n ) {: place :}
   place SPAWN-ABI:CALLER-GROUP = if 0 exit then
   place SPAWN-ABI:DETACHED = if NO-CONSOLE BREAKAWAY or exit then
   NEW-GROUP ;

: FLAGS ( n n -- n ) {: count place :}
   UNICODE-ENV SUSPENDED or place PLACE-FLAGS or
   count 0<> if EXTENDED-INFO or then ;

\ CreateProcessW over the prepared area with the flags: true once it made the
\ child.
: CREATED? ( ^n ^u8 n n -- bool ) {: req:^ area:^ count flags :}
   req area PATH-W req area CMD-W 0 0 count 0<> if 1 else 0 then
   flags req area SORTED-W req area DIRECTORY
   area area PI-AT + CREATE-PROCESS 0<> ;

\ The rejection of flags asking for breakaway that a job forbids.
: NO-BREAKAWAY? ( n -- bool )
   BREAKAWAY and 0<> FFI:ERRNO ERROR-ACCESS-DENIED = and ;

\ FAILED, but a missing working directory answers ENOENT as POSIX's chdir
\ does: CreateProcessW answers ERROR_DIRECTORY for it and for a non-directory.
: START-FAILED ( ^n ^u8 -- n )
   {: req:^ area:^ :}
   FFI:ERRNO ERROR-DIRECTORY <> req DIR-SET? 0= or
   if FAILED exit then
   req area CWD-W FILE-ATTRS -1 = if FAILED exit then
   OS-FILE:ENOTDIR negate ;

\ CreateProcessW over the prepared area, once more without breakaway when a
\ job forbids it: the process HANDLE, or the cause negated.
: START-CHILD ( ^n ^u8 n -- n ) {: req:^ area:^ count :}
   count req PLACE@ FLAGS {: flags :}
   req area count flags CREATED? 0= if
      flags NO-BREAKAWAY? 0= if req area START-FAILED exit then
      req area count flags BREAKAWAY invert and CREATED? 0=
      if req area START-FAILED exit then
   then
   area PI-AT + LE:U64@ area PI-AT + 8 + LE:U64@ req PGROUP@ req PLACE@ ADOPT ;

\ The duplicates made, then each slot past 2's handle, packed into the
\ handle list: their count.
: PACK ( ^n ^u8 -- n ) {: req:^ area:^ :}
   req area HANDLES {: list:^ :}
   0 3 0 do
      area i DUP@ dup 0<> if over cells list + LE:U64! 1+ else drop then
   loop
   req NFDS@ 3 max 3 ?do
      req i SLOT@ dup 0 >= if
         HANDLE-OF over cells list + LE:U64! 1+
      else drop then
   loop ;

\ With the duplicates made: their attribute list, then the child.
: INHERIT ( ^n ^u8 -- n ) {: req:^ area:^ :}
   area STARTUP
   req area PACK {: count :}
   count 0= if req area 0 START-CHILD exit then
   area req area HANDLES count ATTRS dup 0<> if exit then drop
   area LIST-AT + PTR>N area SI-LIST + LE:U64!
   req area count START-CHILD
   area LIST-AT + LIST-DELETE ;

: LAUNCH ( ^n ^u8 NUMBER:alloc-byte-len -- n ) drop {: req:^ area:^ :}
   req area WIDEN dup 0<> if negate exit then drop
   req area ENVIRON dup 0<> if negate exit then drop
   req area DUP-SLOTS dup 0<> if exit then drop
   req area INHERIT
   area CLOSE-DUPS ;

\ The path's bytes before its trailing dots and spaces.
: TRIMMED ( ^u8 -- n ) {: path:^ :}
   path ZLEN begin
      dup 0 > if path over 1- + c@ dup 46 = swap 32 = or else false then
   while 1- repeat ;

: BATCH? ( ^u8 -- bool )
   {: path:^ :}
   path TRIMMED {: len :}
   len 4 < if false exit then
   path len 4 - + 4 >str {: ext:str :}
   ext s" .bat" STR:=CI ext s" .cmd" STR:=CI or ;

: REJECTED? ( ^n -- bool ) {: req:^ :}
   req PATH@ BATCH? if true exit then
   req ARGV@ ROWS 0= if false exit then
   req ARGV@ @ dup ZLEN >str 34 STR:COUNT-CHAR 0<> ;

public
\ The child's process HANDLE, or the negated errno.
: SPAWN ( ^n -- n ) {: req:^ :}
   req REJECTED? if OS-FILE:EINVAL negate exit then
   req req AREA-BYTES MEM:BYTES-ALLOC-LEN [: LAUNCH ;] MEM:WITH-BYTES ;

\ SPAWN's answer as it is: CreateProcessW reports a failed start itself.
: STARTED ( ^n n -- n ) nip ;

private
\ The signal that ends a POSIX process where the exit code's exception or
\ kill ended this child, SIGABRT for any other error-severity NTSTATUS, else 0.
: >SIGNAL ( n -- n ) {: code :}
   code $7F and {: low :}
   code low - KILL-CODE = low 0<> and low $7F <> and if low exit then
   code ACCESS-VIOLATION = code STACK-OVERFLOW = or if SIGSEGV exit then
   code IN-PAGE-ERROR = if SIGBUS exit then
   code ILLEGAL-INSTRUCTION = code PRIVILEGED-INSTRUCTION = or
   if SIGILL exit then
   code ARITHMETIC-FIRST >= code ARITHMETIC-LAST <= and if SIGFPE exit then
   code BREAKPOINT = code SINGLE-STEP = or if SIGTRAP exit then
   code CONTROL-C-EXIT = if SIGINT exit then
   code ERROR-SEVERITY NTSTATUS-RESERVED or and ERROR-SEVERITY =
   if SIGABRT exit then
   0 ;

\ The exit code GetExitCodeProcess wrote in the four bytes at buf, as a wait
\ status in the cell there.
: STATUS! ( ^u8 -- ) {: buf:^ :}
   buf LE:U32@ {: code :}
   code >SIGNAL {: sig :}
   sig 0= if code 8 lshift else sig then buf LE:U64! ;

: REAP ( n ^u8 NUMBER:alloc-byte-len -- n ) drop {: h buf:^ :}
   h INFINITE WAIT-ONE 0<> if FAILED exit then
   h buf EXIT-CODE 0= if FAILED exit then
   h CLOSE-CHILD
   buf STATUS! buf LE:U64@ ;

\ A usage record: GetProcessTimes' creation, exit, kernel and user FILETIMEs,
\ in 100 ns units, then PROCESS_MEMORY_COUNTERS, PeakWorkingSetSize in bytes
\ 8 into it.
16 constant KERNEL-AT
24 constant USER-AT
32 constant COUNTERS-AT
72 constant COUNTERS-BYTES
COUNTERS-AT 8 + constant PEAK-AT

\ The ended child's wait status into buf and usage into use, its HANDLE and
\ job closed: the HANDLE, or the cause negated.
: ENDED ( n ^u8 ^u8 -- n ) {: h buf:^ use:^ :}
   h buf EXIT-CODE 0= if FAILED exit then
   h use use 8 + use KERNEL-AT + use USER-AT + PROCESS-TIMES
   0= if FAILED exit then
   h use COUNTERS-AT + COUNTERS-BYTES MEMORY-INFO 0= if FAILED exit then
   buf STATUS!  h CLOSE-CHILD  h ;

public
\ Waits for the child to end and closes its HANDLE and job: its wait status,
\ or the cause negated.
: WAIT-STATUS ( n -- n )
   8 MEM:BYTES-ALLOC-LEN [: REAP ;] MEM:WITH-BYTES ;

\ The HANDLE once the child ended, its wait status in the cell at the first
\ buffer, its usage at the second and the HANDLE and job closed; 0 while it
\ runs; else the cause negated.
: TRY-STATUS ( n ^u8 ^u8 -- n ) {: h buf:^ use:^ :}
   h 0 WAIT-ONE {: got :}
   got WAIT-TIMEOUT = if 0 exit then
   got 0<> if FAILED exit then
   h buf use ENDED ;

\ TRY-STATUS that waits for the child to end.
: REAP-STATUS ( n ^u8 ^u8 -- n ) {: h buf:^ use:^ :}
   h INFINITE WAIT-ONE 0<> if FAILED exit then
   h buf use ENDED ;

COUNTERS-AT COUNTERS-BYTES + constant USAGE-CAP   \ bytes of a usage record

\ The user and system CPU time, in ns, of a usage record a reap wrote.
: USAGE-CPU ( ^u8 -- n ) {: use:^ :}
   use KERNEL-AT + LE:U64@  use USER-AT + LE:U64@ +  100 * ;

\ The peak working set, in bytes, of a usage record a reap wrote: the child's
\ own address space's alone.
: USAGE-PEAK ( ^u8 -- n ) {: use:^ :}
   use PEAK-AT + LE:U64@ ;

\ 0 until WAIT-STATUS, TRY-STATUS or REAP-STATUS closes the HANDLE, ended
\ child or not, as kill(pid, 0) answers for an unreaped one; then the negated
\ ESRCH.
: ALIVE? ( n -- n )
   PROCESS-ID 0<> if 0 exit then
   FFI:ERRNO ERROR-INVALID-HANDLE = if OS-FILE:ESRCH negate exit then
   0 ;

\ ALIVE? for signal 0, else the child's job, or a DETACHED child alone, ended
\ as killed by sig: Windows delivers no signal.
: KILL ( n n -- n ) {: h sig :}
   sig 0= if h ALIVE? exit then
   h KILL-CODE sig + [: TERMINATE ;] LOCKED ;

\ Ends the child's job, or a DETACHED child alone: 0, or the cause negated.
: KILL-TREE ( n -- n ) SIGKILL KILL ;

\ No process runs a handler for a signal KILL sends: it ends the job.
: CATCHES? ( n n -- bool ) 2drop false ;

private
: DUPLICATED ( n n ^u8 NUMBER:alloc-byte-len -- n ) drop {: h inherit cell:^ :}
   SELF h SELF cell 0 inherit SAME-ACCESS DUPLICATE 0= if FAILED exit then
   cell LE:U64@ ;

public
\ A duplicate of the child's HANDLE, signalled once the child ends, or the
\ cause negated.
: WATCH ( n -- n )
   0 8 MEM:BYTES-ALLOC-LEN [: DUPLICATED ;] MEM:WITH-BYTES ;

\ An inheritable duplicate of descriptor n's HANDLE, for a SPAWN slot past 2,
\ or the cause negated.
: INHERITABLE ( n -- n )
   OS-FILE:HANDLE-OF 1 8 MEM:BYTES-ALLOC-LEN [: DUPLICATED ;] MEM:WITH-BYTES ;

private
\ JOBOBJECT_EXTENDED_LIMIT_INFORMATION (winnt.h, x64): 144 bytes, LimitFlags
\ at 16; class 9 sets it.
144 constant LIMITS-BYTES
16 constant LIMIT-FLAGS
9 constant EXTENDED-LIMITS
$2000 constant KILL-ON-CLOSE            \ JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE

\ The job with KILL-ON-CLOSE set: the job, or the cause negated with the job
\ closed.
: LIMITED ( ^u8 NUMBER:alloc-byte-len -- n ) drop {: buf:^ :}
   0 0 NEW-JOB {: job :}
   job 0= if FAILED exit then
   0 buf LIMITS-BYTES SPAN:MAKE SPAN:FILL
   KILL-ON-CLOSE buf LIMIT-FLAGS + LE:U32!
   job EXTENDED-LIMITS buf LIMITS-BYTES SET-JOB 0<> if job exit then
   FAILED  job CLOSE-HANDLE drop ;

public
\ A job whose last HANDLE's close ends every process in it: that HANDLE,
\ which no child inherits, or the cause negated.
: NEW-REAPER ( -- n )
   LIMITS-BYTES MEM:BYTES-ALLOC-LEN [: LIMITED ;] MEM:WITH-BYTES ;

\ Ends every process in the reaper's job as killed by SIGKILL and closes the
\ HANDLE either way: 0, or the end's cause negated.
: END-REAPER ( n -- n ) {: job :}
   job KILL-CODE SIGKILL + END-JOB 0= if FAILED else 0 then
   job CLOSE-HANDLE drop ;

private
122 constant SHORT-BUFFER               \ ERROR_INSUFFICIENT_BUFFER

: SLASH ( ^u8 n -- ) {: buf:^ len :}
   len 0 ?do buf i + c@ 92 = if 47 buf i + c! then loop ;

\ The area holds IMAGE-NAME's size at 0 and the name from 8.
: IMAGE-PATH ( ^u8 n ^u8 NUMBER:alloc-byte-len -- n ) drop {: buf:^ cap w:^ :}
   cap 1+ w LE:U32!
   SELF 0 w 8 + w IMAGE-NAME 0= if
      FFI:ERRNO SHORT-BUFFER = if cap exit then
      FAILED exit
   then
   w 8 + w LE:U32@ buf cap OS-FILE:WIDE> {: len :}
   len 0 < if cap exit then
   buf len SLASH len ;

public
\ The running program's pathname, its current one after a rename, in WTF-8
\ with `/` as the separator, into the buffer of the given capacity: its
\ bytes, the capacity when it does not fit, or the cause negated.
: OWN-PATH ( ^u8 n -- n )
   dup WIDE-BYTES 8 + MEM:BYTES-ALLOC-LEN [: IMAGE-PATH ;] MEM:WITH-BYTES ;

private
15 constant SIGTERM
87 constant INVALID-PARAMETER           \ ERROR_INVALID_PARAMETER, read as EINVAL
SCRATCH-VARIABLE HANDLER-ON             \ 1 once the stub is a console handler
SCRATCH-VARIABLE CTRL-C-OFF             \ 1 while its own Ctrl-C ignore holds

\ SetConsoleCtrlHandler of a handler, or NULL, and add: 0 or -1.
: CTRL! ( n n -- n )
   CTRL-HANDLER 0= if -1 else 0 then ;

: HANDLER ( n -- n ) {: stub :}
   HANDLER-ON @ 0<> if 0 exit then
   stub 1 CTRL! dup 0= if 1 HANDLER-ON ! then ;

\ The Ctrl-C ignore this process set, undone: 0 or -1.
: CTRL-C-ON ( -- n )
   CTRL-C-OFF @ 0= if 0 exit then
   0 0 CTRL! dup 0= if 0 CTRL-C-OFF ! then ;

public
\ SIGINT or SIGTERM: the stub made a console handler once and, for SIGINT, an
\ ignore this process set undone: 0 or -1. Any other: 0, and never delivered.
: CATCH-SIGNAL ( n n -- n ) {: sig stub :}
   sig SIGINT <> sig SIGTERM <> and if 0 exit then
   stub HANDLER 0<> if -1 exit then
   sig SIGINT <> if 0 exit then
   CTRL-C-ON ;

\ SIGINT: SetConsoleCtrlHandler(NULL, TRUE): 0 or -1. SIGTERM: -1, errno EINVAL:
\ Windows ignores only Ctrl-C, never Ctrl-Break or a close. Any other: 0.
: IGNORE-SIGNAL ( n -- n ) {: sig :}
   sig SIGTERM = if INVALID-PARAMETER LAST-ERROR! -1 exit then
   sig SIGINT <> if 0 exit then
   0 1 CTRL! dup 0= if 1 CTRL-C-OFF ! then ;

\ For SIGINT, this process's ignore undone: 0 or -1. Else 0: the stub declines
\ a signal that is not caught, and Windows' default runs.
: DEFAULT-SIGNAL ( n -- n )
   SIGINT = if CTRL-C-ON exit then 0 ;

\ 1 for SIGINT while this process's own ignore holds, else 0: an inherited
\ ignore cannot be read.
: SIGNAL-IGNORED? ( n -- n )
   SIGINT = if CTRL-C-OFF @ exit then 0 ;

\ Ends this process so that its parent reads it killed by signal n.
: END-AS ( n -- )
   KILL-CODE + EXIT-PROCESS ;

private
\ Whether the mapped view's file is the running program's image, the view
\ unmapped.
: VIEW-IMAGE? ( ^u8 -- bool ) {: view:^ :}
   0 MODULE-BASE view SAME-FILES 0=
   view 1 OS-FILE:UNMAP-FILE drop ;

public
\ Whether the open handle's file is the one the running program's image is
\ mapped from; a file put at the image's path after a rename is not.
: IMAGE? ( n -- bool )
   1 OS-FILE:MAP-READ MATCH nullable
      none OF false ENDOF
      some OF VIEW-IMAGE? ENDOF
   ;MATCH ;

;package
