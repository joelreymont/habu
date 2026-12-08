\ genio-core.f - generic text I/O devices: EMIT, KEY, READ-LINE and
\ the rest reach a device through a vector table, chosen per task. It requires no
\ transport and changes nothing on load.
\ STORAGE CLASS. TASK-LOCAL: the routing cells (GENIO-ABI) and the byte scratch;
\ READ-LINE's line and the chunk a device's accept fills are task slots,
\ so two tasks may each be reading a line from their own device.
\ PROCESS-WIDE: the pool DEVICES, so a task inherits its creator's devices.
\
\ The devices are entries of the pool DEVICES, and a device is its entry's
\ handle. The terminal's entry is in no pool and its handle is 0, which no
\ OPEN answers. The routing cells hold handles, so a cell kept past its
\ device's close names no later device in that entry.
\
\ Dispatch: each dispatcher (KEY, READ, CLOSE and the rest) stores the handle
\ it runs for in ACTIVE-CELL, runs the operation and puts the caller's back,
\ also when the operation throws, so an operation of the caller's device that
\ runs afterwards still sees itself as SELF. An operation that may throw runs
\ under `catch`. EMIT and WRITE skip that catch: their operations throw only a
\ memory fault, and the catch that takes it puts ACTIVE-CELL back itself.
\ Every operation but close, the funnel's write and shutdown included, runs
\ counted as a user of its device's entry (POOL:USE; shutdown by POOL:RETIRE).
\ CLOSE waits for no operation. It ends the device's generation, so later
\ operations go to the terminal, and runs the shutdown operation once, in the
\ closing task, while other tasks may be inside the device's operations.
\ Shutdown makes each blocked operation return, waits for none and releases
\ nothing; a device whose operations never block passes `[: ;]`, a socket
\ device calls TCP4:SHUTDOWN. The close operation runs once, after the
\ device's last operation returned, in the task whose return that was;
\ nothing of the device runs with or after it. Its throw leaves that task's
\ CLOSE or operation, unless the operation threw first. A shutdown that wakes
\ no reader only delays that device's close operation until the read returns.
\ An operation may close its own device; CLOSE inside the device's shutdown
\ or close operation is E-GENIO-STATE.
require src/lib/error.f
require src/lib/prelude.f
require src/lib/type/deftype.f
require src/lib/adt/nullable.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/pool.f
require src/lib/vector.f
require src/lib/line-editor.f
HB-TARGET-WINDOWS? [if]
require src/lib/ffi-abi.f
require src/lib/os-file.f
[then]

package GENIO

public

\ A device's handle; 0 is the terminal's.
\ The raw converters validate nothing; DEVICE and TERMINAL make a handle.
DEFTYPE DEVICE

E-GENIO-STATE constant E-STATE
E-GENIO-IO constant E-IO

private
EXPORT BOOT:data-base

0 constant TERMINAL-HANDLE
1 constant STDOUT-FD
0 constant STDIN-FD

\ FIONREAD, the "how many bytes can I read without waiting" ioctl.
$541B constant FIONREAD-LINUX
$4004667F constant FIONREAD-MACOS

\ One device: its own data (a socket, an fd), a latched write failure
\ (0 = healthy) and its nine operations.
STRUCTURE entry DERIVE addr
   FIELD state n
   FIELD fault n
   FIELD emit [ n -- ]
   FIELD key [ -- n ]
   FIELD ready [ -- bool ]
   FIELD read [ ^u8 n -- n ]
   FIELD write [ str -- ]
   FIELD accept [ ^u8 n -- n ]
   FIELD flush [ -- ]
   FIELD shutdown [ -- ]
   FIELD close [ -- ]
;STRUCTURE

TYPED-VARIABLE DEVICES POOL:pool<entry> SCRATCH-ONLY

SCRATCH-VARIABLE TERMINAL-READY
TYPED-VARIABLE TERMINAL-ENTRY entry SCRATCH-ONLY

\ Task-local: two tasks may hold two devices and neither may see the other's
\ byte. The kernel reads or fills the cell's bytes (write(2), FIONREAD).
TASK:+USER SCRATCH-CELL n

: SCRATCH ( -- ^u8 )
   SCRATCH-CELL BYTE-VIEW ;

\ The routing cells sit in the engine's DATA header, which the engine swaps per
\ task; its output funnel reads OUT-CELL and WRITE-CELL itself.

: OUT-PTR ( -- ^n )
   data-base GENIO-ABI:OUT-CELL + ;

: IN-PTR ( -- ^n )
   data-base GENIO-ABI:IN-CELL + ;

: ACTIVE-PTR ( -- ^n )
   data-base GENIO-ABI:ACTIVE-CELL + ;

\ The handler the funnel calls; the terminal has none.
: WRITE-PTR ( -- ^n )
   data-base GENIO-ABI:WRITE-CELL + ;

CAST: WRITE>N ( [ str -- ] -- n )

\ The entry of a handle or a held number; 0 is the terminal's. No check.
: ENTRY-OF ( n -- ^entry ) {: h:n :}
   h TERMINAL-HANDLE = if TERMINAL-ENTRY exit then
   DEVICES h POOL:AT ;

\ The terminal, or a device open in the handle's generation.
: OPEN? ( device -- bool )
   DEVICE>N {: h:n :}
   h TERMINAL-HANDLE = if true exit then
   DEVICES h POOL:FIND MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

: ACTIVE ( -- n )
   ACTIVE-PTR @ ;

: LATCH-ENTRY ( n n -- ) {: errno:n h:n :}
   errno 0= if exit then
   h ENTRY-OF ENTRY-FAULT {: fault:^ :}
   fault @ 0 <> if exit then
   errno fault ! ;


public

\ The device an operation runs for, and its data: operations are shared
\ code and cannot capture their device. Outside one, the terminal's.
: SELF ( -- device )
   ACTIVE >DEVICE ;

: SELF-STATE ( -- n )
   ACTIVE ENTRY-OF ENTRY-STATE @ ;

\ Latch a failed write on the running device: a write or emit operation runs
\ under the funnel's guard with no catch, and on x86-64 a throw leaves it set.
: FAULT! ( n -- )
   ACTIVE LATCH-ENTRY ;

private

\ A latched write failure STAYS latched: a device whose write failed is broken,
\ and every later operation on it says so until the entry is built again.
: FAULT-CHECK ( ^entry -- ) {: r:^entry :}
   r ENTRY-FAULT @ 0 <> if E-IO throw then ;

\ The terminal's operations name the descriptors rather than calling `emit` and
\ `type`, which follow the current device.

: TERMINAL-WRITE ( str -- ) {: bytes:str :}
   STDOUT-FD bytes write drop ;

: TERMINAL-EMIT ( n -- ) {: c:n :}
   c >U8 SCRATCH c!
   STDOUT-FD SCRATCH 1 >str write drop ;

: TERMINAL-READ ( ^u8 n -- n ) {: bytes:^ cap:n :}
   STDIN-FD bytes cap SPAN:MAKE read dup 0 < if drop E-IO throw then ;

: TERMINAL-KEY ( -- n )
   LINE-EDITOR:KEY ;

\ READ-LINE reads the terminal through its editor, so this runs only when the
\ input device stops being live between two accepts of one line: the line ends.
: TERMINAL-ACCEPT ( ^u8 n -- n ) {: bytes:^ cap:n :}
   -1 ;

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: WAIT-ONE WaitForSingleObject ( n n -- u32 ) ;FUNCTION

\ poll(2)'s POLLIN; SCRATCH holds one struct pollfd: int fd, short events,
\ short revents.
1 constant POLLIN

\ A console's handle is signalled while its input buffer holds a record;
\ poll(2) would answer a console as always ready.
: TERMINAL-READY? ( -- bool )
   LINE-EDITOR:TTY? if STDIN-FD OS-FILE:HANDLE-OF 0 WAIT-ONE 0= exit then
   0 SCRATCH-CELL !  POLLIN SCRATCH 4 + c!
   SCRATCH 1 0 OS-FILE:POLL 1 < if false exit then
   SCRATCH 6 + c@ POLLIN and 0<> ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: FIONREAD ( -- n )
   HB-TARGET-LINUX? if FIONREAD-LINUX exit then
   HB-TARGET-MACOS? if FIONREAD-MACOS exit then
   E-STATE throw ;

: TERMINAL-READY? ( -- bool )
   0 SCRATCH-CELL !
   STDIN-FD FIONREAD SCRATCH ioctl 0 <> if false exit then
   SCRATCH-CELL @ 0 > ;
[then]

: TERMINAL-NOTHING ( -- ) ;

: INSTALL-TERMINAL ( -- )
   TERMINAL-READY @ 0 <> if exit then
   TERMINAL-HANDLE ENTRY-OF {: r:^entry :}
   [: TERMINAL-EMIT ;] r ENTRY-EMIT !
   [: TERMINAL-KEY ;] r ENTRY-KEY !
   [: TERMINAL-READY? ;] r ENTRY-READY !
   [: TERMINAL-READ ;] r ENTRY-READ !
   [: TERMINAL-WRITE ;] r ENTRY-WRITE !
   [: TERMINAL-ACCEPT ;] r ENTRY-ACCEPT !
   [: TERMINAL-NOTHING ;] r ENTRY-FLUSH !
   [: TERMINAL-NOTHING ;] r ENTRY-SHUTDOWN !
   [: TERMINAL-NOTHING ;] r ENTRY-CLOSE !
   0 r ENTRY-STATE !
   0 r ENTRY-FAULT !
   1 TERMINAL-READY ! ;

public


\ The nine operations in order -- emit, key, key?, read, write, accept,
\ flush, shutdown, close -- then the device's own data.
: DEVICE ( [ n -- ] [ -- n ] [ -- bool ] [ ^u8 n -- n ] [ str -- ] [ ^u8 n -- n ] [ -- ] [ -- ] [ -- ] n -- device )
   {: qemit qkey qready qread qwrite qaccept qflush qshutdown qclose state:n :}
   INSTALL-TERMINAL
   DEVICES [type] entry POOL:CLAIM {: n:n :}
   DEVICES n POOL:AT {: r:^entry :}
   qemit r ENTRY-EMIT !
   qkey r ENTRY-KEY !
   qready r ENTRY-READY !
   qread r ENTRY-READ !
   qwrite r ENTRY-WRITE !
   qaccept r ENTRY-ACCEPT !
   qflush r ENTRY-FLUSH !
   qshutdown r ENTRY-SHUTDOWN !
   qclose r ENTRY-CLOSE !
   state r ENTRY-STATE !
   0 r ENTRY-FAULT !
   DEVICES n POOL:OPEN >DEVICE ;

: TERMINAL ( -- device )
   INSTALL-TERMINAL
   TERMINAL-HANDLE >DEVICE ;

private

\ A writer device's state is its quotation; its operations read it through
\ SELF-STATE.
CAST: N>WRITE ( n -- [ str -- ] )

\ Byte i at offset i: a writer's emit hands its byte as a one-byte str into
\ this table, which nothing writes after load, so a str stays valid however
\ the quotation nests emits.
$100 BUFFER: BYTE-TABLE

: FILL-BYTE-TABLE ( -- )
   $100 0 ?do i >U8 BYTE-TABLE i + c! loop ;
FILL-BYTE-TABLE

: WRITER-WRITE ( str -- )
   SELF-STATE N>WRITE execute ;

: WRITER-EMIT ( n -- ) {: c:n :}
   BYTE-TABLE c $FF and + 1 >str WRITER-WRITE ;

: WRITER-KEY ( -- n )
   E-IO throw ;

: WRITER-READY? ( -- bool )
   false ;

: WRITER-READ ( ^u8 n -- n ) {: bytes:^ cap:n :}
   0 ;

: WRITER-ACCEPT ( ^u8 n -- n ) {: bytes:^ cap:n :}
   -1 ;

public

\ An output-only device that hands every write to the quotation: emit hands
\ its byte as a one-byte str, write hands the str. Key throws E-IO, key?
\ answers false, read answers 0 and accept -1, the end of input; flush,
\ shutdown and close do nothing.
: WRITER ( [ str -- ] -- device )
   WRITE>N {: q:n :}
   [: WRITER-EMIT ;] [: WRITER-KEY ;] [: WRITER-READY? ;] [: WRITER-READ ;]
   [: WRITER-WRITE ;] [: WRITER-ACCEPT ;] [: TERMINAL-NOTHING ;]
   [: TERMINAL-NOTHING ;] [: TERMINAL-NOTHING ;] q DEVICE ;

private

\ Runs one of a device's operations with ACTIVE-CELL on the device, and puts
\ the caller's back also when it throws.
: ON-DEVICE ( n [ -- ] -- ) {: h:n op :}
   ACTIVE-PTR @ {: prev:n :}
   h ACTIVE-PTR !
   op catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: SHUTDOWN-ON ( n ^entry -- ) {: h:n r:^entry :}
   h [: r ENTRY-SHUTDOWN @ execute ;] ON-DEVICE ;

\ The `last` of every POOL:USE and POOL:RETIRE of a device.
: CLOSE-ON ( n ^entry -- ) {: h:n r:^entry :}
   h [: r ENTRY-CLOSE @ execute ;] ON-DEVICE ;

\ A cell kept past its device's close answers the terminal.
: CURRENT ( n -- device ) {: h:n :}
   h >DEVICE OPEN? if h >DEVICE exit then
   TERMINAL-HANDLE >DEVICE ;

\ The funnel calls WRITE-CELL whenever OUT-CELL is not 0, so the handler is
\ stored before the handle and cleared after it.
: OUT-TERMINAL ( -- )
   0 OUT-PTR !  0 WRITE-PTR ! ;

\ The handler OUTPUT! stores: the funnel routed ACTIVE-CELL's handle. A closed
\ device's bytes go to the terminal, and so does the task's later output.
: OUT-WRITE ( str -- )
   ACTIVE {: h:n :}
   DEVICES h [: ENTRY-WRITE @ execute ;]
   [: TERMINAL-WRITE OUT-TERMINAL ;] [: h swap CLOSE-ON ;] POOL:USE ;

: STORE-OUT ( device -- )
   DEVICE>N {: h:n :}
   h TERMINAL-HANDLE = if OUT-TERMINAL exit then
   [: OUT-WRITE ;] WRITE>N WRITE-PTR !
   h OUT-PTR ! ;

public

: OUTPUT@ ( -- device )
   INSTALL-TERMINAL
   OUT-PTR @ CURRENT ;

: INPUT@ ( -- device )
   INSTALL-TERMINAL
   IN-PTR @ CURRENT ;

: OUTPUT! ( device -- ) {: dev:device :}
   dev OPEN? 0= if E-STATE throw then
   dev STORE-OUT ;

: INPUT! ( device -- ) {: dev:device :}
   dev OPEN? 0= if E-STATE throw then
   dev DEVICE>N IN-PTR ! ;

\ The caller's devices go back unchecked, so the body's result is never lost:
\ a cell left on a device closed meanwhile answers the terminal.
: WITH-IO ( device device [ -- ] -- ) {: in:device out:device body :}
   INPUT@ {: previn:device :}
   OUTPUT@ {: prevout:device :}
   [: in INPUT!  out OUTPUT!  body execute ;] catch
   {: code:n :}
   previn DEVICE>N IN-PTR !  prevout STORE-OUT
   code 0 <> if code throw then ;

private

: BUSY-PTR ( -- ^n )
   data-base GENIO-ABI:BUSY-CELL + ;

\ Runs body on the open entry a handle names, counted as its user. A cell whose
\ device closed runs it on the terminal rather than throwing, as `type` does.
: USE-ENTRY ( R n [ R n ^entry -- S ] -- S )
   {: h:n body :}
   h TERMINAL-HANDLE = if TERMINAL-HANDLE TERMINAL-ENTRY body execute exit then
   DEVICES h [: h swap body execute ;]
   [: TERMINAL-HANDLE TERMINAL-ENTRY body execute ;]
   [: h swap CLOSE-ON ;] POOL:USE ;

: USE-OUT ( R [ R n ^entry -- S ] -- S )
   INSTALL-TERMINAL
   OUT-PTR @ swap USE-ENTRY ;

: USE-IN ( R [ R n ^entry -- S ] -- S )
   INSTALL-TERMINAL
   IN-PTR @ swap USE-ENTRY ;

\ EMIT and WRITE raise the funnel's guard for the same reason the funnel does:
\ while a device's write runs, an `emit` or `type` INSIDE it must reach the
\ terminal rather than call that write again. They do not read the guard --
\ asking this layer for a device explicitly is not the implicit path the guard
\ protects.
: EMIT-ON ( n n ^entry -- )
   {: c:n h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   h ACTIVE-PTR !  1 BUSY-PTR !
   c r ENTRY-EMIT @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: WRITE-ON ( str n ^entry -- )
   {: bytes:str h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   h ACTIVE-PTR !  1 BUSY-PTR !
   bytes r ENTRY-WRITE @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: FLUSH-ON ( n ^entry -- )
   {: h:n r:^entry :}
   h [: r ENTRY-FLUSH @ execute ;] ON-DEVICE
   r FAULT-CHECK ;

: KEY-ON ( n ^entry -- n )
   {: h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   h ACTIVE-PTR !
   0 [: drop r ENTRY-KEY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: KEY?-ON ( n ^entry -- bool )
   {: h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   h ACTIVE-PTR !
   false [: drop r ENTRY-READY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: READ-ON ( ^u8 n n ^entry -- n )
   {: bytes:^ cap:n h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   h ACTIVE-PTR !
   bytes cap
   \ The buffer stays under the count read, so the catch preserves the shape.
   [: over swap r ENTRY-READ @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   nip ;

public

: EMIT ( n -- )
   [: EMIT-ON ;] USE-OUT ;

: WRITE ( str -- )
   [: WRITE-ON ;] USE-OUT ;

: FLUSH ( -- )
   [: FLUSH-ON ;] USE-OUT ;

: KEY ( -- n )
   [: KEY-ON ;] USE-IN ;

: KEY? ( -- bool )
   [: KEY?-ON ;] USE-IN ;

: READ ( ^u8 n -- n )
   [: READ-ON ;] USE-IN ;

\ E-GENIO-STATE for a closed handle, whatever its entry holds now. A
\ throwing close operation still frees the entry.
: CLOSE ( device -- )
   DEVICE>N {: h:n :}
   h TERMINAL-HANDLE = if exit then
   DEVICES h [: h swap SHUTDOWN-ON ;] [: E-STATE throw ;]
   [: h swap CLOSE-ON ;] POOL:RETIRE ;

private

\ A vector that grows to the longest line its task has read, none until
\ made; the main task has no exit chain, so its line lasts the process.
$100 constant CHUNK-CAP
CHUNK-CAP TASK:+USERS IO-CHUNK u8
TASK:+USER IO-LINE nullable<VEC:vector<u8>>

: CHUNK ( -- ^u8 )
   0 IO-CHUNK ;

: LINE-DISPOSE ( -- )
   IO-LINE @  NULLABLE:NONE IO-LINE !
   MATCH nullable none OF ENDOF some OF VEC:DELETE ENDOF ;MATCH ;

: LINE-REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: LINE-DISPOSE ;] TASK:SELF TASK:AT-EXIT ;

\ The task's line, made at its first read. A rejected registration releases
\ the line it would have released, so a task's live line always has its
\ release armed.
: LINE ( -- ^VEC:vector<u8> )
   IO-LINE @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v NULLABLE:SOME IO-LINE !
   [: LINE-REGISTER ;] catch {: code:n :}
   code 0<> if LINE-DISPOSE code throw then
   v ;

: ACCEPT-ON ( ^u8 n n ^entry -- n )
   {: bytes:^ cap:n h:n r:^entry :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   h ACTIVE-PTR !
   bytes cap
   [: over swap r ENTRY-ACCEPT @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   nip ;

\ At most the buffer of one line, without its terminator. A filled buffer goes on
\ at the next call, 0 when nothing is left; an empty line is 0, the end of input -1.
: ACCEPT ( ^u8 n -- n )
   [: ACCEPT-ON ;] USE-IN ;

\ True when the line goes on past this chunk.
: APPEND-CHUNK ( n -- bool ) {: got:n :}
   got 0 < if false exit then
   CHUNK got >str LINE VEC:APPEND
   got CHUNK-CAP = ;

\ False at the end of input; else LINE holds the whole line.
: LINE-FILL ( -- bool )
   CHUNK CHUNK-CAP ACCEPT {: first:n :}
   first 0 < if false exit then
   first begin APPEND-CHUNK while CHUNK CHUNK-CAP ACCEPT repeat
   true ;

public

\ The terminal's line is the tty editor's own, with its history; another device's
\ comes through its accept. The flag is false at the end of input, never for an
\ empty line.
: READ-LINE ( -- str bool )
   INPUT@ DEVICE>N TERMINAL-HANDLE = if LINE-EDITOR:READ-LINE exit then
   LINE 0 VEC:RESIZE
   LINE-FILL 0= if s" " false exit then
   LINE VEC:BYTES true ;

;package
