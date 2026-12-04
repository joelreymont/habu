\ genio-core.f - the generic text I/O device table: EMIT, KEY, READ-LINE and
\ the rest reach a device through a vector table, chosen per task. It requires no
\ transport and changes nothing on load.
\ STORAGE CLASS. TASK-LOCAL: the routing cells (GENIO-ABI) and the byte scratch;
\ READ-LINE's line and the chunk a device's accept fills are task slots,
\ so two tasks may each be reading a line from their own device.
\ PROCESS-WIDE: the device table, so a task inherits its creator's devices.
\
\ The table is rows in chunks linked first to last, a row's index counted from
\ the first chunk's first row; row 0 is the terminal. A row moves FREE ->
\ CLAIMING (CLAIM-ROW's atomic-cas) -> LIVE (DEVICE, once it has filled the
\ row) -> CLOSING (CLAIM-CLOSE's atomic-cas) -> FREE (RETIRE-ROW, after it adds
\ one to the generation), as spec/GenioRows.tla checks. With no row FREE,
\ CLAIM-ROW links a chunk of FREE rows after the last. The table only grows:
\ rows never move and chunks are never unlinked or unmapped, since OPEN?,
\ LIVE-ROW, SELF-STATE and the output funnel's handler read rows with no lock.
\
\ Dispatch: each dispatcher (KEY, READ, CLOSE and the rest) stores the row it
\ runs for in ACTIVE-CELL, runs the operation and puts the caller's row back,
\ also when the operation throws, so an operation of the caller's device that
\ runs afterwards still sees itself as SELF. An operation that may throw runs
\ under `catch`. EMIT and WRITE skip that catch: their operations throw only a
\ memory fault, and the catch that takes it puts ACTIVE-CELL back itself.
require src/lib/error.f
require src/lib/prelude.f
require src/lib/type/deftype.f
require src/lib/num-types.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/line-editor.f
HB-TARGET-WINDOWS? [if]
require src/lib/ffi-abi.f
require src/lib/os-file.f
[then]

package GENIO

public

\ A handle's row: 0 is the terminal, any other a device's.
\ The raw converters validate nothing; DEVICE and TERMINAL make a handle.
DEFTYPE DEVICE

E-GENIO-OPERAND constant E-OPERAND
E-GENIO-STATE constant E-STATE
E-GENIO-IO constant E-IO

private
EXPORT BOOT:data-base

0 constant TERMINAL-ROW
1 constant STDOUT-FD
0 constant STDIN-FD

\ FIONREAD, the "how many bytes can I read without waiting" ioctl.
$541B constant FIONREAD-LINUX
$4004667F constant FIONREAD-MACOS

\ One device: its status, its generation, its own data (a socket, an fd), a
\ latched write failure (0 = healthy) and its eight operations.
STRUCTURE row DERIVE addr
   FIELD status n
   FIELD gen n
   FIELD state n
   FIELD fault n
   FIELD emit [ n -- ]
   FIELD key [ -- n ]
   FIELD ready [ -- bool ]
   FIELD read [ ^u8 n -- n ]
   FIELD write [ str -- ]
   FIELD accept [ ^u8 n -- n ]
   FIELD flush [ -- ]
   FIELD close [ -- ]
;STRUCTURE

CAST: N>ROW ( n -- ^row )
CAST: CHUNK>N ( ^u8 -- n )
CAST: LINK ( n -- ^n )

0 constant FREE
1 constant LIVE
2 constant CLOSING
3 constant CLAIMING

\ The first chunk, as a number; 0 until a row is first looked up.
SCRATCH-VARIABLE ROW-CHUNKS
\ A chunk is the next chunk as a number, 0 for none, then CHUNK-ROWS rows: the
\ growth unit, not a cap.
$4000 constant CHUNK-BYTES
CHUNK-BYTES CELL - ROW-BYTES / constant CHUNK-ROWS

\ A handle is its row in the low 32 bits and the row's generation above it.
32 constant GEN-SHIFT
$FFFFFFFF constant ROW-MASK

SCRATCH-VARIABLE TERMINAL-READY

\ Task-local: two tasks may hold two devices and neither may see the other's
\ byte. The kernel reads or fills the cell's bytes (write(2), FIONREAD).
TASK:+USER SCRATCH-CELL n

: SCRATCH ( -- ^u8 )
   SCRATCH-CELL BYTE-VIEW ;

\ The current task's input and output devices and its output's write handler
\ are cells of the engine's DATA header: the engine swaps DATA for each task,
\ and the engine's output funnel reads the output cells directly.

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

\ The chunk the link cell holds, linking a fresh one there when it holds none.
\ A fresh mapping is zero, so its rows are FREE before the atomic-cas that
\ publishes them; a task that loses the race unmaps its chunk, which no other
\ task has seen.
: CHUNK-AFTER ( ^n -- n ) {: link:^ :}
   link atomic@ dup 0 <> if exit then
   drop
   CHUNK-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES {: bytes:^ len :}
   bytes CHUNK>N {: c:n :}
   0 c link atomic-cas {: won:n :}
   won 0= if c exit then
   bytes len MEM:RELEASE-BYTES
   won ;

\ The chunk holding a row: the row's chunk count of links from the first.
\ GENIO:>DEVICE takes any number, so a row past the linked chunks is
\ E-OPERAND.
: CHUNK-OF ( n -- n ) {: idx:n :}
   ROW-CHUNKS CHUNK-AFTER
   idx CHUNK-ROWS / 0 ?do
      LINK atomic@ dup 0= if E-OPERAND throw then
   loop ;

: CHUNK-ROW ( n n -- ^row ) {: c:n idx:n :}
   c CELL + N>ROW idx CHUNK-ROWS mod ROW-AT ;

: ROW-OF ( n -- ^row ) {: idx:n :}
   idx CHUNK-OF idx CHUNK-ROW ;

: STATUS@ ( n -- n )
   ROW-OF ROW-STATUS atomic@ ;

: HANDLE ( n n -- device ) {: idx:n gen:n :}
   gen GEN-SHIFT lshift idx or >DEVICE ;

: ROW-HANDLE ( n -- device ) {: idx:n :}
   idx idx ROW-OF ROW-GEN @ HANDLE ;

\ Whether the device is still open: the terminal, or its row live in the
\ device's generation. The generation passes the status, so a row LIVE again
\ in a later generation never matches.
: OPEN? ( device -- bool )
   DEVICE>N {: h:n :}
   h ROW-MASK and {: idx:n :}
   idx TERMINAL-ROW = if true exit then
   idx STATUS@ LIVE <> if false exit then
   idx ROW-HANDLE DEVICE>N h = ;

: ROW ( device -- n )
   {: dev:device :}
   dev OPEN? 0= if E-STATE throw then
   dev DEVICE>N ROW-MASK and ;

\ The first row of chunk c, numbered from first, this task moves FREE ->
\ CLAIMING, -1 when it has none. Row 0 is the terminal's.
: CLAIM-IN ( n n -- n ) {: c:n first:n :}
   CHUNK-ROWS 0 ?do
      first i + TERMINAL-ROW <> if
         FREE CLAIMING c i CHUNK-ROW ROW-STATUS atomic-cas FREE = if
            first i + unloop exit
         then
      then
   loop
   -1 ;

\ A chunk with no FREE row leads to the next, linked when none follows.
: CLAIM-ROW ( -- n )
   ROW-CHUNKS CHUNK-AFTER 0
   begin 2dup CLAIM-IN dup 0 < while
      drop CHUNK-ROWS + swap LINK CHUNK-AFTER swap
   repeat
   nip nip ;

\ Win the right to close before touching anything. The loser of the race is
\ told the handle is gone, which is what it is: the winner is retiring it.
: CLAIM-CLOSE ( n -- ) {: idx:n :}
   LIVE CLOSING idx ROW-OF ROW-STATUS atomic-cas LIVE <> if E-STATE throw then ;

\ The generation has to be visible before the row can be claimed again, so the
\ release is the last store.
: RELEASE-ROW ( n -- ) {: idx:n :}
   idx ROW-OF {: r:^row :}
   r ROW-GEN @ 1+ r ROW-GEN !
   FREE r ROW-STATUS atomic! ;

: ACTIVE-ROW ( -- n )
   ACTIVE-PTR @ ;

: LATCH-ROW ( n n -- ) {: errno:n idx:n :}
   errno 0= if exit then
   idx ROW-OF ROW-FAULT {: fault:^ :}
   fault @ 0 <> if exit then
   errno fault ! ;


public

\ The row an operation is running for and the cell holding its data. The eight
\ operations are shared code (two TCP devices are the same quotations over two
\ connections) and a quotation cannot capture its device, so an operation reads
\ its socket, descriptor or buffer identity here; every dispatcher and the
\ engine funnel publish ACTIVE-CELL before running one. Outside an operation
\ the answer is the terminal's.
: SELF ( -- device )
   ACTIVE-ROW ROW-HANDLE ;

: SELF-STATE ( -- n )
   ACTIVE-ROW ROW-OF ROW-STATE @ ;

\ Latch a failed write on the running device: a write or emit operation runs
\ under the funnel's guard with no catch, and on x86-64 a throw leaves it set.
: FAULT! ( n -- )
   ACTIVE-ROW LATCH-ROW ;

private

\ A latched write failure STAYS latched: a device whose write failed is broken,
\ and every later operation on it says so until the row is built again.
: FAULT-CHECK ( n -- ) {: idx:n :}
   idx ROW-OF ROW-FAULT @ 0 <> if E-IO throw then ;

\ The terminal's operations name the descriptors rather than calling `emit` and
\ `type`, which follow the current device.

: TERMINAL-WRITE ( str -- ) {: bytes:str :}
   STDOUT-FD bytes write drop ;

: TERMINAL-EMIT ( n -- ) {: c:n :}
   c SCRATCH c!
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
   TERMINAL-ROW ROW-OF {: r:^row :}
   [: TERMINAL-EMIT ;] r ROW-EMIT !
   [: TERMINAL-KEY ;] r ROW-KEY !
   [: TERMINAL-READY? ;] r ROW-READY !
   [: TERMINAL-READ ;] r ROW-READ !
   [: TERMINAL-WRITE ;] r ROW-WRITE !
   [: TERMINAL-ACCEPT ;] r ROW-ACCEPT !
   [: TERMINAL-NOTHING ;] r ROW-FLUSH !
   [: TERMINAL-NOTHING ;] r ROW-CLOSE !
   0 r ROW-STATE !
   0 r ROW-FAULT !
   LIVE r ROW-STATUS atomic!
   1 TERMINAL-READY ! ;

public


\ Build a device from its table. The operations are given in this order --
\ emit, key, key?, read, write, accept, flush, close -- and the final cell is the
\ device's own data: a TCP4 connection, a descriptor, a buffer identity. A close
\ moves only the closing task's routing back to the terminal. emit, type, ., cr
\ and the REPL's ok funnel through to the current output device; diagnostics
\ (crash reports, die, E-* lines) stay on descriptor 2. The funnel writes
\ descriptor 1 for a write that re-entered type.
: DEVICE ( [ n -- ] [ -- n ] [ -- bool ] [ ^u8 n -- n ] [ str -- ] [ ^u8 n -- n ] [ -- ] [ -- ] n -- device )
   {: qemit qkey qready qread qwrite qaccept qflush qclose state:n :}
   INSTALL-TERMINAL
   CLAIM-ROW {: idx:n :}
   idx ROW-OF {: r:^row :}
   qemit r ROW-EMIT !
   qkey r ROW-KEY !
   qready r ROW-READY !
   qread r ROW-READ !
   qwrite r ROW-WRITE !
   qaccept r ROW-ACCEPT !
   qflush r ROW-FLUSH !
   qclose r ROW-CLOSE !
   state r ROW-STATE !
   0 r ROW-FAULT !
   idx ROW-HANDLE
   LIVE r ROW-STATUS atomic! ;

: TERMINAL ( -- device )
   INSTALL-TERMINAL
   TERMINAL-ROW ROW-HANDLE ;

private

\ The engine's cell holds the bare row, so reading it back has to re-stamp the
\ generation. A row that has since been closed answers the terminal.
: CURRENT ( n -- device ) {: idx:n :}
   idx STATUS@ LIVE <> if TERMINAL-ROW ROW-HANDLE exit then
   idx ROW-HANDLE ;

public

: OUTPUT@ ( -- device )
   INSTALL-TERMINAL
   OUT-PTR @ CURRENT ;

: INPUT@ ( -- device )
   INSTALL-TERMINAL
   IN-PTR @ CURRENT ;

\ The funnel calls WRITE-CELL whenever OUT-CELL is not 0, so the handler is
\ stored before the row and cleared after it.
: OUT-TERMINAL ( -- )
   0 OUT-PTR !  0 WRITE-PTR ! ;

: OUTPUT! ( device -- )
   ROW {: idx:n :}
   idx TERMINAL-ROW = if OUT-TERMINAL exit then
   idx ROW-OF ROW-WRITE @ WRITE>N WRITE-PTR !
   idx OUT-PTR ! ;

: INPUT! ( device -- )
   ROW IN-PTR ! ;

private

\ Restoring cannot fail over the body's own result: if the body closed the
\ device the caller was on, that task goes back to the terminal, exactly as it
\ would have if the close had happened with no WITH-IO in the picture.
: RESTORE-IN ( device -- ) {: dev:device :}
   dev OPEN? 0= if 0 IN-PTR ! exit then
   dev INPUT! ;

: RESTORE-OUT ( device -- ) {: dev:device :}
   dev OPEN? 0= if 0 OUT-PTR ! exit then
   dev OUTPUT! ;

public

: WITH-IO ( device device [ -- ] -- ) {: in:device out:device body :}
   INPUT@ {: previn:device :}
   OUTPUT@ {: prevout:device :}
   in INPUT!  out OUTPUT!
   body catch {: code:n :}
   previn RESTORE-IN  prevout RESTORE-OUT
   code 0 <> if code throw then ;

private

: BUSY-PTR ( -- ^n )
   data-base GENIO-ABI:BUSY-CELL + ;

\ A closed row answers the terminal rather than throwing, as `type` does once
\ the close cleared the task's routing cells.
: LIVE-ROW ( n -- n ) {: idx:n :}
   idx STATUS@ LIVE <> if TERMINAL-ROW exit then
   idx ;

: OUT-ROW ( -- n )
   INSTALL-TERMINAL
   OUT-PTR @ LIVE-ROW ;

: IN-ROW ( -- n )
   INSTALL-TERMINAL
   IN-PTR @ LIVE-ROW ;

\ Everything the row was, undone, ending with the release: the generation has
\ to be visible before another task can take the row.
: RETIRE-ROW ( n -- ) {: idx:n :}
   OUT-PTR @ idx = if OUT-TERMINAL then
   IN-PTR @ idx = if 0 IN-PTR ! then
   idx ROW-OF {: r:^row :}
   0 r ROW-STATE !
   0 r ROW-FAULT !
   idx RELEASE-ROW ;

public

\ EMIT and WRITE raise the funnel's guard for the same reason the funnel does:
\ while a device's write runs, an `emit` or `type` INSIDE it must reach the
\ terminal rather than call that write again. They do not read the guard --
\ asking this layer for a device explicitly is not the implicit path the guard
\ protects.
: EMIT ( n -- ) {: c:n :}
   OUT-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   idx ACTIVE-PTR !  1 BUSY-PTR !
   c idx ROW-OF ROW-EMIT @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: WRITE ( str -- ) {: bytes:str :}
   OUT-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   idx ACTIVE-PTR !  1 BUSY-PTR !
   bytes idx ROW-OF ROW-WRITE @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: FLUSH ( -- )
   OUT-ROW {: idx:n :}
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   [: idx ROW-OF ROW-FLUSH @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   idx FAULT-CHECK ;

: KEY ( -- n )
   IN-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   0 [: drop idx ROW-OF ROW-KEY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: KEY? ( -- bool )
   IN-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   false [: drop idx ROW-OF ROW-READY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: READ ( ^u8 n -- n ) {: bytes:^ cap:n :}
   IN-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   bytes cap
   \ The buffer stays under the count read, so the catch preserves the shape.
   [: over swap idx ROW-OF ROW-READ @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   nip ;

\ The handle is dead afterwards: the row's generation moves on, so a later
\ device that takes the row answers a different handle and this one is rejected
\ with E-GENIO-STATE rather than routed to somebody else's connection. Closing
\ the terminal is a no-op and never frees row 0. A device that was this task's
\ current input or output leaves it on the terminal.
\
\ The row is released whether the operation returns or throws, and the error is
\ raised afterwards: a failing close is the ordinary way a device dies, and a
\ row held in CLOSING would be neither live nor free for the life of the
\ process.
: CLOSE ( device -- )
   ROW {: idx:n :}
   idx TERMINAL-ROW <> if idx CLAIM-CLOSE then
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   [: idx ROW-OF ROW-CLOSE @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   idx TERMINAL-ROW <> if idx RETIRE-ROW then
   code 0 <> if code throw then ;

private

\ A vector that grows to the longest line its task has read, NULL-PTR until
\ made; the main task has no exit chain, so its line lasts the process.
$100 constant CHUNK-CAP
CHUNK-CAP TASK:+USERS IO-CHUNK u8
TASK:+USER IO-LINE ^VEC:vector<u8>

: CHUNK ( -- ^u8 )
   0 IO-CHUNK ;

: LINE-DISPOSE ( -- )
   IO-LINE @ NULL-PTR IO-LINE ! VEC:DELETE ;

: LINE-REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: LINE-DISPOSE ;] TASK:SELF TASK:AT-EXIT ;

\ A rejected registration releases the line it would have released, so a task's
\ live line always has its release armed.
: LINE-OPEN ( -- )
   IO-LINE @ NULL-PTR <> if exit then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IO-LINE !
   [: LINE-REGISTER ;] catch {: code:n :}
   code 0<> if LINE-DISPOSE code throw then ;

\ At most the buffer of one line, without its terminator. A filled buffer goes on
\ at the next call, 0 when nothing is left; an empty line is 0, the end of input -1.
: ACCEPT ( ^u8 n -- n ) {: bytes:^ cap:n :}
   IN-ROW {: idx:n :}
   idx FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   bytes cap
   [: over swap idx ROW-OF ROW-ACCEPT @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   nip ;

\ True when the line goes on past this chunk.
: APPEND-CHUNK ( n -- bool ) {: got:n :}
   got 0 < if false exit then
   CHUNK got >str IO-LINE @ VEC:APPEND
   got CHUNK-CAP = ;

\ False at the end of input; else IO-LINE holds the whole line.
: LINE-FILL ( -- bool )
   CHUNK CHUNK-CAP ACCEPT {: first:n :}
   first 0 < if false exit then
   first begin APPEND-CHUNK while CHUNK CHUNK-CAP ACCEPT repeat
   true ;

public

\ The terminal's line is the tty editor's own, with its history; another device's
\ comes through its accept. NULL$ is the end of input, never an empty line.
: READ-LINE ( -- str )
   IN-ROW TERMINAL-ROW = if LINE-EDITOR:READ-LINE exit then
   LINE-OPEN
   IO-LINE @ 0 VEC:RESIZE
   LINE-FILL 0= if NULL$ exit then
   IO-LINE @ VEC:BYTES ;

;package
