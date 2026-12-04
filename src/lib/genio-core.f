\ genio-core.f - the generic text I/O device table: EMIT, KEY, READ-LINE and
\ the rest reach a device through a vector table, chosen per task. It requires no
\ transport and changes nothing on load.
\ STORAGE CLASS. TASK-LOCAL: the routing cells (GENIO-ABI) and the byte scratch;
\ READ-LINE's line and the chunk a device's accept fills are task slots,
\ so two tasks may each be reading a line from their own device.
\ PROCESS-WIDE: the device table, so a task inherits its creator's devices.
\
\ The table is rows in chunks; row 0, the terminal's, is in no chunk. A
\ row's index counts on from this process's first row, and chunk k holds
\ CHUNK-ROWS << k rows, as many as all the chunks before it and CHUNK-ROWS
\ more. A directory slot k holds chunk k, so a lookup indexes it: offset o
\ is in slot k, the bit length of (o >> CHUNK-SHIFT) + 1 less one, at o less
\ the (2^k - 1) << CHUNK-SHIFT rows of the slots before.
\ A row's status is LIVE or not: DEVICE stores LIVE once it has filled the
\ row, and CLAIM-CLOSE's atomic-cas moves it to CLOSING, which a released
\ row keeps until a claim fills it; the claim and the release are not
\ stored, as spec/GenioRows.tla checks. A released row goes on a free stack
\ and a claim takes its top, or with the stack empty the next row never
\ claimed, linking its chunk. The stack's head carries a count each pop and
\ push adds one to, so a pop whose top was popped and pushed again since its
\ read loses its atomic-cas. A row's generation moves on at each release,
\ and a row whose generation would no longer fit a handle is never pushed
\ again, so no later fill of a row matches a closed handle. A built
\ program's rows start past every row its build claimed, so a handle kept
\ from the build names no row of the run. The table only grows: rows never
\ move and chunks are never unlinked or unmapped, since OPEN?, LIVE-ROW,
\ SELF-STATE and the output funnel's handler read rows with no lock.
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
\ latched write failure (0 = healthy), its eight operations, its stack link.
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
   FIELD next n   \ the row below on the free stack: its offset + 1, 0: none
;STRUCTURE

CAST: N>ROW ( n -- ^row )
CAST: CHUNK>N ( ^u8 -- n )

1 constant LIVE
2 constant CLOSING

\ The growth unit, not a cap: the most rows, a power of two, that fit
\ CHUNK-BYTES, so a lookup shifts instead of dividing.
$4000 constant CHUNK-BYTES
CHUNK-BYTES ROW-BYTES / leading-zeros 63 swap - constant CHUNK-SHIFT
1 CHUNK-SHIFT lshift constant CHUNK-ROWS

\ A handle is its row in the low 32 bits and the row's generation above it.
32 constant GEN-SHIFT
$FFFFFFFF constant ROW-MASK

\ The slot of a row offset.
: SLOT-OF ( n -- n )
   CHUNK-SHIFT rshift 1+ leading-zeros 63 swap - ;

\ The offset of slot k's first row.
: SLOT-BASE ( n -- n )
   1 swap lshift 1- CHUNK-SHIFT lshift ;

: SLOT-ROWS ( n -- n )
   CHUNK-ROWS swap lshift ;

\ Enough slots that every row index a handle can hold has one.
ROW-MASK SLOT-OF 1+ constant SLOTS
\ Slot k holds chunk k as a number, 0 until FRESH-ROW links it.
SLOTS TYPED-BUFFER CHUNKS n SCRATCH-ONLY
\ This process's first row index, 0 until its first claim.
SCRATCH-VARIABLE FIRST-ROW
\ The free stack's head: its top row's offset plus 1 (0: empty) in the low
\ 32 bits, the count above them.
SCRATCH-VARIABLE FREE-HEAD

\ The first row index never claimed; saved, so a run's rows pass its build's.
variable UNUSED-ROW
TERMINAL-ROW 1+ UNUSED-ROW !

SCRATCH-VARIABLE TERMINAL-READY
TYPED-VARIABLE TERMINAL-CELLS row SCRATCH-ONLY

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

\ A row's offset from the first row; below 0 before it or before a claim.
: OFFSET ( n -- n ) {: idx:n :}
   FIRST-ROW atomic@ {: first:n :}
   first 0= if -1 exit then
   idx first - ;

\ The linked chunk holding a row and the row's place in it; chunk 0 when
\ none does.
: ROW-PLACE ( n -- n n )
   OFFSET {: o:n :}
   o 0 < if 0 0 exit then
   o SLOT-OF {: k:n :}
   k SLOTS >= if 0 0 exit then
   k CHUNKS atomic@  o k SLOT-BASE - ;

\ OPEN? passes only rows of linked chunks, so only a forged ACTIVE-CELL
\ reaches the throw.
: CHUNK-OF ( n -- n n )
   ROW-PLACE over 0= if E-OPERAND throw then ;

: CHUNK-ROW ( n n -- ^row ) {: c:n i:n :}
   c N>ROW i ROW-AT ;

: ROW-OF ( n -- ^row ) {: idx:n :}
   idx TERMINAL-ROW = if TERMINAL-CELLS exit then
   idx CHUNK-OF CHUNK-ROW ;

: STATUS@ ( n -- n )
   ROW-OF ROW-STATUS atomic@ ;

: HANDLE ( n n -- device ) {: idx:n gen:n :}
   gen GEN-SHIFT lshift idx or >DEVICE ;

: ROW-HANDLE ( n -- device ) {: idx:n :}
   idx idx ROW-OF ROW-GEN @ HANDLE ;

\ Whether a row is LIVE in a handle's generation.
: LIVE-IN? ( n ^row -- bool ) {: h:n r:^row :}
   r ROW-STATUS atomic@ LIVE <> if false exit then
   h ROW-MASK and r ROW-GEN @ HANDLE DEVICE>N h = ;

\ The terminal, or a row LIVE in the handle's generation: only the fill that
\ made the handle stores it, so a row LIVE for a later fill never matches.
: OPEN? ( device -- bool )
   DEVICE>N {: h:n :}
   h ROW-MASK and {: idx:n :}
   idx TERMINAL-ROW = if true exit then
   idx ROW-PLACE {: c:n i:n :}
   c 0= if false exit then
   h c i CHUNK-ROW LIVE-IN? ;

: ROW ( device -- n )
   {: dev:device :}
   dev OPEN? 0= if E-STATE throw then
   dev DEVICE>N ROW-MASK and ;

: SLOT-BYTES ( n -- NUM:alloc-byte-len )
   SLOT-ROWS ROW-BYTES * MEM:BYTES-ALLOC-LEN ;

\ Chunk k, linked now when its slot holds none. A fresh mapping is zero, so
\ its rows are not LIVE before the atomic-cas shows them; a loser unmaps
\ its own.
: CHUNK-AT ( n -- n ) {: k:n :}
   k CHUNKS atomic@ dup 0 <> if exit then
   drop
   k SLOT-BYTES MEM:ALLOC-BYTES {: bytes:^ len :}
   bytes CHUNK>N {: c:n :}
   0 c k CHUNKS atomic-cas {: won:n :}
   won 0<> if bytes len MEM:RELEASE-BYTES won exit then
   c ;

\ No chunk is linked before the first row is set, so every task reads one.
: SET-FIRST ( -- )
   FIRST-ROW atomic@ 0<> if exit then
   0 UNUSED-ROW atomic@ FIRST-ROW atomic-cas drop ;

\ The row at an offset from the first row, of a linked chunk.
: OFFSET-ROW ( n -- ^row )
   FIRST-ROW atomic@ + ROW-OF ;

\ The head after h with top as its top, its count one more.
: NEXT-HEAD ( n n -- n )
   {: h:n top:n :}
   h ROW-MASK invert and  ROW-MASK 1+ +  top or ;

\ One pop from head h: the top row's offset, -1 for an empty stack, and
\ false when another pop or push changed the head first.
: POP-FROM ( n -- n bool )
   {: h:n :}
   h ROW-MASK and {: top:n :}
   top 0= if -1 true exit then
   top 1- OFFSET-ROW ROW-NEXT @ {: below:n :}
   h  h below NEXT-HEAD  FREE-HEAD atomic-cas h =
   top 1- swap ;

\ The offset of the free stack's top row, taken off it; -1 when empty.
: FREE-POP ( -- n )
   begin FREE-HEAD atomic@ POP-FROM 0= while drop repeat ;

\ One push of the row at offset o onto head h; false when it lost.
: PUSH-ONTO ( n n -- bool )
   {: o:n h:n :}
   h ROW-MASK and  o OFFSET-ROW ROW-NEXT !
   h  h o 1+ NEXT-HEAD  FREE-HEAD atomic-cas h = ;

: FREE-PUSH ( n -- )
   {: o:n :}
   begin o FREE-HEAD atomic@ PUSH-ONTO until ;

\ Row idx, its chunk linked first, taken unless another claim took it.
: FRESH-AT ( n -- bool )
   {: idx:n :}
   idx ROW-MASK > if E-OPERAND throw then
   idx OFFSET SLOT-OF CHUNK-AT drop
   idx idx 1+ UNUSED-ROW atomic-cas idx = ;

\ The next row never claimed, taken only once its chunk is linked. A row
\ index past ROW-MASK is E-OPERAND: no handle names it.
: FRESH-ROW ( -- n )
   begin UNUSED-ROW atomic@ dup FRESH-AT 0= while drop repeat ;

\ A row off the free stack, else one never claimed.
: CLAIM-ROW ( -- n )
   SET-FIRST
   FREE-POP dup 0 < if drop FRESH-ROW else FIRST-ROW atomic@ + then ;

\ Win the right to close before touching anything. The loser of the race is
\ told the handle is gone, which is what it is: the winner is retiring it.
: CLAIM-CLOSE ( n -- ) {: idx:n :}
   LIVE CLOSING idx ROW-OF ROW-STATUS atomic-cas LIVE <> if E-STATE throw then ;

\ Whether a generation survives HANDLE's shift whole.
: GEN-FITS? ( n -- bool ) {: g:n :}
   g GEN-SHIFT lshift GEN-SHIFT rshift g = ;

\ RETIRE-ROW's last touch of the row: once pushed, a claim may take it, and
\ a store after the push could land on that claimant's fill.
: RELEASE-ROW ( n -- ) {: idx:n :}
   idx ROW-OF {: r:^row :}
   r ROW-GEN @ 1+ {: g:n :}
   g GEN-FITS? 0= if exit then
   g r ROW-GEN !
   idx OFFSET FREE-PUSH ;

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
: FAULT-CHECK ( ^row -- ) {: r:^row :}
   r ROW-FAULT @ 0 <> if E-IO throw then ;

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


\ The operations in order -- emit, key, key?, read, write, accept, flush, close --
\ then the device's own data. A close moves only the closing task's routing.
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

\ The funnel calls WRITE-CELL whenever OUT-CELL is not 0, so the handler is
\ stored before the row and cleared after it.
: OUT-TERMINAL ( -- )
   0 OUT-PTR !  0 WRITE-PTR ! ;

public

: OUTPUT@ ( -- device )
   INSTALL-TERMINAL
   OUT-PTR @ CURRENT ;

: INPUT@ ( -- device )
   INSTALL-TERMINAL
   IN-PTR @ CURRENT ;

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
   dev OPEN? 0= if OUT-TERMINAL exit then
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
: LIVE-ROW ( n -- n ^row ) {: idx:n :}
   idx ROW-OF {: r:^row :}
   r ROW-STATUS atomic@ LIVE <> if
      TERMINAL-ROW TERMINAL-CELLS exit then
   idx r ;

: OUT-ROW ( -- n ^row )
   INSTALL-TERMINAL
   OUT-PTR @ LIVE-ROW ;

: IN-ROW ( -- n ^row )
   INSTALL-TERMINAL
   IN-PTR @ LIVE-ROW ;

\ Everything the row was, undone, ending with the release.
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
   OUT-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   idx ACTIVE-PTR !  1 BUSY-PTR !
   c r ROW-EMIT @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: WRITE ( str -- ) {: bytes:str :}
   OUT-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   BUSY-PTR @ {: busy:n :}
   idx ACTIVE-PTR !  1 BUSY-PTR !
   bytes r ROW-WRITE @ execute
   busy BUSY-PTR !  prev ACTIVE-PTR ! ;

: FLUSH ( -- )
   OUT-ROW {: idx:n r:^row :}
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   [: r ROW-FLUSH @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   r FAULT-CHECK ;

: KEY ( -- n )
   IN-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   0 [: drop r ROW-KEY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: KEY? ( -- bool )
   IN-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   false [: drop r ROW-READY @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then ;

: READ ( ^u8 n -- n ) {: bytes:^ cap:n :}
   IN-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   bytes cap
   \ The buffer stays under the count read, so the catch preserves the shape.
   [: over swap r ROW-READ @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   code 0<> if code throw then
   nip ;

\ A later device in the row has another generation, so this handle is then
\ E-GENIO-STATE. The row is freed even when the close operation throws.
: CLOSE ( device -- )
   ROW {: idx:n :}
   idx TERMINAL-ROW = if exit then
   idx CLAIM-CLOSE
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   [: idx ROW-OF ROW-CLOSE @ execute ;] catch {: code:n :}
   prev ACTIVE-PTR !
   idx RETIRE-ROW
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
   IN-ROW {: idx:n r:^row :}
   r FAULT-CHECK
   ACTIVE-PTR @ {: prev:n :}
   idx ACTIVE-PTR !
   bytes cap
   [: over swap r ROW-ACCEPT @ execute ;] catch {: code:n :}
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
   IN-ROW drop TERMINAL-ROW = if LINE-EDITOR:READ-LINE exit then
   LINE-OPEN
   IO-LINE @ 0 VEC:RESIZE
   LINE-FILL 0= if NULL$ exit then
   IO-LINE @ VEC:BYTES ;

;package
