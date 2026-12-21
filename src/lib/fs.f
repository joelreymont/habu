\ fs.f - checked filesystem helpers. Each E-FS- throw of a public word of
\ package FS (this file, fs-mutate.f, fs-anchored.f, fs-identity.f) states what
\ happened as REASON:TEXT$: E-FS-OPEN what it could not open or make, with the
\ host's reason or the rule that rejected the open; a throw after a failed host
\ call the errno's text; any other the rule the input broke or what the host
\ answered, with FS:ERRNO 0. A throw caught to clean up first goes on with the
\ text it stated; a temp root's rejection also carries its REJECTION record.
\ STORAGE CLASS. TASK-LOCAL: the FS cause, STAT-BUF, the read probe and
\ ERRNO$'s text are the FS-ABI band of the per-task DATA region; the path
\ slots, PATHZ-BUF and each path answer's own slot among them, are the PATHS
\ block. A read's or write's descriptor and counts are its own locals, so an
\ FS call an allocator makes while a read grows its vector leaves that read
\ whole. Every data buffer an FS word takes is CALLER-OWNED.
\ Each walk maps a context of its own for one call and releases it on return
\ or throw. WALK-FILES-IF visits regular files depth-first, in the order the
\ directory stream returns (a caller that needs lexical order sorts). Its allow
\ quotation sees every path, the root and directories included, before the walk
\ stats it; false skips the path and all it holds. Below the root the walk skips
\ special files, links stat cannot follow and entries gone since the read; any
\ other entry stat rejects, and a root that is neither a file nor a directory,
\ is E-FS-STAT. The walk closes every descriptor it opened however it ends, and
\ a callback's path is valid only during the callback. Two walks in flight
\ cover disjoint trees: getdirentries64 on a directory removed meanwhile
\ answers -1 and the walk reports E-FS-DIR.

require src/lib/os-file.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/le.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/adt/nullable.f
require src/core/compile-reads.f

package FS

public
PATH-CAP 1 + constant PATHZ-CAP

private
EXPORT BOOT:data-base
4096 constant DIR-CAP
256 constant STAT-CAP
64 constant TEXT-CAP

public
0 constant O-RDONLY
1 constant O-WRONLY
2 constant O-RDWR
4 constant O-NONBLOCK
$8 constant O-APPEND
$200 constant O-CREAT
$400 constant O-TRUNC
420 constant MODE-0644

private
1 constant X-OK
1 constant READ-PROBE-CAP

public
FS-ABI:S-IFMT constant S-IFMT
FS-ABI:S-IFDIR constant S-IFDIR
FS-ABI:S-IFREG constant S-IFREG
$C000 constant S-IFSOCK

private
$1000 constant S-IFIFO
$2000 constant S-IFCHR
$6000 constant S-IFBLK
FS-ABI:S-IFLNK constant S-IFLNK

public
$2E constant DOT
$2F constant SLASH

\ Win32 also takes \ between path components.
: SEPARATOR? ( n -- bool ) PATH-SEP? ;

EXPORT OS-FILE:EPERM
EXPORT OS-FILE:ENOENT
EXPORT OS-FILE:ESRCH
EXPORT OS-FILE:ENXIO
EXPORT OS-FILE:EBADF
EXPORT OS-FILE:ENOMEM
EXPORT OS-FILE:EACCES
EXPORT OS-FILE:EEXIST
EXPORT OS-FILE:EXDEV
EXPORT OS-FILE:ENOTDIR
EXPORT OS-FILE:EISDIR
EXPORT OS-FILE:EINVAL
EXPORT OS-FILE:ENFILE
EXPORT OS-FILE:EMFILE
EXPORT OS-FILE:ENOSPC
EXPORT OS-FILE:ERANGE
EXPORT OS-FILE:ENAMETOOLONG
EXPORT OS-FILE:ELOOP
EXPORT OS-FILE:ENOTEMPTY
EXPORT OS-FILE:ESTALE
EXPORT OS-FILE:ENODATA

\ Read at once after an E-FS-* or E-FS-LIST-* throw from fs.f, fs-list.f,
\ fs-anchored.f, fs-identity.f or an fs-mutate.f word that says so, an E-FS-IO
\ from a printing word or a profiler report, an E-TASK-THREAD from task.f, an
\ E-GET or E-SET from os-limit.f, or the engine's open, read, write or ioctl
\ primitive answering -1: the host errno, or 0 for a throw no failed call
\ made.
: ERRNO ( -- n )
   data-base FS-ABI:ERRNO-OFF + @ ;

\ Whether throw code n is one an FS or FS-LIST word throws when a host call
\ fails, so ERRNO may hold its errno.
: FAILED? ( n -- bool )
   {: code:n :}
   code E-FS-OPEN =  code E-FS-STAT = or  code E-FS-DIR = or
   code E-FS-IO = or  code E-FS-SYNC = or
   code E-FS-LIST-OPEN = or  code E-FS-LIST-READ = or ;

\ Sets the errno ERRNO answers.
: CAUSE! ( n -- )
   data-base FS-ABI:ERRNO-OFF + ! ;

private
\ The most one pread asks: macOS answers EINVAL to a count above INT_MAX, so a
\ longer range is read over several calls.
$7FFFFFFF constant PREAD-MAX

: NUL-AT ( str -- n )
   {: buf:str :}
   buf STR:LEN 0 ?do buf STR:DATA i + c@ 0= if i unloop exit then loop
   buf STR:LEN ;

: TEXT-BUF ( -- ^u8 )
   data-base FS-ABI:TEXT-OFF + BYTE-VIEW ;

public
\ Errno n's whole host text without its NUL, valid until this task's next
\ ERRNO$ or FS throw that states an errno; ERRNO unchanged. On macOS a text
\ whose NUL passes TEXT-CAP is E-SPAN-CAPACITY.
: ERRNO$ ( n -- str )
   {: e:n :}
   e TEXT-BUF TEXT-CAP OS-FILE:ERRNO-TEXT {: text:str rc:n :}
   rc ERANGE = if E-SPAN-CAPACITY throw then
   text NUL-AT {: len:n :}
   \ An unknown errno answers EINVAL with a text the host cuts silently.
   rc EINVAL = if len 1+ TEXT-CAP >= if E-SPAN-CAPACITY throw then then
   text STR:DATA len >str ;

: CAUSE-CLEAR ( -- )
   0 data-base FS-ABI:ERRNO-OFF + ! ;

\ Throws code n2 with errno n1 as ERRNO, stating its text and number, as
\ `No space left on device (errno 28)`; an errno of 0 throws n2 plain.
: ERRNO-STOP ( n n -- ) {: cause:n code:n :}
   cause CAUSE!
   cause 0= if code throw then
   REASON:OPEN
   cause ERRNO$ REASON:APPEND
   s"  (errno " REASON:APPEND  cause FMT:INT$ REASON:APPEND
   s" )" REASON:APPEND
   code REASON:STOP ;

private
\ Opens the text "cannot VERB `PATH`" that CANNOT-END throws.
: CANNOT-BEGIN ( str str -- ) {: verb:str path:str :}
   REASON:OPEN
   s" cannot " REASON:APPEND  verb REASON:APPEND
   s"  " REASON:APPEND  path false REASON:QUOTE ;

\ Ends the text with ": why", none for a cause of 0, and throws the code, the
\ cause as FS:ERRNO.
: CANNOT-END ( n n -- ) {: cause:n code:n :}
   cause CAUSE!
   cause 0<> if s" : " REASON:APPEND  cause ERRNO$ REASON:APPEND then
   code REASON:STOP ;

\ Throws the code, the cause as FS:ERRNO: "cannot VERB `PATH`: why".
: CANNOT-STOP ( str str n n -- )
   {: verb:str path:str cause:n code:n :}
   verb path CANNOT-BEGIN  cause code CANNOT-END ;

\ Throws the code, the cause as FS:ERRNO: "cannot VERB `PATH` to `TO`: why".
: CANNOT-TO-STOP ( str str str n n -- )
   {: verb:str path:str to:str cause:n code:n :}
   verb path CANNOT-BEGIN
   s"  to " REASON:APPEND  to false REASON:QUOTE
   cause code CANNOT-END ;

: APPEND-INT ( n -- )  FMT:INT$ REASON:APPEND ;

\ Throws E-FS-IO, FS:ERRNO 0: "VERB answered K bytes, past the N asked".
: PAST ( str n n -- )
   {: verb:str k:n ask:n :}
   CAUSE-CLEAR  REASON:OPEN  verb REASON:APPEND
   s"  answered " REASON:APPEND  k APPEND-INT
   s"  bytes, past the " REASON:APPEND  ask APPEND-INT
   s"  asked" REASON:APPEND  E-FS-IO REASON:STOP ;

\ Throws E-FS-IO, FS:ERRNO 0, for a write of n bytes that moved none.
: TOOK-NONE ( n -- )
   {: ask:n :}
   CAUSE-CLEAR  REASON:OPEN  s" write took no byte of " REASON:APPEND
   ask APPEND-INT  E-FS-IO REASON:STOP ;

\ Throws code n2, FS:ERRNO 0, stating "WHAT N1 is negative" when n1 is.
: LEN-CHECK ( str n n -- )
   {: what:str k:n code:n :}
   k 0 >= if exit then
   CAUSE-CLEAR  REASON:OPEN  what REASON:APPEND  s"  " REASON:APPEND
   k APPEND-INT  s"  is negative" REASON:APPEND  code REASON:STOP ;

\ Throws code n3, FS:ERRNO 0, stating "WHAT is N1 bytes, past the N2-byte
\ cap" when n1 passes n2.
: CAP-CHECK ( str n n n -- )
   {: what:str k:n cap:n code:n :}
   k cap <= if exit then
   CAUSE-CLEAR  REASON:OPEN  what REASON:APPEND
   s"  is " REASON:APPEND  k APPEND-INT
   s"  bytes, past the " REASON:APPEND  cap APPEND-INT
   s" -byte cap" REASON:APPEND  code REASON:STOP ;

\ Throws E-FS-PATH, FS:ERRNO 0, stating "WHAT is empty" when n is 0 or
\ "WHAT's length N is negative" when n is.
: EMPTY-CHECK ( str n -- )
   {: what:str k:n :}
   k 0 > if exit then
   CAUSE-CLEAR  REASON:OPEN  what REASON:APPEND
   k 0= if
      s"  is empty" REASON:APPEND
   else
      s" 's length " REASON:APPEND  k APPEND-INT
      s"  is negative" REASON:APPEND
   then
   E-FS-PATH REASON:STOP ;

\ The answer slot of each public word that answers a path: its answer lasts
\ until this task's next call of that word, as no other word writes the slot.
\ A task takes a slot from the heap at its first call of the slot's word, and
\ its end gives the slot back (task.f REGION-RELEASE); main's go with the
\ process, as its other region storage does.
0 constant PATHZ-SLOT
1 constant TARGET-SLOT
2 constant SIBLING-SLOT
3 constant PRIVATE-SLOT
4 constant MKTEMP-DIR-IN-SLOT
5 constant MKTEMP-DIR-SLOT
6 constant MKTEMP-SLOT
7 constant TEMP-DIR-SLOT
8 constant CURRENT-DIR-SLOT
9 constant ANSWER-N

\ A region is a fresh zeroed mapping, so a new task's cells start at zero.
\ layout.f loads before this file and cannot see STAT-CAP, READ-PROBE-CAP,
\ TEXT-CAP or ANSWER-N, so BAND-AGREE checks them once at load.
: BAND-AGREE ( -- )
   STAT-CAP FS-ABI:STAT-BYTES <> if E-FS-BAND throw then
   READ-PROBE-CAP FS-ABI:PROBE-BYTES <> if E-FS-BAND throw then
   TEXT-CAP FS-ABI:TEXT-BYTES <> if E-FS-BAND throw then
   ANSWER-N FS-PATH-ABI:ANSWERS <> if E-FS-BAND throw then ;
BAND-AGREE

: STAT-BUF ( -- ^u8 )
   data-base FS-ABI:STAT-OFF + BYTE-VIEW ;

: READ-PROBE ( -- ^u8 )
   data-base FS-ABI:PROBE-OFF + BYTE-VIEW ;

\ The FS-PATH-ABI block under REJECTION's, at the end of a task-variable area.
: AREA>PATHS ( ^u8 -- ^u8 )
   REJECTION:BLOCK-BYTES - FS-PATH-ABI:BYTES - ;

\ The calling thread's FS-PATH-ABI block.
: PATHS ( -- ^u8 )
   data-base USER-BAND:AREA-CELL + 0 ptr-field @ AREA>PATHS ;

\ A region's area end, none once its pages are cleared; an answer's cell.
CAST: >AREA-END ( ^u8 -- ^nullable<u8> )
CAST: >SLOT-CELL ( ^u8 -- ^nullable<u8> )

: SLOT-CELL ( ^u8 n -- ^nullable<u8> ) {: paths:^ slot:n :}
   paths FS-PATH-ABI:ANSWER-OFF + slot cells + >SLOT-CELL ;

: PATHZ-BUF ( -- SPAN:span<u8> )
   PATHS FS-PATH-ABI:PATHZ-OFF + FS-PATH-ABI:PATHZ-BYTES SPAN:MAKE ;

\ FD-LINKZ's answer, too short to be worth a slot of its own on the heap.
: LINKZ-BUF ( -- ^u8 )
   PATHS FS-PATH-ABI:LINKZ-OFF + ;

: ANSWER ( n -- SPAN:span<u8> )
   PATHS swap SLOT-CELL {: cell:^ :}
   cell @ MATCH nullable
      none OF
         HEAP:ALLOCATOR PATHZ-CAP ALLOC:BYTES drop
         dup NULLABLE:SOME cell !
      ENDOF
      some OF ENDOF
   ;MATCH
   PATHZ-CAP SPAN:MAKE ;

: SLOT-FREE ( ^nullable<u8> -- ) {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF HEAP:ALLOCATOR swap ALLOC:FREE ENDOF
   ;MATCH
   NULLABLE:NONE cell ! ;

\ Gives back the answer slots the task of the DATA region at base took; a
\ region whose pages were cleared holds none.
: RELEASE-ANSWERS ( ^u8 -- )
   USER-BAND:AREA-CELL + >AREA-END @ MATCH nullable
      none OF ENDOF
      some OF AREA>PATHS {: paths:^ :}
         ANSWER-N 0 ?do paths i SLOT-CELL SLOT-FREE loop
      ENDOF
   ;MATCH ;

\ The path, PATH-CAP bytes at most, copied into answer slot n.
: >ANSWER ( str n -- str ) {: s:str slot:n :}
   slot ANSWER {: dst :}
   s dst SPAN:COPY
   dst s STR:LEN SPAN:TAKE SPAN:$ ;

\ THE HANDLE is WALK-HANDLE-CELLS cells and does not move for the whole call:
\   FRAMES  cell 0   the frames mapping, a ptr-field cell, the one raw storage
\                    that may hold an address
\   CAP     cell 1   the frames the mapping holds
\   DEPTH   cell 2   the depth being walked
\
\ THE FRAMES are one mapping of CAP records, one per depth, FRAME-BYTES each:
\   BASE    cell 0   getdirentries64 base cookie; on Windows, which keeps
\                    none, when REMOVE-TREE began listing (fs-mutate.f BASE-START)
\   FD      cell 1   the directory descriptor, -1 when closed
\   N       cell 2   bytes the last block read answered
\   OFF     cell 3   offset of the current record in that block
\   REC     cell 4   length of that record
\   PATH-U  cell 5   length of the path in this depth's slot
\   PATH             PATH-CAP bytes, rounded up to a cell: this depth's path
\   DIR              DIR-CAP bytes: this depth's dirent block
\ WALK-FRAMES0 is where the capacity starts, not a bound: ENSURE-DEPTH doubles
\ the mapping before a descent needs a frame past it, and a tree is as deep as
\ PATH-CAP lets its paths be (E-FS-CAPACITY at the join). Growth MOVES the
\ frames, so no helper holds an address into them across a descent. A frame and
\ its slots are narrowings of the whole frames span at constant offsets, and
\ ENSURE-DEPTH keeps every depth's frame inside it.
0 constant WALK-FRAMES-IDX
1 constant WALK-CAP-CELL
2 constant WALK-DEPTH-CELL
3 constant WALK-HANDLE-CELLS
WALK-HANDLE-CELLS cells constant WALK-HANDLE-BYTES
8 constant WALK-FRAMES0
0 constant FRAME-BASE-CELL
1 constant FRAME-FD-CELL
2 constant FRAME-N-CELL
3 constant FRAME-OFF-CELL
4 constant FRAME-REC-CELL
5 constant FRAME-PATH-U-CELL
6 cells constant FRAME-PATH-OFF
PATH-CAP 1 cells + 1 - 1 cells / cells constant FRAME-PATH-BYTES
FRAME-PATH-OFF FRAME-PATH-BYTES + constant FRAME-DIR-OFF
FRAME-DIR-OFF DIR-CAP + constant FRAME-BYTES

: WALK-FRAMES ( ^n -- ^^u8 )
   WALK-FRAMES-IDX ptr-field ;

: WALK-CAP ( ^n -- ^n )
   WALK-CAP-CELL cells + ;

: WALK-DEPTH@ ( ^n -- n )
   WALK-DEPTH-CELL cells + @ ;

: WALK-DEPTH! ( n ^n -- )
   WALK-DEPTH-CELL cells + ! ;

: WALK-SPAN ( ^n -- SPAN:span<u8> ) {: ctx:^ :}
   ctx WALK-FRAMES @ ctx WALK-CAP @ FRAME-BYTES * SPAN:MAKE ;

: FRAME ( ^n n -- SPAN:span<u8> ) {: ctx:^ d :}
   ctx WALK-SPAN d FRAME-BYTES * FRAME-BYTES SPAN:SUB ;

: FRAME-FIELD ( ^n n n -- ^n ) {: ctx:^ d k :}
   ctx d FRAME SPAN:$ STR:DATA CELL-VIEW k cells + ;

: CUR-FIELD ( ^n n -- ^n ) {: ctx:^ k :}
   ctx ctx WALK-DEPTH@ k FRAME-FIELD ;

: PATH-SLOT ( ^n n -- SPAN:span<u8> )
   FRAME FRAME-PATH-OFF PATH-CAP SPAN:SUB ;

: PATH-U ( ^n n -- ^n )
   FRAME-PATH-U-CELL FRAME-FIELD ;

: CUR-PATH$ ( ^n -- str ) {: ctx:^ :}
   ctx WALK-DEPTH@ {: d :}
   ctx d PATH-SLOT ctx d PATH-U @ SPAN:TAKE SPAN:$ ;

: CUR-DIR ( ^n -- SPAN:span<u8> ) {: ctx:^ :}
   ctx ctx WALK-DEPTH@ FRAME FRAME-DIR-OFF DIR-CAP SPAN:SUB ;

: BASE@ ( ^n -- ^n )
   FRAME-BASE-CELL CUR-FIELD ;

: FD-PTR ( ^n n -- ^n )
   FRAME-FD-CELL FRAME-FIELD ;

: FD@ ( ^n -- n ) {: ctx:^ :}
   ctx ctx WALK-DEPTH@ FD-PTR @ ;

: FD! ( n ^n -- ) {: fd ctx:^ :}
   fd ctx ctx WALK-DEPTH@ FD-PTR ! ;

: FD-CLEAR-AT ( ^n n -- ) {: ctx:^ d :}
   -1 ctx d FD-PTR ! ;

\ A fresh mapping is zeroed, and zero is a descriptor: every frame a mapping
\ adds is marked closed before the walk's depth can reach it.
: FDS-CLEAR ( ^n n n -- ) {: ctx:^ from to :}
   from begin dup to < while
      ctx over FD-CLEAR-AT
      1+
   repeat drop ;

: CLOSE-FD-AT ( ^n n -- ) {: ctx:^ d :}
   ctx d FD-PTR @ dup 0 >= if
      OS-FILE:CLOSE ctx d FD-CLEAR-AT
   else
      drop
   then ;

\ The one cleanup site: WALK-UNMAP runs it whether the walk ended or threw.
: CLOSE-WALK ( ^n -- ) {: ctx:^ :}
   ctx WALK-DEPTH@ begin dup 0 >= while
      ctx over CLOSE-FD-AT
      1-
   repeat drop ;

: N@ ( ^n -- n )
   FRAME-N-CELL CUR-FIELD @ ;

: N! ( n ^n -- )
   FRAME-N-CELL CUR-FIELD ! ;

: OFF@ ( ^n -- n )
   FRAME-OFF-CELL CUR-FIELD @ ;

: OFF! ( n ^n -- )
   FRAME-OFF-CELL CUR-FIELD ! ;

: REC@ ( ^n -- n )
   FRAME-REC-CELL CUR-FIELD @ ;

: REC! ( n ^n -- )
   FRAME-REC-CELL CUR-FIELD ! ;

\ Nothing else is allocated yet, so a failed mapping leaves nothing to release.
: WALK-MAP ( ^n -- ) {: ctx:^ :}
   WALK-FRAMES0 FRAME-BYTES * MEM-ALLOC-BYTES drop ctx WALK-FRAMES !
   WALK-FRAMES0 ctx WALK-CAP !
   0 ctx WALK-DEPTH!
   ctx 0 WALK-FRAMES0 FDS-CLEAR ;

: WALK-UNMAP ( ^n -- ) {: ctx:^ :}
   ctx CLOSE-WALK
   ctx WALK-SPAN MEM:FREE-SPAN ;

\ Make frame d exist before a descent writes it; a descent asks for one frame
\ past the deepest, so doubling always suffices. The handle names the new
\ mapping first and its new frames are closed before the depth reaches them; a
\ failed mapping leaves the walk on its old frames, where CLOSE-WALK still
\ finds every descriptor.
: ENSURE-DEPTH ( ^n n -- ) {: ctx:^ d :}
   ctx WALK-CAP @ {: cap :}
   d cap < if exit then
   cap 2 * {: grown :}
   grown FRAME-BYTES * MEM-ALLOC-BYTES SPAN:MAKE {: fresh :}
   ctx WALK-SPAN {: old :}
   old SPAN:$ fresh SPAN:COPY
   fresh SPAN:$ STR:DATA ctx WALK-FRAMES !
   grown ctx WALK-CAP !
   ctx cap grown FDS-CLEAR
   old MEM:FREE-SPAN ;

\ E-FS-PATH, FS:ERRNO 0, for a path of a negative length or past PATH-CAP.
: PATH-CHECK ( str -- )
   {: s:str :}
   s" the path's length" s STR:LEN E-FS-PATH LEN-CHECK
   s" the path" s STR:LEN PATH-CAP E-FS-PATH CAP-CHECK ;

public
\ FS owns the length gate: a caller's path longer than PATH-CAP, stored or
\ opened as given, is E-FS-PATH, the rejection every fs consumer tests for.
\ OS-FILE:CSTR owns the copy, the terminator and the 0-byte rejection
\ (E-FFI-NUL), bounded by the destination's reach.
: PATHZ-INTO ( str SPAN:span<u8> -- ^u8 )
   {: s:str dst :}
   CAUSE-CLEAR
   s PATH-CHECK
   s dst OS-FILE:CSTR ;

private
\ >PATHZ into FS's own buffer, for a word's host call.
: >CALL-PATHZ ( str -- ^u8 )
   PATHZ-BUF PATHZ-INTO ;

public
\ The path NUL-terminated, valid until this task's next >PATHZ.
: >PATHZ ( str -- ^u8 )
   PATHZ-SLOT ANSWER PATHZ-INTO ;

\ Whether >PATHZ can spell the path: 0 to PATH-CAP bytes, none of them 0.
: PATHZ? ( str -- bool ) {: s:str :}
   s STR:LEN 0 < if false exit then
   s STR:LEN PATH-CAP > if false exit then
   s 0 STR:INDEX-OF MATCH option
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH ;

private
\ >CALL-PATHZ of a path whose file a word reads, the read recorded.
: READ-PATHZ ( str -- ^u8 ) >CALL-PATHZ COMPILE-READS:FILE+ ;

\ >CALL-PATHZ of a path whose final symlink a word reads, not its target,
\ the read recorded.
: READ-LPATHZ ( str -- ^u8 ) >CALL-PATHZ COMPILE-READS:LFILE+ ;

\ Whether stat answers for the NUL-terminated path, into STAT-BUF; it records no
\ read.
: STAT-Z? ( ^u8 -- bool )
   STAT-BUF OS-FILE:STAT64 0 < if false exit then
   true ;

\ Every target's struct stat holds st_ino at 8 as 64 bits and st_dev from 0,
\ where the stat64 primitives leave them; Linux's st_dev keeps the kernel's 32-bit
\ encoding in the low half, which is all of it the primitives leave.
8 constant STAT-INO-OFF
0 constant STAT-DEV-OFF

public
: EXISTS? ( str -- bool )
   READ-PATHZ 0 OS-FILE:ACCESS 0= ;

: STAT-MODE@ ( -- n )
   STAT-BUF FS-ABI:STAT-MODE-OFF + LE:U16@ ;

: STAT-SIZE@ ( -- n )
   STAT-BUF FS-ABI:STAT-SIZE-OFF + LE:U64@ ;

: STAT-MTIME-SEC@ ( -- n )
   STAT-BUF FS-ABI:STAT-MTIME-SEC-OFF + LE:U64@ ;

: STAT-MTIME-NS@ ( -- n )
   STAT-BUF FS-ABI:STAT-MTIME-NS-OFF + LE:U64@ ;

: STAT-CTIME-SEC@ ( -- n )
   STAT-BUF FS-ABI:STAT-CTIME-SEC-OFF + LE:U64@ ;

: STAT-CTIME-NS@ ( -- n )
   STAT-BUF FS-ABI:STAT-CTIME-NS-OFF + LE:U64@ ;

: STAT-INO@ ( -- n )
   STAT-BUF STAT-INO-OFF + LE:U64@ ;

: STAT-DEV@ ( -- n )
   STAT-BUF STAT-DEV-OFF + LE:U32@ ;

: TRY-STAT ( str -- bool ) READ-PATHZ STAT-Z? ;

: TRY-LSTAT ( str -- bool )
   READ-LPATHZ STAT-BUF OS-FILE:LSTAT64 0 < if false exit then
   true ;

private
EXPORT OS-FILE:AT-NOFOLLOW
EXPORT OS-FILE:LIBC-MODE@

: TRY-STAT-MODE ( str -- option<n> )
   TRY-STAT if STAT-MODE@ OPTION:SOME else OPTION:NONE then ;

: TRY-LSTAT-MODE ( str -- option<n> )
   TRY-LSTAT if STAT-MODE@ OPTION:SOME else OPTION:NONE then ;

\ E-FS-STAT with the text "cannot read the status of `NAME`: " and why; the
\ name shows whole. why may be ERRNO$'s text, as for OPEN-STOP.
: STAT-STOP ( str str -- ) {: name:str why:str :}
   REASON:OPEN
   s" cannot read the status of " REASON:APPEND  name false REASON:QUOTE
   s" : " REASON:APPEND  why REASON:APPEND
   E-FS-STAT REASON:STOP ;

public
\ The kind of file mode n's S-IFMT bits name.
: KIND$ ( n -- str )
   S-IFMT and {: fmt :}
   fmt S-IFREG = if s" a regular file" exit then
   fmt S-IFDIR = if s" a directory" exit then
   fmt S-IFIFO = if s" a FIFO" exit then
   fmt S-IFCHR = if s" a character device" exit then
   fmt S-IFBLK = if s" a block device" exit then
   fmt S-IFSOCK = if s" a socket" exit then
   fmt S-IFLNK = if s" a symbolic link" exit then
   s" a file of another kind" ;

private
\ E-FS-STAT naming the path, the kinds of file wanted (want, such as
\ "a regular file") and the kind its mode n gives instead.
: IRREGULAR-STOP ( str str n -- ) {: name:str want:str mode:n :}
   REASON:OPEN
   s" expected " REASON:APPEND  want REASON:APPEND
   s"  at " REASON:APPEND  name false REASON:QUOTE
   s" , found " REASON:APPEND  mode KIND$ REASON:APPEND
   s" ; pass the path of " REASON:APPEND  want REASON:APPEND
   E-FS-STAT REASON:STOP ;

public
: STAT-MODE ( str -- n ) {: s:str :}
   s TRY-STAT-MODE MATCH option
     none OF s ERRNO ERRNO$ STAT-STOP ENDOF
     some OF ENDOF
   ;MATCH ;

: FILE-SIZE ( str -- n ) {: s:str :}
   s TRY-STAT 0= if s ERRNO ERRNO$ STAT-STOP then
   STAT-MODE@ S-IFMT and S-IFREG <> if
      CAUSE-CLEAR  s s" a regular file" STAT-MODE@ IRREGULAR-STOP
   then
   STAT-SIZE@ ;

\ The regular file at the path: size, modification time seconds and
\ nanoseconds, change time seconds and nanoseconds, then true; five zeros and
\ false when stat fails (the file is missing or a directory above it cannot be
\ searched) or it is not a regular file. A malformed path
\ throws, as FILE-META's does: E-FS-PATH, or E-FFI-NUL for a 0 byte.
: TRY-FILE-META ( str -- n n n n n bool )
   TRY-STAT 0= if 0 0 0 0 0 false exit then
   STAT-MODE@ S-IFMT and S-IFREG <> if 0 0 0 0 0 false exit then
   STAT-SIZE@ STAT-MTIME-SEC@ STAT-MTIME-NS@
   STAT-CTIME-SEC@ STAT-CTIME-NS@ true ;

: FILE-META ( str -- n n n n n ) {: s:str :}
   s TRY-STAT 0= if s ERRNO ERRNO$ STAT-STOP then
   STAT-MODE@ S-IFMT and S-IFREG <> if
      CAUSE-CLEAR  s s" a regular file" STAT-MODE@ IRREGULAR-STOP
   then
   STAT-SIZE@ STAT-MTIME-SEC@ STAT-MTIME-NS@
   STAT-CTIME-SEC@ STAT-CTIME-NS@ ;

: FILE? ( str -- bool )
   TRY-STAT-MODE MATCH option
     none OF false ENDOF
     some OF S-IFMT and S-IFREG = ENDOF
   ;MATCH ;

: DIR? ( str -- bool )
   TRY-STAT-MODE MATCH option
     none OF false ENDOF
     some OF S-IFMT and S-IFDIR = ENDOF
   ;MATCH ;

: FIFO? ( str -- bool )
   TRY-STAT-MODE MATCH option
     none OF false ENDOF
     some OF S-IFMT and S-IFIFO = ENDOF
   ;MATCH ;

: SYMLINK? ( str -- bool )
   TRY-LSTAT-MODE MATCH option
     none OF false ENDOF
     some OF S-IFMT and S-IFLNK = ENDOF
   ;MATCH ;

private
\ E-FS-CAPACITY, FS:ERRNO 0: the target of the link at the path fills the
\ n-byte buffer, so readlink may have cut it.
: LINK-FILLS ( str n -- )
   {: path:str cap:n :}
   CAUSE-CLEAR  REASON:OPEN
   s" the target of the symbolic link " REASON:APPEND
   path false REASON:QUOTE
   s"  fills the " REASON:APPEND  cap APPEND-INT
   s" -byte buffer and may be cut; pass a longer one" REASON:APPEND
   E-FS-CAPACITY REASON:STOP ;

public
\ The link's target into buf: its length. An empty buf, or a target filling it,
\ which readlink cuts silently, is E-FS-CAPACITY stating which; no link,
\ E-FS-IO with EINVAL, stating the path and the host's reason.
: READ-LINK ( str SPAN:span<u8> -- n ) {: s:str buf :}
   buf SPAN:LEN 1 < if
      CAUSE-CLEAR
      s" the buffer for the link's target is empty" E-FS-CAPACITY REASON:THROW
   then
   s READ-LPATHZ buf OS-FILE:READLINK {: got:n :}
   got 0 < if s" read the symbolic link" s ERRNO E-FS-IO CANNOT-STOP then
   got buf SPAN:LEN >= if s buf SPAN:LEN LINK-FILLS then
   got ;

\ An execute bit on POSIX; existence on Windows, which has none.
: EXECUTABLE? ( str -- bool )
   READ-PATHZ X-OK OS-FILE:ACCESS 0= ;

: BASENAME ( str -- str ) {: s:str :}
   s PATH-ROOT-END {: lo :}
   s STR:LEN begin
      dup lo > if dup 1 - s STR:DATA + c@ SEPARATOR? 0= else false then
   while 1- repeat {: i :}
   s STR:DATA i + s STR:LEN i - >str ;

\ A parent that already ends in a separator, or is a drive alone such as `C:`,
\ takes no separator; the measure and the write share this one answer.
: JOIN-SEPARATED? ( str -- bool ) {: ps:str :}
   ps STR:LEN 0 <= if false exit then
   ps STR:LEN 2 = ps PATH-ROOT-END 2 = and if true exit then
   ps STR:DATA ps STR:LEN 1 - + c@ SEPARATOR? ;

private
\ Win32 turns / into \ in every path but one that starts `\\?\`.
: JOIN-SEPARATOR ( str -- n ) {: ps:str :}
   HB-TARGET-WINDOWS? 0= if SLASH exit then
   ps STR:LEN 4 < if SLASH exit then
   ps STR:DATA 4 >str s" \\?\" STR:= if [char] \ exit then
   SLASH ;

public
: JOIN-LEN ( str n -- n ) {: ps:str nu :}
   ps JOIN-SEPARATED? if ps STR:LEN nu + exit then
   ps STR:LEN 1 + nu + ;

\ A join that does not fit dst is E-FS-CAPACITY, with nothing written. Each
\ length meets dst's on its own first, so a huge one cannot wrap the sum.
: JOIN-PATH-INTO ( str str SPAN:span<u8> -- n ) {: ps:str ns:str dst :}
   CAUSE-CLEAR
   s" the parent path's length" ps STR:LEN E-FS-PATH LEN-CHECK
   s" the name's length" ns STR:LEN E-FS-PATH LEN-CHECK
   dst SPAN:LEN {: cap :}
   s" the parent path" ps STR:LEN cap E-FS-CAPACITY CAP-CHECK
   s" the name" ns STR:LEN cap E-FS-CAPACITY CAP-CHECK
   s" the joined path" ps ns STR:LEN JOIN-LEN cap E-FS-CAPACITY CAP-CHECK
   ps dst SPAN:COPY
   ps JOIN-SEPARATED? if
      ns dst ps STR:LEN SPAN:SKIP SPAN:COPY
      ps STR:LEN ns STR:LEN + exit
   then
   ps JOIN-SEPARATOR >U8 dst ps STR:LEN SPAN:U8!
   ns dst ps STR:LEN 1 + SPAN:SKIP SPAN:COPY
   ps STR:LEN 1 + ns STR:LEN + ;

\ dst holds PATH-CAP bytes: the reach minted here is the caller's promise.
: JOIN-PATH ( str str ^u8 -- n )
   PATH-CAP SPAN:MAKE JOIN-PATH-INTO ;

private
: PATH= ( str str -- bool )
   STR:= ;

\ Closes file n and throws E-FS-IO stating the errno its failed read left.
: IO-FAIL ( n -- )
   {: file :}
   ERRNO  file OS-FILE:CLOSE  E-FS-IO ERRNO-STOP ;

\ Closes file n1 and throws when the read just made answered n2 bytes, past
\ the n3 it asked.
: READ-WITHIN ( n n n -- )
   {: file k ask :}
   k ask <= if exit then
   file OS-FILE:CLOSE  s" read" k ask PAST ;

\ A FUNCTION: syscall saves no cause of its own.
: ERRNO-FAIL ( n -- )
   OS-FILE:ERRNO swap ERRNO-STOP ;

\ E-FS-OPEN with the text "cannot open `NAME`", where, ": " and why; the name
\ shows whole. why may be ERRNO$'s text: nothing between OPEN and STOP writes it.
: OPEN-STOP ( str str str -- ) {: name:str where:str why:str :}
   REASON:OPEN
   s" cannot open " REASON:APPEND  name false REASON:QUOTE
   where REASON:APPEND  s" : " REASON:APPEND  why REASON:APPEND
   E-FS-OPEN REASON:STOP ;

public
\ After a failed open of the path by a primitive, which left its errno as
\ FS:ERRNO: E-FS-OPEN stating the path and the host's reason.
: OPEN-FAIL ( str -- )
   s" " ERRNO ERRNO$ OPEN-STOP ;

\ The same after a failed open of the path by a libc call (OS-FILE:ERRNO).
: OPEN-CALL-FAIL ( str -- )
   OS-FILE:ERRNO CAUSE!  OPEN-FAIL ;

private

\ The path names something that is not a regular file.
: NOT-FILE-FAIL ( str -- )
   CAUSE-CLEAR  s" " s" not a regular file" OPEN-STOP ;

\ After a failed FUNCTION: call on the name under a directory descriptor.
: OPEN-AT-FAIL ( str -- )
   OS-FILE:ERRNO CAUSE!  s"  in an open directory" ERRNO ERRNO$ OPEN-STOP ;

\ After a failed FUNCTION: call making an unnamed file in a directory.
: TEMP-AT-FAIL ( -- )
   OS-FILE:ERRNO CAUSE!  ERRNO ERRNO$ {: why:str :}
   REASON:OPEN
   s" cannot make a temporary file in an open directory: " REASON:APPEND
   why REASON:APPEND
   E-FS-OPEN REASON:STOP ;

\ After a failed FUNCTION: call making a temporary file, named or unnamed, in
\ the directory the path names.
: SIBLING-AT-FAIL ( str -- ) {: dir:str :}
   OS-FILE:ERRNO CAUSE!  ERRNO ERRNO$ {: why:str :}
   REASON:OPEN
   s" cannot make a temporary file in " REASON:APPEND
   dir false REASON:QUOTE
   s" : " REASON:APPEND  why REASON:APPEND
   E-FS-OPEN REASON:STOP ;

\ E-FS-OPEN with the text and no cause: a rejection no host call made.
: OPEN-RULE-FAIL ( str -- )
   CAUSE-CLEAR  E-FS-OPEN REASON:THROW ;

\ One read from file n2 into dst[len,cap), len n1; answers len grown by the
\ bytes it read and whether any came. A throw closes file.
: READ-ONCE ( n n ^u8 n -- n bool )
   {: len file dst:^ cap :}
   file dst len + cap len - SPAN:MAKE OS-FILE:READ {: got :}
   got 0 < if file IO-FAIL then
   file got cap len - READ-WITHIN
   len got +  got 0<> ;

\ Reads file n1 into dst until cap bytes or its end; answers the bytes read.
\ A throw closes file.
: READ-FILL ( n ^u8 n -- n ) {: file dst:^ cap :}
   0 begin dup cap < while
      file dst cap READ-ONCE 0= if exit then
   repeat ;

: READ-MORE? ( n -- bool ) {: file :}
   file READ-PROBE READ-PROBE-CAP SPAN:MAKE OS-FILE:READ {: got :}
   got 0 < if file IO-FAIL then
   got 0 > ;

\ E-FS-CAPACITY, FS:ERRNO 0: the file at the path holds more than n bytes.
: LONGER-STOP ( str n -- )
   {: path:str cap:n :}
   CAUSE-CLEAR  REASON:OPEN
   s" the file " REASON:APPEND  path false REASON:QUOTE
   s"  is longer than the " REASON:APPEND  cap APPEND-INT
   s" -byte buffer" REASON:APPEND  E-FS-CAPACITY REASON:STOP ;

public
: READ-ALL ( str ^u8 n -- n ) {: ps:str dst:^ cap :}
   s" the buffer's capacity" cap E-FS-CAPACITY LEN-CHECK
   ps READ-PATHZ OS-FILE:OPEN-RD {: file :}
   file 0 < if ps OPEN-FAIL then
   file dst cap READ-FILL {: got :}
   got cap = if
      file READ-MORE? if file OS-FILE:CLOSE  ps cap LONGER-STOP then
   then
   file OS-FILE:CLOSE
   got ;

private
\ Closes file n1, then throws E-FS-IO stating errno n2, its failed pread's,
\ as this task's FS:ERRNO.
: PREAD-FAIL ( n n -- )
   {: file cause :}
   file OS-FILE:CLOSE
   cause E-FS-IO ERRNO-STOP ;

\ Throws E-FS-IO, FS:ERRNO 0, for a file that ends at or before byte n1,
\ short of the n3 bytes asked from byte n2.
: ENDED-STOP ( n n n -- )
   {: at:n off:n len:n :}
   CAUSE-CLEAR  REASON:OPEN
   s" the file ends at or before byte " REASON:APPEND  at APPEND-INT
   s" , short of the " REASON:APPEND  len APPEND-INT
   s"  bytes asked from byte " REASON:APPEND  off APPEND-INT
   E-FS-IO REASON:STOP ;

\ One pread of at most PREAD-MAX bytes of the rest of dst[0,len) into dst+done,
\ from off+done; answers done grown by the bytes it read. A failed pread is
\ E-FS-IO with its errno; an end of file before len, or an answer past the
\ count asked, is E-FS-IO stating it, FS:ERRNO 0. Each throw closes file first.
: PREAD-STEP ( n n n ^u8 n -- n )
   {: done file off dst:^ len :}
   len done - PREAD-MAX min {: want :}
   file dst done + want off done + OS-FILE:PREAD {: got :}
   got 0 < if file OS-FILE:ERRNO PREAD-FAIL then
   got 0= if file OS-FILE:CLOSE  off done + off len ENDED-STOP then
   got want > if file OS-FILE:CLOSE  s" pread" got want PAST then
   done got + ;

: PREAD-FILL ( n n ^u8 n -- )
   {: file off dst:^ len :}
   0 begin dup len < while file off dst len PREAD-STEP repeat drop ;

public
\ Read exactly len bytes of the file at the path, from byte offset off, into
\ dst, which holds at least len. The open is READ-ALL's: a failed one is
\ E-FS-OPEN. pread reads on until len bytes are in dst; an end of file
\ before then is E-FS-IO stating the byte the file ends at or before, a
\ failed pread E-FS-IO with its errno. A negative off or len is E-FS-CAPACITY naming it; a len of 0
\ reads nothing once the open succeeds. The descriptor is closed on every
\ path. Its state is locals and the task's path buffer, so tasks may call it
\ at once.
: READ-AT ( str n ^u8 n -- )
   {: ps:str off dst:^ len :}
   s" the offset" off E-FS-CAPACITY LEN-CHECK
   s" the byte count" len E-FS-CAPACITY LEN-CHECK
   ps READ-PATHZ OS-FILE:OPEN-RD {: file :}
   file 0 < if ps OPEN-FAIL then
   file off dst len PREAD-FILL
   file OS-FILE:CLOSE ;

private
EXPORT OS-FILE:LIBC-SIZE@
EXPORT OS-FILE:LIBC-CTIME@
EXPORT OS-FILE:LIBC-NLINK@
EXPORT OS-FILE:LIBC-STORED?

\ fstat into STAT-BUF. A failure is E-FS-STAT with errno its cause, and the
\ descriptor stays open.
: FD-FSTAT ( fd -- ) {: file:fd :}
   file FD>N STAT-BUF OS-FILE:FSTAT
   0<> if OS-FILE:ERRNO E-FS-STAT ERRNO-STOP then ;

EXPORT OS-FILE:LIBC-MTIME@

\ Rewrites libc's struct stat in STAT-BUF into the layout the stat64 primitives
\ leave, which macOS's struct stat already is. Every field is read before one
\ is written: on Linux the size and the modification time trade places.
: LIBC>STAT ( -- ) STAT-BUF OS-FILE:LIBC>STAT ;

public
\ Open a regular file for reading once and size it from that descriptor, so a
\ writer renaming a new file over the path or a remover unlinking it cannot
\ change what READ-SIZED reads. A path that names nothing (ENOENT, or ENOTDIR
\ or ENAMETOOLONG from a component) is `fd 0 false` with no descriptor open;
\ any other open failure is E-FS-OPEN, and a descriptor that is not a regular
\ file is closed and E-FS-STAT. The open does not block: a FIFO at the path
\ opens at once and is E-FS-STAT, as any file not regular is. A true flag hands
\ the caller an open descriptor that READ-SIZED closes; a throw before
\ READ-SIZED leaves it open.
: OPEN-SIZED ( str -- fd n bool ) {: ps:str :}
   ps READ-PATHZ O-NONBLOCK 0 OS-FILE:OPEN {: file :}
   file 0 < if
      ERRNO {: e :}
      e ENOENT = e ENOTDIR = or e ENAMETOOLONG = or if -1 >FD 0 false exit then
      ps OPEN-FAIL
   then
   file STAT-BUF OS-FILE:FSTAT 0<> if
      OS-FILE:ERRNO {: cause :}
      file OS-FILE:CLOSE  cause CAUSE!  ps ERRNO ERRNO$ STAT-STOP
   then
   STAT-BUF LIBC-MODE@ {: mode :}
   mode S-IFMT and S-IFREG <> if
      file OS-FILE:CLOSE  CAUSE-CLEAR
      ps s" a regular file" mode IRREGULAR-STOP
   then
   file >FD STAT-BUF LIBC-SIZE@ true ;

private
\ Room in the vector for n2 more bytes, so an EXTEND of them cannot throw;
\ else file n1 closed and the rejection thrown on.
: ROOM-OR-CLOSE ( n ^VEC:vector<u8> n -- )
   {: file v:^ size :}
   [: v v VEC:COUNT size + VEC:RESERVE-N ;] catch
   dup 0<> if file OS-FILE:CLOSE throw then drop ;

\ Throws E-FS-IO, FS:ERRNO 0: "the file did not hold the N1 bytes expected:
\ HOW N2 read".
: SIZE-CHANGED ( n str n -- )
   {: size:n how:str got:n :}
   CAUSE-CLEAR  REASON:OPEN
   s" the file did not hold the " REASON:APPEND
   size APPEND-INT  s"  bytes expected: " REASON:APPEND
   how REASON:APPEND  got APPEND-INT  s"  read" REASON:APPEND
   E-FS-IO REASON:STOP ;

\ The span filled whole from file n and nothing left after it; a throw
\ closes file.
: FILL-EXACT ( n SPAN:span<u8> -- )
   SPAN:$ {: file dst:str :}
   dst STR:LEN {: size:n :}
   file dst STR:DATA size READ-FILL {: got:n :}
   got size <> if file OS-FILE:CLOSE  size s" " got SIZE-CHANGED then
   file READ-MORE? if
      file OS-FILE:CLOSE  size s" at least " size 1+ SIZE-CHANGED
   then ;

public
\ Append exactly the size OPEN-SIZED gave and close the descriptor on every
\ path; a throw keeps COUNT. Another size is E-FS-IO stating the size
\ expected and the bytes read.
: READ-SIZED ( fd ^VEC:vector<u8> n -- )
   {: file:fd v:^ size :}
   v VEC:COUNT {: old:n :}
   file FD>N v size ROOM-OR-CLOSE
   [: file FD>N  v size VEC:EXTEND-N FILL-EXACT ;] catch
   dup 0<> if v old VEC:RESIZE-N throw then drop
   file FD>N OS-FILE:CLOSE ;

private
\ Bytes of room each turn of READ-TURN reserves and fills.
4096 constant READ-STEP

\ Room for READ-STEP more bytes, filled from file n up to its end and cut to
\ what came; true when the turn filled whole, so more may follow.
: READ-TURN ( n ^VEC:vector<u8> -- bool )
   {: file v:^ :}
   file v READ-STEP ROOM-OR-CLOSE
   v VEC:COUNT {: at:n :}
   file  v READ-STEP VEC:EXTEND-N SPAN:$ STR:DATA
   READ-STEP READ-FILL {: got:n :}
   v at got + VEC:RESIZE-N
   got READ-STEP = ;

public
\ Append the file to its end, whatever its size, and close the descriptor on
\ every path; a throw keeps COUNT.
: READ-TO-END ( fd ^VEC:vector<u8> -- )
   {: file:fd v:^ :}
   v VEC:COUNT {: old:n :}
   [: begin file FD>N v READ-TURN 0= until ;] catch
   dup 0<> if v old VEC:RESIZE-N throw then drop
   file FD>N OS-FILE:CLOSE ;

\ The whole regular file at the path appended, true; false, the vector unchanged,
\ when the path names nothing. A file whose size reads 0 or that keeps no
\ blocks, as a /proc or /sys file or one all holes, is read to its end:
\ sysfs sizes each text attribute a page. Any other is READ-SIZED's, by its
\ size, so one that grows or shrinks while it is read is E-FS-IO. A throw
\ keeps COUNT and leaves no descriptor open.
: READ-FILE+ ( str ^VEC:vector<u8> -- bool )
   {: path:str v:^ :}
   path OPEN-SIZED {: file:fd size:n found:bool :}
   found 0= if false exit then
   \ STAT-BUF still holds OPEN-SIZED's fstat.
   size 0= STAT-BUF LIBC-STORED? 0= or if
      file v READ-TO-END
   else file v size READ-SIZED then
   true ;

\ READ-FILE+ for a file another process appends to, such as a log or a
\ journal: read to the end its reads find, whatever the size at the open, so
\ bytes appended meanwhile are taken and growth is never E-FS-IO. The bytes
\ may end inside a write still being made. A throw keeps COUNT and leaves no
\ descriptor open.
: READ-GROWING+ ( str ^VEC:vector<u8> -- bool )
   {: path:str v:^ :}
   path OPEN-SIZED nip {: file:fd found:bool :}
   found 0= if false exit then
   file v READ-TO-END true ;

\ The open descriptor's file: change time, seconds then nanoseconds, and size.
: FD-STAMP ( fd -- n n n )
   FD-FSTAT STAT-BUF LIBC-CTIME@  STAT-BUF LIBC-SIZE@ ;

\ The open descriptor's file's link count, 0 once every name of it is removed.
: FD-LINKS ( fd -- n )
   FD-FSTAT STAT-BUF LIBC-NLINK@ ;

\ fstat into the buffer the STAT- accessors read. A failure is E-FS-STAT with
\ errno its cause, and the descriptor stays open.
: FD-STAT ( fd -- )
   FD-FSTAT LIBC>STAT ;

private
\ Closes file n1 and throws when the write just made, which did not fail,
\ moved n2 bytes: none, or past the n3 it asked.
: WRITE-WITHIN ( n n n -- )
   {: file k ask :}
   k 0 > k ask <= and if exit then
   file OS-FILE:CLOSE
   k 0= if ask TOOK-NONE then
   s" write" k ask PAST ;

\ One write to file n2 of src from byte n1; answers n1 grown by the bytes it
\ wrote. A throw closes file.
: WRITE-ONCE ( n n str -- n )
   {: off file src:str :}
   src STR:DATA off +  src STR:LEN off -  >str {: rest:str :}
   file rest OS-FILE:WRITE {: k :}
   k 0 < if ERRNO file OS-FILE:CLOSE E-FS-IO ERRNO-STOP then
   file k rest STR:LEN WRITE-WITHIN
   off k + ;

: WRITE-BY-FLAGS ( str str n -- ) {: ps:str src:str flags :}
   s" the data's length" src STR:LEN E-FS-CAPACITY LEN-CHECK
   ps EXISTS? if ps FILE? 0= if ps NOT-FILE-FAIL then then
   ps >CALL-PATHZ flags MODE-0644 OS-FILE:OPEN {: file :}
   file 0 < if ps OPEN-FAIL then
   ps FILE? 0= if file OS-FILE:CLOSE ps NOT-FILE-FAIL then
   0 begin dup src STR:LEN < while file src WRITE-ONCE repeat drop
   file OS-FILE:CLOSE ;

public
: WRITE-ALL ( str str -- )
   O-WRONLY O-CREAT or O-TRUNC or WRITE-BY-FLAGS ;

: APPEND-FILE ( str str -- )
   O-WRONLY O-CREAT or O-APPEND or WRITE-BY-FLAGS ;

: OPEN-APPEND-FD ( str -- n ) {: ps:str :}
   ps EXISTS? if ps FILE? 0= if ps NOT-FILE-FAIL then then
   ps >CALL-PATHZ O-WRONLY O-CREAT or O-APPEND or MODE-0644 OS-FILE:OPEN
   {: fd :}
   fd 0 < if ps OPEN-FAIL then
   fd ;

private
: DOT-ENTRY? ( str -- bool ) {: s:str :}
   s STR:LEN 1 = if s STR:DATA c@ DOT = else false then ;

: DOTDOT-ENTRY? ( str -- bool ) {: s:str :}
   s STR:LEN 2 = if s STR:DATA c@ DOT = s STR:DATA 1 + c@ DOT = and else false then ;

public
: SKIP-SELF-ENTRY? ( str -- bool )
   dup DOT-ENTRY? if drop true exit then
   DOTDOT-ENTRY? ;

: OPEN-DIR-READ ( str -- n ) {: ps:str :}
   ps READ-PATHZ OS-FILE:OPEN-RD dup 0 < if drop ps OPEN-FAIL then ;

private
EXPORT OS-FILE:AT-CWD
EXPORT OS-FILE:AT-REMOVEDIR

public
EXPORT OS-FILE:OPEN-DIR-FLAGS

private

EXPORT OS-FILE:SEARCH-DIR-FLAGS

public
EXPORT OS-FILE:DIRENT-RECLEN
EXPORT OS-FILE:DIRENT-NAME-OFFSET
EXPORT OS-FILE:DIRENT-TYPE

private
\ E-FS-DIR, FS:ERRNO 0, for a record of n bytes with no NUL after its name.
: NO-NUL ( n -- )
   {: rec:n :}
   CAUSE-CLEAR  REASON:OPEN
   s" a directory record of " REASON:APPEND  rec APPEND-INT
   s"  bytes holds no NUL to end its name" REASON:APPEND
   E-FS-DIR REASON:STOP ;

\ A malformed record throws here without closing a descriptor: closing
\ belongs to whoever opened it.
: DIRENT-NAMELEN ( ^u8 -- n )
   {: ent:^ :}
   ent OS-FILE:DIRENT-NAMELEN {: len:n :}
   len 0 < if ent DIRENT-RECLEN NO-NUL then
   len ;

public
: DIRENT-NAME ( ^u8 -- str )
   dup DIRENT-NAME-OFFSET BYTE+ swap DIRENT-NAMELEN >str ;

private
: DIRENT-NAME-END ( ^u8 -- n ) {: ent:^ :}
   DIRENT-NAME-OFFSET ent DIRENT-NAMELEN + ;

\ Opens E-FS-DIR's text, FS:ERRNO 0, for the malformed record at byte n of
\ the block the host read.
: RECORD-OPEN ( n -- )
   CAUSE-CLEAR  REASON:OPEN
   s" the directory record at byte " REASON:APPEND  APPEND-INT ;

\ The record at byte n1 gives its length as n2, 0 or less.
: RECORD-EMPTY ( n n -- )
   {: off:n rec:n :}
   off RECORD-OPEN  s"  gives its length as " REASON:APPEND
   rec APPEND-INT  E-FS-DIR REASON:STOP ;

\ The record at byte n1, of n2 bytes, passes the n3 bytes the host read.
: RECORD-PAST ( n n n -- )
   {: off:n rec:n got:n :}
   off RECORD-OPEN  s"  of " REASON:APPEND  rec APPEND-INT
   s"  bytes passes the end of the " REASON:APPEND  got APPEND-INT
   s"  bytes the host read" REASON:APPEND  E-FS-DIR REASON:STOP ;

\ The record at byte n1, of n2 bytes, ends its name past them.
: NAME-PAST ( n n ^u8 -- )
   {: off:n rec:n ent:^ :}
   ent DIRENT-NAME-END {: end:n :}
   off RECORD-OPEN  s"  of " REASON:APPEND  rec APPEND-INT
   s"  bytes ends its name at its byte " REASON:APPEND  end APPEND-INT
   E-FS-DIR REASON:STOP ;

\ E-FS-DIR, FS:ERRNO 0, for a record the host answered malformed: a length
\ of 0 or less, a record past the block or a name past the record.
: CHECK-RECORD ( ^n ^u8 -- ) {: ctx:^ ent:^ :}
   ctx OFF@ ctx REC@ ctx N@ {: off:n rec:n got:n :}
   rec 0 <= if off rec RECORD-EMPTY then
   off rec + got > if off rec got RECORD-PAST then
   ent DIRENT-NAME-END rec > if off rec ent NAME-PAST then ;

: READ-DIR ( ^n -- bool ) {: ctx:^ :}
   ctx FD@ ctx CUR-DIR ctx BASE@ OS-FILE:GETDIRENTRIES64
   dup 0 < if drop ERRNO E-FS-DIR ERRNO-STOP then
   dup ctx N! 0 > ;

\ The root reaches the depth-0 slot before any >CALL-PATHZ judges it, so the
\ length gate's rejection is made here.
: WALK-ROOT! ( ^n str -- ) {: ctx:^ s:str :}
   CAUSE-CLEAR
   s PATH-CHECK
   s ctx 0 PATH-SLOT SPAN:COPY
   s STR:LEN ctx 0 PATH-U ! ;

: OPEN-WALK-DIR ( ^n str -- ) {: ctx:^ s:str :}
   s OPEN-DIR-READ ctx FD!
   0 ctx BASE@ ! ;

: CLOSE-CUR-DIR ( ^n -- ) {: ctx:^ :}
   ctx FD@ OS-FILE:CLOSE
   -1 ctx FD! ;

: DIR-BLOCK-BEGIN ( ^n -- )
   0 swap OFF! ;

: DIR-MORE? ( ^n -- bool ) {: ctx:^ :}
   ctx OFF@ ctx N@ < ;

\ The block offset is a running sum of kernel-supplied record lengths; DIR-MORE?
\ keeps it below the bytes the kernel wrote, at most DIR-CAP, and CHECK-RECORD
\ keeps each record inside them. The cursor is the answer, not a context cell: an address never
\ lands in raw storage.
: CUR-ENTRY ( ^n -- ^u8 ) {: ctx:^ :}
   ctx CUR-DIR ctx OFF@ SPAN:AT ;

: LOAD-ENTRY ( ^n -- ^u8 ) {: ctx:^ :}
   ctx CUR-ENTRY {: ent:^ :}
   ent DIRENT-RECLEN ctx REC!
   ctx ent CHECK-RECORD
   ent ;

: ADVANCE-ENTRY ( ^n -- ) {: ctx:^ :}
   ctx OFF@ ctx REC@ + ctx OFF! ;

\ The child frame exists before anything is read, because making it may move
\ the frames: the parent path and the entry name come from the frames as they
\ stand after ENSURE-DEPTH.
: DESCEND-PATH ( ^n -- ^n str ) {: ctx:^ :}
   ctx WALK-DEPTH@ 1 + {: d :}
   ctx d ENSURE-DEPTH
   ctx CUR-PATH$ {: pa:str :}
   ctx CUR-ENTRY DIRENT-NAME {: na:str :}
   pa na ctx d PATH-SLOT JOIN-PATH-INTO ctx d PATH-U !
   d ctx WALK-DEPTH!
   ctx ctx CUR-PATH$ ;

: ASCEND-PATH ( ^n -- ) {: ctx:^ :}
   ctx WALK-DEPTH@ 1 - ctx WALK-DEPTH! ;

\ The entry's S-IFREG or S-IFDIR, or 0 for one below the root the walk skips.
\ stat leaves errno in ERRNO's slot, not libc's; SYMLINK?'s lstat overwrites it.
: WALK-TYPE ( ^n str -- n ) {: ctx:^ s:str :}
   s TRY-STAT-MODE MATCH option
     none OF -1 ENDOF
     some OF S-IFMT and ENDOF
   ;MATCH ERRNO {: fmt e :}
   fmt S-IFREG = fmt S-IFDIR = or if fmt exit then
   ctx WALK-DEPTH@ 0<> if
      fmt 0 >= if 0 exit then
      e ENOENT = if 0 exit then
      s SYMLINK? if 0 exit then
   then
   fmt 0< if e CAUSE!  s e ERRNO$ STAT-STOP then
   CAUSE-CLEAR  s s" a regular file or a directory" fmt IRREGULAR-STOP ;

\ The callback is executed straight off the stack: it needs no cell, and its
\ throw needs no catch here because WALK-UNMAP closes this context's
\ descriptors for every way out of WALK-RUN. The path `a u` lies in the
\ frames, which a descent may move, so it is read only before the first one;
\ the loop carries nothing but the handle across its recursion.
: WALK-PATH ( ^n str [ str -- bool ] [ str -- ] -- )
   {: ctx:^ s:str allow q :}
   s allow execute 0= if exit then
   ctx s WALK-TYPE {: fmt :}
   fmt S-IFREG = if s q execute exit then
   fmt S-IFDIR <> if exit then
   ctx s OPEN-WALK-DIR
   begin ctx READ-DIR while
      ctx DIR-BLOCK-BEGIN
      begin ctx DIR-MORE? while
         ctx LOAD-ENTRY DIRENT-NAME SKIP-SELF-ENTRY? 0= if
            ctx DESCEND-PATH allow q recurse
            ctx ASCEND-PATH
         then
         ctx ADVANCE-ENTRY
      repeat
   repeat
   ctx CLOSE-CUR-DIR ;

\ A quotation-typed LOCAL cannot be caught - the checker rejects
\ `{: a u q :} a u q catch` - so the walk travels on the stack into this
\ preserving word and the literal quotation below catches THAT.
: WALK-RUN ( ^n str [ str -- bool ] [ str -- ] -- ^n str [ str -- bool ] [ str -- ] )
   {: ctx:^ s:str allow q :}
   ctx s WALK-ROOT!
   ctx ctx CUR-PATH$ allow q WALK-PATH
   ctx s allow q ;

\ The WITH-BYTES body: the handle is that scope's bytes, so WITH-BYTES frees it
\ however the walk ends, and the frames are mapped and released here, around
\ the one catch.
: WALK-SCOPE ( str [ str -- bool ] [ str -- ] ^u8 NUM:alloc-byte-len -- )
   drop CELL-VIEW {: s:str allow q ctx:^ :}
   ctx WALK-MAP
   ctx s allow q [: WALK-RUN ;] catch {: code:n :}
   drop drop drop drop
   ctx WALK-UNMAP
   code 0<> if code throw then ;

public
: WALK-FILES-IF ( str [ &str -- bool ] [ &str -- ] -- )
   WALK-HANDLE-BYTES MEM:BYTES-ALLOC-LEN [: WALK-SCOPE ;] MEM:WITH-BYTES ;

: WALK-FILES ( str [ &str -- ] -- ) {: s:str q :}
   s [: drop true ;] q WALK-FILES-IF ;

;package
