\ fs-mutate.f - checked filesystem mutation: directories, links, copies, atomic
\ and staged replacement, temp paths, and the process exit cleanup registry.
\ Public names avoid the primitives' (the dictionary is case-insensitive):
\ MAKE-DIR and REMOVE-DIR, not mkdir or rmdir.
\ STORAGE CLASS. TASK-LOCAL staged paths; PROCESS-WIDE registry.
\
\ An atomic write stages its file as `.tmp-<key>-<seed>-<attempt>` in its
\ destination D's directory, FS:STAGE-CACHED in its dir: key the SHA-256 of D's
\ last name as FS:ATOMIC-TARGET answers it (FS:RESERVE-SIBLING's and
\ FS:STAGE-CACHED's path and FS:PUBLISH-AT's name as given) in 64 lowercase
\ hex digits, then 19 seed and
\ 2 attempt digits, zero-padded: 92 bytes for every seed and name. A writer
\ killed mid-write leaves its sibling. An owner that keeps every other write
\ into a directory out may remove every `.tmp-` entry there; one that keeps
\ every other write of D out, those in D's directory that begin `.tmp-<key>-`,
\ where no FS:STAGE-CACHED stages; $dir D's directory, $name its last name:
\ rm -f -- "$dir"/.tmp-"$(printf %s "$name" | sha256sum | cut -d' ' -f1)"-*

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/le.f
require src/lib/os-file.f
require src/lib/fs-identity.f
require src/lib/fs-lock.f
require src/lib/fs-list.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/at-exit.f
require src/lib/reason.f
require src/lib/adt/nullable.f
HB-TARGET-WINDOWS? [if] require src/lib/os-file/not-empty.f [then]

package FS

private
$FFF constant MODE-PERM
73 constant MODE-EXEC

public
384 constant MODE-PRIVATE-FILE
448 constant MODE-PRIVATE-DIR

private
493 constant MODE-DIR
8192 constant COPY-CAP
64 constant ATOMIC-RETRIES
64 constant TMP-RETRIES
0 constant CLEANUP-FILE
1 constant CLEANUP-DIR
2 constant CLEANUP-TREE
3 constant CLEANUP-LEFT    \ a run's slot whose removal threw an exit status
$2D constant DASH

\ The cleanup registry is one MEM:ALLOC-CELLS table the process owns. Slot i is
\ CLEANUP-STRIDE cells at cell i * CLEANUP-STRIDE: the path's length, its kind,
\ then PATH-CAP path bytes. CLEANUP-N slots are in use, oldest first, of
\ CLEANUP-CAP mapped. A full table doubles (CLEANUP-FIRST slots the first time),
\ and the new table and its capacity are published before the old table is
\ released.
\ CLEANUP-LOCK serializes registration, forgetting, growth and the run, and
\ holds its owner: the address of that task's DATA region, unique per live task.
\
\ The process keeps its registrations and a built program starts with none:
\ CLEANUP-N and CLEANUP-CAP are scratch cells and CLEANUP-TABLE a PTR-VARIABLE,
\ each written as 0 in the product.
PATH-CAP CELL 1- + CELL / 2 + constant CLEANUP-STRIDE
8 constant CLEANUP-FIRST
PTR-VARIABLE CLEANUP-TABLE
SCRATCH-VARIABLE CLEANUP-CAP

SCRATCH-VARIABLE CLEANUP-N
variable CLEANUP-LOCK

\ The staged paths are task-local, in PATHS, FS's own and no public word's
\ answer; a new task's paths start empty.
: PATHZ2-BUF ( -- SPAN:span<u8> )
   PATHS FS-PATH-ABI:PATHZ2-OFF + FS-PATH-ABI:PATHZ2-BYTES SPAN:MAKE ;

: ATOMIC-PATH ( -- SPAN:span<u8> )
   PATHS FS-PATH-ABI:ATOMIC-OFF + FS-PATH-ABI:ATOMIC-BYTES SPAN:MAKE ;

: TMP-PATH-BUF ( -- SPAN:span<u8> )
   PATHS FS-PATH-ABI:TMP-OFF + FS-PATH-ABI:TMP-BYTES SPAN:MAKE ;

: >PATHZ2 ( str -- ^u8 )
   PATHZ2-BUF PATHZ-INTO ;

public
\ A path that does not fit dst is E-FS-CAPACITY, with nothing written. Its
\ reason names the first of the path, the suffix and the suffixed path that
\ passes dst's length.
: SUFFIX-PATH ( str str SPAN:span<u8> -- n ) {: path:str sfx:str dst :}
   CAUSE-CLEAR
   dst SPAN:LEN {: cap :}
   s" the path" path STR:LEN cap E-FS-CAPACITY CAP-CHECK
   s" the suffix" sfx STR:LEN cap E-FS-CAPACITY CAP-CHECK
   s" the suffixed path" path STR:LEN sfx STR:LEN + cap
   E-FS-CAPACITY CAP-CHECK
   path dst SPAN:COPY
   sfx dst path STR:LEN SPAN:SKIP SPAN:COPY
   path STR:LEN sfx STR:LEN + ;

private
: CLEANUP-AT ( n -- ^n ) {: idx :}
   CLEANUP-TABLE @ idx CLEANUP-STRIDE * cells + ;

: CLEANUP-KIND ( n -- ^n ) CLEANUP-AT CELL + ;

: CLEANUP-SLOT ( n -- SPAN:span<u8> )
   CLEANUP-AT 2 cells + BYTE-VIEW PATH-CAP SPAN:MAKE ;

: CLEANUP-PATH ( n -- str ) {: idx :}
   idx CLEANUP-SLOT idx CLEANUP-AT @ SPAN:TAKE SPAN:$ ;

\ Under the lock. A failed mapping leaves the table, its capacity and N as
\ found.
: CLEANUP-GROW ( -- )
   CLEANUP-CAP @ {: cap :}
   cap 2 * CLEANUP-FIRST max {: grown :}
   grown CLEANUP-STRIDE * MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS {: table:^ :}
   CLEANUP-TABLE @ {: old:^ :}
   cap 0 > if
      old BYTE-VIEW table BYTE-VIEW
      CLEANUP-N @ CLEANUP-STRIDE * cells BYTE-COPY
   then
   table CLEANUP-TABLE !
   grown CLEANUP-CAP !
   cap 0 > if
      old cap CLEANUP-STRIDE * MEM:CELLS-ALLOC-COUNT MEM:RELEASE-CELLS
   then ;

: CLEANUP-SELF ( -- n ) data-base BYTE-VIEW NULL-PTR BYTE-VIEW - ;

: CLEANUP-ACQUIRE ( -- )
   CLEANUP-SELF {: self :}
   begin 0 self CLEANUP-LOCK atomic-cas 0= until ;

: CLEANUP-RELEASE ( -- ) 0 CLEANUP-LOCK atomic! ;

public
\ A throw sets FS:ERRNO.
: REMOVE-FILE ( str -- ) {: s:str :}
   s >CALL-PATHZ OS-FILE:UNLINK 0 < if
      s" remove" s ERRNO E-FS-IO CANNOT-STOP
   then ;

\ A throw sets FS:ERRNO.
: RENAME-FILE ( str str -- ) {: src:str dst:str :}
   src >CALL-PATHZ dst >PATHZ2 OS-FILE:RENAME 0 < if
      s" rename" src dst ERRNO E-FS-IO CANNOT-TO-STOP
   then ;

private

\ One rename that never replaces dst, so a throw has not published; false, src
\ kept, if dst names an entry. File systems without it (NFS, 9p) throw E-FS-IO.
: RENAME-NOREPLACE ( n ^u8 ^u8 -- bool )
   {: dir src:^ dst:^ :}
   dir src dir dst OS-FILE:RENAME-AT-NOREPLACE
   0= if true exit then
   OS-FILE:ERRNO EEXIST = if false exit then
   E-FS-IO ERRNO-FAIL ;

public
\ On Windows a mode is only the read-only attribute, set when the owner-write
\ bit (0200) is clear; MKDIR-MODE ignores it, as Windows ignores a folder's.
\ Windows has no execute or search bit, so no mode stops a read or a walk.
\ A throw sets FS:ERRNO.
: CHMOD-MODE ( str n -- ) {: s:str mode :}
   s >CALL-PATHZ mode OS-FILE:CHMOD 0 < if
      s" change the mode of" s ERRNO E-FS-IO CANNOT-STOP
   then ;

private
: DIR-MODE? ( str n -- bool ) {: s:str mode:n :}
   s SYMLINK? if false exit then
   s DIR? if s mode CHMOD-MODE then
   true ;

public
\ Each directory of the tree at the path, the path included, takes mode n; a
\ symlink is not followed. A throw sets FS:ERRNO.
: CHMOD-DIRS ( str n -- ) {: s:str mode:n :}
   s [: mode DIR-MODE? ;] [: drop ;] WALK-FILES-IF ;

\ A throw sets FS:ERRNO.
: CHMOD-X ( str -- ) {: s:str :}
   s STAT-MODE MODE-PERM and MODE-EXEC or {: mode :}
   s mode CHMOD-MODE ;

\ A throw sets FS:ERRNO.
: MAKE-SYMLINK ( str str -- ) {: target:str link:str :}
   target >CALL-PATHZ link >PATHZ2 OS-FILE:SYMLINK 0 < if
      s" make the symbolic link" link target ERRNO E-FS-IO CANNOT-TO-STOP
   then ;

\ A hard link; an existing LINK is E-FS-IO, not replaced. A throw sets FS:ERRNO.
: MAKE-LINK ( str str -- )
   {: target:str link:str :}
   target >CALL-PATHZ link >PATHZ2 OS-FILE:LINK 0<> if
      s" make the hard link" link target OS-FILE:ERRNO E-FS-IO CANNOT-TO-STOP
   then ;

\ A throw sets FS:ERRNO.
: MKDIR-MODE ( str n -- ) {: s:str mode :}
   s >CALL-PATHZ mode OS-FILE:MKDIR 0 < if
      s" make the directory" s ERRNO E-FS-IO CANNOT-STOP
   then ;

\ A throw sets FS:ERRNO.
: MAKE-DIR ( str -- )
   MODE-DIR MKDIR-MODE ;

\ A throw sets FS:ERRNO.
: REMOVE-DIR ( str -- ) {: s:str :}
   s >CALL-PATHZ OS-FILE:RMDIR 0 < if
      s" remove the directory" s ERRNO E-FS-IO CANNOT-STOP
   then ;

\ WALK-UNMAP closes whatever descriptors the walk's frames still hold, however
\ the traversal ended, so the error paths below close none before they throw.

private
\ The entry's own mode, never a link target's, lands in STAT-BUF. A name
\ already gone (ENOENT) is false: a missing root, or an entry removed since its
\ directory was read. Any other failure is E-FS-STAT.
: LSTAT-AT? ( n str -- bool ) {: parent:n name:str :}
   parent name >CALL-PATHZ STAT-BUF AT-NOFOLLOW OS-FILE:STAT-AT
   0= if true exit then
   OS-FILE:ERRNO ENOENT = if false exit then
   OS-FILE:ERRNO CAUSE!  name ERRNO ERRNO$ STAT-STOP ;


: UNLINK-AT ( n str n -- ) {: parent:n name:str flags:n :}
   parent name >CALL-PATHZ flags OS-FILE:UNLINK-AT 0= if exit then
   s" remove" name OS-FILE:ERRNO E-FS-IO CANNOT-STOP ;

HB-TARGET-WINDOWS? [if]
\ Windows keeps no getdirentries64 cookie, so a folder's BASE holds when, in
\ epoch nanoseconds, REMOVE-TREE began listing it, for NOT-EMPTY-STOP.
: BASE-START ( -- n ) epoch-ns ;

\ The evidence is gathered into a buffer before REASON:OPEN, since nothing but
\ REASON's words may run while a text is written.
16384 constant EVIDENCE-CAP

\ Throws E-FS-IO for the folder name, z as given, whose removal under parent
\ just failed with ENOTEMPTY: CANNOT-STOP's text, then
\ OS-FILE-NOT-EMPTY:EVIDENCE gathered into buf.
: NOT-EMPTY-THROW ( n ^u8 n str ^u8 NUMBER:alloc-byte-len -- )
   drop {: parent:n z:^ listed:n name:str buf:^ :}
   parent z listed buf EVIDENCE-CAP OS-FILE-NOT-EMPTY:EVIDENCE {: k :}
   s" remove" name CANNOT-BEGIN
   ENOTEMPTY CAUSE!
   s" : " REASON:APPEND  ENOTEMPTY ERRNO$ REASON:APPEND
   buf k >str REASON:VISIBLE
   E-FS-IO REASON:STOP ;

\ NOT-EMPTY-THROW with the time REMOVE-TREE began listing the folder, whose
\ frame is one past the walk's depth, which has left it.
: NOT-EMPTY-STOP ( ^n n ^u8 str -- ) {: ctx:^ parent:n z:^ name:str :}
   ctx ctx WALK-DEPTH@ 1+ FRAME-BASE-CELL FRAME-FIELD @ {: listed :}
   parent z listed name EVIDENCE-CAP MEM:BYTES-ALLOC-LEN
   [: NOT-EMPTY-THROW ;] MEM:WITH-BYTES ;

\ An emptied folder's removal; ENOTEMPTY's reason also says what the folder
\ still holds.
: RMDIR-AT ( ^n n str -- ) {: ctx:^ parent:n name:str :}
   name >CALL-PATHZ {: z:^ :}
   parent z AT-REMOVEDIR OS-FILE:UNLINK-AT 0= if exit then
   OS-FILE:ERRNO ENOTEMPTY = if ctx parent z name NOT-EMPTY-STOP then
   s" remove" name OS-FILE:ERRNO E-FS-IO CANNOT-STOP ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ getdirentries64's first cookie.
: BASE-START ( -- n ) 0 ;

\ An emptied folder's removal.
: RMDIR-AT ( ^n n str -- ) {: ctx:^ parent:n name:str :}
   parent name AT-REMOVEDIR UNLINK-AT ;
[then]


\ The directory opens one depth down, O_NOFOLLOW, so a link swapped in since
\ the stat is rejected, never followed. The name is staged before that depth's
\ frame is made: a child's name lies in its parent's dirent block, which
\ growing the frames moves.
: OPEN-AT ( ^n n str -- ) {: ctx:^ parent:n name:str :}
   name >CALL-PATHZ {: z:^ :}
   ctx WALK-DEPTH@ 1 + {: d :}
   ctx d ENSURE-DEPTH
   d ctx WALK-DEPTH!
   parent z OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT
   dup 0 < if drop name OPEN-AT-FAIL then
   ctx FD!
   BASE-START ctx BASE@ ! ;

\ The name an emptied directory is unlinked by, once its traversal is back at
\ its parent's depth. That traversal may have grown the frames and so moved the
\ parent's dirent block: a child's name is read again from its parent's
\ current entry. The root's, at depth -1, is the caller's path and never moves.
: OWN-NAME ( ^n str -- str ) {: ctx:^ name:str :}
   ctx WALK-DEPTH@ 0 < if name exit then
   ctx CUR-ENTRY DIRENT-NAME ;

: REMOVE-AT ( ^n n str -- ) {: ctx:^ parent:n name:str :}
   parent name LSTAT-AT? 0= if exit then
   STAT-BUF LIBC-MODE@ S-IFMT and S-IFDIR <> if
      parent name 0 UNLINK-AT exit
   then
   ctx parent name OPEN-AT
   begin ctx READ-DIR while
      ctx DIR-BLOCK-BEGIN
      begin ctx DIR-MORE? while
         ctx LOAD-ENTRY DIRENT-NAME dup SKIP-SELF-ENTRY? if
            drop
         else
            ctx ctx FD@ rot RECURSE
         then
         ctx ADVANCE-ENTRY
      repeat
   repeat
   ctx CLOSE-CUR-DIR
   ctx ASCEND-PATH
   ctx parent ctx name OWN-NAME RMDIR-AT ;


\ n less the separators that end s's first n bytes, the root kept.
: SEP-END ( str n -- n ) {: s:str n:n :}
   s PATH-ROOT-END {: lo:n :}
   n begin
      dup lo > if dup 1- s STR:DATA + c@ SEPARATOR? else false then
   while 1- repeat ;

\ lstat of `link/` follows the link, so a root that is a symlink without its
\ trailing separators is stat'ed without them; any other root as spelled.
: ROOT-LEN ( str -- n ) {: path:str :}
   path path STR:LEN SEP-END {: s :}
   s path STR:LEN < if path STR:DATA s >str SYMLINK? if s exit then then
   path STR:LEN ;

\ Caught as a whole, so one site closes the descriptors and releases the frames
\ for every way out, a root rejected by ROOT-LEN's stat included.
: REMOVE-RUN ( ^n str -- ^n str ) {: ctx:^ s:str :}
   ctx AT-CWD s STR:DATA s ROOT-LEN >str REMOVE-AT
   ctx s ;

\ No flag guards the context: it is this call's alone, so the process exit hook
\ removes trees through CLEANUP-RUN whatever a task was doing.
: REMOVE-SCOPE ( str ^u8 NUMBER:alloc-byte-len -- )
   drop CELL-VIEW {: s:str ctx:^ :}
   ctx WALK-MAP
   \ The depth names the directory being emptied: none until the root opens.
   -1 ctx WALK-DEPTH!
   ctx s [: REMOVE-RUN ;] catch {: code:n :}
   drop drop
   ctx WALK-UNMAP
   code 0<> if code throw then ;

public
target
\ Removes the tree at a, unlinking a symlink root even with a trailing slash; a
\ missing root is a no-op. Descriptors bound its depth. A throw sets FS:ERRNO.
\ On Windows a folder's ENOTEMPTY reason goes on to give the failure's NTSTATUS
\ and time, when this began listing the folder, and the entries still listed,
\ as many as a bounded text holds and then how many more, each with its
\ attributes, creation and last-write times and the status of an
\ attributes-only open, marked late creator, delete pending or skipped, and
\ late writer (src/lib/os-file/not-empty.f). A target word: it lists
\ directories, whose records are one system's layout.
: REMOVE-TREE ( str -- ) {: s:str :}
   s" the path" s STR:LEN EMPTY-CHECK
   s WALK-HANDLE-BYTES MEM:BYTES-ALLOC-LEN [: REMOVE-SCOPE ;] MEM:WITH-BYTES ;

host

private
\ The end of the directory holding the name that ends at n: `a//b` 4 gives 1.
: UP-END ( str n -- n ) {: s:str n:n :}
   s STR:DATA n >str BASENAME STR:LEN {: name:n :}
   s n name - SEP-END ;

\ The end of the name after the separators at n: `a//b` 1 gives 4.
: NAME-END ( str n -- n ) {: s:str n:n :}
   n begin
      dup s STR:LEN < if dup s STR:DATA + c@ SEPARATOR? else false then
   while 1+ repeat
   begin
      dup s STR:LEN < if dup s STR:DATA + c@ SEPARATOR? 0= else false then
   while 1+ repeat ;

\ Makes the first n bytes of s, a path len long: 0 once they name a directory,
\ a link to one included, else the errno to throw. Only EEXIST can mean the
\ folder is there; a non-directory there is ENOTDIR below len, EEXIST at it.
: MKDIR-AT ( str n n -- n ) {: s:str n:n len:n :}
   s STR:DATA n >str {: p:str :}
   p >CALL-PATHZ MODE-DIR OS-FILE:MKDIR 0 >= if 0 exit then
   ERRNO EEXIST <> if ERRNO exit then
   p DIR? if 0 exit then
   n len < if ENOTDIR else EEXIST then ;

: MKDIR-FAIL ( str n n -- ) {: s:str n:n e:n :}
   e CAUSE!
   REASON:OPEN
   s" cannot make " REASON:APPEND  s STR:DATA n >str false REASON:QUOTE
   s" : " REASON:APPEND  e ERRNO$ REASON:APPEND
   E-FS-IO REASON:STOP ;

: MKDIR-ONE ( str n n -- ) {: s:str n:n len:n :}
   s n len MKDIR-AT {: e:n :}
   e 0<> if s n e MKDIR-FAIL then ;

\ Leaf first: a parent is tried on ENOENT, and on ENOTDIR so the walk down
\ names the non-directory in the way. The end of the deepest directory there.
: MKDIR-UP ( str n -- n ) {: s:str len:n :}
   s PATH-ROOT-END {: lo:n :}
   len begin {: n:n :}
      s n len MKDIR-AT {: e:n :}
      e 0= if n exit then
      s n UP-END {: up:n :}
      e ENOENT <> e ENOTDIR <> and up lo <= or if s n e MKDIR-FAIL then
      up
   again ;

public
\ A root that is a directory makes nothing: CreateDirectoryW rejects a root
\ with EACCES. A throw sets FS:ERRNO.
: MAKE-DIRS ( str -- ) {: s:str :}
   s" the path" s STR:LEN EMPTY-CHECK
   s s STR:LEN SEP-END {: len:n :}
   len s PATH-ROOT-END <= if s DIR? if exit then then
   s len MKDIR-UP begin dup len < while
      s swap NAME-END {: n:n :}
      s n len MKDIR-ONE n
   repeat drop ;

private
: PREPARE-DST ( fd fd -- ) {: source dest :}
   source dest SAME-OPEN-FILE? if
      s" cannot copy a file onto itself" OPEN-RULE-FAIL
   then
   dest FD>N 0 OS-FILE:FTRUNCATE 0<> if E-FS-IO ERRNO-FAIL then ;

\ A descriptor a helper must close on its error path is a parameter: -1 stands
\ for "not open yet", which CLOSE-COPY-FD skips.
: CLOSE-COPY-FD ( n -- ) {: fd :}
   fd 0 >= if fd OS-FILE:CLOSE then ;

: COPY-CLOSE ( n n -- ) {: in out :}
   in CLOSE-COPY-FD
   out CLOSE-COPY-FD ;

: COPY-OPEN-SRC ( str -- n ) {: src:str :}
   src READ-PATHZ OS-FILE:OPEN-RD {: in :}
   in 0 < if src OPEN-FAIL then
   in ;

\ Stack-preserving under `catch`: the two descriptors are the quotation's
\ declared window and no path of this body consumes them, so the caller may drop
\ them and read its own locals after the catch.
: COPY-PREPARE-DST ( n n -- n n )
   2dup >FD swap >FD swap PREPARE-DST ;

\ Runs before the source opens, so a rejected destination has nothing to close.
\ The answer lives in the PATHZ2 buffer, which opening the source leaves alone.
: COPY-DST-PATHZ ( str -- ^u8 ) {: dst:str :}
   dst EXISTS? if
      dst FILE? 0= if dst NOT-FILE-FAIL then
   then
   dst >PATHZ2 ;

\ The source's close leaves a cause of its own: the open's errno is read first
\ and stored again as FS:ERRNO.
: DST-OPEN-FAIL ( n str -- ) {: in dst:str :}
   ERRNO {: e:n :}
   in CLOSE-COPY-FD  e CAUSE!
   dst s" " e ERRNO$ OPEN-STOP ;

: COPY-OPEN-DST ( n ^u8 str -- n ) {: in dstz:^ dst:str :}
   dstz O-WRONLY O-CREAT or MODE-0644 OS-FILE:OPEN {: out :}
   out 0 < if in dst DST-OPEN-FAIL then
   \ Opening must not truncate until the descriptor identities differ.
   in out [: COPY-PREPARE-DST ;] catch {: code :}
   2drop
   code 0<> if
      in CLOSE-COPY-FD  out CLOSE-COPY-FD
      code throw
   then
   out ;

\ The write cursor is the deepest argument, so a loop can leave it on the stack
\ and hand the call its known values on top.
: COPY-WRITE-ONE ( n SPAN:span<u8> n n n -- n )
   {: off buf in out u :}
   out buf off SPAN:SKIP  u off - SPAN:TAKE SPAN:$ OS-FILE:WRITE {: wr :}
   u off - {: ask:n :}
   wr 0 < if ERRNO in out COPY-CLOSE E-FS-IO ERRNO-STOP then
   wr 0= if in out COPY-CLOSE ask TOOK-NONE then
   wr ask > if in out COPY-CLOSE s" write" wr ask PAST then
   off wr + ;

: COPY-WRITE-CHUNK ( n SPAN:span<u8> n n -- ) {: u buf in out :}
   0 begin dup u < while
      buf in out u COPY-WRITE-ONE
   repeat drop ;

: COPY-READ-ONE ( SPAN:span<u8> n n -- n ) {: buf in out :}
   in buf OS-FILE:READ {: rd :}
   rd 0 < if ERRNO in out COPY-CLOSE E-FS-IO ERRNO-STOP then
   rd COPY-CAP > if in out COPY-CLOSE s" read" rd COPY-CAP PAST then
   rd ;

: COPY-PUMP ( SPAN:span<u8> n n -- ) {: buf in out :}
   begin buf in out COPY-READ-ONE dup 0 > while
      buf in out COPY-WRITE-CHUNK
   repeat drop ;

\ The WITH-BYTES body: the scope's bytes are this copy's buffer, taken before
\ either file opens, so a failed mapping leaves nothing to close.
: COPY-SCOPE ( str str ^u8 NUMBER:alloc-byte-len -- )
   MEM:ALLOCATION>SPAN {: src:str dst:str buf :}
   dst COPY-DST-PATHZ {: dstz:^ :}
   src COPY-OPEN-SRC {: in :}
   in dstz dst COPY-OPEN-DST {: out :}
   buf in out COPY-PUMP
   in CLOSE-COPY-FD
   out CLOSE-COPY-FD ;

public
\ Copies src's bytes to dst, a regular file made or truncated, through a buffer
\ of the call's own that a throw releases, so tasks may copy at once.
: COPY-FILE-STREAM ( str str -- )
   COPY-CAP MEM:BYTES-ALLOC-LEN [: COPY-SCOPE ;] MEM:WITH-BYTES ;

private
: U-DIGITS ( n -- n ) {: n :}
   n 10 < if 1 exit then
   n 10 / RECURSE 1+ ;

\ Writes value, which has at most width digits, at off as exactly width
\ digits, zero-padded, and answers the offset past them.
: PADDED-U+ ( n SPAN:span<u8> n n -- n ) {: value:n dst off:n width:n :}
   width 0= if off exit then
   value 10 / dst off width 1- RECURSE {: next:n :}
   value 10 mod 48 + >U8 dst next SPAN:U8!
   next 1+ ;

\ A sibling's seed takes the digits of the largest nonnegative cell, its
\ attempt those of the last attempt.
-1 1 rshift U-DIGITS constant SEED-DIGITS
ATOMIC-RETRIES 1- U-DIGITS constant TRY-DIGITS

$40 constant KEY-DIGITS

\ NAME-KEY's bytes: the hash's context, its digest, then the key.
SHA256-CTX-BYTES $20 + KEY-DIGITS + constant KEY-ROOM

\ The SHA-256 of name as KEY-DIGITS lowercase hex digits, in buf's KEY-ROOM
\ bytes.
: NAME-KEY ( str ^u8 -- str ) {: name:str buf:^ :}
   buf SHA256-CTX-BYTES + {: dg:^ :}
   dg $20 + {: hex:^ :}
   buf name dg SHA256-IN
   dg hex SHA256>HEX
   hex KEY-DIGITS >str ;

\ The length of every sibling name, so whether a directory has room for its
\ sibling never depends on the seed it drew or the name it keys.
7 KEY-DIGITS + SEED-DIGITS + TRY-DIGITS + constant SIBLING-LEN-MAX

: SIBLING-Z ( -- ^u8 )
   ATOMIC-PATH SPAN:$ STR:DATA ;

: ATOMIC-BASE-OFF ( str -- n )
   {: path:str :}
   path PATH-ROOT-END {: lo :}
   path STR:LEN begin dup lo > while
      dup 1 - path STR:DATA + c@ SEPARATOR? if exit then
      1-
   repeat ;

\ pre, then `.tmp-<key>-<seed>-<attempt>`, in this task's ATOMIC-PATH; key lies
\ outside it. pre is `<dir>/`, a drive (`C:`), or empty for a descriptor's name.
: BUILD-SIBLING ( str str n n -- str ) {: pre:str key:str seed attempt :}
   CAUSE-CLEAR
   s" the sibling's path" pre STR:LEN SIBLING-LEN-MAX + PATH-CAP
   E-FS-CAPACITY CAP-CHECK
   ATOMIC-PATH {: dst :}
   pre dst SPAN:COPY
   s" .tmp-" dst pre STR:LEN SPAN:SKIP SPAN:COPY
   pre STR:LEN 5 + {: at:n :}
   key dst at SPAN:SKIP SPAN:COPY
   DASH dst at KEY-DIGITS + SPAN:U8!
   seed dst at KEY-DIGITS + 1+ SEED-DIGITS PADDED-U+ {: off:n :}
   DASH dst off SPAN:U8!
   attempt dst off 1+ TRY-DIGITS PADDED-U+ {: u:n :}
   dst u SPAN:TAKE SPAN:$ ;

EXPORT OS-FILE:EXCL-WRITE-FLAGS
EXPORT OS-FILE:EXCL-RDWR-FLAGS

public
: CLOSE-FD ( n -- n )
   OS-FILE:CLOSE-ERRNO ;

private
EXPORT OS-FILE:CREATE-NEW-FLAGS
EXPORT OS-FILE:RDWR-NOFOLLOW-FLAGS

public
\ A new file at the path, opened write-only and close-on-exec, with mode as
\ open(2) applies it, under the umask. Any entry already at the path, a link
\ included, dangling or not, is E-FS-OPEN with FS:ERRNO EEXIST; every other
\ failure is E-FS-OPEN with its errno in FS:ERRNO.
: CREATE-NEW ( str n -- fd ) {: path:str mode :}
   path >CALL-PATHZ CREATE-NEW-FLAGS mode OS-FILE:OPEN-ERRNO {: file:n :}
   file 0 < if path OPEN-CALL-FAIL then
   file >FD ;

\ The existing file at the path, opened for reading and writing, close-on-exec.
\ A link as the last component is rejected, never followed: E-FS-OPEN with
\ FS:ERRNO the host's answer, ELOOP on Linux. Every failure is E-FS-OPEN with
\ its errno in FS:ERRNO.
: OPEN-RDWR-NOFOLLOW ( str -- fd ) {: path:str :}
   path >CALL-PATHZ RDWR-NOFOLLOW-FLAGS 0 OS-FILE:OPEN-ERRNO {: file:n :}
   file 0 < if path OPEN-CALL-FAIL then
   file >FD ;

private
\ Create and open one candidate with the exclusive flags and mode: its
\ descriptor, -1 when the name is taken, E-FS-OPEN with the host's cause for
\ any other rejection.
: OPEN-CANDIDATE ( str n n -- n )
   {: path:str flags mode :}
   path >CALL-PATHZ flags mode OS-FILE:OPEN-ERRNO {: fd :}
   fd 0 >= if fd exit then
   OS-FILE:ERRNO EEXIST = if -1 exit then
   path OPEN-CALL-FAIL ;

: ATOMIC-WRITE-FD ( n str -- ) {: fd src:str :}
   0 begin dup src STR:LEN < while
      {: off:n :}
      fd src STR:DATA off + src STR:LEN off - >str OS-FILE:WRITE {: wr:n :}
      wr 0 < if ERRNO E-FS-IO ERRNO-STOP then
      src STR:LEN off - {: ask:n :}
      wr 0= if ask TOOK-NONE then
      wr ask > if s" write" wr ask PAST then
      off wr +
   repeat drop ;

\ The directory a prefix ending in its separator names, a root kept whole: on
\ Windows `C:` names the drive's current directory, not its root `C:/`.
: PREFIX-DIR ( str -- str ) {: pre:str :}
   pre PATH-ROOT-END pre STR:LEN = if pre exit then
   pre STR:DATA pre STR:LEN 1- >str ;

\ E-FS-CAPACITY, FS:ERRNO 0: "the real path of WHAT`PATH` does not fit the
\ N-byte buffer", N the PATHZ2 buffer's.
: REAL-FILLS ( str str -- )
   {: what:str path:str :}
   CAUSE-CLEAR  REASON:OPEN  s" the real path of " REASON:APPEND
   what REASON:APPEND  path false REASON:QUOTE
   s"  does not fit the " REASON:APPEND  PATHZ2-BUF SPAN:LEN APPEND-INT
   s" -byte buffer" REASON:APPEND  E-FS-CAPACITY REASON:STOP ;

\ The realpath of at, borrowed from this task's PATHZ2 buffer; a failure is
\ stated as one of path's directory.
: DIR-REAL ( str str -- str ) {: at:str path:str :}
   at >CALL-PATHZ PATHZ2-BUF OS-FILE:REALPATH {: u:n :}
   u -2 = if s" the directory of " path REAL-FILLS then
   u 0 < if
      OS-FILE:ERRNO CAUSE!  ERRNO ERRNO$ {: why:str :}
      REASON:OPEN
      s" cannot resolve the directory of " REASON:APPEND  path false REASON:QUOTE
      s" : " REASON:APPEND  why REASON:APPEND
      E-FS-STAT REASON:STOP
   then
   PATHZ2-BUF SPAN:$ STR:DATA u >str ;

\ The directory part of path, before its last component.
: DIR-PART ( str -- str ) {: path:str :}
   path STR:DATA path ATOMIC-BASE-OFF >str dup STR:LEN 0<> if PREFIX-DIR then ;

\ The realpath of the directory that holds the name path leads to, borrowed
\ from this task's PATHZ2 buffer: separators after the name are not part of it,
\ and a last `.` or `..` is resolved, as its directory's name stands elsewhere.
: PARENT-REAL ( str -- str ) {: given:str :}
   given STR:DATA given given STR:LEN SEP-END >str {: path:str :}
   path ATOMIC-BASE-OFF {: off:n :}
   path STR:DATA off + path STR:LEN off - >str SKIP-SELF-ENTRY? if
      path given DIR-REAL DIR-PART exit
   then
   path DIR-PART dup STR:LEN 0= if drop s" ." then given DIR-REAL ;

\ ATOMIC-TARGET's answer in this task's PATHZ2 buffer, which survives sibling
\ reservation and is used unchanged at rename.
: ATOMIC-REAL ( str -- str )
   {: path:str :}
   path >CALL-PATHZ {: input:^ :}
   input PATHZ2-BUF OS-FILE:REALPATH {: u:n :}
   u -2 = if s" " path REAL-FILLS then
   u 0 >= if PATHZ2-BUF SPAN:$ STR:DATA u >str exit then
   OS-FILE:ERRNO {: e:n :}
   input path STR:LEN >str SYMLINK? if
      e CAUSE!  e ERRNO$ {: why:str :}
      REASON:OPEN
      path false REASON:QUOTE
      s"  is a symbolic link whose target cannot be resolved: " REASON:APPEND
      why REASON:APPEND
      E-FS-STAT REASON:STOP
   then
   input path STR:LEN >str ATOMIC-BASE-OFF {: off:n :}
   path STR:LEN off - 0= if
      CAUSE-CLEAR
      REASON:OPEN
      path false REASON:QUOTE
      s"  names no file; pass a path that ends in a file name" REASON:APPEND
      E-FS-STAT REASON:STOP
   then
   input off + path STR:LEN off - >str ATOMIC-PATH SPAN:COPY
   \ The caller's path, not input: PARENT-REAL's >CALL-PATHZ writes over input.
   path PARENT-REAL
   ATOMIC-PATH SPAN:$ STR:DATA path STR:LEN off - >str
   PATHZ2-BUF PATH-CAP SPAN:TAKE JOIN-PATH-INTO {: targetu:n :}
   PATHZ2-BUF SPAN:$ STR:DATA targetu >str ;

public
\ Resolve the complete spelling when it exists, including its final symlink.
\ For a new basename, resolve its parent and append the basename unchanged.
\ The answer is absolute and lasts until this task's next ATOMIC-TARGET.
: ATOMIC-TARGET ( str -- str )
   ATOMIC-REAL TARGET-SLOT >ANSWER ;

private
: ATOMIC-OLD-MODE ( str -- n ) {: path:str :}
   path TRY-STAT if
      STAT-MODE@ dup S-IFMT and S-IFREG = if MODE-PERM and exit then
      drop
   then
   -1 ;

\ Two live processes never share a pid, and the clock tells a reused pid from a
\ sibling its last owner left behind.
: ATOMIC-SEED ( -- n )
   mono-ns getpid xor ;

\ A line `<CLASS> habu: <place>: <text>` on fd 2 is written in pieces, leaving
\ SB alone: a caller's path may be SB's text, and a report takes no memory.
: SAY ( str -- ) {: s:str :}
   2 s write drop ;

\ The code's declared name, else its signed number.
: SAY-CLASS ( n -- ) {: code :}
   code ERROR:NAME$ {: name:str :}
   name STR:LEN 0= if code FMT:INT$ else name then SAY
   s"  habu: " SAY ;

: SAY-TEXT ( str -- )
   s" : " SAY SAY ;

\ `, errno N` when e is a host errno, then the line's end.
: SAY-END ( n -- ) {: e :}
   e 0<> if s" , errno " SAY e FMT:INT$ SAY then
   S\" \n" SAY ;

\ Reporting is best effort after a primary failure: a closed stderr must not
\ replace the fill or rename error. The sibling is named as a directory prefix
\ and a name. The errno is the failed step's FS:ERRNO, which the caller clears
\ before the step; it is read before the first write, which replaces it.
: STAGED-REPORT ( str str n str str -- )
   {: op:str step:str code path:str name:str :}
   ERRNO {: e:n :}
   code SAY-CLASS
   path SAY  name SAY
   s" : " SAY  op SAY  s"  " SAY  step SAY
   s"  failed" SAY
   e SAY-END ;

\ Opened for search only: a directory the caller may write and search but not
\ list still opens.
: OPEN-DIR-SEARCH ( str -- n ) {: s:str :}
   AT-CWD s >CALL-PATHZ SEARCH-DIR-FLAGS 0 OS-FILE:OPEN-AT {: dir :}
   dir 0 < if s OPEN-CALL-FAIL then
   dir ;

\ Pin the target directory before any write: strict callers use this same
\ readable descriptor for the replacement and its required barrier.
: ATOMIC-OPEN-DIR ( str bool -- n ) {: dst:str strict?:bool :}
   dst STR:DATA dst ATOMIC-BASE-OFF >str PREFIX-DIR {: path:str :}
   strict? 0= if path OPEN-DIR-SEARCH exit then
   AT-CWD path >CALL-PATHZ OPEN-DIR-FLAGS 0 OS-FILE:OPEN-AT {: dir :}
   dir 0 < if path OPEN-CALL-FAIL then
   dir ;

\ An open rejected for want of a free descriptor: EMFILE or ENFILE.
: NO-DESCRIPTOR? ( -- bool )
   OS-FILE:ERRNO {: e:n :}
   e EMFILE = e ENFILE = or ;

\ After a failed create of a sibling, OS-FILE:ERRNO its cause: the code with
\ "cannot make a temporary file in `PATH`: why" or, for an empty path, a
\ descriptor's, "cannot make a temporary file for `NAME` in an open directory:
\ why".
: RESERVE-FAIL ( str str n -- ) {: path:str name:str code:n :}
   OS-FILE:ERRNO {: cause:n :}
   path STR:LEN 0<> if
      s" make a temporary file in" path cause code CANNOT-STOP
   then
   s" make a temporary file for" name CANNOT-BEGIN
   s"  in an open directory" REASON:APPEND
   cause code CANNOT-END ;

\ Create base's sibling in dir exclusively, its name staged for SIBLING-Z: its
\ length and descriptor; with spare?, 0 -1 if none is free. Its errors name
\ path, or base as RESERVE-FAIL says.
: ATOMIC-RESERVE ( n str str str n n bool -- n n )
   {: dir path:str base:str key:str seed mode spare?:bool :}
   0 begin dup ATOMIC-RETRIES < while
      dup {: attempt:n :}
      s" " key seed attempt BUILD-SIBLING {: name:str :}
      name STR:LEN ATOMIC-PATH OS-FILE:CSTR! drop
      dir name STR:DATA EXCL-WRITE-FLAGS mode OS-FILE:OPEN-AT {: fd:n :}
      fd 0 >= if drop name STR:LEN fd exit then
      spare? NO-DESCRIPTOR? and if drop 0 -1 exit then
      OS-FILE:ERRNO EEXIST <> if path base E-FS-OPEN RESERVE-FAIL then
      1+
   repeat drop
   path base E-FS-IO RESERVE-FAIL ;

: ATOMIC-SYNC ( n -- n ) dup OS-FILE:FULL-SYNC 0<> if E-FS-IO ERRNO-FAIL then ;

: ORDER-SYNC ( n -- n ) dup OS-FILE:ORDER-SYNC 0<> if E-FS-IO ERRNO-FAIL then ;

\ Stack-preserving under `catch`.
: ATOMIC-FILL ( n str n -- n str n ) {: fd src:str mode :}
   fd src ATOMIC-WRITE-FD
   mode 0 >= if
      fd mode OS-FILE:FCHMOD 0<> if E-FS-IO ERRNO-FAIL then
   then
   fd ATOMIC-SYNC drop
   fd src mode ;

\ Runs after the directory's names change, hence E-FS-SYNC.
: ATOMIC-SYNC-DIR ( n -- n )
   dup OS-FILE:DIR-SYNC 0<> if E-FS-SYNC ERRNO-FAIL then ;

: SYNC-FD ( str n [ n -- n ] -- ) {: path:str fd sync :}
   fd 0 < if path OPEN-FAIL then
   fd sync catch {: code:n :}
   drop
   fd CLOSE-FD drop
   code 0<> if code throw then ;

: SYNC-PATH ( str [ n -- n ] -- ) {: path:str sync :}
   path path >CALL-PATHZ OS-FILE:OPEN-RD sync SYNC-FD ;

: SYNC-ENTRY ( str -- )
   [: dup OS-FILE:FSYNC 0<> if E-FS-IO ERRNO-FAIL then ;] SYNC-PATH ;

: SYNC-WALKED? ( str -- bool ) {: s:str :}
   s DIR? if s SYNC-ENTRY then
   true ;

\ The F_FULLFSYNC last flushes the drive's cache once for every fsync before.
: SYNC-EACH ( str -- ) {: s:str :}
   s [: SYNC-WALKED? ;] [: SYNC-ENTRY ;] WALK-FILES-IF
   s PARENT-REAL SYNC-ENTRY
   s [: ATOMIC-SYNC ;] SYNC-PATH ;

: SYNC-FS ( str -- )
   [: dup OS-FILE:SYNCFS 0<> if E-FS-IO ERRNO-FAIL then ;] SYNC-PATH ;

public
\ On return directory path, every directory and regular file under it and its
\ name in its parent are on disk. A throw sets FS:ERRNO.
: SYNC-TREE ( str -- )
   OS-FILE:SYNCFS? if SYNC-FS else SYNC-EACH then ;

\ On return the names in directory path, and their absence, are on disk. A
\ throw sets FS:ERRNO; E-FS-SYNC is the sync's, any other the open's.
: SYNC-DIR ( str -- ) {: path:str :}
   path path OPEN-DIR-SEARCH [: ATOMIC-SYNC-DIR ;] SYNC-FD ;

private
\ Runs body with path's directory open, then closes it.
: IN-PARENT ( R str [ R n -- S ] -- S ) {: path:str body :}
   path PARENT-REAL OPEN-DIR-SEARCH {: dir:n :}
   [: dir body execute ;] [: dir CLOSE-FD drop ;] finally ;

\ The directory's sync: 0, or why it failed.
: SYNC-CAUSE ( n -- n ) OS-FILE:DIR-SYNC 0= if 0 else OS-FILE:ERRNO then ;
\ Syncs both directories, the second even if the first fails; E-FS-SYNC with
\ the first failure's cause.
: SYNC-BOTH ( n n -- ) {: a:n b:n :}
   a SYNC-CAUSE b SYNC-CAUSE {: x:n y:n :}
   x 0<> if x else y then dup 0= if drop exit then
   E-FS-SYNC ERRNO-STOP ;

\ Linux answers EINVAL both for a file system with no exchange and for a path
\ under the other.
: EXCHANGE-FAIL ( str str -- ) {: a:str b:str :}
   OS-FILE:ERRNO {: cause:n :}
   s" exchange" a CANNOT-BEGIN
   s"  with " REASON:APPEND  b false REASON:QUOTE
   cause EINVAL = if
      s"  (their file system has no exchange, or one is under the other)" REASON:APPEND
   then
   cause E-FS-IO CANNOT-END ;
: EXCHANGE ( str str -- ) {: a:str b:str :}
   AT-CWD a >CALL-PATHZ AT-CWD b >PATHZ2 OS-FILE:RENAME-AT-EXCHANGE 0<> if
      a b EXCHANGE-FAIL
   then ;

public
\ Renames from over to and syncs to's directory, opened first: a throw before
\ the rename leaves both names; E-FS-SYNC is the sync's, after the rename.
: RENAME-SYNCED ( str str -- ) {: from:str to:str :}
   to [: from to RENAME-FILE ATOMIC-SYNC-DIR drop ;] IN-PARENT ;

\ Exchanges a and b, files or directories, in one step, so each name always
\ stands, and syncs the directory of each. A throw sets FS:ERRNO: E-FS-SYNC
\ is a sync's, after the exchange: do not call it again, which would exchange
\ them back, but FS:SYNC-DIR each directory. Any other leaves both as they
\ were, as E-FS-IO where the file system, or Windows, has no exchange.
: EXCHANGE-SYNCED ( str str -- ) {: a:str b:str :}
   a [: b [: a b EXCHANGE SYNC-BOTH ;] IN-PARENT ;] IN-PARENT ;

private

\ Closed exactly once, before publish: a failed close may already have freed
\ the descriptor, so retrying it could close an unrelated recycled fd.
: ATOMIC-CLOSE ( n -- n ) {: fd :}
   fd CLOSE-FD 0<> if E-FS-IO ERRNO-FAIL then
   fd ;

: ATOMIC-PUBLISH ( n ^u8 -- n ^u8 ) {: dir name:^ :}
   dir SIBLING-Z dir name OS-FILE:RENAME-AT 0<> if E-FS-IO ERRNO-FAIL then
   dir name ;

: ATOMIC-UNLINK ( n -- n ) {: dir :}
   dir SIBLING-Z 0 OS-FILE:UNLINK-AT 0<> if E-FS-IO ERRNO-FAIL then
   dir ;

\ Unlinks sib, a NUL-terminated name in dir, or finds it gone; a failure is
\ reported under the prefix pre and never thrown, so the error that called the
\ cleanup stands with the text it stated.
: ATOMIC-DISCARD ( n str str -- ) {: dir pre:str sib:str :}
   CAUSE-CLEAR
   dir sib STR:DATA 0 OS-FILE:UNLINK-AT 0= if exit then
   OS-FILE:ERRNO ENOENT = if exit then
   OS-FILE:ERRNO CAUSE!
   s" atomic replacement" s" cleanup" E-FS-IO pre sib STAGED-REPORT ;

\ Unlinks the sibling; answers the cause found before its cleanup.
: ATOMIC-ABANDON ( n str n -- n ) {: dir pre:str nameu :}
   ERRNO {: cause :}
   dir pre SIBLING-Z nameu >str ATOMIC-DISCARD
   cause ;

\ Throws the code, the cause as FS:ERRNO: "cannot VERB `PATH`: why", why the
\ cause's text, or for a cause of 0 the text str3 its caught throw stated.
: RESTATE-STOP ( str str str n n -- )
   {: verb:str path:str stated:str cause:n code:n :}
   verb path CANNOT-BEGIN
   cause 0=  stated STR:LEN 0<>  and if
      s" : " REASON:APPEND  stated REASON:APPEND
   then
   cause code CANNOT-END ;

\ The text REASON:KEEP copied, empty for none.
: KEPT$ ( nullable<VEC:vector<u8>> -- str )
   MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;

\ Deletes REASON:KEEP's copy, if it made one.
: KEPT-DELETE ( nullable<VEC:vector<u8>> -- )
   MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH ;

\ Runs the cleanup, then throws n2 again with the text its caught throw stated
\ and n1 as FS:ERRNO; a throw out of the cleanup goes on in place of n2.
: CLEAN-THROW ( n n [ -- ] -- ) {: cause:n code:n clean :}
   code REASON:KEEP {: kept :}
   clean catch {: rc:n :}
   rc 0<> if  kept KEPT-DELETE  rc throw  then
   cause CAUSE!  kept code REASON:THROW-KEPT ;

\ Runs after the rename, hence E-FS-SYNC: a throw leaves the new file in place.
: ATOMIC-SYNC-RENAME ( n str bool -- ) {: dir dst:str strict?:bool :}
   strict? if dir OS-FILE:FULL-SYNC else dir OS-FILE:DIR-SYNC then
   0= if exit then
   s" sync the rename onto" dst OS-FILE:ERRNO E-FS-SYNC CANNOT-STOP ;

\ The WITH-BYTES body: name's sibling in dir, which pre names for its errors;
\ for an empty pre, a descriptor's, they name name in an open directory.
: WRITE-RESERVE ( n str str n n ^u8 NUMBER:alloc-byte-len -- n n )
   drop {: dir pre:str name:str seed mode buf:^ :}
   pre STR:LEN 0= if pre else pre PREFIX-DIR then {: where:str :}
   dir where name name buf NAME-KEY seed mode false ATOMIC-RESERVE ;

\ Stack-preserving under `catch`; a throw after the publish leaves the new file.
\ Answers whether it published; a claim on a taken name unlinks the sibling.
: ATOMIC-IN-DIR ( n str str n n bool bool -- n str str n n bool )
   {: dir dst:str src:str mode seed claim?:bool strict?:bool :}
   dst STR:DATA dst ATOMIC-BASE-OFF >str {: pre:str :}
   mode 0 >= if MODE-PRIVATE-FILE else MODE-0644 then {: create-mode :}
   dir pre dst BASENAME seed create-mode
   KEY-ROOM MEM:BYTES-ALLOC-LEN [: WRITE-RESERVE ;] MEM:WITH-BYTES
   {: nameu fd :}
   fd src mode [: ATOMIC-FILL ;] catch {: write-code:n :}
   write-code REASON:TEXT$ {: why:str :}
   2drop drop
   write-code 0<> if
      fd CLOSE-FD drop
      s" write the temporary file for" dst why dir pre nameu ATOMIC-ABANDON
      write-code RESTATE-STOP
   then
   fd [: ATOMIC-CLOSE ;] catch {: close-code:n :}
   drop
   close-code 0<> if
      s" close the temporary file for" dst dir pre nameu ATOMIC-ABANDON
      close-code CANNOT-STOP
   then
   dir pre STR:DATA pre STR:LEN + claim?
   [: if 2dup SIBLING-Z swap RENAME-NOREPLACE else ATOMIC-PUBLISH true then ;]
   catch {: publish-code:n :}
   publish-code 0<> if
      s" rename the temporary file onto" dst dir pre nameu ATOMIC-ABANDON
      publish-code CANNOT-STOP
   then
   {: published:bool :}
   2drop
   published if dir dst strict? ATOMIC-SYNC-RENAME else dir ATOMIC-UNLINK drop then
   dir dst src mode seed published ;

\ PATH-CAP bounds only dst: the sibling is named in dst's directory. Private is
\ 0600, else the old regular mode or umasked 0644; false if claimed and taken.
: ATOMIC-WRITE-SEED ( str str n bool bool bool -- bool )
   {: path:str src:str seed private?:bool claim?:bool strict?:bool :}
   path ATOMIC-REAL {: dst:str :}
   dst STR:LEN PATHZ2-BUF OS-FILE:CSTR! drop
   claim? if dst TRY-LSTAT if false exit then then
   private? if MODE-PRIVATE-FILE else dst ATOMIC-OLD-MODE then {: mode:n :}
   dst strict? ATOMIC-OPEN-DIR {: dir :}
   dir dst src mode seed claim? strict? [: ATOMIC-IN-DIR ;] catch {: code:n :}
   ERRNO {: cause :}
   dir CLOSE-FD drop
   code 0<> if cause CAUSE!  code throw then
   {: published:bool :}
   2drop 2drop drop
   published ;

: RESERVE-IN ( str str n -- str n ) {: pre:str key:str mode :}
   ATOMIC-SEED {: seed :}
   0 begin dup ATOMIC-RETRIES < while
      dup {: attempt:n :}
      pre key seed attempt BUILD-SIBLING
      dup EXCL-WRITE-FLAGS mode OPEN-CANDIDATE {: fd:n :}
      fd 0 >= if nip fd exit then
      drop 1+
   repeat drop
   E-FS-IO ERRNO-FAIL ;

\ A new `.tmp-*` file in dir, built in ATOMIC-PATH after dir's prefix there.
: RESERVE-DIR ( str str n -- str n ) {: dir:str key:str mode :}
   s" the directory path" dir STR:LEN EMPTY-CHECK
   dir s" " ATOMIC-PATH JOIN-PATH-INTO {: u:n :}
   ATOMIC-PATH u SPAN:TAKE SPAN:$ key mode RESERVE-IN ;

\ The WITH-BYTES body: path's sibling, keyed by its last name, made with mode,
\ its path copied into answer slot n2.
: SIBLING-RESERVE ( str n n ^u8 NUMBER:alloc-byte-len -- str n )
   drop {: path:str mode slot:n buf:^ :}
   path STR:DATA path ATOMIC-BASE-OFF >str
   path BASENAME buf NAME-KEY mode RESERVE-IN {: sib:str fd:n :}
   sib slot >ANSWER fd ;

\ RESERVE-SIBLING's file created with mode, before the umask, its path in
\ answer slot n2.
: RESERVE-MODE ( str n n -- str n ) {: path:str mode slot:n :}
   path mode slot KEY-ROOM MEM:BYTES-ALLOC-LEN [: SIBLING-RESERVE ;]
   MEM:WITH-BYTES ;

public
\ Opens a new `.tmp-*` sibling of path, the caller's to remove; its path lasts
\ until this task's next RESERVE-SIBLING. A throw sets FS:ERRNO.
: RESERVE-SIBLING ( str -- str n ) MODE-0644 SIBLING-SLOT RESERVE-MODE ;

\ RESERVE-SIBLING for a file only its owner may read: 0600 from its creation;
\ its path lasts until this task's next RESERVE-SIBLING-PRIVATE.
: RESERVE-SIBLING-PRIVATE ( str -- str n )
   MODE-PRIVATE-FILE PRIVATE-SLOT RESERVE-MODE ;

\ Replace path's file with src's bytes; a reader or crash sees old or whole new.
\ A throw sets FS:ERRNO; E-FS-SYNC, after the rename, leaves the new file.
: ATOMIC-WRITE-FILE ( str str -- )
   {: path:str src:str :}
   path src ATOMIC-SEED false false false ATOMIC-WRITE-SEED drop ;


\ ATOMIC-WRITE-FILE for a file only its owner may read: sibling and result are
\ 0600 whatever the destination held. A throw sets FS:ERRNO.
: ATOMIC-WRITE-PRIVATE ( str str -- )
   {: path:str src:str :}
   path src ATOMIC-SEED true false false ATOMIC-WRITE-SEED drop ;


\ ATOMIC-WRITE-PRIVATE to a free name, else false, the entry untouched. A final
\ symlink counts as its target, a dangling one E-FS-STAT. A throw sets FS:ERRNO.
: ATOMIC-CREATE-PRIVATE ( str str -- bool )
   {: path:str src:str :}
   path src ATOMIC-SEED true true false ATOMIC-WRITE-SEED ;

\ Mandatory parent barrier on the directory actually used for the rename.
: ATOMIC-WRITE-PRIVATE-SYNCED ( str str -- ) {: path:str src:str :}
   path src ATOMIC-SEED true false true ATOMIC-WRITE-SEED drop ;

: ATOMIC-CREATE-PRIVATE-SYNCED ( str str -- bool ) {: path:str src:str :}
   path src ATOMIC-SEED true true true ATOMIC-WRITE-SEED ;

private
\ Whether path's bytes from up to stop are a name: not empty, . or .., nor
\ on Windows holding :, where x:y names stream y of entry x.
: A-COMPONENT? ( ^u8 n n -- bool ) {: path:^ from:n stop:n :}
   stop from - {: u:n :}
   u 0= if false exit then
   path from + {: name:^ :}
   HB-TARGET-WINDOWS? if
      name u >str [char] : STR:COUNT-CHAR 0<> if false exit then
   then
   u 1 = if name c@ DOT <> exit then
   u 2 = if name c@ DOT = name 1 + c@ DOT = and 0= exit then
   true ;

\ E-FS-PATH, FS:ERRNO 0, unless name is one component: no separator or root,
\ and a name by A-COMPONENT?.
: ONE-NAME-CHECK ( str -- ) {: name:str :}
   name ATOMIC-BASE-OFF 0=
   name STR:DATA 0 name STR:LEN A-COMPONENT? and if exit then
   CAUSE-CLEAR  REASON:OPEN  s" the name " REASON:APPEND
   name false REASON:QUOTE  s"  is not one component" REASON:APPEND
   E-FS-PATH REASON:STOP ;

public
\ ATOMIC-WRITE-PRIVATE-SYNCED onto name, one component, in directory fd open to
\ read and kept open; a link at name is replaced. A throw sets FS:ERRNO.
: PUBLISH-AT ( fd str str -- ) {: dir:fd name:str src:str :}
   name ONE-NAME-CHECK
   name >PATHZ2 name STR:LEN >str {: dst:str :}
   dir FD>N dst src MODE-PRIVATE-FILE ATOMIC-SEED false true ATOMIC-IN-DIR
   drop 2drop 2drop drop ;

private
\ FS:ATOMIC-CREATE-FILES is a machine over groups of files, each as many as
\ free descriptors hold open: a sibling's descriptor stays open from its
\ write to its fsync, since a write error is reported to the descriptor open
\ when it happened. FILL asks the body once for each file, in order, and
\ creates, writes and hints each free name's sibling; no free descriptor
\ while the group holds a sibling runs SYNC (each sibling's data ordered
\ before its rename, then closed once) and PUBLISH (each sibling renamed to
\ its name, or unlinked if the name was taken since) for the group and
\ starts the next at that file. After the last file, SYNC and PUBLISH run
\ for the last group, then DIR-SYNC once if a group renamed a name into the
\ directory. A throw in FILL, SYNC or PUBLISH, no free descriptor for a
\ group's first sibling included, goes to ABANDON, which closes the group's
\ open descriptors, unlinks its unpublished siblings and rethrows. Linux
\ fsyncs each file; Darwin barriers each, and DIR-SYNC's F_FULLFSYNC flushes
\ the drive once for them all.

\ NAME_MAX, the longest name component, in bytes, on Linux and Darwin.
255 constant NAME-MAX

\ A slot: sibling descriptor (-1 none open), name length (0 none to publish or
\ unlink), byte count; then the sibling's and the target's names, NUL-ended.
SIBLING-LEN-MAX 1+ constant SIB-ROOM
3 cells SIB-ROOM + NAME-MAX 1+ + CELL 1- + CELL / cells constant SLOT-ROOM

\ The scope: `<dir>/` in PREFIX-ROOM, cells for PUBLISH's names and bytes and the
\ group's first file, KEY-ROOM for the key in use, then slots.
: PREFIX-ROOM ( n -- n ) CELL + CELL / cells ;

: GROUP-SLOT ( ^u8 n -- ^n ) SLOT-ROOM * + CELL-VIEW ;
: SLOT-SIB-LEN ( ^n -- ^n ) CELL + ;
: SLOT-BYTES ( ^n -- ^n ) 2 cells + ;
: SLOT-SIB ( ^n -- ^u8 ) BYTE-VIEW 3 cells + ;
: PUB-BYTES ( ^n -- ^n ) CELL + ;
: PUB-FIRST ( ^n -- ^n ) 2 cells + ;
: PUB-KEY ( ^n -- ^u8 ) BYTE-VIEW 3 cells + ;
: SLOT-NAME ( ^n -- ^u8 ) SLOT-SIB SIB-ROOM + ;

: SLOT-EMPTY ( ^n -- ) {: slot:^ :}
   -1 slot !
   0 slot SLOT-SIB-LEN ! ;

\ SYNC: the slot is marked closed before the close, which runs once.
: SLOT-SYNC ( ^n -- ) {: slot:^ :}
   slot @ {: fd :}
   fd 0 < if exit then
   fd ORDER-SYNC drop
   -1 slot !
   fd ATOMIC-CLOSE drop ;

: SLOT-PUBLISH ( n ^n ^n -- ) {: dir pub:^ slot:^ :}
   slot SLOT-SIB-LEN @ 0= if exit then
   dir slot SLOT-SIB slot SLOT-NAME RENAME-NOREPLACE if
      1 pub +!
      slot SLOT-BYTES @ pub PUB-BYTES +!
   else
      dir slot SLOT-SIB 0 OS-FILE:UNLINK-AT 0<> if E-FS-IO ERRNO-FAIL then
   then
   0 slot SLOT-SIB-LEN ! ;

: GROUP-FLUSH ( n ^n ^u8 n n -- ) {: dir pub:^ slots:^ first end :}
   end first ?do slots i GROUP-SLOT SLOT-SYNC loop
   end first ?do dir pub slots i GROUP-SLOT SLOT-PUBLISH loop ;

\ File idx's sibling: its name's length and descriptor; held?, the group holds a sibling.
: SLOT-RESERVE ( n str str ^n ^u8 n bool -- n n )
   {: dir path:str key:str pub:^ slots:^ idx held?:bool :}
   dir path s" " key ATOMIC-SEED MODE-0644 held? ATOMIC-RESERVE {: sibu fd :}
   fd 0 >= if sibu fd exit then
   dir pub slots pub PUB-FIRST @ idx GROUP-FLUSH
   idx pub PUB-FIRST !
   dir path s" " key ATOMIC-SEED MODE-0644 false ATOMIC-RESERVE ;

\ FILL for file idx: a taken name is skipped. Answers whether the group
\ holds a sibling, held? before.
: SLOT-FILL ( R n str ^n ^u8 n bool [ R n -- R str str ] -- R bool )
   {: dir path:str pub:^ slots:^ idx held?:bool body :}
   idx body execute {: name:str src:str :}
   s" the name" name STR:LEN EMPTY-CHECK
   s" the name" name STR:LEN NAME-MAX E-FS-CAPACITY CAP-CHECK
   dir name LSTAT-AT? if held? exit then
   name pub PUB-KEY NAME-KEY {: key:str :}
   dir path key pub slots idx held? SLOT-RESERVE {: sibu fd :}
   slots idx GROUP-SLOT {: slot:^ :}
   name STR:DATA slot SLOT-NAME name STR:LEN BYTE-COPY
   0 slot SLOT-NAME name STR:LEN + c!
   fd slot !
   SIBLING-Z slot SLOT-SIB sibu 1+ BYTE-COPY
   sibu slot SLOT-SIB-LEN !
   src STR:LEN slot SLOT-BYTES !
   fd src ATOMIC-WRITE-FD
   fd OS-FILE:WRITEBACK-HINT true ;

\ Stack-preserving under `catch`.
: CREATE-FILL ( R n str ^n ^u8 n [ R n -- R str str ] -- R n str ^n ^u8 n [ R n -- R str str ] )
   {: dir path:str pub:^ slots:^ count body :}
   false count 0 ?do
      {: held?:bool :}
      dir path pub slots i held? body SLOT-FILL
   loop drop
   dir pub slots pub PUB-FIRST @ count GROUP-FLUSH
   dir path pub slots count body ;

: SLOT-ABANDON ( n str ^n -- ) {: dir pre:str slot:^ :}
   slot @ {: fd :}
   fd 0 >= if fd CLOSE-FD drop then
   slot SLOT-SIB-LEN @ {: sibu :}
   sibu 0 > if dir pre slot SLOT-SIB sibu >str ATOMIC-DISCARD then ;

\ ABANDON over slots first to count, of which only the group's can hold a
\ sibling: answers the cause it found, after the cleanup.
: CREATE-ABANDON ( n str ^u8 n n -- n )
   {: dir pre:str slots:^ first count :}
   ERRNO {: cause :}
   count first ?do dir pre slots i GROUP-SLOT SLOT-ABANDON loop
   cause ;

: CREATE-SCOPE ( R n str n [ R n -- R str str ] ^u8 NUMBER:alloc-byte-len -- R n n )
   MEM:ALLOCATION>SPAN {: dir path:str count body buf :}
   path s" /" buf SUFFIX-PATH {: preu :}
   buf SPAN:$ STR:DATA {: pre:^ :}
   pre path STR:LEN PREFIX-ROOM + {: at:^ :}
   at CELL-VIEW {: pub:^ :}
   0 pub !
   0 pub PUB-BYTES !
   0 pub PUB-FIRST !
   pub PUB-KEY KEY-ROOM + {: slots:^ :}
   count 0 ?do slots i GROUP-SLOT SLOT-EMPTY loop
   dir path pub slots count body [: CREATE-FILL ;] catch
   {: code:n :}
   2drop 2drop 2drop
   code 0<> if
      dir pre preu >str slots pub PUB-FIRST @ count CREATE-ABANDON
      CAUSE!  code throw
   then
   pub @ 0 > if dir ATOMIC-SYNC-DIR drop then
   pub @  pub PUB-BYTES @ ;

: CREATE-RUN ( R n str n [ R n -- R str str ] -- R n n )
   {: dir path:str count body :}
   dir path count body
   path STR:LEN PREFIX-ROOM 3 cells + KEY-ROOM +  count SLOT-ROOM * +
   MEM:BYTES-ALLOC-LEN [: CREATE-SCOPE ;] MEM:WITH-BYTES ;

public
\ Creates each free name in directory path with the bytes body answers for
\ file i, 0 <= i < count, umasked 0644; a taken name is left as it is. The
\ body's answers need last only until its next call. Each name is one
\ component: an empty one is E-FS-PATH, one over NAME_MAX bytes
\ E-FS-CAPACITY. Count 0 does nothing; a negative count is E-FS-CAPACITY.
\ It answers the count of names it published and the sum of their bytes.
\ On return every name it published is on disk as ATOMIC-SYNC-DIR says. It
\ works in groups of as many files as free descriptors hold open, so the body
\ may be asked with none free; none free for a group's first sibling is
\ E-FS-OPEN with FS:ERRNO EMFILE or ENFILE. A throw unlinks its group's
\ unpublished siblings, reporting on fd 2 one it cannot, and leaves earlier
\ groups' names whole: one in FILL or SYNC publishes none of its group's
\ names, one in PUBLISH keeps those it renamed; E-FS-SYNC leaves every name
\ in place. A throw sets FS:ERRNO.
: ATOMIC-CREATE-FILES ( R str n [ R n -- R str str ] -- R n n )
   {: path:str count body :}
   s" the count" count E-FS-CAPACITY LEN-CHECK
   count 0= if 0 0 exit then
   path OPEN-DIR-SEARCH {: dir :}
   dir path count body [: CREATE-RUN ;] catch {: code:n :}
   ERRNO {: cause :}
   dir CLOSE-FD drop
   code 0<> if cause CAUSE!  code throw then ;


private
\ A temp's name ends in `-` and this many base-32 digits, 40 bits.
8 constant TEMP-DIGITS

public
\ The longest base FS:MKTEMP-DIR-IN makes its temp in for a prefix of n bytes:
\ its `<base>/<prefix>-<digits>` path still fits PATH-CAP.
: TEMP-DIR-BASE-MAX ( n -- n ) {: prefixu:n :}
   PATH-CAP 2 - prefixu - TEMP-DIGITS - ;

private
\ The step is odd, so the attempts of one seed draw distinct names.
: TEMP-DRAW ( n n -- n ) {: seed attempt :}
   attempt $9E3779B97F4A7C15 * seed + ;

\ The base-32 digit `0-9a-v` of a value below 32.
: B32-DIGIT ( n -- u8 )
   dup 10 < if [char] 0 else [char] a 10 - then + >U8 ;

: TEMP-DIGITS+ ( n SPAN:span<u8> n -- n ) {: draw:n dst off:n :}
   TEMP-DIGITS 0 ?do
      draw TEMP-DIGITS 1- i - 5 * rshift 31 and B32-DIGIT
      dst off i + SPAN:U8!
   loop
   off TEMP-DIGITS + ;

: BUILD-TEMP-TRY ( str str n n SPAN:span<u8> -- str )
   {: base:str prefix:str seed attempt dst :}
   s" the prefix" prefix STR:LEN 0 TEMP-DIR-BASE-MAX E-FS-CAPACITY CAP-CHECK
   s" the base" base STR:LEN prefix STR:LEN TEMP-DIR-BASE-MAX
   E-FS-CAPACITY CAP-CHECK
   base prefix dst JOIN-PATH-INTO {: off:n :}
   DASH dst off SPAN:U8!
   seed attempt TEMP-DRAW dst off 1+ TEMP-DIGITS+ {: u:n :}
   dst u SPAN:TAKE SPAN:$ ;

\ Whether mkdir made the candidate: false when the name is taken, by an
\ entry or a dangling link, even one gone since, so the next name is tried;
\ any other failure throws E-FS-IO with mkdir's cause.
: MKDIR-CANDIDATE? ( str -- bool ) {: s:str :}
   s >CALL-PATHZ MODE-PRIVATE-DIR OS-FILE:MKDIR 0= if 0 0= exit then
   ERRNO EEXIST = if 0 0= 0= exit then
   s" make the directory" s ERRNO E-FS-IO CANNOT-STOP ;

: MKTEMP-DIR-SEED ( str str n SPAN:span<u8> -- str )
   {: base:str prefix:str seed dst :}
   0 begin dup TMP-RETRIES < while
      dup {: attempt:n :}
      base prefix seed attempt dst BUILD-TEMP-TRY
      dup MKDIR-CANDIDATE? if nip exit then
      drop 1+
   repeat drop
   s" make a temporary directory in" base EEXIST E-FS-IO CANNOT-STOP ;

: MKTEMP-SEED ( str str n SPAN:span<u8> -- str n )
   {: base:str prefix:str seed dst :}
   0 begin dup TMP-RETRIES < while
      dup {: attempt:n :}
      base prefix seed attempt dst BUILD-TEMP-TRY
      dup EXCL-RDWR-FLAGS MODE-PRIVATE-FILE OPEN-CANDIDATE {: fd:n :}
      fd 0 >= if nip fd exit then
      drop 1+
   repeat drop
   s" make a temporary file in" base EEXIST E-FS-IO CANNOT-STOP ;

\ MKTEMP-DIR-IN's directory, its path built in dst.
: MKTEMP-DIR-INTO ( str str SPAN:span<u8> -- str ) {: base:str prefix:str dst :}
   base prefix mono-ns dst MKTEMP-DIR-SEED ;

public
target
\ FS:MKTEMP-DIR-IN makes the directory under the base as given, and the answer
\ keeps the caller's spelling: a relative base gives a relative answer. The
\ answer lasts until this task's next FS:MKTEMP-DIR-IN: a caller that makes
\ two copies the first. A throw sets FS:ERRNO: E-FS-IO carries mkdir's cause,
\ EEXIST when every name it tried was taken, and E-FS-CAPACITY for a base or
\ prefix too long for a temp carries none. A target word, as is REMOVE-TREE,
\ which removes what it makes.
: MKTEMP-DIR-IN ( str str -- str )
   MKTEMP-DIR-IN-SLOT ANSWER PATH-CAP SPAN:TAKE MKTEMP-DIR-INTO ;

host

private
\ realpath of a temp root into this task's PATHZ2 buffer: the canonical
\ spelling's length, below 0 when realpath rejects the root. A temp's
\ candidates are built in another buffer and made through >CALL-PATHZ only,
\ so the spelling stands through every attempt.
: TEMP-REAL ( str -- n )
   >CALL-PATHZ PATHZ2-BUF OS-FILE:REALPATH ;

\ TMPDIR's value, empty when it is not set.
: TMPDIR$ ( -- str )  s" TMPDIR" GETENV drop ;

\ Whether TMPDIR names the temp root: it is set and not empty.
: TMPDIR-SET? ( -- bool )  TMPDIR$ STR:LEN 0<> ;

\ Named before anything is made, as a later failure would not name it; it
\ comes from the environment or the host, so the record has no place.
: TMPDIR-OPEN ( str str str -- )
   {: s:str c:str why:str :}
   c REJECTION:OPEN  why REJECTION:EMIT-STR
   TMPDIR-SET? if s" TMPDIR" else s" host" then
   REJECTION:NOTE  s REJECTION:EMIT-STR ;

\ Throws the code with the text the quotation states and the record, which
\ prints, that text its reason, only if nothing catches the throw.
: HELP-THROW ( str n [ -- ] -- ) {: h:str code stated :}
   stated catch {: rc:n :}
   rc code = if  s" reason" REJECTION:NOTE  rc REASON:TEXT$ REJECTION:EMIT-STR  then
   REJECTION:HELP  h REJECTION:EMIT-STR
   REJECTION:SAVE
   rc code <> if rc throw then
   rc REJECTION:PASS-ON ;

\ How a temp root's text names it: from TMPDIR when that is set and not
\ empty, else from the host.
: ROOT-SOURCE$ ( -- str )
   TMPDIR-SET? if s" TMPDIR " exit then
   s" the host's temporary directory " ;

\ E-FS-CAPACITY, FS:ERRNO 0: "WHAT<source> `S` is N1 bytes, past the N2-byte
\ cap".
: ROOT-PAST ( str str n n -- ) {: what:str s:str k:n cap:n :}
   ROOT-SOURCE$ {: src:str :}
   CAUSE-CLEAR  REASON:OPEN  what REASON:APPEND
   src REASON:APPEND  s false REASON:QUOTE
   s"  is " REASON:APPEND  k APPEND-INT
   s"  bytes, past the " REASON:APPEND  cap APPEND-INT
   s" -byte cap" REASON:APPEND  E-FS-CAPACITY REASON:STOP ;

\ E-FS-DIR: "<source> `S` names no directory" for a cause of 0, ENOENT or
\ ENOTDIR, else "cannot stat <source> `S`"; then the errno's text, the cause
\ as FS:ERRNO.
: ROOT-NO-DIR ( str n -- ) {: s:str cause:n :}
   ROOT-SOURCE$ {: src:str :}
   cause 0=  cause ENOENT = or  cause ENOTDIR = or {: none:bool :}
   REASON:OPEN
   none 0= if s" cannot stat " REASON:APPEND then
   src REASON:APPEND  s false REASON:QUOTE
   none if s"  names no directory" REASON:APPEND then
   cause E-FS-DIR CANNOT-END ;

\ E-FS-IO: "cannot resolve <source> `S`: why", the cause as FS:ERRNO.
: ROOT-UNRESOLVED ( str n -- ) {: s:str cause:n :}
   ROOT-SOURCE$ {: src:str :}
   REASON:OPEN  s" cannot resolve " REASON:APPEND
   src REASON:APPEND  s false REASON:QUOTE
   cause E-FS-IO CANNOT-END ;

: TMPDIR-LONG ( str [ -- ] -- ) {: s:str stated :}
   s s" E-FS-CAPACITY" s" the temporary directory is too long for a temp path" TMPDIR-OPEN
   s" point TMPDIR at a directory with a shorter path"
   E-FS-CAPACITY stated HELP-THROW ;

\ Whether the path is a directory, and a failed stat's errno, else 0; it records
\ no read: a temp made in the root moves its change time, which no compile reads.
: TMPDIR-STAT ( str -- bool n )
   >CALL-PATHZ STAT-Z? 0= if false ERRNO exit then
   STAT-MODE@ S-IFMT and S-IFDIR = 0 ;

\ The answer is the canonical spelling, borrowed from this task's PATHZ2 buffer.
: TMPDIR-CHECK ( str n -- str ) {: s:str prefixu :}
   s STR:LEN PATH-CAP > if
      s [: s" TMPDIR" s STR:LEN PATH-CAP E-FS-CAPACITY CAP-CHECK ;] TMPDIR-LONG
   then
   s TMPDIR-STAT {: dir?:bool cause:n :}
   dir? 0= if
      s s" E-FS-DIR" s" the temporary directory is not a directory" TMPDIR-OPEN
      s" point TMPDIR at an existing directory"
      E-FS-DIR [: s cause ROOT-NO-DIR ;] HELP-THROW
   then
   s TEMP-REAL OS-FILE:ERRNO {: real:n e:n :}
   \ -2: the canonical spelling and its NUL do not fit PATHZ-CAP.
   real -2 = if s [: ROOT-SOURCE$ s REAL-FILLS ;] TMPDIR-LONG then
   real 0 < if
      s s" E-FS-IO" s" the temporary directory has no canonical path" TMPDIR-OPEN
      s" errno" REJECTION:NOTE  e REJECTION:EMIT-U
      s" make every directory on its path searchable, or point TMPDIR at another"
      E-FS-IO [: s e ROOT-UNRESOLVED ;] HELP-THROW
   then
   real prefixu TEMP-DIR-BASE-MAX > if
      s [: s" the real path of " s real prefixu TEMP-DIR-BASE-MAX ROOT-PAST ;]
      TMPDIR-LONG
   then
   PATHZ2-BUF SPAN:$ STR:DATA real >str ;

\ E-FS-IO: the host's temporary directory past PATH-CAP for an answer of -2,
\ else that the host names none, with errno n2 when it answered -1.
: HOST-TEMP-STOP ( n n -- ) {: rc:n e:n :}
   rc -2 = if
      CAUSE-CLEAR  REASON:OPEN
      s" the host's temporary directory does not fit the " REASON:APPEND
      PATH-CAP APPEND-INT  s" -byte buffer" REASON:APPEND
      E-FS-IO REASON:STOP
   then
   REASON:OPEN  s" the host names no temporary directory" REASON:APPEND
   rc -1 = if e else 0 then E-FS-IO CANNOT-END ;

: HOST-TEMP-REJECT ( n -- ) OS-FILE:ERRNO {: rc e :}
   s" E-FS-IO" REJECTION:OPEN
   rc -2 = if s" the host's temporary directory is too long"
   else s" the host names no temporary directory" then REJECTION:EMIT-STR
   s" call" REJECTION:NOTE  s" OS-FILE:TEMP-DIR" REJECTION:EMIT-STR
   s" answer" REJECTION:NOTE  rc REJECTION:EMIT-N
   rc -1 = if
      s" errno" REJECTION:NOTE  e REJECTION:EMIT-U
   then
   s" set TMPDIR to an existing directory"
   E-FS-IO [: rc e HOST-TEMP-STOP ;] HELP-THROW ;

\ TEMP-DIR, the host's directory written in dst, PATH-CAP bytes.
: TEMP-DIR-INTO ( SPAN:span<u8> -- str ) {: dst :}
   TMPDIR-SET? if TMPDIR$ exit then
   dst OS-FILE:TEMP-DIR {: n :}
   n 0 < if n HOST-TEMP-REJECT then
   dst SPAN:$ STR:DATA n >str ;

public
\ TMPDIR when it is set and not empty, else the host's temporary directory,
\ which lasts until this task's next FS:TEMP-DIR. A throw sets FS:ERRNO.
: TEMP-DIR ( -- str )
   TEMP-DIR-SLOT ANSWER PATH-CAP SPAN:TAKE TEMP-DIR-INTO ;

private
\ CWD-REJECT's text: E-FS-IO with errno n2 for an answer of -1, else
\ E-FS-CAPACITY, FS:ERRNO 0: past PATHZ2-BUF (-2), or n1 bytes past PATH-CAP.
: CWD-STOP ( n n -- ) {: rc:n e:n :}
   rc -1 = if
      REASON:OPEN  s" the host cannot name the current directory" REASON:APPEND
      e E-FS-IO CANNOT-END
   then
   s" the current directory" rc PATH-CAP E-FS-CAPACITY CAP-CHECK
   CAUSE-CLEAR  REASON:OPEN
   s" the current directory does not fit the " REASON:APPEND
   PATHZ2-BUF SPAN:LEN APPEND-INT  s" -byte buffer" REASON:APPEND
   E-FS-CAPACITY REASON:STOP ;

\ n is OS-FILE:CURRENT-DIR's answer below 0, or a length past PATH-CAP.
: CWD-REJECT ( n -- ) OS-FILE:ERRNO {: rc e :}
   rc -1 <> if
      s" E-FS-CAPACITY" REJECTION:OPEN
      s" the current directory is too long" REJECTION:EMIT-STR
   else
      s" E-FS-IO" REJECTION:OPEN
      s" the host cannot name the current directory" REJECTION:EMIT-STR
      s" errno" REJECTION:NOTE  e REJECTION:EMIT-U
   then
   s" call" REJECTION:NOTE  s" OS-FILE:CURRENT-DIR" REJECTION:EMIT-STR
   rc -1 <> if
      s" start the program in a directory with a shorter path" E-FS-CAPACITY
   else s" start the program in a directory that exists" E-FS-IO then
   [: rc e CWD-STOP ;] HELP-THROW ;

public
\ The process's current directory, which FS does not canonicalise, until this
\ task's next FS:CURRENT-DIR. A throw sets FS:ERRNO.
: CURRENT-DIR ( -- str )
   PATHZ2-BUF OS-FILE:CURRENT-DIR {: n :}
   n 0 < if n CWD-REJECT then
   n PATH-CAP > if n CWD-REJECT then
   PATHZ2-BUF SPAN:$ STR:DATA n >str CURRENT-DIR-SLOT >ANSWER ;

private
\ The root is answered in its canonical spelling, so every temp FS:MKTEMP-DIR
\ or FS:MKTEMP makes has a canonical path: a root reached through a symlink
\ (macOS's /tmp is /private/tmp) would otherwise give paths that differ from
\ the canonical ones the engine records for the same files. A caller that hands
\ its child a TMPDIR of its own owns and removes it, so a temp made there goes
\ away with it even when the child is killed before its own CLEANUP-RUN;
\ anywhere else nobody reaps the root, and a maker that leaks there leaks for
\ good.
: TEMP-ROOT ( n -- str )
   {: prefixu:n :}
   TMP-PATH-BUF TEMP-DIR-INTO prefixu TMPDIR-CHECK ;

\ MKTEMP's file, its path built in dst.
: MKTEMP-INTO ( str SPAN:span<u8> -- str fd ) {: prefix:str dst :}
   prefix STR:LEN TEMP-ROOT prefix mono-ns dst MKTEMP-SEED >FD ;

public
target
\ FS:MKTEMP-DIR-IN in the temp root: a new private directory
\ `<root>/<prefix>-<digits>`, until this task's next FS:MKTEMP-DIR. A throw
\ sets FS:ERRNO. A target word, as MKTEMP-DIR-IN is.
: MKTEMP-DIR ( str -- str )
   {: prefix:str :}
   prefix STR:LEN TEMP-ROOT prefix
   MKTEMP-DIR-SLOT ANSWER PATH-CAP SPAN:TAKE MKTEMP-DIR-INTO ;

host

\ Creates and opens a new file `<root>/<prefix>-<digits>` in the temp root, as
\ mkstemp(3) does; its path lasts until this task's next FS:MKTEMP. The caller
\ closes and removes it; nothing is registered. A throw sets FS:ERRNO.
: MKTEMP ( str -- str fd )
   MKTEMP-SLOT ANSWER PATH-CAP SPAN:TAKE MKTEMP-INTO ;

\ One task only: a forked child's inherited paths are its parent's to remove,
\ and a registration another task was in at the fork leaves the lock held.
: CLEANUP-RESET ( -- )
   0 CLEANUP-N !
   CLEANUP-RELEASE ;

private
: CLEANUP-REMOVE ( n -- ) {: idx :}
   idx CLEANUP-PATH {: path:str :}
   idx CLEANUP-KIND @ {: kind :}
   path SYMLINK? if path REMOVE-FILE exit then
   path EXISTS? 0= if exit then
   kind CLEANUP-TREE = if
      path REMOVE-TREE
   else
   kind CLEANUP-DIR = if
      path REMOVE-DIR
   else
      path REMOVE-FILE
   then then ;

\ Whether code n is an exit status, 1 to 255, which a sent record's STOP throws.
: STATUS? ( n -- bool ) {: n :}  n 0 >  n 256 <  and ;

\ Appends "left `PATH` in place" for slot idx when it is CLEANUP-LEFT, after a
\ newline when a line is written already; answers whether one is.
: LEFT-LINE ( bool n -- bool ) {: more:bool idx:n :}
   idx CLEANUP-KIND @ CLEANUP-LEFT <> if more exit then
   more if S\" \n" REASON:APPEND then
   s" left " REASON:APPEND  idx CLEANUP-PATH false REASON:QUOTE
   s"  in place" REASON:APPEND  true ;

\ Throws exit status code with a line for each CLEANUP-LEFT slot of the run's n,
\ newest first; their records stated why, so no removal's failure is restated.
: LEFT-STOP ( n n -- ) {: n:n code:n :}
   REASON:OPEN
   false  0 n 1- do i LEFT-LINE -1 +loop drop
   code REASON:STOP ;

\ Under the lock, newest first, so a child goes before its parent. Every slot is
\ tried, then the first throw restated: its errno or kept text, or LEFT-STOP.
: CLEANUP-REMOVE-ALL ( -- )
   CLEANUP-N @ {: n:n :}
   NULLABLE:NONE 0 0 0 n begin dup 0 > while
      1 - {: kept first:n cause:n slot:n idx:n :}
      idx [: CLEANUP-REMOVE ;] catch ERRNO {: code:n now:n :}
      code STATUS? if CLEANUP-LEFT idx CLEANUP-KIND ! then
      first 0=  code 0<>  and if
         code REASON:KEEP code now idx
      else kept first cause slot then idx
   repeat drop
   0 CLEANUP-N !
   {: kept first:n cause:n slot:n :}
   first 0= if exit then
   first STATUS? if
      [: n first LEFT-STOP ;]
   else
      [: s" remove" slot CLEANUP-PATH kept KEPT$ cause first RESTATE-STOP ;]
   then
   [: kept KEPT-DELETE ;] finally ;

public
\ THE RUN HOLDS THE LOCK FROM ITS FIRST SLOT TO ITS LAST. A slot's path is read
\ in place, and REMOVE-TREE reads its root's name again once the tree below is
\ gone, so a registration that grew the table (releasing the old one) or a
\ forget that shifted the slots while the run stood would hand it freed or
\ moved bytes. The exit hook runs this on whichever task exits, and that task
\ may already hold the lock: a `die` inside a registration, a forget or a run
\ of its own. It then runs under the hold it has, which no other task can
\ move: every counted slot is whole, since a registration counts its slot only
\ once it is written and a growth publishes the new table before releasing the
\ old.
: CLEANUP-RUN ( -- )
   CLEANUP-LOCK atomic@ CLEANUP-SELF = if
      CLEANUP-REMOVE-ALL exit
   then
   CLEANUP-ACQUIRE
   [: CLEANUP-REMOVE-ALL ;] [: CLEANUP-RELEASE ;] finally ;


private
\ CLEANUP-AT-EXIT is the registry's process exit action.
\ Registering adds it, not loading this file: a stripped application restores
\ no engine cell, so its exit vector is zero until its own CLEANUP+ arms it.
\
\ A removal that fails is reported, never swallowed: the code and its
\ rejection's text go to fd 2 as one line, or for an exit status, whose records
\ are sent, a line for each path the text names left, and the exit code the
\ process carries is kept (the engine preserves it across the call). SB's cells
\ and first room and fmt's buffer lie in engine bands below a stripped image's
\ DATA window, which a stripped image maps fresh and zeroed. Nothing that ran
\ before this line reads the builder again, so resetting it is safe.
: EXIT-REPORT ( str n -- ) {: why:str code :}
   SB-RESET
   code STATUS? if
      why 10 [: s" hb: cleanup at exit " SB-APPEND  SB-APPEND  S\" \n" SB-APPEND ;]
      STR:EACH-SPLIT
   else
      s" hb: cleanup at exit threw " SB-APPEND
      code FMT:SB-INT
      why STR:LEN 0<> if s" : " SB-APPEND then
      why SB-APPEND
      S\" \n" SB-APPEND
   then
   2 SB$ write drop ;

: CLEANUP-AT-EXIT ( -- )
   [: CLEANUP-RUN ;] catch {: code :}
   code REASON:TEXT$ {: why:str :}
   code 0<> if why code EXIT-REPORT then ;

\ REGISTRATION IS SAFE FROM ANY TASK although the table is the process's: it
\ runs under CLEANUP-LOCK, which a rejection releases too. The table grows
\ when it is full, the slot is written, and only then is it counted, so every
\ counted slot names a path and a rejected registration - a path past PATH-CAP
\ (E-FS-PATH) or a table that cannot grow - leaves the count it found.
: CLEANUP-APPEND ( str n -- ) {: s:str kind :}
   CLEANUP-N @ {: idx :}
   s" the path" s STR:LEN PATH-CAP E-FS-PATH CAP-CHECK
   idx CLEANUP-CAP @ = if CLEANUP-GROW then
   s idx CLEANUP-SLOT SPAN:COPY
   s STR:LEN idx CLEANUP-AT !
   kind idx CLEANUP-KIND !
   idx 1+ CLEANUP-N ! ;

: CLEANUP-KIND+ ( str n -- ) {: s:str kind :}
   ['] CLEANUP-AT-EXIT AT-EXIT:ADD
   s" the path's length" s STR:LEN E-FS-PATH LEN-CHECK
   CLEANUP-ACQUIRE
   s kind [: CLEANUP-APPEND ;] [: CLEANUP-RELEASE ;] finally ;

public
: CLEANUP+ ( str -- )
   CLEANUP-FILE CLEANUP-KIND+ ;

: CLEANUP-DIR+ ( str -- )
   CLEANUP-DIR CLEANUP-KIND+ ;

target
\ The caller ends what writes in the tree before the process exits: a file
\ made there while the run empties it fails the removal, and the tree stays.
\ A target word: the exit action it registers runs REMOVE-TREE.
: CLEANUP-TREE+ ( str -- )
   CLEANUP-TREE CLEANUP-KIND+ ;

host

private
: CLEANUP-NAMES? ( str n -- bool ) {: s:str idx :}
   idx CLEANUP-AT @ s STR:LEN <> if 0 0= 0= exit then
   idx CLEANUP-PATH s STR:= ;

: CLEANUP-FIND ( str -- n ) {: s:str :}
   CLEANUP-N @ begin dup 0 > while
      1 -
      dup >r s r> CLEANUP-NAMES? if exit then
   repeat
   drop -1 ;

\ The slots above idx move down one in a single forward copy, which is safe
\ because the destination lies below the source.
: CLEANUP-DROP ( str -- ) {: s:str :}
   s CLEANUP-FIND {: idx :}
   idx 0 < if exit then
   CLEANUP-N @ 1- {: last :}
   idx last < if
      idx 1+ CLEANUP-AT BYTE-VIEW idx CLEANUP-AT BYTE-VIEW
      last idx - CLEANUP-STRIDE * cells BYTE-COPY
   then
   last CLEANUP-N ! ;

public
\ Forgets a path its owner removed, so the table holds only what is still owed.
\ The newest slot naming the path goes and every newer slot moves down one, so
\ the run order keeps no gap. A path no slot names is a no-op; an empty path is
\ E-FS-PATH.
: CLEANUP-FORGET ( str -- ) {: s:str :}
   s" the path" s STR:LEN EMPTY-CHECK
   CLEANUP-ACQUIRE
   s [: CLEANUP-DROP ;] [: CLEANUP-RELEASE ;] finally ;

private
\ Once open for the sync, f takes the replaced regular file's mode plus fill's
\ execute bits. The handle is opened for writing first: Windows denies a flush
\ through a handle opened after the mode makes the file read-only.
: STAGED-SYNC ( str n bool -- )
   {: tmp:str mode:n durable:bool :}
   mode 0 >= if
      tmp TRY-STAT 0= if
         s" read the status of" tmp ERRNO E-FS-IO CANNOT-STOP
      then
      STAT-MODE@ MODE-EXEC and mode or
   else -1 then {: kept:n :}
   tmp tmp >CALL-PATHZ O-WRONLY 0 OS-FILE:OPEN [:
      kept 0 >= if
         dup kept OS-FILE:FCHMOD 0<> if E-FS-IO ERRNO-FAIL then
      then
      durable if ATOMIC-SYNC else ORDER-SYNC then ;] SYNC-FD ;

\ FS:REPLACE-STAGED is a machine over one stage directory beside the target.
\ RESERVE makes `.habu-stage-<digits>` owner-only in the target's directory,
\ copies its path into the call's own bytes, opens it, takes its flock without
\ waiting and checks that the name, not followed, is still that directory.
\ Then it creates `<stage>/f` exclusively, 0600 over a regular file and 0644
\ otherwise, and checks that f has the directory's owner: with another, the
\ directory is one another user put under the name between the mkdir and the
\ open. The effective user is not compared: a mount that maps owners gives
\ RESERVE's own directory another. A name gone before the open, a lock another
\ holds or a failed check goes back to the mkdir, f unlinked and the directory
\ left to whoever took it; nothing is written into f before the checks pass.
\ RESERVE has no bound: each turn needs another process to lock or remove the
\ directory between its mkdir and its lock. A create of f that fails removes
\ the stage if the effective user owns it. Any other throw in RESERVE after its
\ mkdir leaves the stage unlocked, empty or holding an empty f, as a kill does,
\ for FS:RECLAIM-STAGED to remove.
\ FILL registers the stage with the exit cleanup and hands f to the fill. SYNC
\ puts f's data on disk and RENAME moves it over the target. REMOVE removes the
\ empty stage and the call returns. A throw in FILL, SYNC or RENAME goes to
\ ABANDON, which removes the stage's tree and rethrows the first cause. Both
\ report a removal that failed on fd 2, forget the registration and then close
\ the descriptor, which drops the lock: the exit cleanup removes only a stage
\ still locked, and a failed removal leaves what a killed writer leaves. The
\ kernel drops a dead holder's lock, so a stage whose lock another process
\ takes has no live writer.
\ FS:RECLAIM-STAGED removes the stages dead writers left. It LISTs a directory
\ for the effective user's directories named exactly as RESERVE names one,
\ opens and locks each as RESERVE does, and checks that the name is still that
\ directory and still the user's. It skips one whose name went, whose lock
\ another holds or that fails a check. It REMOVEs the tree of one that passes
\ before the descriptor's close drops the lock. On a mount that gives the
\ user's files another owner it finds none.
EXPORT OS-FILE:LIBC-UID@
EXPORT OS-FILE:GETEUID

: STAGE-PREFIX$ ( -- str )
   s" .habu-stage" ;

\ Whether the name, not followed, is a directory; its status is in STAT-BUF.
: STAGE-DIR? ( str -- bool ) {: stage:str :}
   AT-CWD stage LSTAT-AT? 0= if false exit then
   STAT-BUF LIBC-MODE@ S-IFMT and S-IFDIR = ;

\ Whether the name, not followed, is a directory with dir's device and inode.
: STAGE-HELD? ( str fd -- bool ) {: stage:str dir:fd :}
   dir STAT-BUF FD-IDENTITY {: device:n inode:n :}
   stage STAGE-DIR? 0= if false exit then
   STAT-BUF DEVICE-INODE inode = swap device = and ;

\ Whether the file whose status is in STAT-BUF is the effective user's.
: STAGE-MINE? ( -- bool )
   STAT-BUF LIBC-UID@ GETEUID = ;

public
\ Whether the path, not followed, is a directory the effective user owns. A
\ missing path is false; any other failure to stat it is E-FS-STAT.
: OWN-DIR? ( str -- bool )
   STAGE-DIR? dup if drop STAGE-MINE? then ;

private

\ The stage's descriptor, or -1 when its name went before the open. EACCES
\ throws: a RESERVE that cannot open what it made would turn for ever.
: STAGE-OPEN ( str -- n ) {: stage:str :}
   stage >CALL-PATHZ OS-FILE:OPEN-LOCK-DIR {: opened:n :}
   opened 0 >= if opened exit then
   OS-FILE:ERRNO ENOENT = if -1 exit then
   stage OPEN-CALL-FAIL ;

\ Whether dir is locked now and the stage's name still names it.
: STAGE-CLAIM? ( str fd -- bool ) {: stage:str dir:fd :}
   dir FS-LOCK:TRY if stage dir STAGE-HELD? else false then ;

\ The claim's answer; dir is closed on false and on a throw.
: STAGE-TAKE? ( fd [ -- bool ] -- bool ) {: dir:fd claim :}
   claim catch {: code:n :}
   code 0<> if
      ERRNO {: cause:n :}
      dir FD>N CLOSE-FD drop
      cause CAUSE!  code throw
   then
   {: held:bool :}
   held 0= if dir FD>N CLOSE-FD drop then
   held ;

public
\ The user id that owns the open descriptor's file, by fstat; 0 on Windows,
\ which has none. A failed fstat is E-FS-STAT with its errno.
: FD-OWNER ( fd -- n )
   FD>N STAT-BUF OS-FILE:FSTAT 0<> if E-FS-STAT ERRNO-FAIL then
   STAT-BUF LIBC-UID@ ;

private

\ Opens the stage's new f by dir's descriptor: a directory's other owner may
\ move its name. Windows' descriptor is the lock's stream, so there by path.
: STAGE-CREATE ( str fd n -- n ) {: tmp:str dir:fd mode:n :}
   HB-TARGET-WINDOWS? if
      tmp >CALL-PATHZ EXCL-WRITE-FLAGS mode OS-FILE:OPEN-ERRNO exit
   then
   dir FD>N S\" f\z" STR:DATA EXCL-WRITE-FLAGS mode OS-FILE:OPEN-AT ;

\ Creates the stage's empty f with the mode; false, f unlinked, when dir has
\ another owner. A create that fails first removes the stage, if the user's.
: STAGE-FILE? ( str str fd n -- bool ) {: stage:str tmp:str dir:fd mode:n :}
   tmp dir mode STAGE-CREATE {: file:n :}
   file 0 < if
      OS-FILE:ERRNO {: cause:n :}
      STAGE-MINE? if stage >CALL-PATHZ OS-FILE:RMDIR drop then
      cause CAUSE!  tmp OPEN-FAIL
   then
   [: file >FD FD-OWNER dir FD-OWNER = ;] catch {: code:n :}
   code 0<> if
      ERRNO {: cause:n :}
      file CLOSE-FD drop
      cause CAUSE!  code throw
   then
   {: own:bool :}
   file CLOSE-FD 0<> if E-FS-IO ERRNO-FAIL then
   own 0= if dir FD>N S\" f\z" STR:DATA 0 OS-FILE:UNLINK-AT drop then
   own ;

\ RESERVE with f's mode: the paths of the stage and its f, in dst, and the
\ stage's locked descriptor. The base leaves room for both within PATH-CAP.
: STAGE-RESERVE ( str n SPAN:span<u8> -- str str fd )
   {: base:str mode:n dst :}
   s" the base" base STR:LEN STAGE-PREFIX$ STR:LEN 2 + TEMP-DIR-BASE-MAX
   E-FS-CAPACITY CAP-CHECK
   begin
      base STAGE-PREFIX$ dst MKTEMP-DIR-INTO s" /f" dst SUFFIX-PATH {: u:n :}
      dst u 2 - SPAN:TAKE SPAN:$ {: stage:str :}
      dst u SPAN:TAKE SPAN:$ {: tmp:str :}
      stage STAGE-OPEN {: opened:n :}
      opened 0 >= if
         opened >FD {: dir:fd :}
         dir [: stage dir STAGE-CLAIM?
            if stage tmp dir mode STAGE-FILE? else false then ;]
         STAGE-TAKE? if stage tmp dir exit then
      then
   again ;

\ FILL, SYNC and RENAME, stack-preserving under `catch`.
: STAGED-RUN ( R str str str n bool [ R str -- R ] -- R str str str n bool [ R str -- R ] )
   {: path:str stage:str tmp:str mode:n durable:bool fill :}
   stage CLEANUP-TREE+
   tmp fill execute
   tmp mode durable STAGED-SYNC
   durable if
      tmp path RENAME-SYNCED
   else
      tmp path RENAME-FILE
   then
   path stage tmp mode durable fill ;

: STAGED-CLEAN ( str -- str )
   dup REMOVE-TREE ;

\ REMOVE's and ABANDON's end of the hold, by the removal each makes.
: STAGE-END ( str fd [ -- ] -- ) {: stage:str dir:fd remove :}
   CAUSE-CLEAR
   remove catch {: code:n :}
   code 0<> if
      s" staged replacement" s" cleanup" code stage s" " STAGED-REPORT
   then
   stage CLEANUP-FORGET
   dir FD>N CLOSE-FD drop ;

\ ABANDON's end of the hold: the stage and all it holds go.
: STAGE-WIPE ( str fd -- ) {: stage:str dir:fd :}
   stage dir [: stage REMOVE-TREE ;] STAGE-END ;

: STAGED-SCOPE ( R str [ R str -- R ] bool ^u8 NUMBER:alloc-byte-len -- R )
   MEM:ALLOCATION>SPAN {: path:str fill durable:bool buf :}
   s" the path's length" path STR:LEN E-FS-PATH LEN-CHECK
   path ATOMIC-OLD-MODE {: mode:n :}
   path ATOMIC-BASE-OFF {: off:n :}
   off 0= if s" ." else path STR:DATA off >str PREFIX-DIR then
   mode 0 >= if MODE-PRIVATE-FILE else MODE-0644 then
   buf STAGE-RESERVE {: stage:str tmp:str dir:fd :}
   path stage tmp mode durable fill [: STAGED-RUN ;] catch
   {: code:n :}
   drop drop drop drop drop drop
   code 0<> if
      ERRNO {: cause:n :}
      cause code [: stage dir STAGE-WIPE ;] CLEAN-THROW
   then
   stage dir [: stage REMOVE-DIR ;] STAGE-END ;

: STAGED-REPLACE ( R str [ R str -- R ] bool -- R )
   PATH-CAP MEM:BYTES-ALLOC-LEN [: STAGED-SCOPE ;] MEM:WITH-BYTES ;

public
\ Renames fill's synced file over path, else removes it. The fill gets `f` in
\ a `.habu-stage-*` directory beside path that the call holds under flock and
\ removes before it returns; a removal that fails is one line on fd 2, no
\ throw. A file system without flock is E-FS-IO. Throws set FS:ERRNO or keep
\ fill's, E-FS-SYNC after the rename.
: REPLACE-STAGED ( R str [ R str -- R ] -- R )
   true STAGED-REPLACE ;

\ REPLACE-STAGED without the directory sync: a crash leaves path's old file,
\ the whole new one, or none where there was none.
: REPLACE-CACHED ( R str [ R str -- R ] -- R )
   false STAGED-REPLACE ;

private
\ A RECLAIM-STAGED call: the entry's path and the first failure's code (0 before
\ one), errno, path and kept text; PATH-CAP rooms outgrow a record on Windows.
STRUCTURE reclaim DERIVE addr
   FIELD code n
   FIELD cause n
   FIELD len n
   FIELD failed SPAN:span<u8>
   FIELD path SPAN:span<u8>
   FIELD text nullable<VEC:vector<u8>>
;STRUCTURE

: B32-DIGIT? ( n -- bool ) {: c:n :}
   c [char] 0 >= c [char] 9 <= and
   c [char] a >= c [char] v <= and or ;

: TEMP-DIGITS? ( str -- bool ) {: s:str :}
   s STR:LEN TEMP-DIGITS <> if false exit then
   true TEMP-DIGITS 0 ?do s STR:DATA i + c@ B32-DIGIT? and loop ;

\ Whether the name is one MKTEMP-DIR-IN gives a stage.
: STAGE-NAME? ( str -- bool ) {: name:str :}
   name STAGE-PREFIX$ STR:STARTS-WITH? 0= if false exit then
   STAGE-PREFIX$ STR:LEN {: at:n :}
   name STR:LEN at <= if false exit then
   name STR:DATA at + c@ DASH <> if false exit then
   name STR:DATA at + 1+  name STR:LEN at - 1- >str TEMP-DIGITS? ;

\ The owner is read again under the lock: the name may have gone to another
\ user's directory before the open.
: STAGE-RECLAIM ( str -- ) {: stage:str :}
   stage OWN-DIR? 0= if exit then
   stage STAGE-OPEN {: opened:n :}
   opened 0 < if exit then
   opened >FD {: dir:fd :}
   dir [: stage dir STAGE-CLAIM? STAGE-MINE? and ;] STAGE-TAKE? 0= if exit then
   [: stage REMOVE-TREE ;] catch {: code:n :}
   ERRNO {: cause:n :}
   opened CLOSE-FD drop
   code 0<> if cause CAUSE!  code throw then ;

: FAILED! ( str n n ^reclaim -- )
   {: stage:str cause:n code:n pass:^ :}
   pass RECLAIM-CODE @ 0<> if exit then
   code REASON:KEEP pass RECLAIM-TEXT !
   stage pass RECLAIM-FAILED @ SPAN:COPY
   stage STR:LEN pass RECLAIM-LEN !
   cause pass RECLAIM-CAUSE !
   code pass RECLAIM-CODE ! ;

: RECLAIM-ENTRY ( str str ^reclaim -- )
   {: name:str base:str pass:^ :}
   name STAGE-NAME? 0= if exit then
   base name pass RECLAIM-PATH @ JOIN-PATH-INTO {: u:n :}
   pass RECLAIM-PATH @ u SPAN:TAKE SPAN:$ {: stage:str :}
   [: stage STAGE-RECLAIM ;] catch ERRNO {: code:n cause:n :}
   code 0<> if stage cause code pass FAILED! then ;

: RECLAIM-LIST ( str ^reclaim -- ) {: base:str pass:^ :}
   base [: base pass RECLAIM-ENTRY ;] FS-LIST:EACH ;

: RECLAIM-STOP ( ^reclaim -- ) {: pass:^ :}
   pass RECLAIM-TEXT @ KEPT$ {: why:str :}
   s" remove"
   pass RECLAIM-FAILED @ pass RECLAIM-LEN @ SPAN:TAKE SPAN:$ why
   pass RECLAIM-CAUSE @ pass RECLAIM-CODE @ RESTATE-STOP ;

: RECLAIM-SCOPE ( str ^reclaim -- ) {: base:str pass:^ :}
   [: base pass RECLAIM-LIST ;] catch ERRNO {: code:n cause:n :}
   pass RECLAIM-CODE @ 0<> if pass RECLAIM-STOP then
   code 0= if exit then
   \ A stage path past PATH-CAP is no failure to list.
   cause 0= if code throw then
   s" list" base cause code CANNOT-STOP ;

: RECLAIM-PATHS ( str ^u8 NUMBER:alloc-byte-len ^reclaim -- )
   {: pass:^ :}
   MEM:ALLOCATION>SPAN {: room :}
   room PATH-CAP SPAN:TAKE pass RECLAIM-FAILED !
   room PATH-CAP SPAN:SKIP pass RECLAIM-PATH !
   [: pass RECLAIM-SCOPE ;] [: pass RECLAIM-TEXT @ KEPT-DELETE ;] finally ;

public
\ Removes from directory path each `.habu-stage-*` directory REPLACE-STAGED or
\ REPLACE-CACHED left when its process died. A live writer's stays, and one the
\ effective user does not own, so all on a mount that maps the user to another.
\ Each is tried, then the first failure is thrown. A throw sets FS:ERRNO.
: RECLAIM-STAGED ( str -- )
   PATH-CAP 2 * MEM:BYTES-ALLOC-LEN [:
      [type] reclaim [: RECLAIM-PATHS ;] MEM:WITH-RECORD ;] MEM:WITH-BYTES ;

private
\ A group entry: the sibling's and the target's byte counts, a cell each, then their bytes.
: GROUP-ADD ( str str ^VEC:vector<u8> -- )
   {: sib:str dst:str group:^ :}
   group VEC:COUNT {: at:n :}
   sib STR:LEN {: sibu:n :}
   dst STR:LEN {: dstu:n :}
   group  at 2 cells + sibu + dstu +  VEC:ENSURE-N
   sibu  group at VEC:AT  LE:U64!
   dstu  group at CELL + VEC:AT  LE:U64!
   sib STR:DATA  group at 2 cells + VEC:AT  sibu BYTE-COPY
   dst STR:DATA  group at 2 cells + sibu + VEC:AT  dstu BYTE-COPY ;

\ The entry at off: its sibling, its target and the next entry's offset.
: GROUP-ENTRY ( ^VEC:vector<u8> n -- str str n ) {: group:^ off:n :}
   group off VEC:AT {: at:^ :}
   at LE:U64@  at CELL + LE:U64@ {: sibu:n dstu:n :}
   at 2 cells + {: sib:^ :}
   sib sibu >str  sib sibu + dstu >str
   off sibu + dstu + 2 cells + ;

\ Removes a sibling; a failure is reported on fd 2, never thrown, so the error
\ that called the cleanup stands; its text CLEAN-THROW keeps.
: STAGE-DROP ( str -- ) {: tmp:str :}
   CAUSE-CLEAR
   tmp [: STAGED-CLEAN ;] catch {: clean-code:n :}
   drop
   clean-code 0= if exit then
   s" staged group" s" cleanup" clean-code tmp s" " STAGED-REPORT ;

\ Removes each sibling from off on.
: GROUP-DISCARD ( ^VEC:vector<u8> n -- ) {: group:^ off:n :}
   group VEC:COUNT {: end:n :}
   off begin dup end < while
      group swap GROUP-ENTRY {: sib:str dst:str next:n :}
      sib STAGE-DROP  next
   repeat drop ;

: RENAME-FAIL ( ^VEC:vector<u8> n n -- ) {: group:^ off:n code:n :}
   ERRNO code [: group off GROUP-DISCARD ;] CLEAN-THROW ;

: GROUP-RENAME ( ^VEC:vector<u8> -- ) {: group:^ :}
   group VEC:COUNT {: end:n :}
   0 begin dup end < while
      {: off:n :}
      group off GROUP-ENTRY {: sib:str dst:str next:n :}
      [: sib dst RENAME-FILE ;] catch {: code:n :}
      code 0<> if group off code RENAME-FAIL then
      next
   repeat drop ;

\ Stack-preserving under `catch`.
: STAGE-FILL ( str n str -- str n str ) {: tmp:str fd src:str :}
   fd src ATOMIC-WRITE-FD
   tmp fd src ;

\ A failed close may already have freed the descriptor: it is not retried.
: STAGE-CLOSE ( str n -- ) {: tmp:str fd :}
   fd CLOSE-FD 0= if exit then
   OS-FILE:ERRNO {: cause:n :}
   tmp STAGE-DROP
   cause E-FS-IO ERRNO-STOP ;

\ A sibling in dir, keyed by path's last name, its name copied from
\ ATOMIC-PATH into buf past the key: group's allocator may make an FS call
\ that reuses ATOMIC-PATH.
: CACHED-RESERVE ( str str ^u8 -- str n ) {: path:str dir:str buf:^ :}
   dir path BASENAME buf NAME-KEY MODE-0644 RESERVE-DIR {: sib:str fd :}
   buf KEY-ROOM + {: own:^ :}
   sib STR:DATA own sib STR:LEN BYTE-COPY
   own sib STR:LEN >str fd ;

\ The WITH-BYTES body of STAGE-CACHED.
: CACHED-STAGE ( str str str ^VEC:vector<u8> ^u8 NUMBER:alloc-byte-len -- )
   drop {: path:str src:str dir:str group:^ buf:^ :}
   path dir buf CACHED-RESERVE {: tmp:str fd :}
   tmp fd src [: STAGE-FILL ;] catch {: code:n :}
   drop drop drop
   code 0<> if
      ERRNO code [: fd CLOSE-FD drop  tmp STAGE-DROP ;] CLEAN-THROW
   then
   tmp fd STAGE-CLOSE
   [: tmp path group GROUP-ADD ;] catch {: add-code:n :}
   add-code 0<> if  0 add-code [: tmp STAGE-DROP ;] CLEAN-THROW  then ;

\ A group, which only FS reads, goes EMPTY, STAGED(n), RENAMING(k), then EMPTY.
\ FS runs nothing for it at exit.
public
\ Adds to group a file holding src, umasked 0644, in dir, on path's file system, for
\ PUBLISH-CACHED to rename over path; a throw adds none and sets FS:ERRNO.
: STAGE-CACHED ( str str str ^VEC:vector<u8> -- )
   KEY-ROOM PATH-CAP + MEM:BYTES-ALLOC-LEN [: CACHED-STAGE ;] MEM:WITH-BYTES ;

\ Renames each sibling over its target in stage order and empties group; a throw removes each
\ sibling not renamed and sets FS:ERRNO. Nothing is synced: a reader takes a damaged target as a miss.
: PUBLISH-CACHED ( ^VEC:vector<u8> -- ) {: group:^ :}
   [: group GROUP-RENAME ;] [: group 0 VEC:RESIZE ;] finally ;

\ Writes src to path as STAGE-CACHED stages it in dir, renamed over path at once. Nothing is
\ synced: a reader takes a damaged file as a miss; a throw leaves no staged copy and sets FS:ERRNO.
: PUBLISH-FILE ( str str str -- ) {: path:str src:str dir:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: group:^ :}
   [: path src dir group STAGE-CACHED  group PUBLISH-CACHED ;]
   [: group VEC:DELETE ;] finally ;

;package
