\ fs-anchored.f - descriptor-anchored lookup, and on Linux the opens, links,
\ renames, removals, directories and stats of one name under a directory
\ descriptor, and the path an open descriptor names. A walk owns its task's
\ work area and two fds. Each component opens relative to the live parent with
\ O_NOFOLLOW (directories also O_DIRECTORY), so a replaced symlink cannot
\ redirect a lookup and an open directory stays the anchor across a rename.
\ The walk does not prove the anchor is the intended root, nor guard a lookup
\ against cross-root renames, hard links, mounts or content changes.
\ Programs outside this tree call its public words.
\ STORAGE CLASS. CALLER-OWNED: every descriptor answered is the caller's.
\ TASK-LOCAL: a walk's work area, a TASK:+USERS row apart from every band a
\ caller's path may live in; a name's NUL copy, FD-LINKZ's path and
\ TRY-STAT-AT's stat, in fs.f's band.
HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
HB-TARGET-ARM64? HB-TARGET-X86-64? or ?TARGET
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/fs-mutate.f
require src/core/compile-reads.f
require src/lib/task.f
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/string.f
require src/lib/vector.f

package FS
private

0 constant A-CUR-CELL
1 constant A-NEXT-CELL
2 cells constant A-PATH-OFF
\ libc struct stat has cell alignment, independently of the byte path's length.
A-PATH-OFF PATHZ-CAP + CELL 1- + CELL negate and constant A-STAT-OFF
A-STAT-OFF STAT-CAP + constant A-WORK-BYTES
\ The work area: the descriptor cells cleanup closes, the path snapshot and the
\ stat buffer.
A-WORK-BYTES TASK:+USERS A-WORK-ROW u8
4 constant A-INTERRUPTED

PROCESS-SYMBOLS
FUNCTION: A-READ-CALL read ( n ^u8 n -- n ) ;FUNCTION

: A-SLOT ( ^u8 n -- ^n ) {: work:^ idx:n :}
   work CELL-VIEW idx cells + ;
: A-CUR@ ( ^u8 -- n ) A-CUR-CELL A-SLOT @ ;
: A-CUR! ( n ^u8 -- ) A-CUR-CELL A-SLOT ! ;
: A-NEXT@ ( ^u8 -- n ) A-NEXT-CELL A-SLOT @ ;
: A-NEXT! ( n ^u8 -- ) A-NEXT-CELL A-SLOT ! ;
: A-PATH-BUF ( ^u8 -- ^u8 ) A-PATH-OFF + ;
: A-STAT-BUF ( ^u8 -- ^u8 ) A-STAT-OFF + ;

\ No walk calls another, so one area per task serves every walk it makes.
: A-WORK ( -- ^u8 )
   0 A-WORK-ROW {: work:^ :}
   -1 work A-CUR! -1 work A-NEXT!
   work ;

\ close(2) can have retired a descriptor even on failure. Clear its slot first.
: A-CLOSE-SLOT ( ^u8 n -- n ) {: work:^ idx:n :}
   work idx A-SLOT @ {: file:n :}
   file 0 < if 0 exit then
   -1 work idx A-SLOT !
   file OS-FILE:CLOSE-ERRNO 0= if 0 exit then
   FFI:ERRNO ;
: A-CLEANUP ( ^u8 -- n ) {: work:^ :}
   work A-NEXT-CELL A-CLOSE-SLOT {: first:n :}
   work A-CUR-CELL A-CLOSE-SLOT {: second:n :}
   first 0<> if first else second then ;

\ The call's code and its cause, 0 0 when it succeeded. The primary cause was
\ taken before cleanup's close calls replaced libc errno.
: A-SETTLE ( ^u8 n n -- n n )
   {: work:^ code:n cause:n :}
   work A-CLEANUP {: closing:n :}
   code 0<> if code cause exit then
   closing 0<> if E-FS-IO closing exit then
   0 0 ;
: A-FINISH ( ^u8 n n -- )
   A-SETTLE {: code:n cause:n :}
   cause CAUSE!
   code 0<> if code throw then ;

\ O_RDONLY|O_NOFOLLOW|O_CLOEXEC|O_NONBLOCK|O_NOCTTY, READ-FILE-AT's last
\ component. Darwin: xnu bsd/sys/fcntl.h. Linux arm64: arch/arm64 asm/fcntl.h
\ overrides the generic nofollow bit; x86-64 uses the generic bits.
: A-FILE-FLAGS ( -- n )
   HB-TARGET-MACOS? if $100 $1000000 or $4 or $20000 or exit then
   HB-TARGET-X86-64? if $20000 $80000 or $800 or $100 or exit then
   $8000 $80000 or $800 or $100 or ;

: A-SNAPSHOT ( str ^u8 -- ^u8 )
   {: src:str work:^ :}
   src STR:LEN 0 <= src STR:LEN PATH-CAP > or if E-FS-PATH throw then
   work A-PATH-BUF {: dst:^ :}
   src dst PATHZ-CAP SPAN:MAKE FFI:CSTR ;
: A-COMPONENT-END ( str n -- n ) {: path:str at:n :}
   at begin dup path STR:LEN < while
      path STR:DATA over + c@ SLASH = if exit then
      1+
   repeat ;
\ Whether path's bytes from up to stop are a name: not empty, . or ..
: A-COMPONENT? ( ^u8 n n -- bool ) {: path:^ from:n stop:n :}
   stop from - {: u:n :}
   u 0= if false exit then
   path from + {: name:^ :}
   u 1 = if name c@ DOT <> exit then
   u 2 = if name c@ DOT = name 1 + c@ DOT = and 0= exit then
   true ;
: A-COMPONENT-OK ( ^u8 n n -- )
   A-COMPONENT? 0= if E-FS-PATH throw then ;
: A-VALIDATE ( str bool -- n )
   {: path:str base:bool :}
   path STR:DATA c@ SLASH = {: absolute:bool :}
   absolute base 0= and if E-FS-PATH throw then
   path STR:LEN 1 = base and if
      absolute if 1 exit then
      path STR:DATA c@ DOT = if 1 exit then
   then
   absolute if 1 else 0 then {: start:n :}
   start begin dup path STR:LEN < while
      {: at:n :}
      path at A-COMPONENT-END {: stop:n :}
      path STR:DATA at stop A-COMPONENT-OK
      stop path STR:LEN < if stop 1 + else stop then
   repeat
   drop
   path STR:DATA path STR:LEN 1 - + c@ SLASH = if E-FS-PATH throw then
   start ;

\ A directory the walk passes through needs search permission only, as
\ the kernel's own lookup does.
: A-FLAGS ( bool bool -- n ) {: last:bool file:bool :}
   last 0= if SEARCH-DIR-FLAGS exit then
   file if A-FILE-FLAGS exit then
   OPEN-DIR-FLAGS ;

: A-OPEN-BASE ( ^u8 n ^u8 -- ) {: path:^ flags:n work:^ :}
   path c@ SLASH = if S\" /\z" else S\" .\z" then {: base:str :}
   AT-CWD base STR:DATA flags 0 OS-FILE:OPEN-AT
   dup 0 < if drop base STR:DATA 1 >str OPEN-CALL-FAIL then
   work A-CUR! ;

\ The component's NUL follows its bytes.
: A-OPEN-NEXT ( ^u8 n str n -- ) {: work:^ parent:n name:str flags:n :}
   parent name STR:DATA flags 0 OS-FILE:OPEN-AT
   dup 0 < if drop name OPEN-AT-FAIL then
   work A-NEXT!
   work A-CUR-CELL A-CLOSE-SLOT dup 0<> if CAUSE! E-FS-IO throw then drop
   work A-NEXT@ work A-CUR!
   -1 work A-NEXT! ;

\ A file walk states its last entry before opening it: a FIFO or device open
\ acts on it and a socket's errno differs by platform. A symlink opens to ELOOP.
: A-ENTRY-CHECK ( ^u8 n str -- ) {: work:^ parent:n name:str :}
   parent name STR:DATA work A-STAT-BUF AT-NOFOLLOW OS-FILE:STAT-AT
   0<> if name OPEN-AT-FAIL then
   work A-STAT-BUF LIBC-MODE@ S-IFMT and {: kind:n :}
   kind S-IFREG <> kind S-IFLNK <> and if E-FS-STAT throw then ;
\ The opened file's own type: an entry swapped in after A-ENTRY-CHECK's stat is
\ rejected here, a FIFO among them opened O_NONBLOCK so the open does not wait.
: A-REGULAR ( ^u8 -- ) {: work:^ :}
   work A-CUR@ work A-STAT-BUF OS-FILE:FSTAT 0<> if E-FS-STAT ERRNO-FAIL then
   work A-STAT-BUF LIBC-MODE@ S-IFMT and S-IFREG <> if E-FS-STAT throw then ;

\ A-VALIDATE checks every component before the first open. Splitting ends each
\ component through FFI:CSTR! inside this call's snapshot, never in the caller's
\ path.
: A-WALK ( str n ^u8 n bool -- )
   {: path:str start:n work:^ parent:n file:bool :}
   start begin dup path STR:LEN < while
      {: at:n :}
      path at A-COMPONENT-END {: stop:n :}
      stop at - path STR:DATA at + PATHZ-CAP at - SPAN:MAKE FFI:CSTR! drop
      path STR:DATA at + stop at - >str {: name:str :}
      stop path STR:LEN = {: last:bool :}
      last file A-FLAGS {: flags:n :}
      work A-CUR@ dup 0 < if drop parent then {: from:n :}
      last file and if work from name A-ENTRY-CHECK then
      work from name flags A-OPEN-NEXT
      stop path STR:LEN < if stop 1 + else stop then
   repeat drop ;

: A-OPEN-RUN ( str ^u8 -- str ^u8 )
   {: src:str work:^ :}
   src work A-SNAPSHOT {: path:^ :}
   path src STR:LEN >str true A-VALIDATE {: start:n :}
   path start src STR:LEN = false A-FLAGS work A-OPEN-BASE
   path src STR:LEN >str start work -1 false A-WALK
   src work ;
: A-OPEN-AT-RUN ( fd str ^u8 bool -- fd str ^u8 bool )
   {: anchor:fd src:str work:^ file:bool :}
   src work A-SNAPSHOT {: path:^ :}
   path src STR:LEN >str false A-VALIDATE {: start:n :}
   path src STR:LEN >str start work anchor FD>N file A-WALK
   file if work A-REGULAR then
   anchor src work file ;

\ The walk's descriptor, its code (0 when it opened) and that code's cause. An
\ opened descriptor leaves the work area first, so cleanup does not close it.
: A-OPEN-AT ( fd str bool -- n n n ) {: anchor:fd src:str file:bool :}
   COMPILE-READS:MISS
   0 CAUSE!
   A-WORK {: work:^ :}
   anchor src work file [: A-OPEN-AT-RUN ;] catch {: code:n :}
   drop drop drop drop
   ERRNO {: cause:n :}
   work A-CUR@ {: opened:n :}
   code 0= if -1 work A-CUR! then
   opened work code cause A-SETTLE ;

\ A TRY word's cause for the walk's code: EINVAL for a rejected path.
: A-TRY-CAUSE ( n n -- n ) {: code:n cause:n :}
   code E-FS-PATH = code E-FFI-NUL = or if EINVAL exit then
   code E-FS-OPEN <> code E-FS-IO <> and code E-FS-STAT <> and if
      cause CAUSE! code throw
   then
   cause ;

: A-READ-STEP ( ^u8 ^u8 n -- n ) {: work:^ dst:^ count:n :}
   begin
      work A-CUR@ dst count A-READ-CALL {: got:n :}
      got 0 >= if got exit then
      FFI:ERRNO dup A-INTERRUPTED = if drop else CAUSE! E-FS-IO throw then
   again ;
\ The bytes read into the room until it fills or read answers 0, and whether
\ read answered 0.
: A-READ-FILL ( ^u8 str -- n bool ) {: work:^ room:str :}
   0 begin dup room STR:LEN < while
      {: done:n :}
      work room STR:DATA done + room STR:LEN done - A-READ-STEP {: got:n :}
      got 0= if done true exit then
      got room STR:LEN done - > if E-FS-IO throw then
      done got +
   repeat false ;
\ The first room is fstat's size and a byte for EOF's probe. A file grown since
\ fills it; each next room is all the read has taken, so the rooms double.
: A-READ-CONTENT ( ^u8 ^VEC:vector<u8> -- ) {: work:^ v:^ :}
   v VEC:COUNT {: base:n :}
   work A-STAT-BUF LIBC-SIZE@ 1 + begin
      {: room:n :}
      v VEC:COUNT {: at:n :}
      work v room VEC:EXTEND SPAN:$ A-READ-FILL {: got:n ended:bool :}
      ended if v at got + VEC:RESIZE exit then
      v VEC:COUNT base -
   again ;
: A-READ-RUN ( fd str ^VEC:vector<u8> ^u8 -- fd str ^VEC:vector<u8> ^u8 )
   {: anchor:fd src:str v:^ work:^ :}
   anchor src work true A-OPEN-AT-RUN drop drop drop drop
   work v A-READ-CONTENT
   anchor src v work ;

\ openat's flags for OPEN-DIR-FOLLOW, without O_NOFOLLOW. Darwin: O_SEARCH
\ (O_EXEC $40000000 with O_DIRECTORY)|O_CLOEXEC, xnu bsd/sys/fcntl.h. Linux:
\ O_PATH|O_DIRECTORY|O_CLOEXEC, include/uapi/asm-generic/fcntl.h; arm64's
\ asm/fcntl.h overrides O_DIRECTORY, x86-64 uses the generic bits.
: A-FOLLOW-FLAGS ( -- n )
   HB-TARGET-MACOS? if $40000000 $100000 or $1000000 or exit then
   HB-TARGET-X86-64? if $200000 $10000 or $80000 or exit then
   $200000 $4000 or $80000 or ;

public
\ A directory the user configured, its path resolved as the kernel resolves
\ it, every link followed; a path inside a tree the program does not trust
\ opens with OPEN-DIR. Search only: the descriptor is the AT words' anchor
\ and the caller's. A failure is E-FS-OPEN with its errno in FS:ERRNO.
: OPEN-DIR-FOLLOW ( str -- fd ) {: src:str :}
   COMPILE-READS:MISS
   AT-CWD src >PATHZ A-FOLLOW-FLAGS 0 OS-FILE:OPEN-AT {: dir:n :}
   dir 0 < if src OPEN-CALL-FAIL then
   dir >FD ;

\ / for an absolute path, . for a relative one; the returned descriptor is the
\ caller's. The AT words borrow their anchor and reject absolute paths. An
\ empty, negative or over-PATH-CAP path and an empty, repeated, trailing, . or
\ .. component throw E-FS-PATH, a NUL E-FFI-NUL (.cache and a..b are
\ ordinary names). A failed syscall leaves its errno in FS:ERRNO, a rejection 0.
: OPEN-DIR ( str -- fd ) {: src:str :}
   COMPILE-READS:MISS
   0 CAUSE!
   A-WORK {: work:^ :}
   src work [: A-OPEN-RUN ;] catch {: code:n :}
   drop drop
   ERRNO {: cause:n :}
   work A-CUR@ {: opened:n :}
   code 0= if -1 work A-CUR! then
   work code cause A-FINISH
   opened >FD ;
: OPEN-DIR-AT ( fd str -- fd )
   false A-OPEN-AT {: opened:n code:n cause:n :}
   cause CAUSE!
   code 0<> if code throw then
   opened >FD ;
\ OPEN-DIR-AT's walk; none where it throws E-FS-OPEN or E-FS-IO, or a rejection
\ with EINVAL. On Linux a symlink component is ENOTDIR (O_DIRECTORY first).
: TRY-OPEN-DIR-AT ( fd str -- option<fd> )
   false A-OPEN-AT {: opened:n code:n cause:n :}
   code 0= if 0 CAUSE! opened >FD OPTION:SOME exit then
   code cause A-TRY-CAUSE CAUSE!
   OPTION:NONE ;
\ Appends the regular file the walk reaches to the vector, read until read
\ answers 0. A file not regular is E-FS-STAT, a failed open or read E-FS-OPEN or
\ E-FS-IO with its errno in FS:ERRNO, a vector that cannot grow its own code;
\ after a throw the vector holds what it held before.
: READ-FILE-AT ( fd str ^VEC:vector<u8> -- )
   {: anchor:fd src:str v:^ :}
   COMPILE-READS:MISS
   0 CAUSE!
   v VEC:COUNT {: old:n :}
   A-WORK {: work:^ :}
   anchor src v work [: A-READ-RUN ;] catch {: code:n :}
   drop drop drop drop
   ERRNO {: cause:n :}
   work code cause A-SETTLE {: failed:n why:n :}
   failed 0<> if v old VEC:RESIZE then
   why CAUSE!
   failed 0<> if failed throw then ;
\ READ-FILE-AT's walk and regular check without the read, with its codes.
: OPEN-FILE-AT ( fd str -- fd )
   true A-OPEN-AT {: opened:n code:n cause:n :}
   cause CAUSE!
   code 0<> if code throw then
   opened >FD ;
\ OPEN-FILE-AT's walk: none where it throws, FS:ERRNO as it sets it (0 for an
\ entry not regular) or EINVAL for a rejection.
: TRY-OPEN-FILE-AT ( fd str -- option<fd> )
   true A-OPEN-AT {: opened:n code:n cause:n :}
   code 0= if 0 CAUSE! opened >FD OPTION:SOME exit then
   code cause A-TRY-CAUSE CAUSE!
   OPTION:NONE ;
: CLOSE-DIR ( fd -- )
   0 CAUSE!
   FD>N OS-FILE:CLOSE-ERRNO 0<> if E-FS-IO ERRNO-FAIL then ;


HB-TARGET-LINUX? [if]
private
EXPORT OS-FILE:NO-REPLACE
PROCESS-SYMBOLS
FUNCTION: A-LINK-CALL linkat ( n ^u8 n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: A-MKDIR-CALL mkdirat ( n ^u8 n -- i32 ) ;FUNCTION

\ Open flags: include/uapi/asm-generic/fcntl.h; arm64's asm/fcntl.h
\ overrides O_DIRECTORY and O_NOFOLLOW.
2 constant A-RDWR
$80000 constant A-CLOEXEC
$200000 constant A-PATH-ONLY                 \ O_PATH
$400000 constant A-TMPFILE                   \ __O_TMPFILE
$1000 constant A-EMPTY-PATH                  \ AT_EMPTY_PATH
: A-NOFOLLOW ( -- n )
   HB-TARGET-X86-64? if $20000 else $8000 then ;
: A-DIRECTORY ( -- n )
   HB-TARGET-X86-64? if $10000 else $4000 then ;
: A-ENTRY-FLAGS ( -- n )
   A-PATH-ONLY A-NOFOLLOW or A-CLOEXEC or ;
\ O_TMPFILE is __O_TMPFILE with O_DIRECTORY, and needs write access.
: A-TEMP-FLAGS ( -- n )
   A-TMPFILE A-DIRECTORY or A-RDWR or A-NOFOLLOW or A-CLOEXEC or ;

: A-NAME? ( str -- bool ) {: name:str :}
   name STR:LEN 0 <= name STR:LEN PATH-CAP > or if false exit then
   name 0 A-COMPONENT-END name STR:LEN <> if false exit then
   name NUL-AT name STR:LEN <> if false exit then
   name STR:DATA 0 name STR:LEN A-COMPONENT? ;

: A-REJECT ( -- ) EINVAL CAUSE! ;
: A-DONE ( n -- bool )
   0= if 0 CAUSE! true exit then
   FFI:ERRNO CAUSE! false ;
: A-OPENED ( n -- option<fd> ) {: rc:n :}
   rc 0 < if FFI:ERRNO CAUSE! OPTION:NONE exit then
   0 CAUSE! rc >FD OPTION:SOME ;

: A-OPEN-NAME ( fd str n -- option<fd> )
   {: dir:fd name:str flags:n :}
   COMPILE-READS:MISS
   name A-NAME? 0= if A-REJECT OPTION:NONE exit then
   dir FD>N name >PATHZ flags 0 OS-FILE:OPEN-AT A-OPENED ;

: A-DIGIT-COUNT ( n -- n )
   1 swap begin dup 9 > while 10 / swap 1+ swap repeat drop ;
\ The decimal digits of n >= 0 at the address; answers their count.
: A-DIGITS ( n ^u8 -- n ) {: v:n dst:^ :}
   v A-DIGIT-COUNT {: du:n :}
   v du begin dup 0 > while
      1- over 10 mod STR:ZERO + over dst + c!  swap 10 / swap
   repeat 2drop du ;
\ A negative n keeps its sign, so /proc/self/fd answers ENOENT for it.
: A-SIGNED ( n ^u8 -- n ) {: v:n dst:^ :}
   v 0 >= if v dst A-DIGITS exit then
   $2D dst c!  v negate dst 1+ A-DIGITS 1+ ;
: A-UNLINK ( fd str n -- bool ) {: dir:fd name:str flags:n :}
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >PATHZ flags OS-FILE:UNLINK-AT A-DONE ;

: A-RENAME ( fd str fd str n -- bool )
   {: from:fd src:str to:fd dst:str flags:n :}
   src A-NAME? dst A-NAME? and 0= if A-REJECT false exit then
   from FD>N src >PATHZ to FD>N dst >PATHZ2 flags
   OS-FILE:RENAMEAT2 A-DONE ;

public
\ Descriptors are borrowed; opens add O_NOFOLLOW|O_CLOEXEC. A name empty, . or
\ .., over PATH-CAP, or with / or NUL is EINVAL. FS:ERRNO: the errno, else 0.

\ An existing file, O_RDWR|O_NONBLOCK, a symlink ELOOP; nothing is created.
: TRY-OPEN-WRITE-AT ( fd str -- option<fd> )
   A-FILE-FLAGS A-RDWR or A-OPEN-NAME ;
\ O_PATH: any kind of entry, a symlink itself included, pinning its inode.
: TRY-OPEN-ENTRY-AT ( fd str -- option<fd> )
   A-ENTRY-FLAGS A-OPEN-NAME ;
\ /proc/self/fd/<fd>, NUL-terminated, until this task's FS builds a path.
\ No FMT word renders the fd: FMT's number buffer may hold the caller's text.
: FD-LINKZ ( fd -- ^u8 )
   PATHZ-BUF SPAN:$ STR:DATA {: z:^ :}
   s" /proc/self/fd/" {: prefix:str :}
   prefix STR:DATA z prefix STR:LEN BYTE-COPY
   FD>N z prefix STR:LEN + A-SIGNED {: du:n :}
   0 z prefix STR:LEN du + + c!  z ;
\ The text of /proc/self/fd/<fd>: the path, " (deleted)" after it once unlinked.
\ readlink cuts silently, so a count that fills the span is E-FS-CAPACITY.
: FD-PATH ( fd SPAN:span<u8> -- n ) {: file:fd buf :}
   COMPILE-READS:MISS
   buf SPAN:LEN 1 < if CAUSE-CLEAR E-FS-CAPACITY throw then
   file FD-LINKZ buf readlink {: got:n :}
   got 0 < if E-FS-STAT throw then
   got buf SPAN:LEN >= if CAUSE-CLEAR E-FS-CAPACITY throw then
   CAUSE-CLEAR got ;
\ An unnamed regular file of mode 0600 in the directory, which TRY-LINK-AT
\ names. A failure is E-FS-OPEN with its errno in FS:ERRNO.
: TEMP-AT ( fd -- fd ) {: dir:fd :}
   dir FD>N S\" .\z" STR:DATA A-TEMP-FLAGS MODE-PRIVATE-FILE OS-FILE:OPEN-AT
   dup 0 < if drop TEMP-AT-FAIL then
   0 CAUSE! >FD ;
\ Names the open file in the directory; an existing name is EEXIST.
: TRY-LINK-AT ( fd fd str -- bool ) {: file:fd dir:fd name:str :}
   name A-NAME? 0= if A-REJECT false exit then
   file FD>N S\" \z" STR:DATA dir FD>N name >PATHZ
   A-EMPTY-PATH A-LINK-CALL A-DONE ;
\ Source then target; an existing target is replaced.
: TRY-RENAME-AT ( fd str fd str -- bool )
   0 A-RENAME ;
\ An existing target is EEXIST, both entries kept.
: TRY-RENAME-NEW-AT ( fd str fd str -- bool )
   NO-REPLACE A-RENAME ;
: TRY-REMOVE-FILE-AT ( fd str -- bool )
   0 A-UNLINK ;
\ An empty directory.
: TRY-REMOVE-DIR-AT ( fd str -- bool )
   AT-REMOVEDIR A-UNLINK ;
\ The last n is the new directory's mode, before the umask.
: TRY-MAKE-DIR-AT ( fd str n -- bool ) {: dir:fd name:str mode:n :}
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >PATHZ mode A-MKDIR-CALL A-DONE ;
\ The entry itself, never a symlink's target, into the buffer STAT-MODE@
\ and the rest read.
: TRY-STAT-AT ( fd str -- bool ) {: dir:fd name:str :}
   COMPILE-READS:MISS
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >PATHZ STAT-BUF AT-NOFOLLOW OS-FILE:STAT-AT
   A-DONE dup if LIBC>STAT then ;
[then]

;package
