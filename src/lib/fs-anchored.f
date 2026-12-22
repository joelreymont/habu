\ fs-anchored.f - descriptor-anchored lookup; the stat, removal and new-name
\ rename of one name under a directory descriptor; on Linux also its other
\ opens, links, renames, removals and directories, and the path an open
\ descriptor names; a temp file with no name. A walk owns its task's work area
\ and two fds. Each component opens relative to the live parent with
\ O_NOFOLLOW (directories also O_DIRECTORY), so a replaced symlink cannot redirect a lookup and an
\ open directory stays the anchor across a rename. The walk does not prove
\ the anchor is the intended root, nor guard a lookup against cross-root
\ renames, hard links, mounts or content changes.
\ Programs outside this tree call its public words.
\ STORAGE CLASS. CALLER-OWNED: every descriptor answered is the caller's.
\ TASK-LOCAL: a walk's work area, a TASK:+USERS slot apart from every band a
\ caller's path may live in; a name's NUL copy and TRY-STAT-AT's stat, in
\ fs.f's band.
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/fs-mutate.f
require src/core/compile-reads.f
require src/lib/task.f
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/reason.f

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
A-WORK-BYTES TASK:+USERS A-WORK-SLOT u8
4 constant A-INTERRUPTED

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
   0 A-WORK-SLOT {: work:^ :}
   -1 work A-CUR! -1 work A-NEXT!
   work ;

\ The close's errno, 0 when it closed.
: A-CLOSE ( n -- n )
   OS-FILE:CLOSE-ERRNO 0= if 0 exit then
   OS-FILE:ERRNO ;
\ close(2) can have retired a descriptor even on failure. Clear its slot first.
: A-CLOSE-SLOT ( ^u8 n -- n ) {: work:^ idx:n :}
   work idx A-SLOT @ {: file:n :}
   file 0 < if 0 exit then
   -1 work idx A-SLOT !
   file A-CLOSE ;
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
\ Throws the caught code on: a walk that succeeded leaves nothing open, so
\ cleanup's close can fail only beside a caught code.
: A-FINISH ( ^u8 n n -- ) {: work:^ caught:n why:n :}
   work caught why A-SETTLE nip CAUSE!
   caught 0<> if caught throw then ;

: A-SNAPSHOT ( str ^u8 -- ^u8 )
   {: src:str work:^ :}
   s" the path" src STR:LEN EMPTY-CHECK
   s" the path" src STR:LEN PATH-CAP E-FS-PATH CAP-CHECK
   work A-PATH-BUF {: dst:^ :}
   src dst PATHZ-CAP SPAN:MAKE FFI:CSTR ;
: A-COMPONENT-END ( str n -- n ) {: path:str at:n :}
   at begin dup path STR:LEN < while
      path STR:DATA over + c@ SEPARATOR? if exit then
      1+
   repeat ;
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
\ E-FS-PATH, FS:ERRNO 0, for path's bytes from up to stop that are no name.
: A-COMPONENT-OK ( ^u8 n n -- ) {: path:^ from:n stop:n :}
   path from stop A-COMPONENT? if exit then
   CAUSE-CLEAR  REASON:OPEN  s" the path's component " REASON:APPEND
   path from + stop from - >str false REASON:QUOTE
   s"  at byte " REASON:APPEND  from APPEND-INT
   s"  is empty, . or .." REASON:APPEND
   HB-TARGET-WINDOWS? if s" , or holds :" REASON:APPEND then
   E-FS-PATH REASON:STOP ;
\ E-FS-PATH, FS:ERRNO 0: "the path `PATH` WHY".
: A-PATH-STOP ( str str -- ) {: path:str why:str :}
   CAUSE-CLEAR  REASON:OPEN  s" the path " REASON:APPEND
   path false REASON:QUOTE  why REASON:APPEND
   E-FS-PATH REASON:STOP ;
: A-VALIDATE ( str bool -- n )
   {: path:str base:bool :}
   path PATH-ROOT-END {: start:n :}
   start 0<> base 0= and if
      path s"  starts at a root, which an AT word rejects"
      A-PATH-STOP
   then
   base if
      start path STR:LEN = if start exit then
      path STR:LEN 1 = path STR:DATA c@ DOT = and if 1 exit then
   then
   start begin dup path STR:LEN < while
      {: at:n :}
      path at A-COMPONENT-END {: stop:n :}
      path STR:DATA at stop A-COMPONENT-OK
      stop path STR:LEN < if stop 1 + else stop then
   repeat
   drop
   path STR:DATA path STR:LEN 1 - + c@ SEPARATOR? if
      path s"  ends in a separator" A-PATH-STOP
   then
   start ;

\ A directory the walk passes through needs search permission only, as
\ the kernel's own lookup does.
: A-FLAGS ( bool bool -- n ) {: last:bool file:bool :}
   last 0= if SEARCH-DIR-FLAGS exit then
   file if OS-FILE:READ-NOFOLLOW-FLAGS exit then
   OPEN-DIR-FLAGS ;

: A-OPEN-BASE ( str n ^u8 -- ) {: path:str flags:n work:^ :}
   path STR:DATA path PATH-ROOT-END >str {: root:str :}
   root STR:LEN 0= if s" ." else root then {: base:str :}
   AT-CWD base >CALL-PATHZ flags 0 OS-FILE:OPEN-AT
   dup 0 < if drop base OPEN-CALL-FAIL then
   work A-CUR! ;

\ The component's NUL follows its bytes.
: A-OPEN-NEXT ( ^u8 n str n -- ) {: work:^ parent:n name:str flags:n :}
   parent name STR:DATA flags 0 OS-FILE:OPEN-AT
   dup 0 < if drop name OPEN-AT-FAIL then
   work A-NEXT!
   work A-CUR-CELL A-CLOSE-SLOT {: closed:n :}
   closed 0<> if closed E-FS-IO ERRNO-STOP then
   work A-NEXT@ work A-CUR!
   -1 work A-NEXT! ;

\ A file walk states its last entry before opening it: a FIFO or device open
\ acts on it and a socket's errno differs by platform. A symlink opens to ELOOP.
: A-ENTRY-CHECK ( ^u8 n str -- ) {: work:^ parent:n name:str :}
   parent name STR:DATA work A-STAT-BUF AT-NOFOLLOW OS-FILE:STAT-AT
   0<> if name OPEN-AT-FAIL then
   work A-STAT-BUF LIBC-MODE@ S-IFMT and {: kind:n :}
   kind S-IFREG = kind S-IFLNK = or if exit then
   CAUSE-CLEAR  REASON:OPEN  name false REASON:QUOTE
   s"  is neither a regular file nor a symbolic link" REASON:APPEND
   E-FS-STAT REASON:STOP ;
\ The opened file's own type: an entry swapped in after A-ENTRY-CHECK's stat is
\ rejected here, a FIFO among them opened O_NONBLOCK so the open does not wait.
: A-REGULAR ( str ^u8 -- ) {: path:str work:^ :}
   work A-CUR@ work A-STAT-BUF OS-FILE:FSTAT 0<> if E-FS-STAT ERRNO-FAIL then
   work A-STAT-BUF LIBC-MODE@ S-IFMT and S-IFREG = if exit then
   CAUSE-CLEAR  REASON:OPEN  s" the file opened at " REASON:APPEND
   path false REASON:QUOTE
   s"  is not a regular file" REASON:APPEND
   E-FS-STAT REASON:STOP ;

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
   path src STR:LEN >str start src STR:LEN = false A-FLAGS work A-OPEN-BASE
   path src STR:LEN >str start work -1 false A-WALK
   src work ;
: A-OPEN-AT-RUN ( fd str ^u8 bool -- fd str ^u8 bool )
   {: anchor:fd src:str work:^ file:bool :}
   src work A-SNAPSHOT {: path:^ :}
   path src STR:LEN >str false A-VALIDATE {: start:n :}
   path src STR:LEN >str start work anchor FD>N file A-WALK
   file if src work A-REGULAR then
   anchor src work file ;

\ Whether a TRY word answers none for the walk's code.
: A-TRY-CODE? ( n -- bool ) {: code:n :}
   code E-FS-PATH = code E-FFI-NUL = or code E-FS-OPEN = or
   code E-FS-IO = or code E-FS-STAT = or ;

\ The walk's descriptor, code and cause; a failure is thrown unless try and
\ A-TRY-CODE? hold; an opened one leaves the work area so cleanup keeps it.
: A-OPEN-AT ( fd str bool bool -- n n n )
   {: anchor:fd src:str file:bool try:bool :}
   COMPILE-READS:MISS
   0 CAUSE!
   A-WORK {: work:^ :}
   anchor src work file [: A-OPEN-AT-RUN ;] catch {: code:n :}
   drop drop drop drop
   ERRNO {: cause:n :}
   work A-CUR@ {: opened:n :}
   code 0= if -1 work A-CUR! then
   opened work code cause A-SETTLE
   code 0<> try code A-TRY-CODE? and 0= and if
      cause CAUSE! code throw
   then ;

\ A TRY word's cause for the walk's code: EINVAL for a rejected path.
: A-TRY-CAUSE ( n n -- n ) {: code:n cause:n :}
   code E-FS-PATH = code E-FFI-NUL = or if EINVAL exit then
   cause ;

: A-READ-STEP ( n ^u8 n n -- n ) {: file:n dst:^ count:n off:n :}
   begin
      file dst count off OS-FILE:PREAD {: got:n :}
      got 0 >= if got exit then
      OS-FILE:ERRNO dup A-INTERRUPTED = if drop else E-FS-IO ERRNO-STOP then
   again ;
\ The bytes read from file n1 into the room, which starts at the file's offset
\ n2, until it fills or read answers 0, and whether read answered 0.
: A-READ-FILL ( n str n -- n bool ) {: file:n room:str from:n :}
   0 begin dup room STR:LEN < while
      {: done:n :}
      file room STR:DATA done + room STR:LEN done - from done + A-READ-STEP
      {: got:n :}
      got 0= if done true exit then
      got room STR:LEN done - > if
         s" pread" got room STR:LEN done - PAST
      then
      done got +
   repeat false ;
\ File n1 appended to the vector, the first room n2 bytes. A file grown since
\ fills it; each next room is all the read has taken, so the rooms double.
: A-READ-CONTENT ( n ^VEC:vector<u8> n -- ) {: file:n v:^ first:n :}
   v VEC:COUNT {: base:n :}
   first begin
      {: room:n :}
      v VEC:COUNT {: at:n :}
      file v room VEC:EXTEND-N SPAN:$ at base - A-READ-FILL {: got:n ended:bool :}
      ended if v at got + VEC:RESIZE-N exit then
      v VEC:COUNT base -
   again ;
\ A-READ-CONTENT, then file n1 closed whatever it answers. The descriptor is a
\ local, out of the work area: the vector's allocator may make an FS call that
\ walks. A throw leaves the vector's count as it was.
: A-READ-CLOSE ( n ^VEC:vector<u8> n -- ) {: file:n v:^ first:n :}
   v VEC:COUNT {: old:n :}
   [: file v first A-READ-CONTENT ;] catch {: code:n :}
   ERRNO {: cause:n :}
   file A-CLOSE {: closing:n :}
   code 0= closing 0= and if 0 CAUSE! exit then
   v old VEC:RESIZE-N
   code 0<> if cause CAUSE!  code throw then
   closing E-FS-IO ERRNO-STOP ;

public
\ A directory the user configured, its path resolved as the kernel resolves
\ it, every link followed; a path inside a tree the program does not trust
\ opens with OPEN-DIR. Search only: the descriptor is the AT words' anchor
\ and the caller's. A failure is E-FS-OPEN with its errno in FS:ERRNO.
: OPEN-DIR-FOLLOW ( str -- fd ) {: src:str :}
   COMPILE-READS:MISS
   AT-CWD src >CALL-PATHZ OS-FILE:FOLLOW-DIR-FLAGS 0 OS-FILE:OPEN-AT {: dir:n :}
   dir 0 < if src OPEN-CALL-FAIL then
   dir >FD ;

\ E-FS-PATH, FS:ERRNO 0: a path empty or over PATH-CAP; a component empty, .
\ or .., or on Windows holding :; a root given to an AT word. A NUL: E-FFI-NUL.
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
   false false A-OPEN-AT CAUSE! drop >FD ;
\ OPEN-DIR-AT's walk; none where it throws E-FS-OPEN or E-FS-IO, or a rejection
\ with EINVAL. On Linux a symlink component is ENOTDIR (O_DIRECTORY first).
: TRY-OPEN-DIR-AT ( fd str -- option<fd> )
   false true A-OPEN-AT {: opened:n code:n cause:n :}
   code 0= if 0 CAUSE! opened >FD OPTION:SOME exit then
   code cause A-TRY-CAUSE CAUSE!
   OPTION:NONE ;
\ Appends the regular file the walk reaches to the vector, read until read
\ answers 0. A file not regular is E-FS-STAT, a failed open or read E-FS-OPEN or
\ E-FS-IO with its errno in FS:ERRNO, a vector that cannot grow its own code;
\ after a throw the vector holds what it held before.
: READ-FILE-AT ( fd str ^VEC:vector<u8> -- )
   {: anchor:fd src:str v:^ :}
   anchor src true false A-OPEN-AT 2drop {: file:n :}
   \ The walk's A-REGULAR left the file's fstat in the work area.
   0 A-WORK-SLOT A-STAT-BUF LIBC-SIZE@ 1 + {: first:n :}
   file v first A-READ-CLOSE ;
\ READ-FILE-AT's walk and regular check without the read, with its codes.
: OPEN-FILE-AT ( fd str -- fd )
   true false A-OPEN-AT CAUSE! drop >FD ;
\ OPEN-FILE-AT's walk: none where it throws, FS:ERRNO as it sets it (0 for an
\ entry not regular) or EINVAL for a rejection.
: TRY-OPEN-FILE-AT ( fd str -- option<fd> )
   true true A-OPEN-AT {: opened:n code:n cause:n :}
   code 0= if 0 CAUSE! opened >FD OPTION:SOME exit then
   code cause A-TRY-CAUSE CAUSE!
   OPTION:NONE ;
: CLOSE-DIR ( fd -- )
   0 CAUSE!
   FD>N OS-FILE:CLOSE-ERRNO 0<> if E-FS-IO ERRNO-FAIL then ;

private
: A-NAME? ( str -- bool ) {: name:str :}
   name STR:LEN 0= name STR:LEN PATH-CAP > or if false exit then
   name 0 A-COMPONENT-END name STR:LEN <> if false exit then
   name NUL-AT name STR:LEN <> if false exit then
   name STR:DATA 0 name STR:LEN A-COMPONENT? ;

: A-REJECT ( -- ) EINVAL CAUSE! ;
: A-DONE ( n -- bool )
   0= if 0 CAUSE! true exit then
   OS-FILE:ERRNO CAUSE! false ;

: A-UNLINK ( fd str n -- bool ) {: dir:fd name:str flags:n :}
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >CALL-PATHZ flags OS-FILE:UNLINK-AT A-DONE ;

: A-RENAME ( fd str fd str bool -- bool )
   {: from:fd src:str to:fd dst:str replace:bool :}
   src A-NAME? dst A-NAME? and 0= if A-REJECT false exit then
   from FD>N src >CALL-PATHZ to FD>N dst >PATHZ2
   replace if OS-FILE:RENAME-AT else OS-FILE:RENAME-AT-NOREPLACE then A-DONE ;

public
\ Borrowed descriptors; FS:ERRNO is the errno, else 0. EINVAL: a name empty, .
\ or .., over PATH-CAP, or holding a separator, a NUL or on Windows a :.

\ Source, then target. An existing target is EEXIST, both entries kept.
: TRY-RENAME-NEW-AT ( fd str fd str -- bool )
   false A-RENAME ;
: TRY-REMOVE-FILE-AT ( fd str -- bool )
   0 A-UNLINK ;
\ The entry itself, never a symlink's target, into the buffer STAT-MODE@
\ and the rest read.
: TRY-STAT-AT ( fd str -- bool ) {: dir:fd name:str :}
   COMPILE-READS:MISS
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >CALL-PATHZ STAT-BUF AT-NOFOLLOW OS-FILE:STAT-AT
   A-DONE dup if LIBC>STAT then ;

HB-TARGET-LINUX? [if]
private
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
\ One architecture's bits, which a cross-build's build machine need not share.
target
: A-NOFOLLOW ( -- n )
   HB-TARGET-X86-64? if $20000 else $8000 then ;
: A-DIRECTORY ( -- n )
   HB-TARGET-X86-64? if $10000 else $4000 then ;

host
: A-ENTRY-FLAGS ( -- n )
   A-PATH-ONLY A-NOFOLLOW or A-CLOEXEC or ;
\ O_TMPFILE is __O_TMPFILE with O_DIRECTORY, and needs write access.
: A-TEMP-FLAGS ( -- n )
   A-TMPFILE A-DIRECTORY or A-RDWR or A-NOFOLLOW or A-CLOEXEC or ;

: A-OPENED ( n -- option<fd> ) {: rc:n :}
   rc 0 < if FFI:ERRNO CAUSE! OPTION:NONE exit then
   0 CAUSE! rc >FD OPTION:SOME ;

: A-OPEN-NAME ( fd str n -- option<fd> )
   {: dir:fd name:str flags:n :}
   COMPILE-READS:MISS
   name A-NAME? 0= if A-REJECT OPTION:NONE exit then
   dir FD>N name >CALL-PATHZ flags 0 OS-FILE:OPEN-AT A-OPENED ;

: A-DIGIT-COUNT ( n -- n )
   1 swap begin dup 9 > while 10 / swap 1+ swap repeat drop ;
\ The decimal digits of n >= 0 at the address; answers their count.
: A-DIGITS ( n ^u8 -- n ) {: v:n dst:^ :}
   v A-DIGIT-COUNT {: du:n :}
   v du begin dup 0 > while
      1- over 10 mod STR:ZERO + >U8 over dst + c!  swap 10 / swap
   repeat 2drop du ;
\ A negative n keeps its sign, so /proc/self/fd answers ENOENT for it.
: A-SIGNED ( n ^u8 -- n ) {: v:n dst:^ :}
   v 0 >= if v dst A-DIGITS exit then
   $2D dst c!  v negate dst 1+ A-DIGITS 1+ ;

public
\ Opens add O_NOFOLLOW|O_CLOEXEC.

\ An existing file, O_RDWR|O_NONBLOCK, a symlink ELOOP; nothing is created.
: TRY-OPEN-WRITE-AT ( fd str -- option<fd> )
   OS-FILE:READ-NOFOLLOW-FLAGS A-RDWR or A-OPEN-NAME ;
\ O_PATH: any kind of entry, a symlink itself included, pinning its inode.
: TRY-OPEN-ENTRY-AT ( fd str -- option<fd> )
   A-ENTRY-FLAGS A-OPEN-NAME ;
private
\ /proc/self/fd/<fd>, NUL-terminated, written at z.
\ No FMT word renders the fd: FMT's number buffer may hold the caller's text.
: LINKZ-AT ( fd ^u8 -- ^u8 ) {: file:fd z:^ :}
   s" /proc/self/fd/" {: prefix:str :}
   prefix STR:DATA z prefix STR:LEN BYTE-COPY
   file FD>N z prefix STR:LEN + A-SIGNED {: du:n :}
   0 z prefix STR:LEN du + + c!  z ;
public
\ /proc/self/fd/<fd>, NUL-terminated, valid until this task's next FD-LINKZ.
: FD-LINKZ ( fd -- ^u8 )
   LINKZ-BUF LINKZ-AT ;
\ The text of /proc/self/fd/<fd>: the path, " (deleted)" after it once unlinked.
\ readlink cuts silently, so a count that fills the span is E-FS-CAPACITY.
: FD-PATH ( fd SPAN:span<u8> -- n ) {: file:fd buf :}
   COMPILE-READS:MISS
   buf SPAN:LEN 1 < if
      CAUSE-CLEAR
      s" the buffer for the descriptor's path is empty"
      E-FS-CAPACITY REASON:THROW
   then
   file PATHZ-BUF SPAN:$ STR:DATA LINKZ-AT buf readlink {: got:n :}
   got 0 < if ERRNO E-FS-STAT ERRNO-STOP then
   got buf SPAN:LEN >= if
      PATHZ-BUF SPAN:$ {: z:str :}
      z STR:DATA z NUL-AT >str buf SPAN:LEN LINK-FILLS
   then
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
   file FD>N S\" \z" STR:DATA dir FD>N name >CALL-PATHZ
   A-EMPTY-PATH A-LINK-CALL A-DONE ;
\ An existing target is replaced.
: TRY-RENAME-AT ( fd str fd str -- bool )
   true A-RENAME ;
\ An empty directory.
: TRY-REMOVE-DIR-AT ( fd str -- bool )
   AT-REMOVEDIR A-UNLINK ;
\ The last n is the new directory's mode, before the umask.
: TRY-MAKE-DIR-AT ( fd str n -- bool ) {: dir:fd name:str mode:n :}
   name A-NAME? 0= if A-REJECT false exit then
   dir FD>N name >CALL-PATHZ mode A-MKDIR-CALL A-DONE ;
[then]

private
\ FS:MKTEMP's `<prefix>-<digits>`, unlinked at once: a process killed between
\ the two leaves it.
: TEMP-UNLINKED ( str -- fd ) {: prefix:str :}
   prefix TMP-PATH-BUF MKTEMP-INTO {: path:str file:fd :}
   path >CALL-PATHZ OS-FILE:UNLINK 0 < if
      ERRNO {: cause:n :}
      file FD>N OS-FILE:CLOSE
      s" remove" path cause E-FS-IO CANNOT-STOP
   then
   file ;

HB-TARGET-LINUX? [if]
95 constant A-EOPNOTSUPP                \ include/uapi/asm-generic/errno.h
\ The root's unnamed file; none where its filesystem has no O_TMPFILE (NFS,
\ CIFS). Opened by path, with no directory descriptor a later open could start
\ at, so a compile records no read: its bytes are only those its caller writes.
: TEMP-UNNAMED ( str -- option<fd> ) {: root:str :}
   AT-CWD root >CALL-PATHZ A-TEMP-FLAGS MODE-PRIVATE-FILE OS-FILE:OPEN-AT
   {: file:n :}
   file 0 < if
      OS-FILE:ERRNO A-EOPNOTSUPP = if OPTION:NONE exit then
      root SIBLING-AT-FAIL
   then
   0 CAUSE! file >FD OPTION:SOME ;
[then]

public
\ A new regular file of mode 0600 in the temp root, with FS:MKTEMP's checks and
\ codes, read and written through the answer, the caller's, and gone with its
\ last descriptor. On Linux it never has a name (O_TMPFILE), so it goes however
\ the process ends; where the root's filesystem has no O_TMPFILE, and off
\ Linux, FS:MKTEMP makes it and it is unlinked at once, so a process killed
\ between the two leaves `<prefix>-<digits>`.
HB-TARGET-LINUX? [if]
: TEMP-FILE ( str -- fd ) {: prefix:str :}
   prefix STR:LEN TEMP-ROOT TEMP-UNNAMED
   MATCH option
      some OF ENDOF
      none OF prefix TEMP-UNLINKED ENDOF
   ;MATCH ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEMP-FILE ( str -- fd ) TEMP-UNLINKED ;
[then]

;package
