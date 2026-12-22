\ engine-id.f - the running program's path, OWN-PATH, as the kernel reports
\ it, and the running engine's stamp, KEY$. KEY$ is decimal
\ `<inode>-<mtime seconds>.<nanoseconds>-<size>` (on Windows the file index
\ and the last write time), read by fstat from a descriptor bound to the
\ running image (/proc/self/exe on Linux; on macOS one whose vnode matches the
\ main executable's mapped vnode; on Windows a handle, sharing read, write and
\ delete, that the image's mapping shows is its file), never from the pathname,
\ which another file can take. PATH-KEY$ forms the same text for the regular
\ file at a path. The stamp names the file and its contents' time, never its
\ change time or its device, whose number a boot, a remount or a WSL start
\ changes: a hard link (perf's build-id cache, an engine linked into bin/), a
\ chmod or a rename leaves it, and another file put at the path, a new build
\ renamed in or a copy, changes it. The inode is unsigned and the time signed.
\ A stamp is at most 64 bytes, the room a memory profile's header keeps for it;
\ a longer one is E-ENGINE-KEY.
\ OWN-PATH and KEY$ each cache one text, which any thread may ask for first. The
\ cache is a cell, null until an atomic-cas sets it, once, to a finished text. A
\ caller that finds null makes the text in storage of its own, and frees it when
\ its fill throws or another caller's text is there first. No caller waits for
\ another, and a child forked at any point finds null or a finished text.
\ The storage is BLOCK-HEAP's, not libc's, whose lock a raw fork can leave held.
\ STORAGE CLASS. PROCESS-WIDE: both cells, which a build leaves out, their texts,
\ never freed, and PATH-KEY, for one PATH-KEY$ caller at a time.

require src/core/block-heap.f
require src/lib/error.f
require src/lib/string.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/os-file.f
require src/lib/os-process.f

package ENGINE-ID

PATH-CAP 1 + constant OWN-PATH-CAP

\ A text is a block: its length in the first cell, then its bytes.
TYPED-VARIABLE PATH-TEXT ^u8 SCRATCH-ONLY
TYPED-VARIABLE KEY-TEXT ^u8 SCRATCH-ONLY

: TEXT$ ( ^u8 -- str ) {: text:^ :}
   text CELL +  text CELL-VIEW @  >str ;

\ A text of at most n bytes, which the fill writes and answers the length of.
: FILLED ( n [ ^u8 -- n ] -- ^u8 ) {: cap:n fill :}
   cap CELL + BLOCK-HEAP:TAKE {: mine:^ :}
   [: mine CELL + fill execute  mine CELL-VIEW ! ;] catch {: code:n :}
   code 0<> if mine BLOCK-HEAP:FREE code throw then
   mine ;

\ The text the cell holds from now on; the given one is freed when not it.
: PUBLISH ( ^u8 ^^u8 -- ^u8 ) {: mine:^ cell:^ :}
   NULL-PTR mine cell atomic-cas {: was:^ :}
   was NULL-PTR = if mine exit then
   mine BLOCK-HEAP:FREE
   was ;

: CACHED ( n [ ^u8 -- n ] ^^u8 -- str ) {: cap:n fill cell:^ :}
   cell atomic@ {: found:^ :}
   found NULL-PTR <> if found TEXT$ exit then
   cap fill FILLED cell PUBLISH TEXT$ ;

\ A count of OWN-PATH-CAP is a pathname longer than PATH-CAP.
: PATH-FILL ( ^u8 -- n )
   OWN-PATH-CAP OS-PROCESS:OWN-PATH {: u:n :}
   u 0 <= u OWN-PATH-CAP >= or if E-ENGINE-PATH throw then
   u ;

public

\ Throws E-ENGINE-PATH where the OS will not report the pathname (a sandbox, no
\ /proc) or it is longer than PATH-CAP.
: OWN-PATH ( -- str )
   OWN-PATH-CAP [: PATH-FILL ;] PATH-TEXT CACHED ;

private

: OPEN-OWN ( -- n ) OWN-PATH FS:>PATHZ OS-FILE:OPEN-RD ;

HB-TARGET-WINDOWS? [if]
: OPEN-RUNNING ( -- n ) OPEN-OWN ;

: VERIFY-RUNNING ( n -- )
   OS-PROCESS:IMAGE? 0= if E-ENGINE-KEY throw then ;
[then]

HB-TARGET-WINDOWS? 0= [if]
\ sys/proc_info.h in the local macOS SDK: PROC_PIDREGIONPATHINFO returns a
\ proc_regionwithpathinfo (1272 bytes), with prp_vip.vip_vi.vi_stat dev/ino at
\ offsets 96/104. PROC_PIDFDVNODEINFO returns a vnode_fdinfo (176 bytes), with
\ pvi.vi_stat dev/ino at 24/32. The same SDK probe verified both full returns
\ and equal identities for the running executable and its opened descriptor.
8 constant EID-PROC-REGION
1 constant EID-PROC-FD-VNODE
1272 constant EID-REGION-BYTES
176 constant EID-FD-BYTES
96 constant EID-REGION-DEV
104 constant EID-REGION-INO
24 constant EID-FD-DEV
32 constant EID-FD-INO

STRUCTURE vnodes DERIVE addr
   BUFFER mapped EID-REGION-BYTES
   BUFFER opened EID-FD-BYTES
;STRUCTURE

: OPEN-RUNNING ( -- n )
   HB-TARGET-LINUX? if
      OS-PROCESS:PROC-SELF-EXE OS-FILE:OPEN-RD exit
   then
   HB-TARGET-MACOS? if OPEN-OWN exit then
   E-ENGINE-KEY throw ;

: SAME-VNODE ( n ^vnodes -- ) {: fd:n v:^ :}
   v VNODES-MAPPED {: mapped :}
   v VNODES-OPENED {: opened :}
   OS-PROCESS:MAIN-HEADER {: header:n :}
   header 0= if E-ENGINE-KEY throw then
   getpid EID-PROC-REGION header mapped 0 SPAN:AT EID-REGION-BYTES
   OS-PROCESS:MAPPED-INFO
   EID-REGION-BYTES <> if E-ENGINE-KEY throw then
   getpid fd EID-PROC-FD-VNODE opened 0 SPAN:AT EID-FD-BYTES
   OS-PROCESS:OPENED-INFO
   EID-FD-BYTES <> if E-ENGINE-KEY throw then
   mapped EID-REGION-DEV SPAN:AT LE:U32@
   opened EID-FD-DEV SPAN:AT LE:U32@ =
   mapped EID-REGION-INO SPAN:AT LE:U64@
   opened EID-FD-INO SPAN:AT LE:U64@ = and
   0= if E-ENGINE-KEY throw then ;

: VERIFY-MACOS ( n -- )
   [type] vnodes [: SAME-VNODE ;] MEM:WITH-RECORD ;

: VERIFY-RUNNING ( n -- )
   HB-TARGET-MACOS? if VERIFY-MACOS else drop then ;
[then]

64 constant EID-KEY-LEN

\ Appends the text at the offset in a buffer of EID-KEY-LEN bytes; answers the
\ offset past it. Text past the buffer's end is E-ENGINE-KEY.
: TEXT+ ( ^u8 n str -- n ) {: dst:^u8 at:n text:str :}
   at text STR:LEN + EID-KEY-LEN > if E-ENGINE-KEY throw then
   text STR:DATA dst at + text STR:LEN BYTE-COPY
   at text STR:LEN + ;

\ Appends the byte, then the number in decimal without padding, with a sign
\ when negative.
: SIGNED+ ( ^u8 n n n -- n ) {: dst:^u8 at:n sep:n v:n :}
   at EID-KEY-LEN >= if E-ENGINE-KEY throw then
   sep >U8 dst at + c!
   dst at 1+ v FMT:INT$ TEXT+ ;

\ `<inode>-<sec>.<ns>-<size>` from the fstat in FS's STAT-BUF into the buffer,
\ EID-KEY-LEN bytes; answers its length.
: FORM ( ^u8 -- n ) {: dst:^u8 :}
   dst 0 FS:STAT-INO@ REJECTION:DIGITS TEXT+ {: a:n :}
   dst a $2D FS:STAT-MTIME-SEC@ SIGNED+ {: b:n :}
   dst b $2E FS:STAT-MTIME-NS@ SIGNED+ {: c:n :}
   dst c $2D FS:STAT-SIZE@ SIGNED+ ;

: STAMP-RUNNING ( n ^u8 -- n ) {: fd:n dst:^ :}
   fd VERIFY-RUNNING
   fd >FD FS:FD-STAT dst FORM ;

: KEY-FILL ( ^u8 -- n ) {: dst:^ :}
   OPEN-RUNNING {: fd:n :}
   fd 0 < if E-ENGINE-KEY throw then
   [: fd dst STAMP-RUNNING ;] [: fd OS-FILE:CLOSE ;] finally ;

EID-KEY-LEN SCRATCH-BUFFER: PATH-KEY
SCRATCH-VARIABLE PATH-KEY-U

\ The stamp of the regular file at the path into PATH-KEY, length 0 when the
\ path names nothing; the descriptor is closed on every path.
: STAMP-PATH ( str -- ) {: path:str :}
   0 PATH-KEY-U !
   path FS:OPEN-SIZED {: file:fd size:n found:bool :}
   found 0= if exit then
   [: file FS:FD-STAT PATH-KEY FORM PATH-KEY-U ! ;] catch {: code:n :}
   file FD>N OS-FILE:CLOSE
   code 0<> if code throw then ;

public

: KEY$ ( -- str )
   EID-KEY-LEN [: KEY-FILL ;] KEY-TEXT CACHED ;

\ The stamp of the regular file at the path, formed as KEY$ forms it; empty
\ when no regular file is there (missing, a directory, unreadable).
: PATH-KEY$ ( str -- str ) {: path:str :}
   [: path STAMP-PATH ;] catch {: code:n :}
   code 0<> if 0 PATH-KEY-U ! then
   PATH-KEY PATH-KEY-U @ >str ;

;package
