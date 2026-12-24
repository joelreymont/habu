\ OS-FILE:RESERVE, MAP-WRITE, CHECK-WRITE-BACK, WRITE-BACK and MSYNC on a
\ scratch file: a reserved file's length and blocks, and bytes stored
\ through its shared mapping read back by a separate descriptor once
\ checked, once written back and once synced. Fails on: RESERVE not growing
\ the file to the length or not allocating its blocks; MAP-WRITE not mapping
\ a read-write descriptor, or a store through it not read back after
\ CHECK-WRITE-BACK, WRITE-BACK or MSYNC; MAP-WRITE of a read-only descriptor
\ not none with EACCES; RESERVE of a bad descriptor not -1 with EBADF;
\ CHECK-WRITE-BACK or WRITE-BACK of a bad descriptor on Linux not -1 with
\ EBADF, or of an address off a page on macOS not -1 with EINVAL; MSYNC of
\ an address off a page not -1 with EINVAL.
\ PREAD-NOWAIT and PREFETCH-HINT on Linux, on a scratch file outside tmpfs:
\ bytes written and synced not read whole without waiting; after
\ posix_fadvise DONTNEED, not -1 with EAGAIN; after PREFETCH-HINT and a
\ PREAD, not read whole again; on /dev/shm's tmpfs, not -1 with EOPNOTSUPP.
\ Off Linux, PREAD-NOWAIT not -1.
require src/lib/test/assert.f
require src/lib/ffi-abi.f
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/le.f

package OS-FILE-MAP-TEST

65536 constant LEN
create PATH PATH-CAP allot
variable PATH-N
create STAT 256 allot
create BACK 16 allot

: PATH$ ( -- str ) PATH PATH-N @ >str ;

\ libc's st_blocks, in 512-byte units: at 104 on macOS, 64 on Linux.
: BLOCKS@ ( ^u8 -- n ) HB-TARGET-MACOS? if 104 else 64 then + LE:U64@ ;

: OPEN-RW ( -- n )
   PATH$ FS:>PATHZ FS:O-RDWR FS:O-CREAT or FS:MODE-0644 OS-FILE:OPEN ;

: RESERVED ( n -- ) {: fd :}
   s" RESERVE grows the file and allocates its blocks" T-LABEL
   fd LEN OS-FILE:RESERVE 0 T=
   fd STAT OS-FILE:FSTAT 0 T=
   STAT OS-FILE:LIBC-SIZE@ LEN T=
   STAT BLOCKS@ 512 * LEN >= TTRUE ;

\ Bytes on both sides of the first page's end and at the file's ends.
: STORE ( ^u8 -- ) {: at:^ :}
   $A5 at c!  $5A at 4095 + c!  $C3 at 4096 + c!  $3C at LEN 1- + c! ;

: BYTE-AT ( n n -- n ) {: fd off :}
   fd BACK 1 off OS-FILE:PREAD 1 T=
   BACK c@ ;

\ WRITE-BACK reads the descriptor on Linux and the address on macOS.
: BAD-WRITE-BACK ( n ^u8 -- ) {: fd at:^ :}
   HB-TARGET-LINUX? if
      s" WRITE-BACK of a bad descriptor answers -1 with EBADF" T-LABEL
      -1 at LEN OS-FILE:WRITE-BACK -1 T=
      OS-FILE:ERRNO OS-FILE:EBADF T= exit
   then
   s" WRITE-BACK of an address off a page answers -1 with EINVAL" T-LABEL
   fd at 1+ LEN 1- OS-FILE:WRITE-BACK -1 T=
   OS-FILE:ERRNO OS-FILE:EINVAL T= ;

\ CHECK-WRITE-BACK reads the descriptor on Linux and the address on macOS.
: BAD-CHECK-WRITE-BACK ( n ^u8 -- ) {: fd at:^ :}
   HB-TARGET-LINUX? if
      s" CHECK-WRITE-BACK of a bad descriptor answers -1 with EBADF" T-LABEL
      -1 at LEN OS-FILE:CHECK-WRITE-BACK -1 T=
      OS-FILE:ERRNO OS-FILE:EBADF T= exit
   then
   s" CHECK-WRITE-BACK of an address off a page answers -1 with EINVAL" T-LABEL
   fd at 1+ LEN 1- OS-FILE:CHECK-WRITE-BACK -1 T=
   OS-FILE:ERRNO OS-FILE:EINVAL T= ;

\ A separate descriptor reads the bytes before WRITE-BACK runs: Linux's
\ check writes nothing back, and the store is in the file's page cache.
: CHECKED ( n ^u8 -- ) {: fd at:^ :}
   s" a store through MAP-WRITE reads back after CHECK-WRITE-BACK" T-LABEL
   fd at LEN OS-FILE:CHECK-WRITE-BACK 0 T=
   PATH$ FS:>PATHZ OS-FILE:OPEN-RD {: rd :}
   rd 0 >= TTRUE
   rd 0 >= if
      rd 0 BYTE-AT $A5 T=  rd LEN 1- BYTE-AT $3C T=
      rd OS-FILE:CLOSE
   then
   fd at BAD-CHECK-WRITE-BACK ;

\ A separate descriptor reads the bytes before MSYNC runs.
: WRITTEN-BACK ( n ^u8 -- ) {: fd at:^ :}
   s" a store through MAP-WRITE reads back after WRITE-BACK" T-LABEL
   fd at LEN OS-FILE:WRITE-BACK 0 T=
   PATH$ FS:>PATHZ OS-FILE:OPEN-RD {: rd :}
   rd 0 >= TTRUE
   rd 0 >= if
      rd 0 BYTE-AT $A5 T=  rd LEN 1- BYTE-AT $3C T=
      rd OS-FILE:CLOSE
   then
   fd at BAD-WRITE-BACK ;

: SYNCED ( n ^u8 -- ) {: fd at:^ :}
   at STORE
   fd at CHECKED
   fd at WRITTEN-BACK
   s" a store through MAP-WRITE reads back after MSYNC" T-LABEL
   fd at LEN OS-FILE:MSYNC 0 T=
   s" MSYNC of an address off a page answers -1 with EINVAL" T-LABEL
   fd at 1+ LEN 1- OS-FILE:MSYNC -1 T=
   OS-FILE:ERRNO OS-FILE:EINVAL T=
   at LEN OS-FILE:UNMAP-FILE 0 T= ;

: WRITTEN ( n -- ) {: fd :}
   s" MAP-WRITE maps a read-write descriptor" T-LABEL
   fd LEN OS-FILE:MAP-WRITE MATCH nullable
      none OF T-FAIL ENDOF
      some OF fd swap SYNCED ENDOF
   ;MATCH ;

: READ-ONLY ( n -- ) {: fd :}
   fd 0 BYTE-AT $A5 T=  fd 4095 BYTE-AT $5A T=
   fd 4096 BYTE-AT $C3 T=  fd LEN 1- BYTE-AT $3C T=
   s" MAP-WRITE of a read-only descriptor answers none with EACCES" T-LABEL
   fd LEN OS-FILE:MAP-WRITE MATCH nullable
      none OF OS-FILE:ERRNO OS-FILE:EACCES T= ENDOF
      some OF LEN OS-FILE:UNMAP-FILE drop T-FAIL ENDOF
   ;MATCH ;

: READ-BACK ( -- )
   s" a separate descriptor reads the stored bytes" T-LABEL
   PATH$ FS:>PATHZ OS-FILE:OPEN-RD {: fd :}
   fd 0 >= TTRUE
   fd 0 < if exit then
   fd READ-ONLY
   fd OS-FILE:CLOSE ;

: BAD-FD ( -- )
   s" RESERVE of a bad descriptor answers -1 with EBADF" T-LABEL
   -1 LEN OS-FILE:RESERVE -1 T=
   OS-FILE:ERRNO OS-FILE:EBADF T= ;

\ Linux's statfs f_type of tmpfs, EOPNOTSUPP and POSIX_FADV_DONTNEED.
$01021994 constant TMPFS-MAGIC
95 constant EOPNOTSUPP
4 constant FADV-DONTNEED
16384 constant NLEN
NLEN BUFFER: SRC
NLEN BUFFER: DST
create NPATH PATH-CAP allot
variable NPATH-N

PROCESS-SYMBOLS
FUNCTION: STATFS statfs ( ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: FSTATFS fstatfs ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: FADVISE posix_fadvise ( n n n n -- i32 ) ;FUNCTION

: NPATH$ ( -- str ) NPATH NPATH-N @ >str ;
: SRC$ ( -- str ) SRC NLEN >str ;
: DST$ ( -- str ) DST NLEN >str ;

: FILL-SRC ( -- ) NLEN 0 do i 7 * >U8 SRC i + c! loop ;
: CLEAR-DST ( -- ) NLEN 0 do 0 DST i + c! loop ;

: OPEN-NPATH ( -- n )
   NPATH$ FS:>PATHZ FS:O-RDWR FS:O-CREAT or FS:MODE-0644 OS-FILE:OPEN ;

\ A new file holding SRC, synced so its cached pages are clean.
: OPEN-NOWAIT ( -- n )
   OPEN-NPATH {: fd :}
   s" the no-wait scratch file opens and takes its bytes" T-LABEL
   fd 0 >= TTRUE
   fd 0 < if fd exit then
   fd SRC$ 0 OS-FILE:PWRITE NLEN T=
   fd OS-FILE:FSYNC 0 T=
   fd ;

: READ-WHOLE ( n -- ) {: fd :}
   CLEAR-DST
   fd DST NLEN 0 OS-FILE:PREAD-NOWAIT NLEN T=
   DST$ SRC$ T$= ;

: TMPFS? ( n -- bool ) {: fd :}
   fd STAT FSTATFS 0 T=
   STAT LE:U64@ TMPFS-MAGIC = ;

: REFUSED ( n n -- ) {: fd e :}
   fd DST NLEN 0 OS-FILE:PREAD-NOWAIT -1 T=
   OS-FILE:ERRNO e T= ;

\ The blocking PREAD waits for the read PREFETCH-HINT started.
: CACHED ( n -- ) {: fd :}
   s" bytes just written and synced read whole without waiting" T-LABEL
   fd READ-WHOLE
   s" a dropped clean file's bytes answer -1 with EAGAIN" T-LABEL
   fd 0 NLEN FADV-DONTNEED FADVISE 0 T=
   fd OS-FILE:EAGAIN REFUSED
   s" bytes asked for and read read whole without waiting again" T-LABEL
   fd 0 NLEN OS-FILE:PREFETCH-HINT
   fd DST NLEN 0 OS-FILE:PREAD NLEN T=
   fd READ-WHOLE ;

: UNSAID ( n -- ) {: fd :}
   s" PREAD-NOWAIT on tmpfs answers -1 with EOPNOTSUPP" T-LABEL
   fd EOPNOTSUPP REFUSED ;

\ The directory's file system decides which case its file shows.
: ON-FILE ( str -- ) {: dir:str :}
   dir s" nowait" NPATH FS:JOIN-PATH NPATH-N !
   OPEN-NOWAIT {: fd :}
   fd 0 < if exit then
   fd TMPFS? if fd UNSAID else fd CACHED then
   fd OS-FILE:CLOSE ;

: SHM-TMPFS? ( -- bool )
   S\" /dev/shm\z" STR:DATA STAT STATFS 0=
   STAT LE:U64@ TMPFS-MAGIC = and ;

: OFF-LINUX ( -- )
   s" off Linux PREAD-NOWAIT answers -1" T-LABEL
   -1 DST NLEN 0 OS-FILE:PREAD-NOWAIT -1 T=
   -1 0 NLEN OS-FILE:PREFETCH-HINT ;

: NOWAIT ( str -- ) {: root:str :}
   HB-TARGET-LINUX? 0= if OFF-LINUX exit then
   FILL-SRC
   root ON-FILE
   SHM-TMPFS? 0= if exit then
   s" /dev/shm" s" habu-os-file-nowait" FS:MKTEMP-DIR-IN {: shm:str :}
   shm FS:CLEANUP-TREE+
   shm ON-FILE ;

public

: RUN ( -- )
   T-RESET FS:CLEANUP-RESET
   s" habu-os-file-map" FS:MKTEMP-DIR {: root:str :}
   root FS:CLEANUP-TREE+
   root s" spill" PATH FS:JOIN-PATH PATH-N !
   OPEN-RW {: fd :}
   s" the scratch file opens to read and write" T-LABEL
   fd 0 >= TTRUE
   fd 0 >= if
      fd RESERVED  fd WRITTEN  fd OS-FILE:CLOSE
      READ-BACK
   then
   BAD-FD
   root NOWAIT
   FS:CLEANUP-RUN
   T-REPORT ;

;package

OS-FILE-MAP-TEST:RUN
