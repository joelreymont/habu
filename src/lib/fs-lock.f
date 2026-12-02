\ fs-lock.f - advisory exclusive flock on caller-held descriptors, binding only
\ cooperating processes on one kernel. TRY never waits and answers false only
\ when another holder blocks it; WAIT retries EINTR. RELEASE unlocks the open
\ file description, so the lock goes even while another descriptor of it (a
\ forked child's copy) stays open. None owns or closes the descriptor.
\ OPEN-DIR's descriptor is O_CLOEXEC so an exec child cannot prolong ownership.
\ Other flock failures are E-FS-IO with their errno in FS:ERRNO; an OPEN-DIR
\ failure is E-FS-OPEN stating the path, with its errno in FS:ERRNO.
\ STORAGE CLASS. CALLER-OWNED: the held descriptor; no module state.

require src/lib/error.f
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/ffi-abi.f

package FS-LOCK

2 constant LOCK-EX
4 constant LOCK-NB
8 constant LOCK-UN               \ both targets' sys/file.h
4 constant EINTR                 \ both targets' errno.h
35 constant WOULD-BLOCK-MACOS
11 constant WOULD-BLOCK-LINUX

PROCESS-SYMBOLS
FUNCTION: FLOCK-CALL flock ( n n -- i32 ) ;FUNCTION

: OPEN-FLAGS ( -- n )
   HB-TARGET-MACOS? if $1100000 exit then    \ O_CLOEXEC | O_DIRECTORY.
   \ Linux arch/arm64/include/uapi/asm/fcntl.h: O_DIRECTORY bit 14, O_DIRECT bit 16.
   HB-TARGET-LINUX? HB-TARGET-ARM64? and
      if $84000 exit then  \ O_CLOEXEC | O_DIRECTORY.
   \ x86-64 takes include/uapi/asm-generic/fcntl.h: O_DIRECTORY is bit 16, the
   \ bit arm64 spends on O_DIRECT.
   HB-TARGET-LINUX? HB-TARGET-X86-64? and
      if $90000 exit then  \ O_CLOEXEC | O_DIRECTORY.
   E-FS-OPEN throw ;

: WOULD-BLOCK ( -- n )
   HB-TARGET-MACOS? if WOULD-BLOCK-MACOS else WOULD-BLOCK-LINUX then ;

\ A FUNCTION: call saves no cause of its own.
: FLOCK-FAIL ( -- )
   FFI:ERRNO FS:CAUSE! E-FS-IO throw ;

public

: OPEN-DIR ( str -- fd )
   {: path:str :}
   path FS:>PATHZ OPEN-FLAGS 0 OS-FILE:OPEN-ERRNO {: opened:n :}
   opened 0 < if path FS:OPEN-CALL-FAIL then
   opened >FD ;

: TRY ( fd -- bool )
   FD>N LOCK-EX LOCK-NB or FLOCK-CALL 0= if true exit then
   FFI:ERRNO WOULD-BLOCK = if false exit then
   FLOCK-FAIL ;

: WAIT ( fd -- )
   {: f:fd :}
   begin
      f FD>N LOCK-EX FLOCK-CALL 0= if exit then
      FFI:ERRNO EINTR <> if FLOCK-FAIL then
   again ;

: RELEASE ( fd -- )
   FD>N LOCK-UN FLOCK-CALL 0= if exit then
   FLOCK-FAIL ;

;package
