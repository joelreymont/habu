\ entropy.f - one cell from the host's secure generator: libc getentropy
\ (macOS; glibc 2.25 and later), on Windows bcrypt's BCryptGenRandom.
\ RANDOM blocks only until the generator is first seeded. A failed call is
\ logged with its errno, on Windows its NTSTATUS, then E-FILL.
\ STORAGE CLASS. TASK-LOCAL: the call writes through a pointer, so its cell
\ is a TASK:+USER slot.

require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/log.f
require src/lib/task.f

package ENTROPY
public

\ Codes -9540..-9549, the block after UTF16's.
-9540 constant E-FIRST
-9549 constant E-LAST
-9540 s" the secure generator failed to fill a cell" ERROR:FAULT E-FILL

private

TASK:+USER DRAWN n

: FILL-FAILED ( str n -- )
   {: what:str code:n :}
   LOG:ERROR s" entropy" LOG:LINE what LOG:TEXT+
      code LOG:INT+ LOG:;LINE
   E-FILL throw ;

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: GETENTROPY-CALL getentropy ( ^u8 n -- i32 )
;FUNCTION

: FILL ( ^u8 n -- )
   GETENTROPY-CALL 0<> if
      s" getentropy failed, errno " FFI:ERRNO FILL-FAILED
   then ;
[then]

HB-TARGET-WINDOWS? [if]
2 constant PREFERRED-RNG    \ BCRYPT_USE_SYSTEM_PREFERRED_RNG

LIBRARY bcrypt.dll
FUNCTION: GEN-RANDOM BCryptGenRandom ( n ^u8 n n -- i32 )
;FUNCTION

\ No algorithm handle: the flag names the system's generator.
: FILL ( ^u8 n -- )
   {: buf:^ len:n :}
   0 buf len PREFERRED-RNG GEN-RANDOM {: status:n :}
   status 0<> if
      s" BCryptGenRandom failed, NTSTATUS " status FILL-FAILED
   then ;
[then]

public

: RANDOM ( -- n )
   DRAWN BYTE-VIEW CELL FILL  DRAWN @ ;

;package
