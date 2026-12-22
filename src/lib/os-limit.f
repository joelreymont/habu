\ os-limit.f - the process's resource limits, read and set through
\ getrlimit(2) and setrlimit(2). A resource names one limit: ADDRESS-SPACE
\ (RLIMIT_AS), OPEN-FILES (RLIMIT_NOFILE), FILE-SIZE (RLIMIT_FSIZE) or STACK
\ (RLIMIT_STACK). A limit is the host's rlim_t in a cell: RLIM_INFINITY is -1
\ on Linux and $7FFFFFFFFFFFFFFF on macOS. GET or SET the host rejects throws
\ E-GET or E-SET with the host's errno in FS:ERRNO; SET with the soft limit
\ above the hard one is such a rejection (EINVAL). A call maps, if it maps at
\ all, before its host call: a limit SET has set binds the caller's next
\ mapping. Off Linux and macOS only RAISE-OPEN-FILES and ORIGINAL-OPEN-FILES
\ exist: the first does nothing and the second answers 0.
\ STORAGE CLASS. CALLER-OWNED: each call's struct rlimit or sysctl buffer is a
\ MEM:WITH-BYTES scope. PROCESS-WIDE: ORIGINAL, written once at entry before
\ any task, read after.

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/le.f
require src/lib/memory.f

package OS-LIMIT
private
-9390 constant E-FIRST
-9399 constant E-LAST
public
-9390 s" the host rejected a process limit read (getrlimit)" ERROR:FAULT E-GET
-9391 s" the host rejected a process limit change (setrlimit): a soft limit above the hard one, a hard limit raised without the privilege to, or a limit the host does not admit" ERROR:CODE E-SET

NEWTYPE resource

private

CAST: >RESOURCE ( n -- resource )
CAST: RESOURCE>N ( resource -- n )

16 constant RLIMIT-BYTES    \ struct rlimit: soft, then hard, an rlim_t each

\ A build bakes none: the builder's limit is not the target's.
TYPED-VARIABLE ORIGINAL n SCRATCH-ONLY

PROCESS-SYMBOLS
FUNCTION: GET-CALL getrlimit ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-CALL setrlimit ( n ^u8 -- i32 ) ;FUNCTION

\ The errno, which nothing between the call and here has changed, becomes
\ FS:ERRNO and the throw's stated text.
: REJECTED ( n -- ) FFI:ERRNO swap FS:ERRNO-STOP ;

: LIMITS@ ( ^u8 -- n n ) {: buf :}
   buf CELL-VIEW @  buf 1 cells + CELL-VIEW @ ;

: LIMITS! ( n n ^u8 -- ) {: soft:n hard:n buf :}
   soft buf CELL-VIEW !  hard buf 1 cells + CELL-VIEW ! ;

: READ ( resource ^u8 NUMBER:alloc-byte-len -- n n )
   drop {: r:resource buf :}
   r RESOURCE>N buf GET-CALL 0<> if E-GET REJECTED then
   buf LIMITS@ ;

: WRITE ( n n resource ^u8 NUMBER:alloc-byte-len -- )
   drop {: soft:n hard:n r:resource buf :}
   soft hard buf LIMITS!
   r RESOURCE>N buf SET-CALL 0<> if E-SET REJECTED then ;

\ kern.maxfilesperproc through sysctl, a 4-byte int: the buffer holds the
\ name's two ints, the answer at 8 and its size_t length at 16.
1 constant CTL-KERN
29 constant KERN-MAXFILESPERPROC
24 constant SYSCTL-BYTES

FUNCTION: SYSCTL sysctl ( ^u8 n ^u8 ^u8 str -- i32 ) ;FUNCTION

\ The answer, and false when the host rejects the read.
: READ-MAX-FILES ( ^u8 NUMBER:alloc-byte-len -- n bool )
   drop {: buf :}
   CTL-KERN buf LE:U32!
   KERN-MAXFILESPERPROC buf 4 + LE:U32!
   4 buf 16 + CELL-VIEW !
   buf 2 buf 8 + buf 16 + NULL-PTR 0 >str SYSCTL 0= {: ok:bool :}
   buf 8 + LE:U32@ ok ;

: MAX-FILES ( -- n bool )
   SYSCTL-BYTES MEM:BYTES-ALLOC-LEN
   [: READ-MAX-FILES ;] MEM:WITH-BYTES ;

public

: ADDRESS-SPACE ( -- resource )
   HB-TARGET-MACOS? if 5 else 9 then >RESOURCE ;

: OPEN-FILES ( -- resource )
   HB-TARGET-MACOS? if 8 else 7 then >RESOURCE ;

: FILE-SIZE ( -- resource )
   1 >RESOURCE ;

: STACK ( -- resource )
   3 >RESOURCE ;

\ The soft limit, then the hard one.
: GET ( resource -- n n )
   RLIMIT-BYTES MEM:BYTES-ALLOC-LEN [: READ ;] MEM:WITH-BYTES ;

\ Takes the soft limit, then the hard one.
: SET ( n n resource -- )
   RLIMIT-BYTES MEM:BYTES-ALLOC-LEN [: WRITE ;] MEM:WITH-BYTES ;

private

\ Signed compares hold: Linux sets no NOFILE above fs.nr_open, itself below
\ 2^31, and macOS's RLIM_INFINITY is positive.

\ The most the soft open-file limit may be under the hard one: on macOS no
\ more than kern.maxfilesperproc. False when the host rejects that read.
: FILES-CAP ( n -- n bool ) {: hard:n :}
   HB-TARGET-MACOS? 0= if hard true exit then
   MAX-FILES {: most:n ok:bool :}
   hard most min ok ;

: LIFT-TO ( n n n ^u8 -- ) {: soft:n hard:n cap:n buf :}
   soft cap < 0= if exit then
   cap hard buf LIMITS!
   OPEN-FILES RESOURCE>N buf SET-CALL drop ;

: LIFT ( ^u8 NUMBER:alloc-byte-len -- )
   drop {: buf :}
   OPEN-FILES RESOURCE>N buf GET-CALL 0<> if exit then
   buf LIMITS@ {: soft:n hard:n :}
   soft ORIGINAL !
   hard FILES-CAP 0= if drop exit then {: cap:n :}
   soft hard cap buf LIFT-TO ;

public

\ Lifts the soft open-file limit to the most this process may set, keeping
\ the hard one. A host call the host rejects leaves the limit as it was.
: RAISE-OPEN-FILES ( -- )
   RLIMIT-BYTES MEM:BYTES-ALLOC-LEN [: LIFT ;] MEM:WITH-BYTES ;

\ The soft open-file limit this program started with, 0 when the
\ host rejected the read.
: ORIGINAL-OPEN-FILES ( -- n ) ORIGINAL @ ;

;package
[then]

HB-TARGET-MACOS? HB-TARGET-LINUX? or 0= [if]
package OS-LIMIT
public
: RAISE-OPEN-FILES ( -- ) ;
: ORIGINAL-OPEN-FILES ( -- n ) 0 ;
;package
[then]
