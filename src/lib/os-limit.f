\ os-limit.f - the process's resource limits, read and set through
\ getrlimit(2) and setrlimit(2), and their CEILING. A resource names one
\ limit: ADDRESS-SPACE (RLIMIT_AS), OPEN-FILES (RLIMIT_NOFILE), FILE-SIZE
\ (RLIMIT_FSIZE) or STACK (RLIMIT_STACK). A limit is the host's rlim_t in a
\ cell: RLIM_INFINITY is -1 on Linux and $7FFFFFFFFFFFFFFF on macOS. A call
\ the host rejects throws E-GET or E-SET with the host's errno in FS:ERRNO;
\ SET with the soft limit above the hard one is such a rejection (EINVAL). A
\ call maps, if it maps at all, before its host call: a limit SET has set
\ binds the caller's next mapping.
\ STORAGE CLASS. CALLER-OWNED: constants only; each call's struct rlimit is a
\ MEM:WITH-BYTES scope.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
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
-9390 s" the host rejected a process limit read (getrlimit, or sysctl for macOS's open-file ceiling)" ERROR:FAULT E-GET
-9391 s" the host rejected a process limit change (setrlimit): a soft limit above the hard one, a hard limit raised without the privilege to, or a limit the host does not admit" ERROR:CODE E-SET

NEWTYPE resource

private

CAST: >RESOURCE ( n -- resource )
CAST: RESOURCE>N ( resource -- n )

16 constant RLIMIT-BYTES    \ struct rlimit: soft, then hard, an rlim_t each

PROCESS-SYMBOLS
FUNCTION: GET-CALL getrlimit ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-CALL setrlimit ( n ^u8 -- i32 ) ;FUNCTION

\ The errno, which nothing between the call and here has changed, becomes
\ FS:ERRNO.
: REJECTED ( n -- ) FFI:ERRNO FS:CAUSE! throw ;

: READ ( resource ^u8 NUM:alloc-byte-len -- n n )
   drop {: r:resource buf :}
   r RESOURCE>N buf GET-CALL 0<> if E-GET REJECTED then
   buf CELL-VIEW @  buf 1 cells + CELL-VIEW @ ;

: WRITE ( n n resource ^u8 NUM:alloc-byte-len -- )
   drop {: soft:n hard:n r:resource buf :}
   soft buf CELL-VIEW !  hard buf 1 cells + CELL-VIEW !
   r RESOURCE>N buf SET-CALL 0<> if E-SET REJECTED then ;

\ kern.maxfilesperproc through sysctl, a 4-byte int: the buffer holds the
\ name's two ints, the answer at 8 and its size_t length at 16.
1 constant CTL-KERN
29 constant KERN-MAXFILESPERPROC
24 constant SYSCTL-BYTES

FUNCTION: SYSCTL sysctl ( ^u8 n ^u8 ^u8 str -- i32 ) ;FUNCTION

: READ-MAX-FILES ( ^u8 NUM:alloc-byte-len -- n )
   drop {: buf :}
   CTL-KERN buf LE:U32!
   KERN-MAXFILESPERPROC buf 4 + LE:U32!
   4 buf 16 + CELL-VIEW !
   buf 2 buf 8 + buf 16 + NULL-PTR 0 >str SYSCTL 0<> if
      E-GET REJECTED
   then
   buf 8 + LE:U32@ ;

: MAX-FILES ( -- n )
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

\ The largest soft limit this process may set: the hard limit, and on
\ macOS no more than kern.maxfilesperproc for OPEN-FILES.
: CEILING ( resource -- n ) {: r:resource :}
   r GET nip {: hard:n :}
   HB-TARGET-MACOS? 0= if hard exit then
   r RESOURCE>N OPEN-FILES RESOURCE>N <> if hard exit then
   hard MAX-FILES min ;

;package
