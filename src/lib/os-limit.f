\ os-limit.f - the process's resource limits, read and set through
\ getrlimit(2) and setrlimit(2). A resource names one limit: ADDRESS-SPACE
\ (RLIMIT_AS), OPEN-FILES (RLIMIT_NOFILE) or FILE-SIZE (RLIMIT_FSIZE). A limit
\ is the host's rlim_t in a cell: RLIM_INFINITY is -1 on Linux and
\ $7FFFFFFFFFFFFFFF on macOS. A call the host rejects is logged with its
\ errno and throws E-GET or E-SET; SET with the soft limit above the hard one
\ is such a rejection (EINVAL). A call maps, if it maps at all, before its
\ host call: a limit SET has set binds the caller's next mapping.
\ STORAGE CLASS. CALLER-OWNED: constants only; each call's struct rlimit is a
\ MEM:WITH-BYTES scope.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/log.f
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

PROCESS-SYMBOLS
FUNCTION: GET-CALL getrlimit ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-CALL setrlimit ( n ^u8 -- i32 ) ;FUNCTION

\ Logs the rejected call with its errno, which nothing between the call and
\ here has changed, and throws code.
: REJECTED ( str n -- ) {: what:str code:n :}
   FFI:ERRNO {: err:n :}
   LOG:ERROR s" os-limit" LOG:LINE what LOG:TEXT+
      s"  failed, errno " LOG:TEXT+ err LOG:INT+
      s" : " LOG:TEXT+ code LOG:CODE+ LOG:;LINE
   code throw ;

: READ ( resource ^u8 NUM:alloc-byte-len -- n n )
   drop {: r:resource buf :}
   r RESOURCE>N buf GET-CALL 0<> if s" getrlimit" E-GET REJECTED then
   buf CELL-VIEW @  buf 1 cells + CELL-VIEW @ ;

: WRITE ( n n resource ^u8 NUM:alloc-byte-len -- )
   drop {: soft:n hard:n r:resource buf :}
   soft buf CELL-VIEW !  hard buf 1 cells + CELL-VIEW !
   r RESOURCE>N buf SET-CALL 0<> if s" setrlimit" E-SET REJECTED then ;

public

: ADDRESS-SPACE ( -- resource )
   HB-TARGET-MACOS? if 5 else 9 then >RESOURCE ;

: OPEN-FILES ( -- resource )
   HB-TARGET-MACOS? if 8 else 7 then >RESOURCE ;

: FILE-SIZE ( -- resource )
   1 >RESOURCE ;

\ The soft limit, then the hard one.
: GET ( resource -- n n )
   RLIMIT-BYTES MEM:BYTES-ALLOC-LEN [: READ ;] MEM:WITH-BYTES ;

\ Takes the soft limit, then the hard one.
: SET ( n n resource -- )
   RLIMIT-BYTES MEM:BYTES-ALLOC-LEN [: WRITE ;] MEM:WITH-BYTES ;

;package
