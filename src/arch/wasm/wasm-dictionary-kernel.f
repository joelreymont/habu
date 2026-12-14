\ Runtime providers for the existing dictionary primitives. Dispatch still
\ uses the owning EPPRIM declarations from prims.f: names here are linker
\ providers, not replacements for the checker's ownership rules.
require src/arch/wasm/profile.f
require src/habu/layout.f
require src/arch/wasm/wasm-dictionary.f
require src/lib/error.f
require src/core/exit-status.f
require src/core/checker-owner-abi.f
require src/core/checker-owner-guard.f

package WASM-DICTIONARY-KERNEL
private

EXPORT WASM-DICTIONARY:BASE
EXPORT WASM-DICTIONARY:COUNT
EXPORT WASM-DICTIONARY:LOOKUP
EXPORT WASM-DICTIONARY:CUT
EXPORT WASM-DICTIONARY:PENDING
EXPORT WASM-DICTIONARY:COMMIT

CAST: >BYTES ( n -- ^u8 )
CAST: AS-REWIND ( n -- [ n n -- ] )
CAST: AS-PUBLISHED ( n -- [ n -- ] )

: DATA-CELL ( n -- ^n ) WPROF:DATA-VA + >BYTES CELL-VIEW ;
: CONTEXT-CELL ( n -- ^n ) WPROF:CTX-BASE + >BYTES CELL-VIEW ;


: DBASE ( -- n ) BASE PTR>N ;
: NDICT ( -- n ) COUNT ;
: HERE-ADDRESS ( -- ^u8 ) DP-CELL DATA-CELL @ >BYTES ;
: CURRENT-WID ( -- n ) CUR-CELL DATA-CELL @ ;

: SEARCH ( str n -- n )
   LOOKUP MATCH nullable
      none OF 0 ENDOF
      some OF @ ENDOF
   ;MATCH ;

\ Match the native rollback's order: notify the installed rewind reader
\ before truncating, record the old count for rekeying, invalidate saved
\ lookups, and clear LASTC when its row is no longer live. The interpreter
\ has already restored the checker owner at its transaction boundary.
: NDICT! ( n -- ) {: mark:n :}
   NDICT {: old:n :}
   mark 0 <  mark old > or if E-COMP-STATE throw then
   mark old = if exit then
   PROVIDED-XT:REWIND-CELL DATA-CELL @ {: hook:n :}
   hook 0<> if WPROF:CTX-CODE-NEXT CONTEXT-CELL @ mark hook AS-REWIND execute then
   old NDICT-HW-CELL DATA-CELL @ max NDICT-HW-CELL DATA-CELL !
   1 DICT-CHANGES-CELL DATA-CELL +!
   LASTC-CELL DATA-CELL @  DBASE mark DREC * + >= if 0 LASTC-CELL DATA-CELL ! then
   mark CUT ;

: BAD-APPEND ( -- )
   s" E-SEAL-VIOLATION" REJECTION:OPEN
   s" ndict-append needs the expected pending record in the compiler's publication window" REJECTION:EMIT-STR
   EXIT-STATUS:SEAL-VIOLATION REJECTION:STOP ;

\ Same publication prerequisites as the native primitive: the active
\ compiler owns the pending row or its one prepared does> companion.
: ADMITTED ( n -- )
   NDICT <> if BAD-APPEND then
   NDICT DICT-CAP >= if BAD-APPEND then
   TASK-TCB-CELL DATA-CELL @ 0<> if BAD-APPEND then
   NCOMP-DISPATCH:COMP-LATCH-CELL DATA-CELL @ 0= if BAD-APPEND then
   PEND-CELL DATA-CELL @ {: pending:n :}
   pending 0= if BAD-APPEND then
   PENDING PTR>N {: row:n :}
   row pending = if exit then
   row pending DREC + <> CLAUSE-CELL DATA-CELL @ 0= or if BAD-APPEND then ;

: NDICT-APPEND ( n -- )
   ADMITTED
   NCOMP-DISPATCH:DECL-CELL DATA-CELL @ {: owner:n :}
   owner 0<> if
      owner >BYTES CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF CELL +
      CHECKER-OWNER-GUARD:VALIDATE
      CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF + CELL-VIEW @
   else 0 then {: hook:n :}
   COMMIT {: row:n :}
   hook 0<> if row hook AS-PUBLISHED execute then ;

;package
