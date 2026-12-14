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
require src/lib/heap.f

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

: CLEAR-DEFINITION ( -- )
   0 NCOMP-DISPATCH:COMP-LATCH-CELL DATA-CELL !
   0 TSIG-A-CELL DATA-CELL !  0 TSIG-U-CELL DATA-CELL !
   0 TCSIG-A-CELL DATA-CELL !  0 TCSIG-U-CELL DATA-CELL !
   0 DOESB-CELL DATA-CELL !  0 TRUSTED-CELL DATA-CELL !
   0 CLAUSE-CELL DATA-CELL ! ;

: BAD-OPEN ( -- )
   s" E-SEAL-VIOLATION" REJECTION:OPEN
   s" def-open needs a fresh name, open wordlist, and no pending definition, task or overlay" REJECTION:EMIT-STR
   EXIT-STATUS:SEAL-VIOLATION REJECTION:STOP ;

: OPEN-CHECK ( str n n -- ) {: name:str wid:n kind:n :}
   kind DKIND:MASK DNAME-CELL or DNAME-ALLOC or DNAME-BUFFER or DNAME-TARGET or invert and 0<>
   wid 0 < or  PEND-CELL DATA-CELL @ 0<> or  NDICT DICT-CAP >= or
   name STR:LEN 0= or  name STR:LEN DNAME-LEN-MASK > or
   TASK-TCB-CELL DATA-CELL @ 0<> or  REPLAY-SCOPE:LATCH DATA-CELL @ 0<> or
   if BAD-OPEN then
   SEAL-NDICT-CELL DATA-CELL @ 0<> if
      wid OWNER-API-PUB-WID =  wid OWNER-API-PRI-WID = or if
         s" E-SEAL-WORDLIST" REJECTION:OPEN
         s" def-open into a wordlist protected by the seal" REJECTION:EMIT-STR
         EXIT-STATUS:SEAL-WORDLIST REJECTION:STOP
      then
   then
   name wid SEARCH 0<> if BAD-OPEN then ;

: DEF-OPEN ( str n n -- ) {: name:str wid:n kind:n :}
   name wid kind OPEN-CHECK
   PENDING {: row:^ :}
   name STR:LEN {: len:n :}
   len DNAME-INL > if
      len BLOCK-HEAP:TAKE {: saved:^ :}
      name STR:DATA saved len BYTE-COPY
      saved PTR>N
   else 0 then {: ext:n :}
   WPROF:CTX-CODE-NEXT CONTEXT-CELL @ row CELL-VIEW !
   0 row CELL + CELL-VIEW !
   kind len or  ext 0<> if DNAME-EXT or then  row 16 + CELL-VIEW !
   ext row 24 + CELL-VIEW !  0 row 32 + CELL-VIEW !
   ext 0= if name STR:DATA row 24 + len BYTE-COPY then
   wid row 40 + CELL-VIEW !
   CLEAR-DEFINITION
   row PTR>N PEND-CELL DATA-CELL !
   TKA-CELL DATA-CELL @ PENDTKA-CELL DATA-CELL !
   NCOMP-DISPATCH:COMP-CELL DATA-CELL @ 0<> if 1 else 0 then
   NCOMP-DISPATCH:COMP-LATCH-CELL DATA-CELL ! ;

: DEF-CLOSE ( -- )
   PEND-CELL DATA-CELL @ {: row:n :}
   row 0=  NCOMP-DISPATCH:COMP-LATCH-CELL DATA-CELL @ 0= or if BAD-OPEN then
   row 16 + >BYTES CELL-VIEW @ DKIND:MASK and {: kind:n :}
   kind 0<>  kind DKIND:CAST <> and if row LASTC-CELL DATA-CELL ! then
   CLEAR-DEFINITION
   0 LOCN-CELL DATA-CELL !  0 CAPDEPTH-CELL DATA-CELL !  0 RAWNEXT-CELL DATA-CELL !
   0 TOKLOCN-CELL DATA-CELL !  0 TOKDEPTH-CELL DATA-CELL !  0 TOKRAW-CELL DATA-CELL !
   0 PEND-CELL DATA-CELL ! ;

;package
