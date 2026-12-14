\ The Wasm engine's boot entry reads the record image linked for this
\ instance. The evaluator is the same owner-built Habu code as the console's.
require src/habu/interpreter.f
require src/arch/wasm/profile.f
require src/arch/wasm/wasm-dictionary.f

package WASM-ENGINE
private

EXPORT WASM-DICTIONARY:OPEN-FROM

CAST: MEMORY ( n -- ^u8 )

: NO-LINE ( -- str bool ) s" " false ;

public

: RUN ( -- )
   WPROF:CTX-BASE WPROF:CTX-DICT-BASE + MEMORY CELL-VIEW @ MEMORY
   WPROF:CTX-BASE WPROF:CTX-DICT-BYTES + MEMORY CELL-VIEW @ >str
   OPEN-FROM
   ['] NO-LINE INTERPRETER:REPL-WITH ;

;package
