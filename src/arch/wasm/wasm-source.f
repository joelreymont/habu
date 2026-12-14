\ The typed parser used by ordinary Habu definitions sees the same cursor
\ and token cells as the interpreter. The native kernels implement this
\ primitive inline; the portable kernel uses the interpreter scanner itself.
require src/habu/interpreter.f
require src/habu/layout.f

package WASM-SOURCE
private

EXPORT INTERPRETER:TOKEN
EXPORT INTERPRETER:TOKEN$
EXPORT SRCLOC:CURSOR

: PARSE-NAME ( -- str )
   TOKEN if TOKEN$ exit then
   CURSOR @ 0 >str ;

;package
