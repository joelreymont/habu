\ codegen.f - a shared growing byte buffer for building text: a generated word's
\ name, or a generator tool's output. STORAGE CLASS. CALLER-OWNED: each buffer's
\ text lives in a vector made on first use, so CONTENTS holds only until the
\ next append or reset; the module keeps no state.

require src/lib/prelude.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/nullable.f

package CODEGEN

private
EXPORT BOOT:cell-mark-room

CAST: >CELL ( ^n -- ^nullable<VEC:vector<u8>> )

: VECTOR ( ^n -- ^VEC:vector<u8> ) {: d:^ :}
   d >CELL @ MATCH nullable
      none OF HEAP:ALLOCATOR VEC:NEW-BYTES dup NULLABLE:SOME d >CELL ! ENDOF
      some OF ENDOF
   ;MATCH ;

public

\ Defines NAME as a buffer descriptor, its cell scratch so a save holds no
\ vector. `CODEGEN:BUFFER NAME` reads like `create`. The definer has no
\ trailing colon: a package word ending in `:` cannot be resolved through a
\ `CODEGEN:` qualifier.
: BUFFER ( -- )
   here 1 cell-mark-room
   create 1 cells SCRATCH-ALLOT  does> ( -- ^n ) ;

: RESET ( ^n -- )  VECTOR 0 VEC:RESIZE ;

: APPEND-BYTE ( n ^n -- ) {: c:n d:^ :}
   c >U8  d VECTOR VEC:PUSH  c! ;

: APPEND-STRING ( str ^n -- )  VECTOR VEC:APPEND ;

private

\ The digits of a value at most zero. Division truncates toward zero, so each
\ remainder is at most zero and the most negative value needs no negate.
: CB-DIGITS ( n ^n -- ) {: v:n d:^ :}
   v -10 <= if v 10 / d recurse then
   [char] 0 v 10 mod - d APPEND-BYTE ;

public

: APPEND-DECIMAL ( n ^n -- ) {: v:n d:^ :}
   v 0 < if [char] - d APPEND-BYTE then
   v 0 > if v negate else v then d CB-DIGITS ;

: CONTENTS ( ^n -- str )  VECTOR VEC:BYTES ;

;package
