\ float32-buffer.f - raw little-endian F32 byte-buffer conversion.
\ Each value moves by one 32-bit access, unaligned: every target is little-endian and admits it.
\
\ STORE, LOAD, PACK and UNPACK trust the caller for the capacity each needs.
\
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/float32.f

package F32-BUF

using F32

public

: STORE ( n ^u8 -- ) LE:U32! ;

: LOAD ( ^u8 -- n ) LE:U32@ ;

: PACK ( ^r n ^u8 -- ) {: src:^ count:n dst:^ :}
   count 0 ?do
      src i cells + @ NARROW
      dst i 4 * + STORE
   loop ;

: UNPACK ( ^u8 n ^r -- ) {: src:^ count:n dst:^ :}
   count 0 ?do
      src i 4 * + LOAD WIDEN
      dst i cells + !
   loop ;

;using
;package
