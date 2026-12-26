\ float32.f - exact scalar IEEE-754 F32 narrowing and widening; byte marshalling
\ is src/lib/float32-buffer.f. Neither word throws.
\ NARROW rounds to nearest, ties to even, keeps signed zero, underflows gradually
\ to signed zero and overflows to signed infinity; its answer's upper 32 bits are
\ zero. WIDEN reads only the low 32 bits and is exact. A NaN keeps its sign and
\ payload (the high bits when narrowing) and comes out quiet; on Wasm a NaN's
\ sign and payload are the engine's.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

package F32
public

EXPORT F32:narrow
EXPORT F32:widen

;package
