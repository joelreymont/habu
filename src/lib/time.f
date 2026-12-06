\ time.f - checked wrappers around native clocks, in `package TIME`.
\ MONO-NS is monotonic nanoseconds: compare readings for order or elapsed time
\ only, never as absolute values. It counts real time. ELAPSED-MS
\ measures the time since a MONO-NS reading. NS-PER-MS and NS-PER-S convert
\ between nanoseconds and milliseconds or seconds.
\
\ STORAGE CLASS. CALLER-OWNED: engine primitives; no module state.

package TIME

public

1000000 constant NS-PER-MS
1000000000 constant NS-PER-S

: MONO-NS ( -- n )
   mono-ns ;

\ Whole milliseconds from a MONO-NS reading to now, truncated.
: ELAPSED-MS ( n -- n )
   mono-ns swap - NS-PER-MS / ;

;package
