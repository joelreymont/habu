\ time.f - checked wrappers around native clocks, in `package TIME`.
\ MONO-NS is monotonic nanoseconds: compare readings for order or elapsed time
\ only, never as absolute values. It counts real time. ELAPSED-MS
\ measures the time since a MONO-NS reading. NS-PER-MS and NS-PER-S convert
\ between nanoseconds and milliseconds or seconds. FOREVER is the window of a
\ wait without end.
\
\ STORAGE CLASS. CALLER-OWNED: engine primitives; no module state.

require src/lib/memory.f

package TIME

public

1000000 constant NS-PER-MS
1000000000 constant NS-PER-S

: MONO-NS ( -- n )
   mono-ns ;

\ Whole milliseconds from a MONO-NS reading to now, truncated.
: ELAPSED-MS ( n -- n )
   mono-ns swap - NS-PER-MS / ;

\ The window of a wait without end: no clock reaches its deadline.
: FOREVER ( -- ms ) MEM-MAX-N >MS ;

;package
