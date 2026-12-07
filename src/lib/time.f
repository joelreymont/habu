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

\ When a window of ms from now ends: now for 0 or less; MEM-MAX-N, which mono-ns
\ never reaches, past what a cell holds, tested by dividing so nothing wraps.
: DEADLINE ( ms -- n ) {: window:ms :}
   window MS>N 0 max {: want:n :}
   mono-ns {: now:n :}
   want MEM-MAX-N now - NS-PER-MS / > if MEM-MAX-N exit then
   want NS-PER-MS * now + ;

\ The ms until a MONO-NS deadline, rounded up so a wait for it reaches it, 0
\ once it has passed; compared before subtracting, so no deadline wraps.
: LEFT ( n -- ms )
   {: deadline:n :}
   deadline MEM-MAX-N = if FOREVER exit then
   mono-ns {: now:n :}
   deadline now <= if 0 >MS exit then
   deadline now - 1- NS-PER-MS / 1+ >MS ;

;package
