\ time.f - checked wrappers around native clocks, in `package TIME`.
\ MONO-NS is monotonic nanoseconds: compare readings for order or elapsed time
\ only, never as absolute values. It counts real time. ELAPSED-MS
\ measures the time since a MONO-NS reading. NS-PER-MS and NS-PER-S convert
\ between nanoseconds and milliseconds or seconds. FOREVER, -1, is the window of
\ a wait without end.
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

\ The window of a wait without end. Any negative window waits without end, as
\ poll(2)'s does; 0 checks once and does not block.
: FOREVER ( -- ms ) -1 >MS ;

\ When a window of ms from now ends: MEM-MAX-N, which mono-ns never reaches, for
\ a negative window or one past what a cell holds (tested by dividing, so
\ nothing wraps); now for 0. A never deadline is the latest, so deadlines
\ combine by min.
: DEADLINE ( ms -- n ) {: window:ms :}
   window MS>N {: want:n :}
   want 0 < if MEM-MAX-N exit then
   mono-ns {: now:n :}
   want MEM-MAX-N now - NS-PER-MS / > if MEM-MAX-N exit then
   want NS-PER-MS * now + ;

\ The window until a MONO-NS deadline: FOREVER for MEM-MAX-N, 0 once it has
\ passed, else the ms left rounded up so a wait for it reaches it; compared
\ before subtracting, so no deadline wraps.
: LEFT ( n -- ms )
   {: deadline:n :}
   deadline MEM-MAX-N = if FOREVER exit then
   mono-ns {: now:n :}
   deadline now <= if 0 >MS exit then
   deadline now - 1- NS-PER-MS / 1+ >MS ;

;package
