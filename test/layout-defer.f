\ layout-defer.f - DEFER-LAYOUT-BUFFER, a layout column whose region and count
\ cells are bound at run time: its accessor checks like LAYOUT-BUFFER's,
\ NAME-BIND sizes from the counted need reusing the largest region, and
\ NAME-GROW carries live cells over.

require src/lib/test/assert.f

T-RESET

\ A deferred column over an arity-0 nominal scalar family (width 1).
NEWTYPE dtk

\ The declaration itself is the decisive assertion: if the checker rejected the
\ deferred accessor body, this line throws and the load fails.
DEFER-LAYOUT-BUFFER DTK-AT dtk

\ A test id is any integer; the casts give it the nominal it is stored as.
CAST: N>DTK ( n -- dtk )
CAST: DTK>N ( dtk -- n )

: DTK-GET ( n -- n )  DTK-AT @ DTK>N ;
: DTK-PUT ( n n -- ) {: v:n i:n :}  v N>DTK i DTK-AT ! ;

\ (B) bind to 3 (derived count); zero image; store + read back
3 DTK-AT-BIND
0 DTK-GET 0 T=                       \ fresh region reads as family id 0
11 0 DTK-PUT  22 1 DTK-PUT  33 2 DTK-PUT
0 DTK-GET 11 T=
1 DTK-GET 22 T=
2 DTK-GET 33 T=

\ (D) grow-to-largest: bind to 5 allots a fresh larger region (zero image)
5 DTK-AT-BIND
4 DTK-GET 0 T=                       \ new slot present and zeroed
44 4 DTK-PUT  4 DTK-GET 44 T=

\ (E) shrink reuses the region
2 DTK-AT-BIND
0 DTK-GET 0 T=

\ Copy-on-grow (NAME-GROW) keeps live cells across a two-phase grow.
variable DTK-BASE
CAST: DTK-ADDR ( ^dtk -- n )   \ read the accessor's base pointer as a number

\ (G) copy-on-grow preserves live cells: bind to 3, write, GROW past capacity;
\ every live cell is byte-identical in the moved region and new cells read 0.
3 DTK-AT-BIND
111 0 DTK-PUT  222 1 DTK-PUT  333 2 DTK-PUT
7 DTK-AT-GROW                        \ 7 > cap 5 -> realloc, copy live 3, zero the tail
0 DTK-GET 111 T=                     \ live cell carried byte-identical
1 DTK-GET 222 T=
2 DTK-GET 333 T=
3 DTK-GET 0 T=                       \ grown-into cells zeroed
6 DTK-GET 0 T=

\ (H) grow-to-at-least: G's grow to 7 doubled the region (cap 5 -> max(10,7)=10),
\ so growing to 8 fits and reuses it in place - the accessor base does not move.
0 DTK-AT DTK-ADDR DTK-BASE !
8 DTK-AT-GROW
0 DTK-AT DTK-ADDR DTK-BASE @ T=      \ base unmoved => capacity grew past the request
0 DTK-GET 111 T=
7 DTK-GET 0 T=                       \ index 7 now exposed and zeroed

\ (K) a within-capacity grow ZEROES the newly exposed slots even when a prior
\ shrink left them dirty: write index 5, shrink live below it, grow back -> 0.
555 5 DTK-PUT
3 DTK-AT-BIND                        \ shrink live to 3 (region reused, index 5 dirty)
8 DTK-AT-GROW                        \ grow back within cap -> exposes [3,8), zeroes them
5 DTK-GET 0 T=                       \ index 5 zeroed, not the stale 555

\ The definer rejects the illegal types LAYOUT-BUFFER rejects.
DEFLINEAR dfl-lin
SUMTYPE dfl-owned
   VARIANT hold dfl-lin ;VARIANT
;SUMTYPE

TYPED-VARIABLE DFL-EVAL-A ^u8
variable DFL-EVAL-U
: DFL-EVAL-RUN ( -- )  DFL-EVAL-A @ DFL-EVAL-U @ >str evaluate-closed ;
: DFL-EVAL ( str -- n ) {: s:str :}
   s STR:LEN DFL-EVAL-U ! s STR:DATA DFL-EVAL-A !  [: DFL-EVAL-RUN ;] catch ;

s" DEFER-LAYOUT-BUFFER DC-OPEN dfl-owned" DFL-EVAL 70 T=
\ A second declaration of the column redefines its accessor.
REJECTION:CAPTURE
s" DEFER-LAYOUT-BUFFER DTK-AT dtk" DFL-EVAL 70 T=
REJECTION:BUFFER-OFF
REJECTION:BUFFER$ s" error[E-DUPLICATE-DEFINITION]" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" `DTK-AT`" STR:CONTAINS? TTRUE
s" DEFER-LAYOUT-BUFFER DC-BAD TFAM:BAD" DFL-EVAL 70 T=

T-REPORT
