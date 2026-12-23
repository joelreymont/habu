\ `.` and `u.` over MIN-N ($8000000000000000), whose negation is itself. The
\ engine's signed printer (src/habu/rt.f G-PRINT9) negates and then divides
\ unsigned, which reads the negated pattern as its magnitude; a signed divide
\ there writes bytes below '0'. `u.` shares the itoa shape: an edit to either
\ printer must keep both. src/lib/fmt.f's checked renderer is covered by
\ src/lib/fmt-test.f.
\ `.s` and `f.` are the engine's other printers: their text is read back from
\ fd 1, which `f.` writes straight to.

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/genio-core.f
require src/lib/ieee754.f

package PRINT-MIN-INT
private

$8000000000000000 constant MIN-N
$7FFFFFFFFFFFFFFF constant MAX-N
$100 constant SINK-CAP
$A constant LF
$5E constant SINK-MARK                  \ the device's own state cell

create SINK SINK-CAP allot
variable SINK-N
variable SINK-OVER                      \ a write past the buffer, latched
variable SINK-DEV

\ `.` and `u.` write through the engine's output funnel (src/lib/genio-core.f):
\ the sink is a write-only device appending to a buffer. Each case installs it,
\ prints one number, restores the terminal and only then asserts, so a failing
\ assertion reaches the terminal. A write operation may not throw, so an overrun
\ is latched and checked once at the end.
: SINK-RESET ( -- )
   0 SINK-N !  0 SINK-OVER ! ;

: SINK-PUT ( n -- ) {: c:n :}
   SINK-N @ SINK-CAP >= if 1 SINK-OVER ! exit then
   c >U8 SINK SINK-N @ + c!
   SINK-N @ 1+ SINK-N ! ;

: SINK-WRITE ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ SINK-PUT loop ;

: SINK-KEY ( -- n )
   GENIO:E-IO throw ;

: SINK-READY? ( -- bool )
   0 0= 0= ;

: SINK-READ ( ^u8 n -- n ) {: a:^ cap:n :}
   0 ;

: SINK-ACCEPT ( ^u8 n -- n ) {: a:^ cap:n :}
   -1 ;

: SINK-NOTHING ( -- ) ;

: SINK-BUILD ( -- GENIO:device )
   [: SINK-PUT ;] [: SINK-KEY ;] [: SINK-READY? ;] [: SINK-READ ;]
   [: SINK-WRITE ;] [: SINK-ACCEPT ;] [: SINK-NOTHING ;] [: SINK-NOTHING ;]
   [: SINK-NOTHING ;] SINK-MARK GENIO:DEVICE ;

: SINK@ ( -- GENIO:device )
   SINK-DEV @ GENIO:>DEVICE ;

\ Both printers end their text with a newline, so the case compares what came
\ before it and asserts the newline separately.
: BODY$ ( -- str )
   SINK-N @ 0= if SINK 0 >str exit then
   SINK SINK-N @ 1- >str ;

: TERMINATOR ( -- n )
   SINK-N @ 0= if 0 exit then
   SINK SINK-N @ 1- + c@ ;

: DOT-CAPTURED ( n -- ) {: v:n :}
   SINK-RESET
   SINK@ GENIO:OUTPUT!
   v .
   GENIO:TERMINAL GENIO:OUTPUT! ;

: U-CAPTURED ( n -- ) {: v:n :}
   SINK-RESET
   SINK@ GENIO:OUTPUT!
   v u.
   GENIO:TERMINAL GENIO:OUTPUT! ;

: CHECKED ( str -- ) {: ws:str :}
   BODY$ ws T$=
   TERMINATOR LF T=
   SINK-OVER @ 0 T= ;

: T-DOT ( n str -- ) {: v:n ws:str :}
   ws T-LABEL
   v DOT-CAPTURED
   ws CHECKED ;

: T-U. ( n str -- ) {: v:n ws:str :}
   ws T-LABEL
   v U-CAPTURED
   ws CHECKED ;

\ fd 1 on a pipe while a printer runs; STDOUT-BACK restores it and answers what
\ reached the pipe, so a failing assertion after it reaches the terminal.
variable FD1-KEPT
variable CAP-R
variable CAP-W
variable CAP-N
create CAP-BUF SINK-CAP allot

: FREE-FD ( n -- n ) begin dup 1 0 fcntl 0 < 0= while 1+ repeat ;

: STDOUT-TO-PIPE ( -- )
   pipe 0 <> if 1 throw then CAP-W ! CAP-R !
   10 FREE-FD FD1-KEPT !
   1 FD1-KEPT @ dup2 drop
   CAP-W @ 1 dup2 drop
   CAP-W @ close ;

: STDOUT-BACK ( -- str )
   FD1-KEPT @ 1 dup2 drop
   FD1-KEPT @ close
   CAP-R @ CAP-BUF SINK-CAP SPAN:MAKE read CAP-N !
   CAP-R @ close
   CAP-BUF CAP-N @ 0 max >str ;

: DOTS-CASE ( -- )
   s" .s writes the stack's cells, deepest first, and leaves them" T-LABEL
   STDOUT-TO-PIPE 7 -3 .s STDOUT-BACK {: out:str :}
   -3 T= 7 T=
   out S\" 7\n-3\n" T$= ;

: FDOT ( n -- ) IEEE754:BITS>F64 f. ;

\ `nan` for a NaN whatever its sign, `inf` or `-inf` for an infinity, else the
\ sign bit's `-`, the truncated magnitude, which saturates at MAX-N, and the
\ first six digits of the rest, truncated.
: FDOT-CASE ( -- )
   s" f. writes nan, inf, a saturated magnitude and six truncated digits" T-LABEL
   STDOUT-TO-PIPE
   0 FDOT  $8000000000000000 FDOT  $BFF8000000000000 FDOT
   $3FF00001FE07017C FDOT  1 FDOT
   $43DFFFFFFFFFFFFF FDOT  $43E0000000000000 FDOT
   $7FF0000000000000 FDOT  $FFF0000000000000 FDOT
   $7FF8000000000000 FDOT  $FFF8000000000000 FDOT
   STDOUT-BACK
   S\" 0.000000\n-0.000000\n-1.500000\n1.000001\n0.000000\n9223372036854774784.000000\n9223372036854775807.000000\ninf\n-inf\nnan\nnan\n"
   T$= ;

public

: PRINT-MIN-INT-RUN ( -- )
   T-RESET
   SINK-BUILD GENIO:DEVICE>N SINK-DEV !

   MIN-N     s" -9223372036854775808" T-DOT
   MIN-N 1+  s" -9223372036854775807" T-DOT   \ the neighbour that negates cleanly
   MAX-N     s" 9223372036854775807"  T-DOT
   -1        s" -1"                   T-DOT
   0         s" 0"                    T-DOT
   7         s" 7"                    T-DOT

   \ MIN-N's pattern is the magnitude the signed printer needs.
   MIN-N     s" 9223372036854775808"  T-U.
   MIN-N 1+  s" 9223372036854775809"  T-U.
   MAX-N     s" 9223372036854775807"  T-U.
   -1        s" 18446744073709551615" T-U.
   0         s" 0"                    T-U.

   SINK@ GENIO:CLOSE
   DOTS-CASE
   FDOT-CASE
   T-REPORT ;

;package

PRINT-MIN-INT:PRINT-MIN-INT-RUN
