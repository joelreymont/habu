\ ffi-callback-wide.f - the callback of 23 C arguments that
\ src/lib/ffi-callback-test.f and src/lib/ffi-callback-win-test.f call through
\ a C caller: WIDE, its body, each argument's value and the answer.
require src/lib/string.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f

package FFI-CB-WIDE
using FFI-CB
public

CALLBACK: WIDE ( n r n r n r n r n r n r n str r i32 r n r n r n -- n )
   0 FALLBACK ;CALLBACK

23 constant WIDE-ARGC
27333 constant WIDE-ANSWER
variable WIDE-N                          \ the stack arguments the body read
variable WIDE-I32
variable WIDE-R
variable WIDE-STR

\ S and s are one str's base and length.
: WIDE-KINDS$ ( -- str ) s" nrnrnrnrnrnrnSsrirnrnrn" ;
: WIDE-TEXT$ ( -- str ) s" xyz" ;

private

CAST: >WIDE-R ( ^n -- ^r )

: WT ( n n n -- n ) * + ;
: WTR ( n r n -- n ) swap f>s swap * + ;

\ Each argument weighed by its place, the str by its length plus its first
\ byte; the last n, the i32, the last r and the str are kept.
: WIDE-IMPL ( n r n r n r n r n r n r n str r n r n r n r n -- n )
   {: a:n b:r c:n d:r e:n f:r g:n h:r j:n k:r l:n m:r o:n s:str
      p:r q:n t:r u:n v:r y:n z:r aa:n :}
   aa WIDE-N !  q WIDE-I32 !  z f>s WIDE-R !
   s WIDE-TEXT$ STR:= bool>n WIDE-STR !
   0  a 1 WT  b 2 WTR  c 3 WT  d 4 WTR  e 5 WT  f 6 WTR  g 7 WT  h 8 WTR
   j 9 WT  k 10 WTR  l 11 WT  m 12 WTR  o 13 WT
   s STR:LEN s STR:DATA c@ + 14 WT
   p 15 WTR  q 16 WT  t 17 WTR  u 18 WT  v 19 WTR  y 20 WT  z 21 WTR
   aa 22 WT ;

' WIDE-IMPL WIDE-BODY !

public

\ Stores C argument c of kind ch at cell: 101 on by place, the str's halves
\ one place; the i32 is $FFFFFFFE, which reads -2 only sign-extended.
: WIDE-VALUE! ( ^n n n -- )
   {: cell:^ c:n ch:n :}
   c 14 < if c 1+ else c then 100 + {: v:n :}
   ch [char] r = if v s>f cell >WIDE-R ! exit then
   ch [char] S = if WIDE-TEXT$ STR:DATA FFI:>CELL cell ! exit then
   ch [char] s = if WIDE-TEXT$ STR:LEN cell ! exit then
   ch [char] i = if $FFFFFFFE cell ! exit then
   v cell ! ;

private

;using
;package
