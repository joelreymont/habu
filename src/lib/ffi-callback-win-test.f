\ oleaut32's DispCallFunc calls a CALLBACK: of 23 C arguments, all but the
\ first four in C's stack. A windows-x86-64 program: build it and run its MAIN
\ by hand. Fails on: an argument read from another stack slot than its
\ position's (the answer weighs each argument by its place), an i32 there not
\ sign-extended, a float there misread, or a str's base and length not read
\ from their two slots.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f
require src/lib/string.f
require src/lib/test/assert.f
require test/ffi-callback-wide.f

package FFI-CB-WIN-TEST
using FFI-CB
using FFI-CB-WIDE
private

LIBRARY oleaut32.dll
FUNCTION: DISP-CALL DispCallFunc ( n n n n n ^u8 ^u8 ^u8 -- i32 ) ;FUNCTION

24 constant VAR-BYTES                   \ a VARIANT
4 constant CC-STDCALL
5 constant VT-R8
3 constant VT-I4
20 constant VT-I8
create VTS WIDE-ARGC 2 * allot          \ each argument's VARTYPE
create VARS WIDE-ARGC VAR-BYTES * allot
create PVARS WIDE-ARGC cells allot      \ each VARIANT's address
create RESULT VAR-BYTES allot

CAST: >HALF ( ^u8 -- ^u16 )

: VT-OF ( n -- n ) {: ch:n :}
   ch [char] r = if VT-R8 exit then
   ch [char] i = if VT-I4 exit then
   VT-I8 ;

: VAR ( n -- ^u8 ) VAR-BYTES * VARS + ;
: SLOT ( n -- ^n ) VAR 8 + CELL-VIEW ;

: FILL ( -- )
   WIDE-ARGC 0 ?do
      WIDE-KINDS$ STR:DATA i + c@ {: ch:n :}
      ch VT-OF {: vt:n :}
      vt VTS i 2 * + >HALF w!
      vt i VAR >HALF w!
      i SLOT i ch WIDE-VALUE!
      i VAR FFI:>CELL PVARS i cells + CELL-VIEW !
   loop ;

\ DispCallFunc with no instance calls the address in its vtable offset.
: WIDE-CALL ( -- n )
   FILL
   WIDE TASK:SELF-CONTEXT ENTRY {: fn:n :}
   0 fn CC-STDCALL VT-I8 WIDE-ARGC VTS PVARS RESULT DISP-CALL
   WIDE UNBIND ;

global
: MAIN ( -- )
   T-RESET
   s" DispCallFunc succeeds" T-LABEL WIDE-CALL 0 T=
   s" the callback answers the sum of its arguments weighed by place" T-LABEL
   RESULT 8 + CELL-VIEW @ WIDE-ANSWER T=
   s" an n in C's stack reads back" T-LABEL WIDE-N @ 122 T=
   s" an i32 there reads back -2" T-LABEL WIDE-I32 @ -2 T=
   s" an r there reads back" T-LABEL WIDE-R @ 121 T=
   s" the str reads back whole" T-LABEL WIDE-STR @ -1 T=
   T-REPORT ;
private

;using
;using
;package
