\ visible.f - text with each Cc, Cf, Zl and Zp character written `U+` and at
\ least four uppercase hex digits, and each byte no UTF-8 character starts
\ written `\x` and two hex digits.
\
\ STORAGE CLASS. PROCESS-WIDE read-only table (src/lib/unicode/visible-data.f,
\ generated); any task may call.

require src/lib/vector.f
require src/lib/utf8-scalar.f
require src/lib/unicode/table.f
require src/lib/unicode/visible-data.f

package UNICODE-VISIBLE

public

\ Unicode General_Category Cc, Cf, Zl or Zp; false outside the scalars.
: HIDDEN? ( n -- bool )
   HIDDEN-RANGES UNICODE-TABLE:IN-RANGES? ;

private

: DIGITS ( n -- n ) {: cp:n :}
   cp $FFFF <= if 4 exit then
   cp $FFFFF <= if 5 exit then
   6 ;

\ Pushes the low count hex digits of n, highest first.
: HEX-PUT ( n n ^VEC:vector<u8> -- ) {: v:n count:n out:^ :}
   count 0 ?do
      s" 0123456789ABCDEF" STR:DATA v count 1- i - 4 * rshift $F and + c@
      out VEC:PUSH c!
   loop ;

\ The bytes written for the character at the cursor, and the cursor after it.
: STEP-LEN ( str n -- n n ) {: s:str at:n :}
   s at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF {: cp:n next:n :}
         cp HIDDEN? if cp DIGITS 2 + else next at - then next
      ENDOF
      raw-byte OF nip 4 swap ENDOF
   ;MATCH ;

\ Appends the character at the cursor; answers the cursor after it.
: STEP-PUT ( str n ^VEC:vector<u8> -- n ) {: s:str at:n out:^ :}
   s at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF {: cp:n next:n :}
         cp HIDDEN? if
            s" U+" out VEC:APPEND cp cp DIGITS out HEX-PUT
         else
            s STR:DATA at + next at - >str out VEC:APPEND
         then next
      ENDOF
      raw-byte OF {: b:n next:n :}
         s" \x" out VEC:APPEND b 2 out HEX-PUT next
      ENDOF
   ;MATCH ;

public

\ The bytes of the text's visible form.
: LEN ( str -- n ) {: s:str :}
   0 0 begin dup s STR:LEN < while s swap STEP-LEN -rot + swap repeat drop ;

\ Writes the text's visible form at the vector's end; the text may not lie in
\ the vector, whose growth releases it.
: APPEND ( str ^VEC:vector<u8> -- ) {: s:str v:^ :}
   0 begin dup s STR:LEN < while s swap v STEP-PUT repeat drop ;

;package
