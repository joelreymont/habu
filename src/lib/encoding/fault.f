\ fault.f - the fault of package ENCODING (src/lib/encoding.f), bytes an
\ encoding cannot decode, and what a decoder does at one, in a part of its own
\ so that each decoder part can use them.
\ STORAGE CLASS. PROCESS-WIDE constants.

require src/lib/error.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package ENCODING
public

-9890 constant E-FIRST
-9899 constant E-LAST
-9890 s" bytes the encoding cannot decode" ERROR:CODE E-DECODE

private

\ The Standard's decoder error: U+FFFD in its replacement mode, which the flag
\ says, and E-DECODE in its fatal mode.
: UNDECODED ( ^VEC:vector<u8> bool -- )
   {: v:^ lossy:bool :}
   lossy 0= if E-DECODE throw then
   $FFFD v UTF8:APPEND-SCALAR ;

;package
