\ utf16.f - UTF-16 code units of UTF-8 text (UNITS and OFFSET, the measure LSP
\ positions take by default), the order of two texts' units (COMPARE), the same
\ three for WTF-8 text (WTF8-UNITS, WTF8-OFFSET, WTF8-COMPARE), strict UTF-16LE
\ conversion both ways, strict UTF-16BE decoding, WTF-8 to and from UTF-16LE in
\ a caller's span (WTF8>LE, LE>WTF8), UTF-16LE appended to a vector as WTF-8
\ (APPEND-LE>WTF8), and WTF-8 appended to a vector as .NET's UTF-8 of it
\ (WTF8>UTF8+). UNITS, OFFSET and
\ COMPARE take each byte UTF8:NEXT answers as `raw-byte` as one unit, U+FFFD,
\ departing from Unicode's maximal-subpart practice (chapter 3, "U+FFFD
\ Substitution of Maximal Subparts") only for a truncated sequence that starts
\ well (E2 82 then `A`, or F0 9F 98 at the span's end), which that practice
\ makes one U+FFFD. A negative length or unit index is E-STR-BOUNDS, thrown
\ before a byte moves, except at WTF8>UTF8+, which takes a length of 0 or
\ more. Every conversion is strict but for WTF8>UTF8+'s U+FFFD for a lone
\ surrogate: no replacement character, BOM, terminator or normalisation; NUL
\ is ordinary; input may not overlap the destination. An APPEND- conversion
\ and WTF8>UTF8+ append to a vector without clearing it, which may move its
\ storage; a throw may leave part of the append, which the caller discards.
\ WTF-8 is UTF-8 that also
\ spells a surrogate, U+D800 to U+DFFF, in its three bytes ED A0 80 to ED BF BF,
\ so any UTF-16 converts to bytes and back unchanged: a pair is always the
\ four-byte scalar it encodes. WTF8>LE and LE>WTF8 write from the span's start
\ and answer the bytes written, or -1 when they do not fit, the span's bytes
\ then unspecified. The WTF8- measures take the UTF-16 the text encodes: a
\ surrogate's three bytes are one unit, a high one's before a low one's too (the
\ two units of two WTF-8 texts joined bytewise), and the rest is taken as UNITS
\ takes it. COMPARE and WTF8-COMPARE step a unit at a time: a lone high
\ surrogate's next unit meets the low one of a pair in the other text.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/be.f
require src/lib/error.f
require src/lib/le.f
require src/lib/span.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package UTF16
public

-9530 constant E-FIRST
-9539 constant E-LAST
-9530 s" UTF-16 of odd byte length or with an unpaired surrogate" ERROR:CODE E-UTF16
-9531 s" UTF-8 that UTF8:NEXT reads as a raw byte" ERROR:CODE E-UTF8

private

$10000 constant PAIR-FIRST        \ the first scalar UTF-16 writes as a surrogate pair
$D800 constant HIGH-FIRST         \ the first high (leading) surrogate
$DC00 constant LOW-FIRST          \ the first low (trailing) surrogate
$E000 constant LOW-END            \ the first unit past the low surrogates
10 constant PAIR-SHIFT            \ the scalar bits each surrogate carries
$3FF constant PAIR-MASK
2 constant UNIT-BYTES
8 constant BYTE-SHIFT
$FFFD constant REPLACEMENT

: SCALAR-UNITS ( n -- n )
   PAIR-FIRST < if 1 else 2 then ;

\ The step's scalar and next byte, a byte it answers as `raw-byte` U+FFFD.
: STEP>CODE ( UTF8:scalar-step -- n n )
   MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF nip REPLACEMENT swap ENDOF
   ;MATCH ;

: UTF8-CODE ( str n -- n n )
   UTF8:NEXT STEP>CODE ;

\ The words below take CODE, which answers the code at a byte and the next byte:
\ UTF8-CODE, or WTF8-CODE for WTF-8 text.
: STEP ( n n str [ str n -- n n ] -- n n )
   {: units:n cursor:n s:str code :}
   s cursor code execute swap SCALAR-UNITS units + swap ;

: UNITS-BY ( str [ str n -- n n ] -- n )
   {: s:str code :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   0 0 begin dup s STR:LEN < while s code STEP repeat
   drop ;

: OFFSET-BY ( str n [ str n -- n n ] -- n )
   {: s:str unit:n code :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   unit 0 < if E-STR-BOUNDS throw then
   0 0 begin over unit < over s STR:LEN < and while s code STEP repeat
   nip ;

public

\ A scalar below U+10000 is one unit, one at or above it a surrogate pair.
: UNITS ( str -- n )
   [: UTF8-CODE ;] UNITS-BY ;

\ The byte where a unit index starts: index 0 is byte 0, an index at or past the
\ span's units is its length, and an index inside a surrogate pair rounds to the
\ byte after that scalar. It inverts UNITS only at scalar boundaries.
: OFFSET ( str n -- n )
   [: UTF8-CODE ;] OFFSET-BY ;

\ The scalar a high and a low surrogate encode; the caller checks their ranges.
: PAIR>SCALAR ( n n -- n )
   {: high:n low:n :}
   high HIGH-FIRST - PAIR-SHIFT lshift  low LOW-FIRST - or  PAIR-FIRST + ;

\ The high and low surrogates of a scalar the caller knows is above U+FFFF.
: SCALAR>PAIR ( n -- n n )
   PAIR-FIRST - {: bits:n :}
   bits PAIR-SHIFT rshift HIGH-FIRST +  bits PAIR-MASK and LOW-FIRST + ;

\ Whether the unit is a high (leading) surrogate, $D800 to $DBFF: a text cut
\ into pieces must not end a piece on one.
: HIGH? ( n -- bool )
   {: unit:n :}
   unit HIGH-FIRST >= unit LOW-FIRST < and ;

\ Whether the unit is a low (trailing) surrogate, $DC00 to $DFFF.
: LOW? ( n -- bool )
   {: unit:n :}
   unit LOW-FIRST >= unit LOW-END < and ;

private

\ A place is a byte and the low surrogate due from the pair before it, else 0,
\ which no surrogate is. The unit at a place, and the next place.
: UNIT-STEP ( str n n [ str n -- n n ] -- n n n )
   {: s:str at:n low:n code :}
   low 0<> if low at 0 exit then
   s at code execute {: c:n next:n :}
   c PAIR-FIRST < if c next 0 exit then
   c SCALAR>PAIR {: high:n second:n :}
   high next second ;

\ Positive while units are left from the place.
: LEFT ( n n str -- n )
   {: at:n low:n s:str :}
   s STR:LEN at -  low 0<> if 1+ then ;

: ORDER ( n n -- n )
   2dup < if 2drop -1 exit then
   > if 1 else 0 then ;

: BOTH-LEFT? ( n n n n str str -- n n n n bool )
   {: at-a:n low-a:n at-b:n low-b:n a:str b:str :}
   at-a low-a at-b low-b
   at-a low-a a LEFT 0 >  at-b low-b b LEFT 0 >  and ;

\ Both texts' next places and the order of their units at the given ones.
: STEP-BOTH ( n n n n str str [ str n -- n n ] -- n n n n n )
   {: at-a:n low-a:n at-b:n low-b:n a:str b:str code :}
   a at-a low-a code UNIT-STEP {: unit-a:n next-a:n then-a:n :}
   b at-b low-b code UNIT-STEP {: unit-b:n next-b:n then-b:n :}
   next-a then-a next-b then-b unit-a unit-b ORDER ;

: COMPARE-BY ( str str [ str n -- n n ] -- n )
   {: a:str b:str code :}
   a STR:LEN 0 <  b STR:LEN 0 <  or if E-STR-BOUNDS throw then
   0 0 0 0 begin a b BOTH-LEFT? while
      a b code STEP-BOTH dup 0<> if nip nip nip nip exit then drop
   repeat
   {: at-a:n low-a:n at-b:n low-b:n :}
   at-a low-a a LEFT  at-b low-b b LEFT  ORDER ;

public

\ -1, 0 or 1 by .NET's String.CompareOrdinal order of the texts' units: a
\ scalar at or above U+10000 sorts below U+E000..U+FFFF, a prefix first.
: COMPARE ( str str -- n )
   [: UTF8-CODE ;] COMPARE-BY ;

private

\ The decoding words below take READ, which answers the unit at a byte in the
\ input's byte order (LE:U16@ or BE:U16@).
: APPEND-PAIR ( n n str [ ^u8 -- n ] ^VEC:vector<u8> -- n )
   {: high:n at:n s:str read v:^ :}
   at UNIT-BYTES + s STR:LEN >= if E-UTF16 throw then
   s STR:DATA at UNIT-BYTES + + read execute {: low:n :}
   low LOW? 0= if E-UTF16 throw then
   high low PAIR>SCALAR v UTF8:APPEND-SCALAR
   at UNIT-BYTES 2 * + ;


: DECODE-STEP ( n str [ ^u8 -- n ] ^VEC:vector<u8> -- n )
   {: at:n s:str read v:^ :}
   s STR:DATA at + read execute {: unit:n :}
   unit HIGH? if unit at s read v APPEND-PAIR exit then
   unit LOW? if E-UTF16 throw then
   unit v UTF8:APPEND-SCALAR
   at UNIT-BYTES + ;

: CHECK-LENGTH ( str -- )
   {: s:str :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   s STR:LEN UNIT-BYTES mod 0<> if E-UTF16 throw then ;

: DECODE-UNITS ( str [ ^u8 -- n ] ^VEC:vector<u8> -- )
   {: s:str read v:^ :}
   s CHECK-LENGTH
   0 begin dup s STR:LEN < while s read v DECODE-STEP repeat
   drop ;

: APPEND-UNIT ( n ^VEC:vector<u8> -- )
   {: unit:n v:^ :}
   unit >U8 v VEC:PUSH c!
   unit BYTE-SHIFT rshift >U8 v VEC:PUSH c! ;


: APPEND-SCALAR-LE ( n ^VEC:vector<u8> -- )
   {: scalar:n v:^ :}
   scalar PAIR-FIRST < if scalar v APPEND-UNIT exit then
   scalar SCALAR>PAIR {: high:n low:n :}
   high v APPEND-UNIT  low v APPEND-UNIT ;


: ENCODE-STEP ( n str ^VEC:vector<u8> -- n )
   {: at:n s:str v:^ :}
   s at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF swap v APPEND-SCALAR-LE ENDOF
      raw-byte OF 2drop E-UTF8 throw ENDOF
   ;MATCH ;

public

\ Two-byte little-endian units, a high-then-low pair one scalar; an odd byte
\ length or an unpaired surrogate (a high at the span's end too) is E-UTF16.
: APPEND-LE>UTF8 ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s [: LE:U16@ ;] v DECODE-UNITS ;

\ APPEND-LE>UTF8 with two-byte big-endian units.
: APPEND-BE>UTF8 ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s [: BE:U16@ ;] v DECODE-UNITS ;

\ A scalar at or above U+10000 becomes a surrogate pair; every raw byte -
\ malformed, overlong, an encoded surrogate, past U+10FFFF or truncated - is
\ E-UTF8.
: APPEND-UTF8>LE ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   0 begin dup s STR:LEN < while s v ENCODE-STEP repeat
   drop ;

private

$ED constant SURROGATE-LEAD
3 constant SURROGATE-BYTES
$80 constant CONT-TAG
$3F constant CONT-BITS
6 constant CONT-SHIFT

: SURROGATE? ( n -- bool )
   {: unit:n :}
   unit HIGH-FIRST >= unit LOW-END < and ;

: SURROGATE! ( n ^u8 -- )
   {: unit:n p:^ :}
   SURROGATE-LEAD p c!
   unit CONT-SHIFT rshift CONT-BITS and CONT-TAG or >U8 p 1+ c!
   unit CONT-BITS and CONT-TAG or >U8 p 2 + c! ;

\ The scalar or surrogate as UTF-16LE at byte out of the span: the next byte,
\ or -1 when it does not fit.
: UNITS>SPAN ( n SPAN:span<u8> n -- n )
   {: code:n dst out:n :}
   code SCALAR-UNITS UNIT-BYTES * out + {: next:n :}
   next dst SPAN:LEN > if -1 exit then
   code PAIR-FIRST < if code dst out SPAN:AT LE:U16! next exit then
   code SCALAR>PAIR {: high:n low:n :}
   high dst out SPAN:AT LE:U16!
   low dst out UNIT-BYTES + SPAN:AT LE:U16!
   next ;

\ The character at byte at as units at byte out of the span: the next byte
\ and out, out -1 when they do not fit.
: WTF8-STEP ( n n str SPAN:span<u8> -- n n )
   {: at:n out:n s:str dst :}
   s at UTF8:NEXT-WTF8 MATCH UTF8:scalar-step
      scalar OF swap dst out UNITS>SPAN ENDOF
      raw-byte OF 2drop E-UTF8 throw ENDOF
   ;MATCH ;

\ The unit at byte at, or the scalar of a high-then-low pair there, and the
\ bytes it takes.
: CODE-AT ( str n -- n n )
   {: s:str at:n :}
   s STR:DATA at + LE:U16@ {: unit:n :}
   unit HIGH? 0=  at UNIT-BYTES + s STR:LEN >=  or if unit UNIT-BYTES exit then
   s STR:DATA at UNIT-BYTES + + LE:U16@ {: low:n :}
   low LOW? 0= if unit UNIT-BYTES exit then
   unit low PAIR>SCALAR UNIT-BYTES 2 * ;

\ The code at byte at as WTF-8 at byte out of the span: the next byte and
\ out, out -1 when it does not fit.
: LE-STEP ( n n str SPAN:span<u8> -- n n )
   {: at:n out:n s:str dst :}
   s at CODE-AT {: code:n bytes:n :}
   code SURROGATE? {: lone:bool :}
   lone if SURROGATE-BYTES else code UTF8:SCALAR-WIDTH then out + {: next:n :}
   at bytes +
   next dst SPAN:LEN > if -1 exit then
   lone if code dst out SPAN:AT SURROGATE! next exit then
   code dst out SPAN:AT UTF8:SCALAR! drop next ;

3 constant WTF8-UNIT-MOST         \ the most WTF-8 bytes one unit takes

public

\ A surrogate's three bytes are one unit; a high surrogate's bytes followed by a
\ low one's, and every other byte APPEND-UTF8>LE rejects, are E-UTF8.
: WTF8>LE ( str SPAN:span<u8> -- n )
   {: s:str dst :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   0 0 begin over s STR:LEN < over 0 >= and while s dst WTF8-STEP repeat
   nip ;

\ A high-then-low pair is one scalar, any other surrogate its three bytes. An
\ odd byte length is E-UTF16.
: LE>WTF8 ( str SPAN:span<u8> -- n )
   {: s:str dst :}
   s CHECK-LENGTH
   0 0 begin over s STR:LEN < over 0 >= and while s dst LE-STEP repeat
   nip ;

\ LE>WTF8's text, appended through room for three bytes a unit; an odd or
\ negative byte length throws before the vector grows.
: APPEND-LE>WTF8 ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s CHECK-LENGTH
   v VEC:COUNT {: old:n :}
   s v s STR:LEN UNIT-BYTES / WTF8-UNIT-MOST * VEC:EXTEND-N LE>WTF8
   v swap old + VEC:RESIZE-N ;

private

4 constant SEQUENCE-MOST          \ the most bytes a UTF-8 sequence takes
\ NEXT-WTF8's code, U+FFFD for a `raw-byte`, in the text cut after the longest
\ sequence at the byte, where a high surrogate before a low one is itself.
: WTF8-CODE ( str n -- n n )
   {: s:str at:n :}
   s STR:DATA  at SEQUENCE-MOST + s STR:LEN min  >str  at UTF8:NEXT-WTF8 STEP>CODE ;

public

\ UNITS of WTF-8 text.
: WTF8-UNITS ( str -- n )
   [: WTF8-CODE ;] UNITS-BY ;

\ OFFSET of WTF-8 text.
: WTF8-OFFSET ( str n -- n )
   [: WTF8-CODE ;] OFFSET-BY ;

\ COMPARE of WTF-8 texts.
: WTF8-COMPARE ( str str -- n )
   [: WTF8-CODE ;] COMPARE-BY ;

private

\ The character at byte at, appended to the vector: the next byte.
: REPLACE-STEP ( n str ^VEC:vector<u8> -- n )
   {: at:n s:str v:^ :}
   s at UTF8:NEXT-WTF8 MATCH UTF8:scalar-step
      scalar OF
         {: c:n next:n :}
         c SURROGATE? if REPLACEMENT else c then v UTF8:APPEND-SCALAR
         next
      ENDOF
      raw-byte OF 2drop E-UTF8 throw ENDOF
   ;MATCH ;

public

\ The UTF-8 .NET's Encoding.UTF8.GetBytes writes for the text's UTF-16: a lone
\ surrogate is U+FFFD, EF BF BD, and every byte WTF8>LE rejects is E-UTF8.
: WTF8>UTF8+ ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   0 begin dup s STR:LEN < while s v REPLACE-STEP repeat
   drop ;

;package
