\ utf16.f - UTF-16 code units of UTF-8 text (UNITS and OFFSET, the measure LSP
\ positions take by default), the order of two texts' units (COMPARE), strict
\ UTF-16LE conversion both ways and strict UTF-16BE decoding. UNITS, OFFSET and
\ COMPARE take each byte UTF8:NEXT answers as `raw-byte` as one unit, U+FFFD,
\ departing from Unicode's maximal-subpart practice (chapter 3, "U+FFFD
\ Substitution of Maximal Subparts") only for a truncated sequence that starts
\ well (E2 82 then `A`, or F0 9F 98 at the span's end), which that practice
\ makes one U+FFFD. A negative length or unit index is E-STR-BOUNDS.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/be.f
require src/lib/error.f
require src/lib/le.f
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
$FF constant BYTE-MASK
16 constant UNIT-BITS
$FFFD constant REPLACEMENT

: SCALAR-UNITS ( n -- n )
   PAIR-FIRST < if 1 else 2 then ;

: NEXT-SCALAR ( str n -- n n )
   UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF nip REPLACEMENT swap ENDOF
   ;MATCH ;

: STEP ( n n str -- n n )
   {: units:n cursor:n s:str :}
   s cursor NEXT-SCALAR swap SCALAR-UNITS units + swap ;

public

\ A scalar below U+10000 is one unit, one at or above it a surrogate pair.
: UNITS ( str -- n )
   {: s:str :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   0 0 begin dup s STR:LEN < while s STEP repeat
   drop ;

\ The byte where a unit index starts: index 0 is byte 0, an index at or past the
\ span's units is its length, and an index inside a surrogate pair rounds to the
\ byte after that scalar. It inverts UNITS only at scalar boundaries.
: OFFSET ( str n -- n )
   {: s:str unit:n :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   unit 0 < if E-STR-BOUNDS throw then
   0 0 begin over unit < over s STR:LEN < and while s STEP repeat
   nip ;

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

private

\ A scalar's units in one number, the first unit in the high bits, so that
\ numbers order as the units do.
: UNIT-KEY ( n -- n )
   {: c:n :}
   c PAIR-FIRST < if c UNIT-BITS lshift exit then
   c SCALAR>PAIR swap UNIT-BITS lshift or ;

: KEY-STEP ( str n -- n n )
   NEXT-SCALAR swap UNIT-KEY swap ;

: ORDER ( n n -- n )
   2dup < if 2drop -1 exit then
   > if 1 else 0 then ;

: STEP-BOTH ( n n str str -- n n n )
   {: at-a:n at-b:n a:str b:str :}
   a at-a KEY-STEP {: key-a:n next-a:n :}
   b at-b KEY-STEP {: key-b:n next-b:n :}
   next-a next-b key-a key-b ORDER ;

public

\ -1, 0 or 1 by .NET's String.CompareOrdinal order of the texts' units: a
\ scalar at or above U+10000 sorts below U+E000..U+FFFF, a prefix first.
: COMPARE ( str str -- n )
   {: a:str b:str :}
   a STR:LEN 0 <  b STR:LEN 0 <  or if E-STR-BOUNDS throw then
   0 0 begin over a STR:LEN <  over b STR:LEN <  and while
      a b STEP-BOTH dup 0<> if nip nip exit then drop
   repeat
   {: at-a:n at-b:n :}
   a STR:LEN at-a -  b STR:LEN at-b -  ORDER ;

private

: LOW? ( n -- bool )
   {: unit:n :}
   unit LOW-FIRST >= unit LOW-END < and ;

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

: DECODE-UNITS ( str [ ^u8 -- n ] ^VEC:vector<u8> -- )
   {: s:str read v:^ :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   s STR:LEN UNIT-BYTES mod 0<> if E-UTF16 throw then
   0 begin dup s STR:LEN < while s read v DECODE-STEP repeat
   drop ;

: APPEND-UNIT ( n ^VEC:vector<u8> -- )
   {: unit:n v:^ :}
   unit BYTE-MASK and v VEC:PUSH c!
   unit BYTE-SHIFT rshift v VEC:PUSH c! ;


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

\ Every conversion appends to a vector without clearing it, strictly:
\ no replacement character, BOM, terminator or normalisation; NUL is ordinary.
\ A negative length is E-STR-BOUNDS before a byte moves. Input may not overlap
\ the destination's storage, which an append may move. A throw while
\ converting may leave part of the append; the caller discards it.
\ Two-byte little-endian units; a high-then-low pair is one scalar. An odd byte
\ length or an unpaired surrogate, high (at the span's end included) or low, is
\ E-UTF16.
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

;package
