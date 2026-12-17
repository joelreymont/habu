\ collate.f - text order by the Unicode Collation Algorithm (UTS #10) with
\ CLDR's root collation: CLDR 46's allkeys_CLDR.txt for Unicode 16.0.0, the
\ order of ICU's root locale on FCD text (NFC and NFD included), at three
\ levels with non-ignorable variable weighting. KEY appends a span's sort key
\ to a vector, and keys in byte order are spans in collation order; COMPARE
\ answers -1, 0 or 1 as one span sorts before, with or after another.
\ Canonically equivalent spans, and spans that differ only by completely
\ ignorable scalars such as most controls, have one key; no weight is 0000,
\ so bytes appended after 0000 order spans of one key. Malformed UTF-8
\ throws UNICODE:E-UTF8.
\ A span is put in NFD and walked by scalar (UTS #10 S2). At each scalar no
\ match took, the longest contraction of it and the next one or two scalars
\ no match took is the match (S2.1), else its own entry; then each later
\ non-starter up to the next starter joins the match, and is taken, when no
\ scalar left between has its combining class or a higher one and the joined
\ scalars are a contraction (S2.1.1-S2.1.3). A scalar with no entry has the
\ implicit elements [AAAA.0020.0002][BBBB.0000.0000] of UTS #10 10.1.3. The
\ key is the nonzero primary weights, 0000, the nonzero secondaries, 0000,
\ the nonzero tertiaries, each weight two bytes, high byte first.
\ STORAGE CLASS. PROCESS-WIDE read-only tables; any task may call. KEY and
\ COMPARE take working vectors from the heap and give them back.

require src/lib/heap.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/string.f
require src/lib/utf8-scalar.f
require src/lib/unicode.f
require src/lib/unicode/table.f
require src/lib/unicode/collate-data.f

package COLLATE

private

\ A walked scalar packs its value, its canonical combining class from bit
\ 21, TAKEN once a discontiguous match took it, and from NEXT-SHIFT the index
\ of the next scalar whose class differs from its own.
21 constant CLASS-SHIFT
$1FFFFF constant SCALAR-MASK
$FF constant CLASS-MASK
$20000000 constant TAKEN
32 constant NEXT-SHIFT
\ An entry's value packs element offset * 2^9 + CONTRACTS when a contraction
\ starts with the scalar + element count.
9 constant OFFSET-SHIFT
$100 constant CONTRACTS
$FF constant COUNT-MASK
\ A contraction key packs its scalars 21 bits each, the first from bit 42.
21 constant KEY-SHIFT
3 constant CONTRACTION-MAX
\ An element packs primary * 2^16 + secondary * 2^5 + tertiary.
16 constant PRIMARY-SHIFT
5 constant SECONDARY-SHIFT
$7FF constant SECONDARY-MASK
$1F constant TERTIARY-MASK
4 constant IMPLICIT-WIDTH
$FBC0 constant UNASSIGNED-BASE
15 constant IMPLICIT-SHIFT
$7FFF constant IMPLICIT-MASK
$8000 constant IMPLICIT-BIT
$20 constant COMMON-SECONDARY
2 constant COMMON-TERTIARY

: PUSH-N ( n ^VEC:vector<n> -- )
   VEC:PUSH ! ;

: SCALAR@ ( ^VEC:vector<n> n -- n )
   VEC:AT @ SCALAR-MASK and ;

: CLASS@ ( ^VEC:vector<n> n -- n )
   VEC:AT @ CLASS-SHIFT rshift CLASS-MASK and ;

: TAKEN? ( ^VEC:vector<n> n -- bool )
   VEC:AT @ TAKEN and 0<> ;

: TAKE ( ^VEC:vector<n> n -- )
   VEC:AT {: at:^ :}
   at @ TAKEN or at ! ;

: SCALAR-AT ( str n -- n n )
   UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF ENDOF
   ;MATCH ;

\ Appends each scalar of NFD bytes with its class and the index of the next
\ scalar of another class.
: DECODE ( str ^VEC:vector<n> -- )
   {: text:str v:^ :}
   0 begin dup text STR:LEN < while
      text swap SCALAR-AT {: cp:n next:n :}
      cp UNICODE:COMBINING-CLASS CLASS-SHIFT lshift cp or v PUSH-N
      next
   repeat drop
   v VEC:COUNT {: count:n :}
   count count 1- begin dup 0 >= while
      {: later:n i:n :}
      i 1+ count < if v i 1+ CLASS@ v i CLASS@ = else false then
      if later else i 1+ then {: nd:n :}
      v i VEC:AT dup @ nd NEXT-SHIFT lshift or swap !
      nd i 1-
   repeat 2drop ;

: SINGLE ( n -- n bool )
   UNICODE-COLLATE-DATA:SINGLES UNICODE-TABLE:PAIR ;

: CONTRACTION ( n -- n bool )
   UNICODE-COLLATE-DATA:CONTRACTIONS UNICODE-TABLE:PAIR ;

\ Appends an entry's elements.
: ELEMENTS+ ( n ^VEC:vector<n> -- )
   {: value:n ces:^ :}
   UNICODE-COLLATE-DATA:ELEMENTS value OFFSET-SHIFT rshift cells +
   {: at:^ :}
   value COUNT-MASK and 0 ?do at i cells + @ ces PUSH-N loop ;

: ELEMENT ( n n n -- n )
   {: p:n sec:n t:n :}
   p PRIMARY-SHIFT lshift sec SECONDARY-SHIFT lshift or t or ;

\ A scalar's implicit base primary and the scalar its second weight counts
\ from, 0 when that weight is the low 15 bits and the base adds the rest.
: IMPLICIT-BASE ( n -- n n )
   UNICODE-COLLATE-DATA:IMPLICITS IMPLICIT-WIDTH UNICODE-TABLE:RANGE-ENTRY
   0= if drop UNASSIGNED-BASE 0 exit then
   {: entry:^ :}
   entry 2 cells + @ entry 3 cells + @ ;

: IMPLICIT-WEIGHTS ( n -- n n )
   {: cp:n :}
   cp IMPLICIT-BASE {: base:n start:n :}
   start 0<> if base cp start - IMPLICIT-BIT or exit then
   base cp IMPLICIT-SHIFT rshift +
   cp IMPLICIT-MASK and IMPLICIT-BIT or ;

: IMPLICIT ( n ^VEC:vector<n> -- )
   {: cp:n ces:^ :}
   cp IMPLICIT-WEIGHTS {: a:n b:n :}
   a COMMON-SECONDARY COMMON-TERTIARY ELEMENT ces PUSH-N
   b 0 0 ELEMENT ces PUSH-N ;

\ The first index past at that no match took, or the count.
: LIVE-AFTER ( ^VEC:vector<n> n -- n )
   {: v:^ at:n :}
   at 1+ begin dup v VEC:COUNT < while
      v over TAKEN? 0= if exit then
      1+
   repeat ;

\ The first live index from the next scalar of another class than j's: a
\ run's classes never fall in NFD, so each scalar passed has j's class and
\ is blocked.
: PAST-CLASS ( ^VEC:vector<n> n -- n )
   {: v:^ j:n :}
   v j VEC:AT @ NEXT-SHIFT rshift {: k:n :}
   k v VEC:COUNT >= if k exit then
   v k TAKEN? 0= if k exit then
   v k LIVE-AFTER ;

\ A key of count scalars with one more scalar joined.
: JOINED ( n n n -- n )
   {: key:n count:n cp:n :}
   key cp CONTRACTION-MAX 1- count - KEY-SHIFT * lshift or ;

\ The longest contraction of the scalar at at, whose value is given, and
\ the next one or two live scalars: its value, key, scalar count and last
\ index; else the scalar's own.
: CONTIGUOUS ( ^VEC:vector<n> n n -- n n n n )
   {: v:^ at:n value:n :}
   0 0 v at SCALAR@ JOINED {: k1:n :}
   v at LIVE-AFTER {: i1:n :}
   i1 v VEC:COUNT >= if value k1 1 at exit then
   k1 1 v i1 SCALAR@ JOINED {: k2:n :}
   v i1 LIVE-AFTER {: i2:n :}
   i2 v VEC:COUNT < if
      k2 2 v i2 SCALAR@ JOINED {: k3:n :}
      k3 CONTRACTION if k3 3 i2 exit then drop
   then
   k2 CONTRACTION if k2 2 i1 exit then drop
   value k1 1 at ;

\ The match's value once each unblocked non-starter after its last index
\ that extends it to a contraction has joined it and been taken.
: DISCONTIGUOUS ( ^VEC:vector<n> n n n n -- n )
   {: v:^ last:n value0:n key0:n count0:n :}
   value0 key0 count0 0 v last LIVE-AFTER
   begin dup v VEC:COUNT < while
      {: value:n key:n count:n high:n j:n :}
      v j CLASS@ {: c:n :}
      c 0= if value exit then
      c high > count CONTRACTION-MAX < and if
         key count v j SCALAR@ JOINED {: wider:n :}
         wider CONTRACTION if
            v j TAKE wider count 1+ high v j LIVE-AFTER
         else
            drop value key count c v j PAST-CLASS
         then
      else
         value key count c v j PAST-CLASS
      then
   repeat
   2drop 2drop ;

\ Appends the elements of the match at a live index; answers the index
\ past its last contiguous scalar.
: MATCH-AT ( ^VEC:vector<n> ^VEC:vector<n> n -- n )
   {: v:^ ces:^ at:n :}
   v at SCALAR@ {: cp:n :}
   cp SINGLE 0= if drop cp ces IMPLICIT at 1+ exit then
   {: value:n :}
   value CONTRACTS and 0= if value ces ELEMENTS+ at 1+ exit then
   v at value CONTIGUOUS {: found:n key:n count:n last:n :}
   v last found key count DISCONTIGUOUS ces ELEMENTS+
   last 1+ ;

: COLLECT ( ^VEC:vector<n> ^VEC:vector<n> -- )
   {: v:^ ces:^ :}
   0 begin dup v VEC:COUNT < while
      {: at:n :}
      v at TAKEN? if at 1+ else v ces at MATCH-AT then
   repeat drop ;

: BYTE+ ( n ^VEC:vector<u8> -- )
   {: b:n out:^ :}
   b $FF and >U8 out VEC:PUSH c! ;

: WEIGHT+ ( n ^VEC:vector<u8> -- )
   {: w:n out:^ :}
   w 8 rshift out BYTE+ w out BYTE+ ;

\ Appends the nonzero weights q takes from each element.
: LEVEL+ ( ^VEC:vector<n> ^VEC:vector<u8> [ n -- n ] -- )
   {: ces:^ out:^ q :}
   ces VEC:COUNT 0 ?do
      ces i VEC:AT @ q execute
      dup 0<> if out WEIGHT+ else drop then
   loop ;

: PRIMARY ( n -- n )
   PRIMARY-SHIFT rshift ;

: SECONDARY ( n -- n )
   SECONDARY-SHIFT rshift SECONDARY-MASK and ;

: TERTIARY ( n -- n )
   TERTIARY-MASK and ;

: WRITE-KEY ( ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: ces:^ out:^ :}
   ces out [: PRIMARY ;] LEVEL+ 0 out WEIGHT+
   ces out [: SECONDARY ;] LEVEL+ 0 out WEIGHT+
   ces out [: TERTIARY ;] LEVEL+ ;

\ -1, 0 or 1 as one byte string sorts before, with or after another.
: BYTE-ORDER ( str str -- n )
   {: a:str b:str :} a b STR:< bool>n b a STR:< bool>n - ;

public

\ Appends a span's sort key to a vector, the span lying outside it.
: KEY ( str ^VEC:vector<u8> -- )
   {: text:str out:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: nfd:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: walk:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: ces:^ :}
   [: text nfd UNICODE:NFD nfd VEC:BYTES walk DECODE
      walk ces COLLECT ces out WRITE-KEY ;]
   [: nfd VEC:DELETE walk VEC:DELETE ces VEC:DELETE ;] finally ;

: COMPARE ( str str -- n )
   {: left:str right:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: a:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: b:^ :}
   [: left a KEY right b KEY a VEC:BYTES b VEC:BYTES BYTE-ORDER ;]
   [: a VEC:DELETE b VEC:DELETE ;] finally ;

seal-package
;package
