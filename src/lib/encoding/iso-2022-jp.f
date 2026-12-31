\ iso-2022-jp.f - the Encoding Standard's ISO-2022-JP decoder, a part of
\ package ENCODING (src/lib/encoding.f), as the ISO-2022-JP table. Its states
\ are the Standard's decoder states, `ended` its finished, and `resume`, which
\ takes no byte and goes to the state the Standard's output state names: an
\ escape selects that state, and an error in one goes back to it. Each other IN
\ row's SENSE takes the next byte, as the Standard's handler is given it, and
\ answers the case the Standard's step switches on; a line holds that case's
\ effect. An error's line runs UNDECODED (src/lib/encoding/fault.f), which
\ throws E-DECODE in fatal mode, leaving what was appended before, and in
\ replacement mode writes U+FFFD; its action then gives back the bytes the
\ Standard restores to its queue.
\ A part of a text that is not the last stops the table where its bytes end,
\ before a SENSE would find no byte, and answers what the next part goes on
\ from.
\ STORAGE CLASS. CALLER-OWNED: the decoder's record lives for one call.

require src/lib/adt/option.f
require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/fsm.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package ENCODING
private

\ What an escape selects, the Standard's decoder output state.
ENUM jp-set ascii roman katakana jis0208 ;ENUM

\ The input, the cursor, the byte a SENSE took last, the Standard's
\ ISO-2022-JP leading, output and output state, the destination, and whether
\ the mode is replacement.
STRUCTURE jp-decoder DERIVE addr
   FIELD text str
   FIELD cursor n
   FIELD byte n
   FIELD lead n
   FIELD output bool
   FIELD set jp-set
   FIELD out ^VEC:vector<u8>
   FIELD lossy bool
;STRUCTURE

: JP-BYTE@ ( ^jp-decoder -- n ) JP-DECODER-BYTE @ ;
: JP-LEAD@ ( ^jp-decoder -- n ) JP-DECODER-LEAD @ ;
: JP-OUTPUT@ ( ^jp-decoder -- bool ) JP-DECODER-OUTPUT @ ;
: JP-SET@ ( ^jp-decoder -- jp-set ) JP-DECODER-SET @ ;

\ Takes the next byte; false at the input's end.
: JP-TAKE? ( ^jp-decoder -- bool )
   {: d :}
   d JP-DECODER-TEXT @ {: s:str :}
   d JP-DECODER-CURSOR @ {: at:n :}
   at s STR:LEN >= if false exit then
   s STR:DATA at + c@ d JP-DECODER-BYTE !
   at 1+ d JP-DECODER-CURSOR !  true ;

: JP-IN? ( ^jp-decoder n n -- bool )
   {: d lo:n hi:n :}
   d JP-BYTE@ lo >= d JP-BYTE@ hi <= and ;

\ The jis0208 code point of the lead and the byte, 0 where it has none.
: JP-JIS0208@ ( ^jp-decoder -- n )
   {: d :}
   d JP-LEAD@ $21 - 94 * d JP-BYTE@ + $21 - INDEX-JIS0208 @ ;

ENUM jp-state ascii roman katakana lead trail escape-start escape resume
   ended ;ENUM
ENUM ascii-byte escape text end other ;ENUM
ENUM roman-byte escape yen overline text end other ;ENUM
ENUM kana-byte escape kana end other ;ENUM
ENUM lead-byte escape lead end other ;ENUM
ENUM trail-byte escape mapped unmapped end other ;ENUM
ENUM escape-byte intermediate end other ;ENUM
ENUM designation selected repeated end other ;ENUM

\ The senses, one per IN row.

: JP-ASCII ( ^jp-decoder -- ascii-byte )
   {: d :}
   d JP-TAKE? 0= if construct ascii-byte end exit then
   d JP-BYTE@ {: b:n :}
   b $1B = if construct ascii-byte escape exit then
   b $0E = b $0F = or b $7F > or if construct ascii-byte other exit then
   construct ascii-byte text ;

: JP-ROMAN ( ^jp-decoder -- roman-byte )
   {: d :}
   d JP-TAKE? 0= if construct roman-byte end exit then
   d JP-BYTE@ {: b:n :}
   b $1B = if construct roman-byte escape exit then
   b $5C = if construct roman-byte yen exit then
   b $7E = if construct roman-byte overline exit then
   b $0E = b $0F = or b $7F > or if construct roman-byte other exit then
   construct roman-byte text ;

: JP-KATAKANA ( ^jp-decoder -- kana-byte )
   {: d :}
   d JP-TAKE? 0= if construct kana-byte end exit then
   d JP-BYTE@ $1B = if construct kana-byte escape exit then
   d $21 $5F JP-IN? if construct kana-byte kana exit then
   construct kana-byte other ;

: JP-LEAD ( ^jp-decoder -- lead-byte )
   {: d :}
   d JP-TAKE? 0= if construct lead-byte end exit then
   d JP-BYTE@ $1B = if construct lead-byte escape exit then
   d $21 $7E JP-IN? if construct lead-byte lead exit then
   construct lead-byte other ;

: JP-TRAIL ( ^jp-decoder -- trail-byte )
   {: d :}
   d JP-TAKE? 0= if construct trail-byte end exit then
   d JP-BYTE@ $1B = if construct trail-byte escape exit then
   d $21 $7E JP-IN? 0= if construct trail-byte other exit then
   d JP-JIS0208@ 0= if construct trail-byte unmapped exit then
   construct trail-byte mapped ;

: JP-ESCAPE-START ( ^jp-decoder -- escape-byte )
   {: d :}
   d JP-TAKE? 0= if construct escape-byte end exit then
   d JP-BYTE@ {: b:n :}
   b $24 = b $28 = or if construct escape-byte intermediate exit then
   construct escape-byte other ;

\ What the escape's lead and byte select.
: JP-SELECTION ( ^jp-decoder -- option<jp-set> )
   {: d :}
   d JP-LEAD@ {: lead:n :}
   d JP-BYTE@ {: b:n :}
   lead $28 = b $42 = and if construct jp-set ascii OPTION:SOME exit then
   lead $28 = b $4A = and if construct jp-set roman OPTION:SOME exit then
   lead $28 = b $49 = and if construct jp-set katakana OPTION:SOME exit then
   lead $24 = b $40 = b $42 = or and
   if construct jp-set jis0208 OPTION:SOME exit then
   OPTION:NONE ;

\ Keeps what the escape selects. One right after another, with no output
\ between, is `repeated`.
: JP-ESCAPE ( ^jp-decoder -- designation )
   {: d :}
   d JP-TAKE? 0= if construct designation end exit then
   d JP-SELECTION MATCH option
      none OF construct designation other ENDOF
      some OF
         d JP-DECODER-SET !
         d JP-OUTPUT@ if construct designation repeated
         else construct designation selected then
      ENDOF
   ;MATCH ;

\ The actions.

: JP-APPEND ( n ^jp-decoder -- )
   {: c:n d :}
   c d JP-DECODER-OUT @ UTF8:APPEND-SCALAR
   false d JP-DECODER-OUTPUT ! ;

: JP-TEXT ( ^jp-decoder -- ) dup JP-BYTE@ swap JP-APPEND ;
: JP-YEN ( ^jp-decoder -- ) $A5 swap JP-APPEND ;
: JP-OVERLINE ( ^jp-decoder -- ) $203E swap JP-APPEND ;
: JP-KANA ( ^jp-decoder -- ) dup JP-BYTE@ $FF61 $21 - + swap JP-APPEND ;

: JP-KEEP-LEAD ( ^jp-decoder -- )
   {: d :}
   d JP-BYTE@ d JP-DECODER-LEAD !
   false d JP-DECODER-OUTPUT ! ;

\ The trail keeps the output flag the lead cleared.
: JP-JIS0208 ( ^jp-decoder -- )
   {: d :}
   d JP-JIS0208@ d JP-DECODER-OUT @ UTF8:APPEND-SCALAR ;

: JP-INTERMEDIATE ( ^jp-decoder -- )
   dup JP-BYTE@ swap JP-DECODER-LEAD ! ;

: JP-SELECT ( ^jp-decoder -- ) true swap JP-DECODER-OUTPUT ! ;

\ An error that leaves the output flag, as the second of two escapes does: it
\ selects all the same.
: JP-REPEATED ( ^jp-decoder -- )
   {: d :} d JP-DECODER-OUT @ d JP-DECODER-LOSSY @ UNDECODED ;

: JP-ERROR ( ^jp-decoder -- )
   {: d :} d JP-REPEATED  false d JP-DECODER-OUTPUT ! ;

\ JP-ERROR with the last byte, or the last two, to be read again.
: JP-BACK ( ^jp-decoder -- )
   {: d :} d JP-ERROR  -1 d JP-DECODER-CURSOR +! ;
: JP-BACK-TWO ( ^jp-decoder -- )
   {: d :} d JP-ERROR  -2 d JP-DECODER-CURSOR +! ;

FSM:DEFINE ISO-2022-JP ( ^jp-decoder ) jp-state ascii-byte
   IN ascii  JP-ASCII ( ascii-byte )
      escape  -         >escape-start
      text    JP-TEXT   >ascii
      end     -         >ended
      other   JP-ERROR  >ascii
   IN roman  JP-ROMAN ( roman-byte )
      escape    -            >escape-start
      yen       JP-YEN       >roman
      overline  JP-OVERLINE  >roman
      text      JP-TEXT      >roman
      end       -            >ended
      other     JP-ERROR     >roman
   IN katakana  JP-KATAKANA ( kana-byte )
      escape  -         >escape-start
      kana    JP-KANA   >katakana
      end     -         >ended
      other   JP-ERROR  >katakana
   IN lead  JP-LEAD ( lead-byte )
      escape  -             >escape-start
      lead    JP-KEEP-LEAD  >trail
      end     -             >ended
      other   JP-ERROR      >lead
   IN trail  JP-TRAIL ( trail-byte )
      escape    JP-ERROR    >escape-start
      mapped    JP-JIS0208  >lead
      unmapped  JP-ERROR    >lead
      end       JP-ERROR    >lead
      other     JP-ERROR    >lead
   IN escape-start  JP-ESCAPE-START ( escape-byte )
      intermediate  JP-INTERMEDIATE  >escape
      end           JP-ERROR         >resume
      other         JP-BACK          >resume
   IN escape  JP-ESCAPE ( designation )
      selected  JP-SELECT    >resume
      repeated  JP-REPEATED  >resume
      end       JP-BACK      >resume
      other     JP-BACK-TWO  >resume
   IN resume  JP-SET@ ( jp-set )
      ascii     -  >ascii
      roman     -  >roman
      katakana  -  >katakana
      jis0208   -  >lead
   FINAL ended  -
;DEFINE

: JP-RUN ( str ^VEC:vector<u8> bool ^jp-decoder -- )
   {: s:str v:^ lossy:bool d :}
   s d JP-DECODER-TEXT !  v d JP-DECODER-OUT !  lossy d JP-DECODER-LOSSY !
   construct jp-set ascii d JP-DECODER-SET !
   d construct jp-state ascii ISO-2022-JP ;

: DECODE-ISO-2022-JP ( str ^VEC:vector<u8> bool -- )
   [type] jp-decoder [: JP-RUN ;] MEM:WITH-RECORD ;

\ What the decoder keeps between two bytes, all zero before the first.
STRUCTURE jp-kept
   FIELD state jp-state
   FIELD lead n
   FIELD output bool
   FIELD set jp-set
;STRUCTURE

: JP-START ( -- jp-kept )
   construct jp-state ascii 0 false construct jp-set ascii JP-KEPT-MAKE ;

: JP-LOAD ( jp-kept ^jp-decoder -- jp-state )
   {: d :}
   JP-KEPT-UNMAKE
   d JP-DECODER-SET !  d JP-DECODER-OUTPUT !  d JP-DECODER-LEAD ! ;

: JP-SAVE ( jp-state ^jp-decoder -- jp-kept )
   {: d :} d JP-LEAD@ d JP-OUTPUT@ d JP-SET@ JP-KEPT-MAKE ;

: JP-LEFT? ( ^jp-decoder -- bool )
   {: d :} d JP-DECODER-CURSOR @ d JP-DECODER-TEXT @ STR:LEN < ;

\ No row's SENSE takes more than one byte.
: JP-STEPS ( jp-state ^jp-decoder -- jp-state )
   {: d :}
   begin d JP-LEFT? while d swap ISO-2022-JP-STEP drop repeat ;

: JP-PART
   ( str ^VEC:vector<u8> bool jp-kept ^jp-decoder -- jp-kept )
   {: s:str v:^ last:bool kept d :}
   s d JP-DECODER-TEXT !  v d JP-DECODER-OUT !
   kept d JP-LOAD {: state :}
   last if d state ISO-2022-JP JP-START exit then
   state d JP-STEPS d JP-SAVE ;

\ Decodes a part in fatal mode from what the parts before it kept; the flag
\ says it is the last.
: DECODE-ISO-2022-JP-PART ( str ^VEC:vector<u8> bool jp-kept -- jp-kept )
   [type] jp-decoder [: JP-PART ;] MEM:WITH-RECORD ;

;package
