\ encoding.f - package ENCODING: the WHATWG Encoding Standard's labels, BOM
\ sniff and decoders, writing UTF-8. DECODE is the Standard's fatal mode and
\ DECODE-LOSSY its replacement mode, over the same decoders. Both append to a
\ vector without clearing it. DECODE throws E-DECODE at the first decoder error
\ (UTF16:E-UTF16 for UTF-16) and leaves what was appended before it.
\ DECODE-LOSSY writes U+FFFD for each error and goes on where the Standard does:
\ a trail byte that makes no character with its lead is read again when it is
\ ASCII, so a lead cannot take the `<` or the quote after it. The input may not
\ overlap the vector's storage, which an append may move. Each legacy multi-byte
\ decoder but ISO-2022-JP's reads one whole sequence at a cursor; UTF-8 is
\ checked whole before it is appended. A sequence the input's end cuts off is
\ one error. The indexes (src/lib/encoding/data.f) hold no surrogate, 0 or
\ scalar past U+10FFFF, so the output is valid UTF-8.
\ DECODE-PART decodes a text given in parts cut anywhere to what DECODE makes
\ of them joined, its throw included, holding between two parts the at most 3
\ bytes of a sequence that may be cut and what ISO-2022-JP selected. DECODE
\ appends nothing of UTF-8 with an error in it or of UTF-16 of odd length;
\ DECODE-PART may by then have appended characters before the error.
\ STORAGE CLASS. PROCESS-WIDE read-only tables; CALLER-OWNED output and
\ decoder.

require src/lib/adt/option.f
require src/lib/arena.f
require src/lib/be.f
require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/encoding/iso-2022-jp.f
require src/lib/le.f
require src/lib/span.f
require src/lib/utf16.f
require src/lib/utf8-lossy.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package ENCODING

private

: BYTE@ ( n str -- n )
   {: at:n s:str :}
   s STR:DATA at + c@ ;

\ The byte at a cursor, -1 at the input's end.
: TRAIL@ ( n str -- n )
   {: at:n s:str :}
   at s STR:LEN >= if -1 exit then
   at s BYTE@ ;

: IN? ( n n n -- bool )
   {: b:n lo:n hi:n :}
   b lo >= b hi <= and ;

: ASCII? ( n -- bool ) 0 $7F IN? ;

\ A step is given a cursor below the input's length. It appends the character
\ there and answers the cursor after it and true, or appends nothing and
\ answers the cursor the Standard goes on from after its error, and false.
\ EACH-BELOW takes the steps from cursors below n and answers the one after.
: EACH-BELOW
   ( str n ^VEC:vector<u8> bool [ n str ^VEC:vector<u8> -- n bool ] -- n )
   {: s:str end:n v:^ lossy:bool step :}
   0 begin dup end < while
      s v step execute 0= if v lossy UNDECODED then
   repeat ;

: EACH ( str ^VEC:vector<u8> bool [ n str ^VEC:vector<u8> -- n bool ] -- )
   {: s:str v:^ lossy:bool step :}
   s s STR:LEN v lossy step EACH-BELOW drop ;

\ A step's answer for the code point of the sequence whose last byte is at the
\ cursor, or is the end that cuts it off; 0 is no code point. The Standard
\ reads that byte again after the error when it is ASCII.
: MAPPED ( n n str ^VEC:vector<u8> -- n bool )
   {: cp:n at:n s:str v:^ :}
   cp 0<> if cp v UTF8:APPEND-SCALAR  at 1+ true exit then
   at s STR:LEN >=  at s TRAIL@ ASCII?  or if at else at 1+ then
   false ;

\ The input after a leading mark, or the whole input without one.
: UNMARKED ( str str -- str )
   {: s:str mark:str :}
   s mark STR:STARTS-WITH? 0= if s exit then
   s STR:DATA mark STR:LEN +  s STR:LEN mark STR:LEN -  >str ;

: UTF8-MARK ( -- str ) s\" \xEF\xBB\xBF" ;
: BE-MARK ( -- str ) s\" \xFE\xFF" ;
: LE-MARK ( -- str ) s\" \xFF\xFE" ;

\ The Standard's errors are the maximal subparts REPAIR replaces.
: DECODE-UTF8 ( str ^VEC:vector<u8> bool -- )
   {: s:str v:^ lossy:bool :}
   s UTF8:VALID? if s v VEC:APPEND exit then
   lossy 0= if E-DECODE throw then
   [: s swap UTF8-LOSSY:REPAIR v VEC:APPEND ;] ARENA:WITH ;

\ The UTF-16 words below take READ, which answers the unit at a byte in the
\ input's byte order, and DECODE, the strict decoder of that order.

: UNIT@ ( n str [ ^u8 -- n ] -- n )
   {: at:n s:str read :}
   at 2 + s STR:LEN > if -1 exit then
   s STR:DATA at + read execute ;

\ The bytes of the character at a cursor, 0 where there is none.
: UTF16-WIDTH ( n str [ ^u8 -- n ] -- n )
   {: at:n s:str read :}
   at s read UNIT@ {: unit:n :}
   unit 0< if 0 exit then
   unit $D800 $DFFF IN? 0= if 2 exit then
   unit UTF16:HIGH?  at 2 + s read UNIT@ $DC00 $DFFF IN?  and
   if 4 else 0 then ;

\ The end of the characters from a cursor on.
: UTF16-RUN ( n str [ ^u8 -- n ] -- n )
   {: s:str read :}
   begin dup s read UTF16-WIDTH dup 0<> while + repeat drop ;

\ The cursor after an error: past the unit, or at the input's end when that
\ cuts off a unit or the one after a high surrogate.
: UTF16-PAST ( n str [ ^u8 -- n ] -- n )
   {: at:n s:str read :}
   at s read UNIT@ UTF16:HIGH? if 4 else 2 then at + s STR:LEN >
   if s STR:LEN else at 2 + then ;

: UTF16-LOSSY
   ( str ^VEC:vector<u8> [ ^u8 -- n ] [ str ^VEC:vector<u8> -- ] -- )
   {: s:str v:^ read decode :}
   0 begin dup s STR:LEN < while
      {: at:n :}
      at s read UTF16-RUN {: end:n :}
      s STR:DATA at + end at - >str v decode execute
      end s STR:LEN < if v true UNDECODED end s read UTF16-PAST else end then
   repeat
   drop ;

: DECODE-UTF16BE ( str ^VEC:vector<u8> bool -- )
   {: s:str v:^ lossy:bool :}
   s v
   lossy if [: BE:U16@ ;] [: UTF16:APPEND-BE>UTF8 ;] UTF16-LOSSY exit then
   UTF16:APPEND-BE>UTF8 ;

: DECODE-UTF16LE ( str ^VEC:vector<u8> bool -- )
   {: s:str v:^ lossy:bool :}
   s v
   lossy if [: LE:U16@ ;] [: UTF16:APPEND-LE>UTF8 ;] UTF16-LOSSY exit then
   UTF16:APPEND-LE>UTF8 ;

\ TABLE answers the cell of a pointer, the byte less $80, 0 where the index has
\ no code point.
: SINGLE-BYTE ( n [ n -- ^n ] ^VEC:vector<u8> bool -- )
   {: b:n table v:^ lossy:bool :}
   b ASCII? if b v UTF8:APPEND-SCALAR exit then
   b $80 - table execute @ {: cp:n :}
   cp 0= if v lossy UNDECODED else cp v UTF8:APPEND-SCALAR then ;

: DECODE-SINGLE ( str ^VEC:vector<u8> bool [ n -- ^n ] -- )
   {: s:str v:^ lossy:bool table :}
   s STR:LEN 0 ?do i s BYTE@ table v lossy SINGLE-BYTE loop ;

: USER-DEFINED ( n ^VEC:vector<u8> -- )
   {: b:n v:^ :}
   b ASCII? if b v UTF8:APPEND-SCALAR exit then
   b $80 - $F780 + v UTF8:APPEND-SCALAR ;

\ Every byte is a character.
: DECODE-USER-DEFINED ( str ^VEC:vector<u8> bool -- )
   drop {: s:str v:^ :}
   s STR:LEN 0 ?do i s BYTE@ v USER-DEFINED loop ;

\ The whole input is one error.
: DECODE-REPLACEMENT ( str ^VEC:vector<u8> bool -- )
   {: s:str v:^ lossy:bool :}
   s STR:LEN 0<> if v lossy UNDECODED then ;

: RANGE-POINTER ( n -- n ) 2 * INDEX-GB18030-RANGES @ ;

\ The ranges are in pointer order and the first starts at pointer 0: the
\ last range at or below a pointer, by halving.
: RANGE-AT ( n -- n )
   {: p:n :}
   0 GB18030-RANGE-COUNT
   begin over 1+ over < while
      2dup + 2 / dup RANGE-POINTER p > if nip else rot drop swap then
   repeat
   drop ;

\ The Standard's "index gb18030 ranges code point", 0 for none.
: RANGES-SCALAR ( n -- n )
   {: p:n :}
   p 39419 > p 189000 < and p 1237575 > or if 0 exit then
   p 7457 = if $E7C7 exit then
   p RANGE-AT {: r:n :}
   r 2 * 1+ INDEX-GB18030-RANGES @  p +  r RANGE-POINTER - ;

\ The pointer of four bytes.
: FOUR-POINTER ( n n n n -- n )
   {: first:n second:n third:n fourth:n :}
   first $81 - 10 * second $30 - + 126 * third $81 - + 10 * fourth $30 - + ;

\ The answer of a step whose third or fourth byte, at the cursor i, is out of
\ its range: every byte after the lead is read again, none when the input's end
\ cut the sequence off.
: LEAD-ONLY ( n n str -- n bool )
   {: at:n i:n s:str :}
   i s STR:LEN >= if i else at 1+ then false ;

\ Four bytes from a lead at the cursor whose second byte is a digit.
: GB18030-FOUR ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at 2 + s TRAIL@ {: third:n :}
   third $81 $FE IN? 0= if at at 2 + s LEAD-ONLY exit then
   at 3 + s TRAIL@ {: fourth:n :}
   fourth $30 $39 IN? 0= if at at 3 + s LEAD-ONLY exit then
   at s BYTE@ at 1+ s BYTE@ third fourth FOUR-POINTER RANGES-SCALAR {: cp:n :}
   cp 0= if at 4 + false exit then
   cp v UTF8:APPEND-SCALAR  at 4 + true ;

\ The -SCALAR words answer the code point of a lead in its range and a trail,
\ 0 for none.

: GB18030-SCALAR ( n n -- n )
   {: lead:n b:n :}
   b $40 $7E IN? b $80 $FE IN? or 0= if 0 exit then
   lead $81 - 190 *  b +  b $7F < if $40 else $41 then -
   INDEX-GB18030 @ ;

: GB18030-STEP ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at s BYTE@ {: b:n :}
   b ASCII? if b v UTF8:APPEND-SCALAR at 1+ true exit then
   b $80 = if $20AC v UTF8:APPEND-SCALAR at 1+ true exit then
   b $FF = if at 1+ false exit then
   at 1+ s TRAIL@ {: second:n :}
   second $30 $39 IN? if at s v GB18030-FOUR exit then
   b second GB18030-SCALAR at 1+ s v MAPPED ;

: BIG5-POINTER ( n n -- n )
   {: lead:n b:n :}
   lead $81 - 157 *  b +  b $7F < if $40 else $62 then - ;

\ The combining mark after the letter a pointer gives, 0 for none: four
\ pointers the index has nothing for give two code points.
: BIG5-MARK ( n -- n )
   {: p:n :}
   p 1133 = p 1164 = or if $304 exit then
   p 1135 = p 1166 = or if $30C exit then
   0 ;

: BIG5-PAIR ( n n ^VEC:vector<u8> -- )
   {: p:n mark:n v:^ :}
   p 1164 < if $CA else $EA then v UTF8:APPEND-SCALAR
   mark v UTF8:APPEND-SCALAR ;

: BIG5-TRAIL? ( n -- bool )
   {: b:n :} b $40 $7E IN? b $A1 $FE IN? or ;

: BIG5-STEP ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at s BYTE@ {: b:n :}
   b ASCII? if b v UTF8:APPEND-SCALAR at 1+ true exit then
   b $81 $FE IN? 0= if at 1+ false exit then
   at 1+ s TRAIL@ {: trail:n :}
   trail BIG5-TRAIL? 0= if 0 at 1+ s v MAPPED exit then
   b trail BIG5-POINTER {: p:n :}
   p BIG5-MARK {: mark:n :}
   mark 0<> if p mark v BIG5-PAIR at 2 + true exit then
   p INDEX-BIG5 @ at 1+ s v MAPPED ;

: EUC-KR-SCALAR ( n n -- n )
   {: lead:n b:n :}
   b $41 $FE IN? 0= if 0 exit then
   lead $81 - 190 *  b $41 - +  INDEX-EUC-KR @ ;

: EUC-KR-STEP ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at s BYTE@ {: b:n :}
   b ASCII? if b v UTF8:APPEND-SCALAR at 1+ true exit then
   b $81 $FE IN? 0= if at 1+ false exit then
   b at 1+ s TRAIL@ EUC-KR-SCALAR at 1+ s v MAPPED ;

\ The halfwidth katakana of a byte $A1-$DF.
: JIS-KANA ( n -- n ) $FF61 $A1 - + ;

\ The code point TABLE gives a lead $A1-$FE and a trail, 0 for none.
: EUC-JP-SCALAR ( n n [ n -- ^n ] -- n )
   {: lead:n b:n table :}
   b $A1 $FE IN? 0= if 0 exit then
   lead $A1 - 94 * b + $A1 - table execute @ ;

: EUC-JP-KANA ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at 1+ s TRAIL@ {: b:n :}
   b $A1 $DF IN? if b JIS-KANA else 0 then at 1+ s v MAPPED ;

\ $8F then a pair of index jis0212.
: EUC-JP-JIS0212 ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at 1+ s TRAIL@ {: lead:n :}
   lead $A1 $FE IN? 0= if 0 at 1+ s v MAPPED exit then
   lead at 2 + s TRAIL@ [: INDEX-JIS0212 ;] EUC-JP-SCALAR
   at 2 + s v MAPPED ;

: EUC-JP-STEP ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at s BYTE@ {: b:n :}
   b ASCII? if b v UTF8:APPEND-SCALAR  at 1+ true exit then
   b $8E = if at s v EUC-JP-KANA exit then
   b $8F = if at s v EUC-JP-JIS0212 exit then
   b $A1 $FE IN? 0= if at 1+ false exit then
   b at 1+ s TRAIL@ [: INDEX-JIS0208 ;] EUC-JP-SCALAR
   at 1+ s v MAPPED ;

: SHIFT-JIS-TRAIL? ( n -- bool )
   {: b:n :}
   b $40 $7E IN? b $80 $FC IN? or ;

: SHIFT-JIS-POINTER ( n n -- n )
   {: lead:n b:n :}
   lead $A0 < if $81 else $C1 then {: lead-off:n :}
   b $7F < if $40 else $41 then {: off:n :}
   lead lead-off - 188 * b + off - ;

\ Pointers 8836-10715 are Windows' user-defined characters from U+E000.
: SHIFT-JIS-SCALAR ( n n -- n )
   {: lead:n b:n :}
   b SHIFT-JIS-TRAIL? 0= if 0 exit then
   lead b SHIFT-JIS-POINTER {: p:n :}
   p 8836 10715 IN? if p 8836 - $E000 + exit then
   p INDEX-JIS0208 @ ;

: SHIFT-JIS-STEP ( n str ^VEC:vector<u8> -- n bool )
   {: at:n s:str v:^ :}
   at s BYTE@ {: b:n :}
   b $80 <= if b v UTF8:APPEND-SCALAR  at 1+ true exit then
   b $A1 $DF IN? if b JIS-KANA v UTF8:APPEND-SCALAR  at 1+ true exit then
   b $81 $9F IN? b $E0 $FC IN? or 0= if at 1+ false exit then
   b at 1+ s TRAIL@ SHIFT-JIS-SCALAR at 1+ s v MAPPED ;

\ ASCII whitespace: TAB, LF, FF, CR and SPACE.
: WHITE? ( n -- bool )
   {: c:n :}
   c 9 = c 10 = or c 12 = or c 13 = or c 32 = or ;

: WHITE-AT? ( n str -- bool )
   {: at:n s:str :}
   at s STR:LEN >= if false exit then
   at s BYTE@ WHITE? ;

: TRIM-WHITE ( str -- str )
   {: s:str :}
   0 begin dup s WHITE-AT? while 1+ repeat {: start:n :}
   s STR:LEN begin dup start > if dup 1- s WHITE-AT? else false then
   while 1- repeat {: end:n :}
   s STR:DATA start +  end start -  >str ;

: LABEL-ENCODING ( n -- encoding )
   LABEL-AT {: name:str e:encoding :} e ;

public

\ The Standard's "get an encoding": the label with ASCII whitespace trimmed
\ from both ends, matched ASCII case-insensitively.
: LABEL ( str -- option<ENCODING:encoding> )
   TRIM-WHITE {: t:str :}
   LABEL-COUNT 0 ?do
      i LABEL-AT drop t STR:=CI if
         i LABEL-ENCODING OPTION:SOME unloop exit
      then
   loop
   OPTION:NONE ;

\ The Standard's "BOM sniff".
: BOM ( str -- option<ENCODING:encoding> )
   {: s:str :}
   s UTF8-MARK STR:STARTS-WITH? if ENCODING-ENCODING:UTF-8 OPTION:SOME exit then
   s BE-MARK STR:STARTS-WITH? if ENCODING-ENCODING:UTF-16BE OPTION:SOME exit then
   s LE-MARK STR:STARTS-WITH? if ENCODING-ENCODING:UTF-16LE OPTION:SOME exit then
   OPTION:NONE ;

private

: IS? ( encoding encoding -- bool ) ENCODING-ENCODING:EQ ;

\ The mark DECODE drops, empty where the encoding has none.
: MARK ( encoding -- str )
   {: e:encoding :}
   e ENCODING-ENCODING:UTF-8 IS? if UTF8-MARK exit then
   e ENCODING-ENCODING:UTF-16BE IS? if BE-MARK exit then
   e ENCODING-ENCODING:UTF-16LE IS? if LE-MARK exit then
   s" " ;

\ Decodes text past its mark in the Standard's replacement mode when the flag is
\ true, else in its fatal mode.
: DECODE-IN ( str encoding ^VEC:vector<u8> bool -- )
   {: s:str e:encoding v:^ lossy:bool :}
   s v lossy e MATCH encoding
      utf-8 OF DECODE-UTF8 ENDOF
      ibm866 OF [: INDEX-IBM866 ;] DECODE-SINGLE ENDOF
      iso-8859-2 OF [: INDEX-ISO-8859-2 ;] DECODE-SINGLE ENDOF
      iso-8859-3 OF [: INDEX-ISO-8859-3 ;] DECODE-SINGLE ENDOF
      iso-8859-4 OF [: INDEX-ISO-8859-4 ;] DECODE-SINGLE ENDOF
      iso-8859-5 OF [: INDEX-ISO-8859-5 ;] DECODE-SINGLE ENDOF
      iso-8859-6 OF [: INDEX-ISO-8859-6 ;] DECODE-SINGLE ENDOF
      iso-8859-7 OF [: INDEX-ISO-8859-7 ;] DECODE-SINGLE ENDOF
      iso-8859-8 OF [: INDEX-ISO-8859-8 ;] DECODE-SINGLE ENDOF
      iso-8859-8-i OF [: INDEX-ISO-8859-8 ;] DECODE-SINGLE ENDOF
      iso-8859-10 OF [: INDEX-ISO-8859-10 ;] DECODE-SINGLE ENDOF
      iso-8859-13 OF [: INDEX-ISO-8859-13 ;] DECODE-SINGLE ENDOF
      iso-8859-14 OF [: INDEX-ISO-8859-14 ;] DECODE-SINGLE ENDOF
      iso-8859-15 OF [: INDEX-ISO-8859-15 ;] DECODE-SINGLE ENDOF
      iso-8859-16 OF [: INDEX-ISO-8859-16 ;] DECODE-SINGLE ENDOF
      koi8-r OF [: INDEX-KOI8-R ;] DECODE-SINGLE ENDOF
      koi8-u OF [: INDEX-KOI8-U ;] DECODE-SINGLE ENDOF
      macintosh OF [: INDEX-MACINTOSH ;] DECODE-SINGLE ENDOF
      windows-874 OF [: INDEX-WINDOWS-874 ;] DECODE-SINGLE ENDOF
      windows-1250 OF [: INDEX-WINDOWS-1250 ;] DECODE-SINGLE ENDOF
      windows-1251 OF [: INDEX-WINDOWS-1251 ;] DECODE-SINGLE ENDOF
      windows-1252 OF [: INDEX-WINDOWS-1252 ;] DECODE-SINGLE ENDOF
      windows-1253 OF [: INDEX-WINDOWS-1253 ;] DECODE-SINGLE ENDOF
      windows-1254 OF [: INDEX-WINDOWS-1254 ;] DECODE-SINGLE ENDOF
      windows-1255 OF [: INDEX-WINDOWS-1255 ;] DECODE-SINGLE ENDOF
      windows-1256 OF [: INDEX-WINDOWS-1256 ;] DECODE-SINGLE ENDOF
      windows-1257 OF [: INDEX-WINDOWS-1257 ;] DECODE-SINGLE ENDOF
      windows-1258 OF [: INDEX-WINDOWS-1258 ;] DECODE-SINGLE ENDOF
      x-mac-cyrillic OF [: INDEX-X-MAC-CYRILLIC ;] DECODE-SINGLE ENDOF
      gbk OF [: GB18030-STEP ;] EACH ENDOF
      gb18030 OF [: GB18030-STEP ;] EACH ENDOF
      big5 OF [: BIG5-STEP ;] EACH ENDOF
      euc-jp OF [: EUC-JP-STEP ;] EACH ENDOF
      iso-2022-jp OF DECODE-ISO-2022-JP ENDOF
      shift-jis OF [: SHIFT-JIS-STEP ;] EACH ENDOF
      euc-kr OF [: EUC-KR-STEP ;] EACH ENDOF
      replacement OF DECODE-REPLACEMENT ENDOF
      utf-16be OF DECODE-UTF16BE ENDOF
      utf-16le OF DECODE-UTF16LE ENDOF
      x-user-defined OF DECODE-USER-DEFINED ENDOF
   ;MATCH ;

public

\ One leading byte-order mark of UTF-8, UTF-16BE or UTF-16LE is dropped, as
\ TextDecoder does by default; another encoding's mark is text.
: DECODE ( str ENCODING:encoding ^VEC:vector<u8> -- )
   {: s:str e:encoding v:^ :}
   s e MARK UNMARKED e v false DECODE-IN ;

\ DECODE, writing U+FFFD for each of the errors DECODE throws at the first of.
: DECODE-LOSSY ( str ENCODING:encoding ^VEC:vector<u8> -- )
   {: s:str e:encoding v:^ :}
   s e MARK UNMARKED e v true DECODE-IN ;

private

\ ---- a text in parts -------------------------------------------------------

\ A sequence is at most four bytes, so three more complete any a part's end
\ cut.
3 constant HELD-MOST
6 constant JOINED-BYTES

ENUM text-state start text ;ENUM

public

\ What a part's end left: the state, the count of bytes held at the front of
\ `joined`, where the next part's first bytes go after them, and what
\ ISO-2022-JP's decoder keeps. Zero-filled storage is ready for a text.
STRUCTURE decoder OPAQUE DERIVE addr
   FIELD state text-state
   FIELD held n
   BUFFER joined JOINED-BYTES
   FIELD jp jp-kept
;STRUCTURE

private

: READY ( ^decoder -- )
   {: d :}
   construct text-state start d DECODER-STATE !
   0 d DECODER-HELD !
   JP-START d DECODER-JP ! ;

: AFTER ( str n -- str )
   {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

: HOLD ( str ^decoder -- )
   {: s:str d :}
   s d DECODER-JOINED SPAN:COPY
   s STR:LEN d DECODER-HELD ! ;

\ The held bytes and the part's first ones.
: JOIN ( str ^decoder -- str )
   {: s:str d :}
   d DECODER-HELD @  s STR:LEN HELD-MOST min {: held:n more:n :}
   s STR:DATA more >str  d DECODER-JOINED held SPAN:SKIP  SPAN:COPY
   d DECODER-JOINED held more + SPAN:TAKE SPAN:$ ;

\ The bytes of the mark at a text's start, or -1 while more bytes may make one.
: MARK-END ( str encoding bool -- n )
   {: s:str e:encoding last:bool :}
   e MARK {: mark:str :}
   s mark STR:STARTS-WITH? if mark STR:LEN exit then
   last 0=  mark s STR:STARTS-WITH?  and if -1 else 0 then ;

\ The bytes up to a character the end cuts.
: UTF8-UNCUT ( str -- n )
   {: s:str :}
   s STR:LEN {: len:n :}
   len HELD-MOST min 1+ 1 ?do
      s len i - UTF8:CUT? if len i - unloop exit then
   loop
   len ;

: UTF16-UNCUT ( str [ ^u8 -- n ] -- n )
   {: s:str read :}
   s STR:LEN dup 2 mod - {: len:n :}
   len 0= if 0 exit then
   len  len 2 - s read UNIT@ UTF16:HIGH? if 2 - then ;

: UNCUT ( str encoding -- n )
   {: s:str e:encoding :}
   e ENCODING-ENCODING:UTF-8 IS? if s UTF8-UNCUT exit then
   e ENCODING-ENCODING:UTF-16BE IS? if s [: BE:U16@ ;] UTF16-UNCUT exit then
   e ENCODING-ENCODING:UTF-16LE IS? if s [: LE:U16@ ;] UTF16-UNCUT exit then
   s STR:LEN ;

\ The -UPTO words decode a text up to a sequence its end may cut, all of it when
\ the flag says no part follows, and answer the bytes read, all but at most
\ HELD-MOST.

: STEP-UPTO
   ( str bool ^VEC:vector<u8> [ n str ^VEC:vector<u8> -- n bool ] -- n )
   {: s:str last:bool v:^ step :}
   s STR:LEN last 0= if HELD-MOST - then {: end:n :}
   s end v false step EACH-BELOW ;

: DECODE-UPTO ( str encoding bool ^VEC:vector<u8> -- n )
   {: s:str e:encoding last:bool v:^ :}
   e ENCODING-ENCODING:GBK IS?  e ENCODING-ENCODING:GB18030 IS?  or if
      s last v [: GB18030-STEP ;] STEP-UPTO exit
   then
   e ENCODING-ENCODING:BIG5 IS? if
      s last v [: BIG5-STEP ;] STEP-UPTO exit
   then
   e ENCODING-ENCODING:EUC-JP IS? if
      s last v [: EUC-JP-STEP ;] STEP-UPTO exit
   then
   e ENCODING-ENCODING:SHIFT-JIS IS? if
      s last v [: SHIFT-JIS-STEP ;] STEP-UPTO exit
   then
   e ENCODING-ENCODING:EUC-KR IS? if
      s last v [: EUC-KR-STEP ;] STEP-UPTO exit
   then
   last if s STR:LEN else s e UNCUT then {: end:n :}
   s STR:DATA end >str e v false DECODE-IN
   end ;

\ DECODE-UPTO, with ISO-2022-JP going on from what its decoder kept.
: DECODE-ON
   ( str encoding bool ^VEC:vector<u8> jp-kept ^decoder -- n )
   {: s:str e:encoding last:bool v:^ kept d :}
   e ENCODING-ENCODING:ISO-2022-JP IS? 0= if s e last v DECODE-UPTO exit then
   s v last kept DECODE-ISO-2022-JP-PART d DECODER-JP !
   s STR:LEN ;

\ The machine of a text in parts, one move: in `start` no byte but a mark's
\ first ones has come, in `text` the mark is dropped or there is none. A part
\ goes from `start` to `start` while more bytes may make a mark, else to
\ `text`, and from `text` to `text`; the last part and a throw go to `start`
\ from either, so the decoder is made ready before a byte is decoded. The
\ bytes a part does not decode are held; the answer is how many it did.
: ADVANCE ( str encoding bool ^VEC:vector<u8> ^decoder -- n )
   {: s:str e:encoding last:bool v:^ d :}
   d DECODER-STATE @  d DECODER-JP @ {: state kept :}
   d READY
   state MATCH text-state
      start OF s e last MARK-END ENDOF
      text OF 0 ENDOF
   ;MATCH {: at:n :}
   at 0 < if s d HOLD 0 exit then
   s at AFTER e last v kept d DECODE-ON at + {: end:n :}
   last if end exit then
   construct text-state text d DECODER-STATE !
   s end AFTER d HOLD
   end ;

public

\ Appends what a part adds to its text; the flag says the part is the last. The
\ decoder is then ready for another text, as it is after a throw. While every
\ byte given was below $80 and none was ESC, SO or SI, the encoding may change
\ between any two but UTF-16 and `replacement`, which do not read those bytes as
\ ASCII: held bytes are read in the encoding of the part after them.
: DECODE-PART
   ( ^ENCODING:decoder str ENCODING:encoding bool ^VEC:vector<u8> -- )
   {: d s:str e:encoding last:bool v:^ :}
   s STR:LEN 0=  last 0=  and if exit then
   d DECODER-HELD @ {: held:n :}
   held 0= if s e last v d ADVANCE drop exit then
   s d JOIN {: joined:str :}
   joined STR:LEN held - s STR:LEN = if joined e last v d ADVANCE drop exit then
   joined e false v d ADVANCE held - {: at:n :}
   s at AFTER e last v d ADVANCE drop ;

;package
