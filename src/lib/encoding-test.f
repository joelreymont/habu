\ encoding-test.f - the Encoding Standard's labels, BOM sniff and decoders
\ through src/lib/encoding.f: the rules the index files do not hold. Expected
\ bytes are written from the Standard and the pinned indexes, not computed.
\ `?` in what DECODE-LOSSY is to write stands for U+FFFD. A four-byte gb18030
\ sequence names its pointer,
\ (((b1-$81)*10+b2-$30)*126+b3-$81)*10+b4-$30. A property gives drawn bytes in
\ drawn parts to DECODE-PART, which DECODE's answer on the whole judges.
\ Run: bin/hb --load src/lib/encoding-test.f

require src/lib/adt/option.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/property.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/utf16.f
require src/lib/vector.f

package ENCODING-TEST

\ The vector, NULL-PTR while it is not made.
TYPED-VARIABLE ENC-OUT ^VEC:vector<u8>

: RELEASE ( -- )
   ENC-OUT @ VEC:DELETE  NULL-PTR ENC-OUT ! ;

\ NULL-PTR goes in before NEW: a rejected NEW leaves no vector to delete twice.
: FRESH ( -- )
   RELEASE  HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ENC-OUT ! ;

: GBK ( -- ENCODING:encoding ) ENCODING-ENCODING:GBK ;
: GB18030 ( -- ENCODING:encoding ) ENCODING-ENCODING:GB18030 ;
: BIG5 ( -- ENCODING:encoding ) ENCODING-ENCODING:BIG5 ;
: EUC-KR ( -- ENCODING:encoding ) ENCODING-ENCODING:EUC-KR ;
: EUC-JP ( -- ENCODING:encoding ) ENCODING-ENCODING:EUC-JP ;
: SHIFT-JIS ( -- ENCODING:encoding ) ENCODING-ENCODING:SHIFT-JIS ;
: UTF-8 ( -- ENCODING:encoding ) ENCODING-ENCODING:UTF-8 ;
: UTF-16BE ( -- ENCODING:encoding ) ENCODING-ENCODING:UTF-16BE ;
: UTF-16LE ( -- ENCODING:encoding ) ENCODING-ENCODING:UTF-16LE ;
: W-874 ( -- ENCODING:encoding ) ENCODING-ENCODING:WINDOWS-874 ;
: W-1252 ( -- ENCODING:encoding ) ENCODING-ENCODING:WINDOWS-1252 ;

: DECODES ( str ENCODING:encoding str -- )
   {: s:str e want:str :}
   ENC-OUT @ 0 VEC:RESIZE
   s e ENC-OUT @ ENCODING:DECODE
   ENC-OUT @ VEC:BYTES want T$= ;

\ The throw's code, then the bytes appended before it.
: REJECTS ( str ENCODING:encoding n str -- )
   {: s:str e code:n want:str :}
   ENC-OUT @ 0 VEC:RESIZE
   [: s e ENC-OUT @ ENCODING:DECODE ;] code TTHROWSQ
   ENC-OUT @ VEC:BYTES want T$= ;

: CUT ( str ENCODING:encoding str -- )
   {: s:str e want:str :}
   s e ENCODING:E-DECODE want REJECTS ;

\ The text with each `?` as U+FFFD.
: MARKED ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b [char] ? = if s\" \xEF\xBF\xBD" v VEC:APPEND
      else b >U8 v VEC:PUSH c! then
   loop ;

: REPLACES ( str ENCODING:encoding str -- )
   {: s:str e want:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   want v MARKED
   ENC-OUT @ 0 VEC:RESIZE
   s e ENC-OUT @ ENCODING:DECODE-LOSSY
   ENC-OUT @ VEC:BYTES v VEC:BYTES T$=
   v VEC:DELETE ;

: MULTI-BYTE-ASCII ( -- )
   s\" \x00a~\x7F" GBK s\" \x00a~\x7F" DECODES
   s\" \x00a~\x7F" GB18030 s\" \x00a~\x7F" DECODES
   s\" \x00a~\x7F" BIG5 s\" \x00a~\x7F" DECODES
   s\" \x00a~\x7F" EUC-KR s\" \x00a~\x7F" DECODES ;

: GB18030-RULES ( ENCODING:encoding -- )
   {: e :}
   s\" \x80" e s\" \xE2\x82\xAC" DECODES                \ U+20AC
   s\" \xB0\xA1" e s\" \xE5\x95\x8A" DECODES            \ pointer 9026, U+554A
   s\" \x81\x30\x81\x30" e s\" \xC2\x80" DECODES        \ 0, U+0080
   s\" \x84\x31\xA4\x39" e s\" \xEF\xBF\xBF" DECODES    \ 39419, U+FFFF
   s\" \x81\x35\xF4\x37" e s\" \xEE\x9F\x87" DECODES    \ 7457, U+E7C7
   s\" \x90\x30\x81\x30" e s\" \xF0\x90\x80\x80" DECODES \ 189000, U+10000
   s\" \xE3\x32\x9A\x35" e s\" \xF4\x8F\xBF\xBF" DECODES ; \ 1237575, U+10FFFF

\ Pointers 1133, 1135, 1164 and 1166.
: BIG5-PAIRS ( -- )
   s\" \x88\x62" BIG5 s\" \xC3\x8A\xCC\x84" DECODES     \ U+00CA U+0304
   s\" \x88\x64" BIG5 s\" \xC3\x8A\xCC\x8C" DECODES     \ U+00CA U+030C
   s\" \x88\xA3" BIG5 s\" \xC3\xAA\xCC\x84" DECODES     \ U+00EA U+0304
   s\" \x88\xA5" BIG5 s\" \xC3\xAA\xCC\x8C" DECODES ;   \ U+00EA U+030C

: EUC-JP-CASES ( -- )
   s" " EUC-JP s" " DECODES
   s" Ab~" EUC-JP s" Ab~" DECODES
   s\" a\x8E\xB1" EUC-JP s\" a\xEF\xBD\xB1" DECODES    \ katakana U+FF71
   s\" \x8F\xA2\xAF" EUC-JP s\" \xCB\x98" DECODES      \ jis0212 108, U+02D8
   s\" \xC6\xFC" EUC-JP s\" \xE6\x97\xA5" DECODES      \ jis0208 3569, U+65E5
   s\" \xA1\xA1x" EUC-JP s\" \xE3\x80\x80x" DECODES    \ jis0208 0, U+3000
   s\" a\xA9\xA1" EUC-JP s" a" CUT                     \ jis0208 752 is empty
   s\" a\x8F\xA1\xA1" EUC-JP s" a" CUT                 \ jis0212 0 is empty
   s\" a\xC6\x41" EUC-JP s" a" CUT                     \ an ASCII byte after a lead
   s\" a\xC6\xA0" EUC-JP s" a" CUT                     \ a trail outside $A1-$FE
   s\" a\xC6\xFF" EUC-JP s" a" CUT
   s\" a\x8E\xE0" EUC-JP s" a" CUT                     \ $8E then no katakana
   s\" a\x8E\xA0" EUC-JP s" a" CUT
   s\" a\x8F\x41\xA1" EUC-JP s" a" CUT                 \ $8F then an ASCII byte
   s\" a\x8F\xA2\xA0" EUC-JP s" a" CUT                 \ $8F, a lead, a bad trail
   s\" a\x8F\xA2\xFF" EUC-JP s" a" CUT
   s\" a\x80" EUC-JP s" a" CUT                         \ a byte that leads nothing
   s\" a\xFF" EUC-JP s" a" CUT
   s\" a\xC6" EUC-JP s" a" CUT                         \ cut off after a lead
   s\" a\x8E" EUC-JP s" a" CUT
   s\" a\x8F\xA2" EUC-JP s" a" CUT ;

: SHIFT-JIS-CASES ( -- )
   s" " SHIFT-JIS s" " DECODES
   s\" Ab\x80" SHIFT-JIS s\" Ab\xC2\x80" DECODES       \ $80 is U+0080
   s\" a\xB1" SHIFT-JIS s\" a\xEF\xBD\xB1" DECODES     \ katakana U+FF71
   s\" \xF0\x40" SHIFT-JIS s\" \xEE\x80\x80" DECODES   \ pointer 8836, U+E000
   s\" \xF9\xFC" SHIFT-JIS s\" \xEE\x9D\x97" DECODES   \ pointer 10715, U+E757
   s\" \x93\xFA" SHIFT-JIS s\" \xE6\x97\xA5" DECODES   \ jis0208 3569, U+65E5
   s\" \x81\x40x" SHIFT-JIS s\" \xE3\x80\x80x" DECODES \ jis0208 0, U+3000
   s\" a\x85\x40" SHIFT-JIS s" a" CUT                  \ jis0208 752 is empty
   s\" a\x93\x7F" SHIFT-JIS s" a" CUT                  \ a trail outside both ranges
   s\" a\x93\x3F" SHIFT-JIS s" a" CUT
   s\" a\x93\xFD" SHIFT-JIS s" a" CUT
   s\" a\xFC\xFF" SHIFT-JIS s" a" CUT
   s\" a\xA0" SHIFT-JIS s" a" CUT                      \ a byte that leads nothing
   s\" a\xFD" SHIFT-JIS s" a" CUT
   s\" a\x93" SHIFT-JIS s" a" CUT ;                    \ cut off after a lead

\ iso-8859-8-i reads iso-8859-8's index; windows-874 has no $DB.
: SINGLE-BYTE ( -- )
   s\" a\x80" W-874 s\" a\xE2\x82\xAC" DECODES
   s\" a\xDB" W-874 ENCODING:E-DECODE s" a" REJECTS
   s\" \xE0" ENCODING-ENCODING:ISO-8859-8-I s\" \xD7\x90" DECODES ;

: OTHERS ( -- )
   s\" a\x80\xFF" ENCODING-ENCODING:X-USER-DEFINED
   s\" a\xEF\x9E\x80\xEF\x9F\xBF" DECODES               \ U+F780, U+F7FF
   s" " ENCODING-ENCODING:REPLACEMENT s" " DECODES
   s" a" ENCODING-ENCODING:REPLACEMENT ENCODING:E-DECODE s" " REJECTS
   s\" a\xFF" UTF-8 ENCODING:E-DECODE s" " REJECTS ;

: UTF16-ERRORS ( -- )
   s\" a\x00b" UTF-16LE UTF16:E-UTF16 s" " REJECTS      \ odd length
   s\" a\x00\x3D\xD8" UTF-16LE UTF16:E-UTF16 s" a" REJECTS \ high at the end
   s\" \x00a\xDC\x00" UTF-16BE UTF16:E-UTF16 s" a" REJECTS ; \ low alone

\ One mark of the encoding itself goes; a second, another's, or one in another
\ encoding is text.
: MARKS ( -- )
   s\" \xEF\xBB\xBFa" UTF-8 s" a" DECODES
   s\" \xEF\xBB\xBF\xEF\xBB\xBF" UTF-8 s\" \xEF\xBB\xBF" DECODES
   s\" \xFE\xFF\x00a" UTF-16BE s" a" DECODES
   s\" \xFF\xFEa\x00" UTF-16LE s" a" DECODES
   s\" \xFF\xFE" UTF-16BE s\" \xEF\xBF\xBE" DECODES     \ U+FFFE
   s\" \xEF\xBB\xBF" W-1252 s\" \xC3\xAF\xC2\xBB\xC2\xBF" DECODES ;

\ A sequence the input's end cuts off, a lead before an ASCII byte that
\ makes no pointer, and a lead or a trail outside its range.
: CUTS ( -- )
   s\" a\x81" GB18030 s" a" CUT
   s\" a\x81\x30" GB18030 s" a" CUT
   s\" a\x81\x30\x81" GB18030 s" a" CUT
   s\" a\x88" BIG5 s" a" CUT
   s\" a\xB0" EUC-KR s" a" CUT
   s\" a\x81 b" GB18030 s" a" CUT
   s\" a\x88 b" BIG5 s" a" CUT
   s\" a\xB0 b" EUC-KR s" a" CUT
   s\" a\xFF" GB18030 s" a" CUT
   s\" a\x81\x7F" GB18030 s" a" CUT
   s\" a\x81\xFF" GB18030 s" a" CUT
   s\" a\x80" BIG5 s" a" CUT
   s\" a\xFF" BIG5 s" a" CUT
   s\" a\x88\x3F" BIG5 s" a" CUT
   s\" a\x88\x7F" BIG5 s" a" CUT
   s\" a\x88\xA0" BIG5 s" a" CUT
   s\" a\x88\xFF" BIG5 s" a" CUT
   s\" a\x80" EUC-KR s" a" CUT
   s\" a\xFF" EUC-KR s" a" CUT
   s\" a\xB0\x40" EUC-KR s" a" CUT
   s\" a\xB0\xFF" EUC-KR s" a" CUT ;

\ A maximal subpart is one error: a sequence cut short is one, an overlong
\ one, a surrogate or a scalar past U+10FFFF one for each byte.
: UTF-8-REPLACED ( -- )
   s\" a\xE2\x82" UTF-8 s" a?" REPLACES
   s\" \xE2\x82<\xF0\x9F\x98b" UTF-8 s" ?<?b" REPLACES
   s\" \xC0\xAFa" UTF-8 s" ??a" REPLACES
   s\" \xE0\x80\xAFa" UTF-8 s" ???a" REPLACES
   s\" \xED\xA0\x80a" UTF-8 s" ???a" REPLACES
   s\" \xF4\x90\x80\x80a" UTF-8 s" ????a" REPLACES
   s\" \xEF\xBB\xBF\xFF\xC3\xA9" UTF-8 s\" ?\xC3\xA9" REPLACES ;

\ The unit after an unpaired high surrogate is read again; the end cuts a high
\ surrogate and what is left after it off as one error.
: UTF-16-REPLACED ( -- )
   s\" \x3D\xD8a\x00" UTF-16LE s" ?a" REPLACES
   s\" \x3D\xD8\x3D\xD8\x00\xDE" UTF-16LE s\" ?\xF0\x9F\x98\x80" REPLACES
   s\" \x00\xDEa\x00" UTF-16LE s" ?a" REPLACES
   s\" a\x00b" UTF-16LE s" a?" REPLACES
   s\" a\x00\x3D\xD8" UTF-16LE s" a?" REPLACES
   s\" a\x00\x3D\xD8b" UTF-16LE s" a?" REPLACES
   s\" a\x00\x00\xDEb" UTF-16LE s" a??" REPLACES
   s\" \xFE\xFF\xDC\x00\x00a\xD8" UTF-16BE s" ?a?" REPLACES ;

\ An ASCII trail byte is read again, another is not.
: TRAILS-REPLACED ( -- )
   s\" a\x93<b" SHIFT-JIS s" a?<b" REPLACES
   s\" a\x85\x40\xA0b" SHIFT-JIS s" a?@?b" REPLACES
   s\" a\x93\xFDb\x93" SHIFT-JIS s" a?b?" REPLACES
   s\" a\x88\x22b\x88\xFFc\x80" BIG5 s\" a?\x22b?c?" REPLACES
   s\" a\xB0 b\xB0\xFFc\xB0" EUC-KR s" a? b?c?" REPLACES
   s\" a\xC6A\xC6\xA0b\x8E\xE0c\x8E" EUC-JP s" a?A?b?c?" REPLACES
   s\" \x8FA\x8F\xA2B\x8F\xA2\xA0c\x8F\xA2" EUC-JP s" ?A?B?c?" REPLACES ;

\ Four bytes that go wrong at the third or the fourth give back all but the
\ lead; four in range with no code point are one error.
: GB18030-REPLACED ( -- )
   s\" a\x81<\x81\xFFb\xFFc\x81" GB18030 s" a?<?b?c?" REPLACES
   s\" \x81\x30<" GB18030 s" ?0<" REPLACES
   s\" \x81\x30\x81\x40" GB18030 s\" ?0\xE4\xB8\x82" REPLACES  \ 81 40, U+4E02
   s\" \x84\x31\xA5\x30a" GB18030 s" ?a" REPLACES            \ 39420
   s\" a\x81\x30" GB18030 s" a?" REPLACES
   s\" a\x81\x30\x81" GB18030 s" a?" REPLACES ;

: OTHERS-REPLACED ( -- )
   s\" a\xDBb" W-874 s" a?b" REPLACES
   s" abc" ENCODING-ENCODING:REPLACEMENT s" ?" REPLACES
   s" " ENCODING-ENCODING:REPLACEMENT s" " REPLACES
   s\" a\x80b" ENCODING-ENCODING:ISO-2022-JP s" a?b" REPLACES ;

: SOME= ( option<ENCODING:encoding> ENCODING:encoding -- )
   {: want :}
   MATCH option
      none OF false TTRUE ENDOF
      some OF want ENCODING-ENCODING:EQ TTRUE ENDOF
   ;MATCH ;

: NONE? ( option<ENCODING:encoding> -- )
   MATCH option
      none OF true TTRUE ENDOF
      some OF drop false TTRUE ENDOF
   ;MATCH ;

\ TAB, LF, FF, CR and SPACE are trimmed; VT is not ASCII whitespace.
: LABELS ( -- )
   s\" \x09\x0A\x0C\x0D Latin1 \x0D\x0C\x0A\x09" ENCODING:LABEL W-1252 SOME=
   s" UTF-8" ENCODING:LABEL UTF-8 SOME=
   s" Big5-HKSCS" ENCODING:LABEL BIG5 SOME=
   s" utf-9" ENCODING:LABEL NONE?
   s\" \x0Butf-8" ENCODING:LABEL NONE?
   s" " ENCODING:LABEL NONE? ;

: SNIFFS ( -- )
   s\" \xEF\xBB\xBFx" ENCODING:BOM UTF-8 SOME=
   s\" \xFE\xFF" ENCODING:BOM UTF-16BE SOME=
   s\" \xFF\xFEx" ENCODING:BOM UTF-16LE SOME=
   s" ab" ENCODING:BOM NONE?
   s\" \xEF\xBB" ENCODING:BOM NONE? ;

\ ---- a text in parts -------------------------------------------------------

40 constant ENCODINGS
ENCODINGS TYPED-BUFFER ENCODING-AT ENCODING:encoding
variable NAMED

: NAME+ ( str -- )
   {: name:str :}
   name STR:LEN 0= if exit then
   name ENCODING:LABEL MATCH option
      none OF name T-LABEL false TTRUE ENDOF
      some OF NAMED @ ENCODING-AT !  1 NAMED +! ENDOF
   ;MATCH ;

: NAMES+ ( str -- ) 32 [: NAME+ ;] STR:EACH-SPLIT ;

\ Every encoding, once each.
: NAME-ALL ( -- )
   0 NAMED !
   s" utf-8 utf-16be utf-16le gbk gb18030 big5 euc-jp shift_jis" NAMES+
   s" iso-2022-jp euc-kr replacement x-user-defined ibm866" NAMES+
   s" iso-8859-2 iso-8859-3 iso-8859-4 iso-8859-5 iso-8859-6" NAMES+
   s" iso-8859-7 iso-8859-8 iso-8859-8-i iso-8859-10" NAMES+
   s" iso-8859-13 iso-8859-14 iso-8859-15 iso-8859-16 koi8-r" NAMES+
   s" koi8-u macintosh windows-874 windows-1250 windows-1251" NAMES+
   s" windows-1252 windows-1253 windows-1254 windows-1255" NAMES+
   s" windows-1256 windows-1257 windows-1258 x-mac-cyrillic" NAMES+
   NAMED @ ENCODINGS T= ;

: IS? ( ENCODING:encoding ENCODING:encoding -- bool ) ENCODING-ENCODING:EQ ;

\ An encoding's characters of each shape, commas between: a plain one, then its
\ mark where it has one, then the rest.
: SAMPLES ( ENCODING:encoding -- str )
   {: e :}
   e UTF-8 IS? if
      s\" a,\xEF\xBB\xBF,\xC3\xA9,\xE6\x97\xA5,\xF0\x9F\x98\x80" exit then
   e UTF-16BE IS? if
      s\" \x00a,\xFE\xFF,\x65\xE5,\xD8\x3D\xDE\x00" exit then
   e UTF-16LE IS? if
      s\" a\x00,\xFF\xFE,\xE5\x65,\x3D\xD8\x00\xDE" exit then
   e GBK IS?  e GB18030 IS?  or if
      s\" a,\x80,\xB0\xA1,\x81\x30\x81\x30,\x90\x30\x81\x30" exit then
   e BIG5 IS? if s\" a,\xA4\x40,\x88\x62,\xA4\xA4" exit then
   e EUC-JP IS? if s\" a,\xC6\xFC,\x8E\xB1,\x8F\xA2\xAF" exit then
   e SHIFT-JIS IS? if s\" a,\x93\xFA,\xB1,\xF0\x40,\x80" exit then
   e EUC-KR IS? if s\" a,\xB0\xA1,\xC7\xD1" exit then
   e ENCODING-ENCODING:ISO-2022-JP IS? if
      s\" a,\x1B(J\x5C,\x1B(I\x31,\x1B$B\x46\x7C,\x46\x7C,\x1B(Ba,\x1B(J" exit then
   s\" a,\xEF\xBB\xBF,\xE9,\xC7" ;

: SAMPLE ( str n -- str )
   {: s:str n:n :}
   0 n 0 ?do s 44 rot STR:SPLIT-NEXT drop nip loop
   s 44 rot STR:SPLIT-NEXT 2drop ;

\ The text, for each of its bytes how it is cut after it, DECODE's bytes, and
\ the second bound of what DECODE-PART may append.
TYPED-VARIABLE ENC-IN ^VEC:vector<u8>
TYPED-VARIABLE ENC-CUTS ^VEC:vector<u8>
TYPED-VARIABLE ENC-WANT ^VEC:vector<u8>

0 constant UNCUT
4 constant CUT-HERE
5 constant EMPTY-HERE          \ a cut and an empty part
6 constant CUT-DRAWS

: BYTE+ ( n n -- )
   {: b:n cut:n :}
   b >U8 ENC-IN @ VEC:PUSH c!  cut >U8 ENC-CUTS @ VEC:PUSH c! ;

: BLANK ( -- ) ENC-IN @ 0 VEC:RESIZE  ENC-CUTS @ 0 VEC:RESIZE ;

: PART ( ^ENCODING:decoder ENCODING:encoding n n bool -- )
   {: d e from:n to:n last:bool :}
   d  ENC-IN @ VEC:BYTES STR:DATA from + to from - >str  e last
   ENC-OUT @ ENCODING:DECODE-PART ;

\ An empty part, then the text in its parts.
: PARTS ( ^ENCODING:decoder ENCODING:encoding -- )
   {: d e :}
   d e 0 0 false PART
   0 ENC-IN @ VEC:COUNT 0 ?do
      ENC-CUTS @ i VEC:AT c@ {: cut:n :}
      cut CUT-HERE >= if
         {: from:n :}  d e from i 1+ false PART
         cut EMPTY-HERE = if d e 0 0 false PART then
         i 1+
      then
   loop {: from:n :}
   d e from ENC-IN @ VEC:COUNT true PART ;

\ DECODE appends nothing of a rejected text in UTF-8, nor of one of odd length
\ in UTF-16.
: CHECKED-WHOLE? ( ENCODING:encoding -- bool )
   {: e :} e UTF-8 IS?  e UTF-16BE IS? or  e UTF-16LE IS? or ;

\ What the parts of a rejected text appended starts with DECODE's bytes and
\ goes no further than the first error, where DECODE-LOSSY's turn from it.
: WITHIN ( ENCODING:encoding -- )
   {: e :}
   ENC-OUT @ VEC:BYTES ENC-WANT @ VEC:BYTES STR:STARTS-WITH?
   0= if s" the parts append less" PROP:FAIL then
   ENC-WANT @ 0 VEC:RESIZE
   ENC-IN @ VEC:BYTES e ENC-WANT @ ENCODING:DECODE-LOSSY
   ENC-WANT @ VEC:BYTES ENC-OUT @ VEC:BYTES STR:STARTS-WITH?
   0= if s" the parts append other bytes" PROP:FAIL then ;

: SAME ( ^ENCODING:decoder ENCODING:encoding -- )
   {: d e :}
   ENC-OUT @ 0 VEC:RESIZE  ENC-WANT @ 0 VEC:RESIZE
   [: ENC-IN @ VEC:BYTES e ENC-WANT @ ENCODING:DECODE ;] catch {: code:n :}
   [: d e PARTS ;] catch code s" code" PROP:AGREE
   code 0<>  e CHECKED-WHOLE?  and if e WITHIN exit then
   ENC-OUT @ VEC:BYTES ENC-WANT @ VEC:BYTES s" bytes" PROP:AGREE$ ;

\ The second text finds the decoder as the first's end or throw left it.
: SAME-TWICE ( ENCODING:encoding ^ENCODING:decoder -- )
   {: e d :} d e SAME  d e SAME ;

: AGREES ( ENCODING:encoding -- )
   [type] ENCODING:decoder [: SAME-TWICE ;] MEM:WITH-RECORD ;

: DRAW+ ( n -- ) CUT-DRAWS PROP:RND% BYTE+ ;

\ A sample, or one time in 32 any byte.
: DRAW-CHARACTER ( ENCODING:encoding -- )
   SAMPLES {: all:str :}
   32 PROP:RND% 31 = if 256 PROP:RND% DRAW+ exit then
   all all 44 STR:COUNT-CHAR 1+ PROP:RND% SAMPLE {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ DRAW+ loop ;

: PARTS-AGREE? ( -- bool )
   BLANK
   ENCODINGS PROP:RND% {: at:n :}
   s" encoding " at PROP:NOTE-N
   at ENCODING-AT @ {: e :}
   begin 24 PROP:MORE? while e DRAW-CHARACTER repeat
   ENC-IN @ VEC:BYTES PROP:NOTE
   e AGREES  true ;

4000 constant CASES
TYPED-VARIABLE RUN PROP:config

: DRAWN-PARTS ( -- )
   CASES RUN PROP-CONFIG:COUNT !  PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   s" drawn parts decode as the whole does" T-LABEL
   RUN [: PARTS-AGREE? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

: UNCUT+ ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ UNCUT BYTE+ loop ;

\ The second sample, then all of them.
: SHORT+ ( ENCODING:encoding -- )
   SAMPLES {: all:str :}
   all 1 SAMPLE UNCUT+
   all 44 STR:COUNT-CHAR 1+ 0 ?do all i SAMPLE UNCUT+ loop ;

: CUT! ( n n -- ) {: cut:n at:n :} cut >U8 ENC-CUTS @ at VEC:AT c! ;

\ A text cut after each of its bytes in turn, then after them all.
: CUT-EACH ( ENCODING:encoding -- )
   {: e :}
   ENC-IN @ VEC:COUNT 0 ?do
      EMPTY-HERE i CUT!  e AGREES  UNCUT i CUT!
   loop
   ENC-IN @ VEC:COUNT 0 ?do CUT-HERE i CUT! loop
   e AGREES ;

\ Each start of the short text, so that every sequence is cut off too.
: SHORT-PARTS ( ENCODING:encoding -- )
   {: e :}
   BLANK e SHORT+
   ENC-IN @ VEC:COUNT 0 swap ?do
      BLANK e SHORT+
      ENC-IN @ i VEC:RESIZE-N  ENC-CUTS @ i VEC:RESIZE-N
      e CUT-EACH
   -1 +loop ;

\ A text whose first bytes, all plain, are given in one encoding and the rest
\ in another is the whole in the other.
: CHANGED ( n ENCODING:encoding ENCODING:encoding ^ENCODING:decoder -- )
   {: at:n first e d :}
   ENC-OUT @ 0 VEC:RESIZE  ENC-WANT @ 0 VEC:RESIZE
   ENC-IN @ VEC:BYTES e ENC-WANT @ ENCODING:DECODE
   d first 0 at false PART
   d e at ENC-IN @ VEC:COUNT true PART
   ENC-OUT @ VEC:BYTES ENC-WANT @ VEC:BYTES T$= ;

: CHANGES-FROM ( ENCODING:encoding ENCODING:encoding -- )
   {: first e :}
   6 0 ?do
      i first e [type] ENCODING:decoder [: CHANGED ;] MEM:WITH-RECORD
   loop ;

: CHANGES-TO ( ENCODING:encoding -- )
   {: e :}
   BLANK s" <html" UNCUT+  e SAMPLES 1 SAMPLE UNCUT+
   W-1252 e CHANGES-FROM
   UTF-8 e CHANGES-FROM
   GB18030 e CHANGES-FROM
   ENCODING-ENCODING:ISO-2022-JP e CHANGES-FROM ;

: PART-CASES ( -- )
   NAME-ALL
   HEAP:ALLOCATOR VEC:NEW-BYTES ENC-IN !
   HEAP:ALLOCATOR VEC:NEW-BYTES ENC-CUTS !
   HEAP:ALLOCATOR VEC:NEW-BYTES ENC-WANT !
   DRAWN-PARTS
   ENCODINGS 0 ?do i ENCODING-AT @ SHORT-PARTS loop
   UTF-8 CHANGES-TO  W-1252 CHANGES-TO  GB18030 CHANGES-TO
   SHIFT-JIS CHANGES-TO  ENCODING-ENCODING:ISO-2022-JP CHANGES-TO
   ENC-IN @ VEC:DELETE  ENC-CUTS @ VEC:DELETE  ENC-WANT @ VEC:DELETE ;

: MAIN ( -- )
   T-RESET
   FRESH
   MULTI-BYTE-ASCII
   GB18030 GB18030-RULES
   GBK GB18030-RULES
   BIG5-PAIRS
   EUC-JP-CASES
   SHIFT-JIS-CASES
   SINGLE-BYTE
   OTHERS
   UTF16-ERRORS
   MARKS
   CUTS
   UTF-8-REPLACED
   UTF-16-REPLACED
   TRAILS-REPLACED
   GB18030-REPLACED
   OTHERS-REPLACED
   PART-CASES
   RELEASE
   LABELS
   SNIFFS
   T-REPORT
   s" encoding-test: ok" type cr ;

MAIN

;package
