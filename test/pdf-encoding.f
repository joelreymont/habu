\ Exhaustive code-to-Unicode comparison with pinned public mapping data.
require src/lib/pdf-encoding.f
require src/lib/glyph-names.f
require src/lib/utf8-scalar.f
require src/lib/fs.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/test/assert.f

package PDF-ENCODING-TEST
private
: HEX ( str -- n )
   {: text:str :} 0 text STR:LEN 0 ?do
      16 * text STR:DATA i + c@ dup 57 > if 55 - else 48 - then +
   loop ;
: LINE ( str ^VEC:vector<n> bool -- )
   {: line:str expected:^ modern:bool :}
   line STR:LEN 7 < if exit then line STR:DATA c@ 35 = if exit then
   line 5 2 STR:SLICE HEX {: code:n :}
   expected code VEC:AT @ 0<> if exit then
   modern code 128 >= code 141 <= and and if code 128 - $2768 +
   else line 0 4 STR:SLICE HEX then expected code VEC:AT ! ;
: CHECK ( str [ n -- n ] bool ^ARENA:arena -- )
   {: path:str actual modern:bool a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: raw:^ :}
   path raw FS:READ-FILE+ TTRUE
   al 256 [type] n VEC:NEW-N {: expected:^ :}
   raw VEC:BYTES 10 [: expected modern LINE ;] STR:EACH-SPLIT
   256 0 ?do i actual execute expected i VEC:AT @ dup 0= if drop -1 then T= loop ;
: SCALAR+ ( str ^VEC:vector<u8> -- ) {: raw:str out:^ :} raw HEX out UTF8:APPEND-SCALAR ;
: GLYPH-LINE ( str ^VEC:vector<u8> ^VEC:vector<u8> bool -- )
   {: line:str expected:^ actual:^ dingbat:bool :}
   line STR:LEN 0= if exit then line STR:DATA c@ 35 = if exit then
   line 59 0 STR:SPLIT-NEXT drop {: name:str at:n :}
   line at line STR:LEN at - STR:SLICE {: values:str :}
   name dingbat if GLYPH-NAMES:DINGBAT else GLYPH-NAMES:FIND then values T$=
   expected 0 VEC:RESIZE-N actual 0 VEC:RESIZE-N
   values 32 [: expected SCALAR+ ;] STR:EACH-SPLIT
   name actual dingbat if GLYPH-NAMES:DINGBATS+ else GLYPH-NAMES:APPEND then TTRUE actual VEC:BYTES expected VEC:BYTES T$= ;
: GLYPH-LIST ( str bool ^ARENA:arena -- )
   {: path:str dingbat:bool a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: raw:^ :} al VEC:NEW-BYTES {: expected:^ :} al VEC:NEW-BYTES {: actual:^ :}
   path raw FS:READ-FILE+ TTRUE
   raw VEC:BYTES 10 [: expected actual dingbat GLYPH-LINE ;] STR:EACH-SPLIT ;
: GLYPH-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" data/encoding/adobe/glyphlist.txt" false a GLYPH-LIST s" data/encoding/adobe/zapfdingbats.txt" true a GLYPH-LIST
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" a1" out GLYPH-NAMES:APPEND 0= TTRUE out VEC:COUNT 0 T=
   s" a1" out GLYPH-NAMES:DINGBATS+ TTRUE out VEC:BYTES S" ✁" T$= out 0 VEC:RESIZE-N
   s" f_i.alt" out GLYPH-NAMES:APPEND TTRUE out VEC:BYTES s" fi" T$=
   out 0 VEC:RESIZE-N s" uni004103A9_u1F600" out GLYPH-NAMES:APPEND TTRUE out VEC:BYTES S" AΩ😀" T$=
   s" f_unmapped" out GLYPH-NAMES:APPEND 0= TTRUE out VEC:BYTES S" AΩ😀" T$=
   s" uniD800" out GLYPH-NAMES:APPEND 0= TTRUE s" u110000" out GLYPH-NAMES:APPEND 0= TTRUE ;
: MACROMAN-CHECK ( -- )
   32 PDF-ENCODING:MACROMAN 32 T= 39 PDF-ENCODING:MACROMAN 39 T= 96 PDF-ENCODING:MACROMAN 96 T=
   127 PDF-ENCODING:MACROMAN -1 T= 128 PDF-ENCODING:MACROMAN 196 T= 142 PDF-ENCODING:MACROMAN 233 T=
   202 PDF-ENCODING:MACROMAN 32 T= 219 PDF-ENCODING:MACROMAN 164 T=
   173 PDF-ENCODING:MACROMAN -1 T= 176 PDF-ENCODING:MACROMAN -1 T= 178 PDF-ENCODING:MACROMAN -1 T=
   179 PDF-ENCODING:MACROMAN -1 T= 182 PDF-ENCODING:MACROMAN -1 T= 183 PDF-ENCODING:MACROMAN -1 T=
   184 PDF-ENCODING:MACROMAN -1 T= 185 PDF-ENCODING:MACROMAN -1 T= 186 PDF-ENCODING:MACROMAN -1 T=
   189 PDF-ENCODING:MACROMAN -1 T= 195 PDF-ENCODING:MACROMAN -1 T= 197 PDF-ENCODING:MACROMAN -1 T=
   198 PDF-ENCODING:MACROMAN -1 T= 215 PDF-ENCODING:MACROMAN -1 T= 240 PDF-ENCODING:MACROMAN -1 T= ;
: RUN ( -- )
   ARENA:NEW {: a:^ :}
   [: s" data/encoding/adobe/stdenc.txt" ['] PDF-ENCODING:STANDARD false a CHECK
      s" data/encoding/adobe/symbol.txt" ['] PDF-ENCODING:SYMBOL false a CHECK
      s" data/encoding/adobe/zdingbat.txt" ['] PDF-ENCODING:DINGBATS true a CHECK a GLYPH-CASES MACROMAN-CHECK ;]
   [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
