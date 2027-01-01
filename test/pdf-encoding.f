\ Exhaustive code-to-Unicode comparison with pinned public mapping data.
require src/lib/pdf-encoding.f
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
: RUN ( -- )
   ARENA:NEW {: a:^ :}
   [: s" data/encoding/adobe/stdenc.txt" ['] PDF-ENCODING:STANDARD false a CHECK
      s" data/encoding/adobe/symbol.txt" ['] PDF-ENCODING:SYMBOL false a CHECK
      s" data/encoding/adobe/zdingbat.txt" ['] PDF-ENCODING:DINGBATS true a CHECK ;]
   [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
