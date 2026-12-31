\ generate-test.f - the HTML reader's tables are what tools/html/generate.f
\ makes of data/html/, byte for byte.
\ Run: bin/hb --load tools/html/generate-test.f

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/test/assert.f
require tools/html/generate.f

package GENERATE-TEST
private

: SAME ( str str -- ) {: path:str made:str :}
   path T-LABEL
   HEAP:ALLOCATOR VEC:NEW-BYTES {: held:^ :}
   path held FS:READ-FILE+ TTRUE
   held VEC:BYTES made STR:= TTRUE ;

T-RESET
s" src/lib/html/entities.bin" GENERATE:RENDER-ENTITIES SAME
s" src/lib/html/recovery.bin" GENERATE:RENDER-RECOVERY SAME
T-REPORT

;package
