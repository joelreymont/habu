\ collate-verify-main.f - the pinned CLDR root collation table is the
\ generator's rendering of its pinned inputs, byte for byte.

require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require tools/unicode/collate-generate.f

package UNICODE-COLLATE-VERIFY-MAIN

: READ ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

s" src/lib/unicode/collate-data.f" READ
UNICODE-COLLATE-GENERATE:RENDER STR:= TTRUE
T-REPORT
;package
