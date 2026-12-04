\ buffer-after.f - declares ENDS, requires buffer-decl.f, then fills ENDS: the build
\ is rejected LINKER:E-BUFFER-RESERVED at this file, whose end leaves ENDS reserved.

package FILE-OBJECTS-BUFFER-AFTER
DYNAMIC-BUFFER ENDS n

: PUT-ONE ( n -- ) 1 ENDS-RESERVE  0 ENDS ! ;
;package

require test/fixtures/file-objects/buffer-decl.f

package FILE-OBJECTS-BUFFER-AFTER
5 PUT-ONE

global
: MAIN ( -- ) 0 ENDS @ . ;
;package
