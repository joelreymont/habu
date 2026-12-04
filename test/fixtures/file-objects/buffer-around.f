\ buffer-around.f - fills ENDS, requires buffer-decl.f, then releases ENDS: the build
\ is rejected LINKER:E-BUFFER-RESERVED at ENDS's declaration, since the require ends
\ the piece with ENDS reserved.

package FILE-OBJECTS-BUFFER-AROUND
DYNAMIC-BUFFER ENDS n

: PUT-ONE ( n -- ) 1 ENDS-RESERVE  0 ENDS ! ;
5 PUT-ONE
;package

require test/fixtures/file-objects/buffer-decl.f

package FILE-OBJECTS-BUFFER-AROUND
ENDS-RELEASE

global
: MAIN ( -- ) s" released" type ;
;package
