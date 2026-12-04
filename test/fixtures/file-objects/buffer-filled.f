\ buffer-filled.f - fills buffer-decl.f's ENDS at top level: the build is rejected
\ LINKER:E-BUFFER-RESERVED at this file, whose end leaves ENDS reserved.

require test/fixtures/file-objects/buffer-decl.f

package FILE-OBJECTS-BUFFER-FILLED
5 FILE-OBJECTS-BUFFER-DECL:ADD+

global
: MAIN ( -- ) FILE-OBJECTS-BUFFER-DECL:N-KEYS @ . ;
;package
