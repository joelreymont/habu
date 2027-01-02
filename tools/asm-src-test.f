\ asm-src-test.f - unchecked source ARM64 encoder regression.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f tools/asm-src-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f

\ `require`, never `included`: an unrecorded load is read again and redefined by
\ a later require of the same file.
require src/arch/arm64/asm.f
require src/arch/arm64/icode.f
require src/arch/arm64/mnem.f

using A64ASM
using A64ICODE

$2000000000000000 constant AST-DNAME-EXT

: AST-U32@ ( n -- n )
   CW@ dup c@
   swap 1 CODE-BYTE+ dup c@ $8 lshift
   swap 1 CODE-BYTE+ dup c@ $10 lshift
   swap 1 CODE-BYTE+ c@ $18 lshift
   or or or ;

: AST-TEST-CORE ( -- )
   14 15 ENC-LDAR $C8DFFDEE T=
   11 5 ENC-STLR $C89FFCAB T=
   14 15 ENC-LDARW $88DFFDEE T=
   11 5 ENC-STLRW $889FFCAB T=
   0 0 1 2 ENC-FMADD $1F410800 T= ;

: AST-TEST-LIMM ( -- )
   14 14 AST-DNAME-EXT >LIMM ENC-ANDI $924301CE T= ;

: AST-TEST-ICODE ( -- )
   ARESET
   1 2 3 ADD,
   0 AST-U32@ $8B030041 T=
   ARESET
   14 15 LDAR,
   0 AST-U32@ $C8DFFDEE T=
   ARESET
   11 5 STLR,
   0 AST-U32@ $C89FFCAB T=
   ARESET
   9 AST-DNAME-EXT LIT64,
   ASM-LEN $4 T=
   0 AST-U32@ $D2E40009 T= ;

$6001 constant AST-FIXUPS

\ Forward branches to one label, B and CBZ by turns: each kind's own field.
: AST-BRANCHES ( label -- ) {: end:label :}
   AST-FIXUPS 0 ?do
      i 1 and 0 <> if 3 end CBZ, else end B, then
   loop ;

: AST-BRANCH ( n -- n ) {: i:n :}
   AST-FIXUPS i - $4 * {: bytes:n :}
   i 1 and 0 <> if 3 bytes ENC-CBZ else bytes ENC-B then ;

: AST-WRONG ( n -- n ) {: first:n :}
   0  AST-FIXUPS 0 ?do
      first i + AST-U32@ i AST-BRANCH <> if 1 + then
   loop ;

\ The second label's branches reuse the slots the first one's gave back.
: AST-TEST-PENDING ( -- )
   ASM-INIT
   2 0 ?do
      LBL {: end:label :}
      end AST-BRANCHES  end LBL,
      AST-FIXUPS i * AST-WRONG 0 T=
   loop
   ASM-RELEASE ;

: AST-MAIN ( -- )
   T-RESET
   AST-TEST-CORE
   AST-TEST-LIMM
   AST-TEST-ICODE
   AST-TEST-PENDING
   T-REPORT
   s" asm-src-test: ok" type cr ;

AST-MAIN

;using
;using
