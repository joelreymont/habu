\ x86-64-emit-rejections.f - the streams X64CODE rejects, each run by a case text
\ of test/x86-64-emit.f. A rejection dies before a byte is patched. A rel32 site
\ out of reach needs a 2 GB stream: not built.

require src/arch/x86-64/icode.f
require src/lib/vector.f

package X64-EMIT-TEST
private
using X64CODE

\ The -Ttext address GNU ld linked the llvm-mc object at.
$401000 constant LINK-VA

4 TYPED-BUFFER RANGES n
: RANGE! ( n n n -- ) {: a:n b:n k:n :}
   a k 2 * RANGES !  b k 2 * 1 + RANGES ! ;

public

: UNRESOLVED ( -- )  LBL JMP,  LINK-VA ASM-LINK ;
: REDEFINED ( -- )  LBL {: l:label :}  l LBL,  l LBL, ;
: FOREIGN ( -- )  LBL LABEL>N 1 + >LABEL JMP, ;

: STALE-LINKED ( -- )
   LBL {: old:label :}
   old LBL,  LINK-VA ASM-LINK
   LBL LBL,  old JMP, ;
: STALE-RESET ( -- )
   LBL {: old:label :}
   old LBL,  ASM-RESET
   LBL LBL,  old JMP, ;

: TRUNCATED ( -- )
   LBL {: l:label :}
   l JMP,  l LBL,
   ASM-SINK 0 VEC:RESIZE
   LINK-VA ASM-LINK ;

private

\ A jump to the ret after it, then two bytes of data, keeping [0, n).
: KEEP-FIRST ( n -- ) {: n:n :}
   LBL {: l:label :}
   l JMP,  l LBL,  RET,  s" hi" BYTES,
   0 n 0 RANGE!
   0 RANGES 1 0 X64CODE:CUT ;

public

: CUT-LABEL ( -- ) 2 KEEP-FIRST ;
\ A call's rel32 field is [1, 5); keeping [0, 3) splits it.
: CUT-SITE ( -- )
   LBL {: l:label :}
   l CALL,  l LBL,  RET,
   0 3 0 RANGE!
   0 RANGES 1 0 X64CODE:CUT ;
: CUT-DATA ( -- ) 4 KEEP-FIRST ;
: CUT-BEYOND ( -- ) 6 KEEP-FIRST ;

;using
;package
