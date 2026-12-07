\ prim-row-test.f - verify-source reads an entry's header and body by the entry
\ rule. An entry opens only in a file the engine provides, so each case scans
\ its bytes as the bytes of src/habu/prims.f; its records name <input>.

require src/lib/test/assert.f
require src/lib/string.f
require src/habu/verify-source.f

package PRIM-ENTRY-TEST
private

0 constant LOADED               \ what `catch` answers for a source that verified

\ A REF operand is one raw token, a string opener or a closer included, so the
\ entry runs to its last closer.
: REF-OPERAND ( -- )
   s\" EPRIM: FOO REF s\" REF EPRIM; REF : EPRIM;"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;

: FLAG-BODY ( -- )
   s" EPRIM: FOO PE-N PE-IN EFIXED-ABI EPRIM;"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;

: PARSER-BODY ( -- )
   s" EPRIM: FOO postpone EPRIM; PE-N EPRIM;"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;

: OPEN-ENTRY ( -- )
   s" EPRIM: FOO PE-N"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;

\ The action stops with a record that opens with h.
: REJECTED ( [ -- ] str -- ) {: q h:str :}
   REJECTION:CAPTURE  q catch  REJECTION:BUFFER-OFF
   70 T=
   REJECTION:BUFFER$ h STR:STARTS-WITH? TTRUE ;

: ENTRY-CASE ( -- )
   s" a REF operand is one raw token, a string opener or a closer included"
   T-LABEL
   [: REF-OPERAND ;] LOADED TTHROWSQ

   s" a flag before the closer is part of the entry" T-LABEL
   [: FLAG-BODY ;] LOADED TTHROWSQ

   s" a parsing word in an entry body makes the entry malformed" T-LABEL
   [: PARSER-BODY ;]
   S\" error[E-MALFORMED-REGISTRY-ENTRY]: found `postpone` in the primitive-axiom entry opened at 1:1\n --> <input>:1:12\n  |\n1 | EPRIM: FOO postpone EPRIM; PE-N EPRIM;\n  |            ^^^^^^^^ breaks the entry\n  = help: an entry's name and package are neither an opener nor a closer, its body holds only `PE-` or `;PE-` atoms, `REF` clauses and the flags `ETRUSTED-ONLY`, `EIMMEDIATE` and `EFIXED-ABI`, and it ends at `EPRIM;` or `ECLOSE-PRIVATE`: close the entry before this token or replace it\n"
   REJECTED

   s" a source that ends inside an entry makes the entry malformed" T-LABEL
   [: OPEN-ENTRY ;]
   S\" error[E-MALFORMED-REGISTRY-ENTRY]: found the end of the source in the primitive-axiom entry opened at 1:1\n --> <input>:1:16\n  |\n1 | EPRIM: FOO PE-N\n  |                ^ the source ends before the entry closes\n  = help: an entry's name and package are neither an opener nor a closer, its body holds only `PE-` or `;PE-` atoms, `REF` clauses and the flags `ETRUSTED-ONLY`, `EIMMEDIATE` and `EFIXED-ABI`, and it ends at `EPRIM;` or `ECLOSE-PRIVATE`: close the entry\n"
   REJECTED

   s" a closer where an entry's name stands makes the entry malformed" T-LABEL
   [: s" EPRIM: EPRIM; PE-N EPRIM;"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;]
   S\" error[E-MALFORMED-REGISTRY-ENTRY]: found `EPRIM;` in the primitive-axiom entry opened at 1:1\n --> <input>:1:8\n"
   REJECTED

   s" an opener where an entry's package stands makes the entry malformed" T-LABEL
   [: s" EPPRIM: EPRIM: FOO PE-N ECLOSE-PRIVATE"
      s" src/habu/prims.f" s" <input>" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;]
   S\" error[E-MALFORMED-REGISTRY-ENTRY]: found `EPRIM:` in the primitive-axiom entry opened at 1:1\n --> <input>:1:9\n"
   REJECTED ;

public

: RUN ( -- )
   T-RESET
   ENTRY-CASE
   T-REPORT ;

;package

PRIM-ENTRY-TEST:RUN
