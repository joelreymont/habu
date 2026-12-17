\ Fresh engine whose current directory test/source-root-test.f made: the app
\ directory its argument names requires fallback/shared.f, which the app lacks,
\ so the file loads from the current directory, and shared.f's own require of
\ fallback/leaf.f resolves there too, never to the app's copy.
require src/lib/test/assert.f
require tools/source-discovery.f
require test/fixtures/source-root-count.f

using SOURCE-ROOT
package SOURCE-ROOT-FALLBACK-CHILD

: APP$ ( -- str ) 0 SCRIPT-ARGV$ ;

: LOADS ( -- )
   s" the fallback's own require loads the current directory's leaf.f" T-LABEL
   APP$ s" main.f" JOIN script-required
   SOURCE-ROOT-COUNT:LOADED @ 100 T= ;

: DISCOVERED ( -- )
   s" discovery reads shared.f and its leaf.f under the current directory" T-LABEL
   APP$ s" main.f" JOIN ENTRY-RESOLVE drop RESOLVED-ROOT$
   DISCOVER:READ-IN DISCOVER:RUN-READ
   SOURCE-EVENT:COUNT 1 T=
   0 SOURCE-EVENT:PATH@ s" fallback/shared.f" CANONICAL TTRUE T$=
   0 SOURCE-EVENT:ROOT@ CWD$ T$=
   0 SOURCE-EVENT:PATH@ 0 SOURCE-EVENT:ROOT@ DISCOVER:READ-IN DISCOVER:RUN-READ
   SOURCE-EVENT:COUNT 1 T=
   0 SOURCE-EVENT:PATH@ s" fallback/leaf.f" CANONICAL TTRUE T$= ;

: RUN ( -- )
   T-RESET LOADS DISCOVERED T-REPORT
   s" source root fallback: ok" type cr ;

RUN
;package
;using
