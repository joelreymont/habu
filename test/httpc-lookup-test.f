\ httpc-lookup-test.f - HTTPC's name lookup bounded by its deadline. A child
\ engine runs test/httpc-lookup-child.f in LOOKUP-NAMESPACE's namespaces,
\ where its hosts come from files, then from the nameserver the child holds
\ on 127.0.0.1.
HB-TARGET-LINUX? ?TARGET
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/process-command.f
require test/lookup-namespace.f

package HTTPC-LOOKUP-TEST
private

: CHILD ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" test/httpc-lookup-child.f" CMD:ARG+ ;

: SPAWN ( CMD:command -- CMD:command )
   ['] CHILD LOOKUP-NAMESPACE:RUN {: rc:n :}
   rc 0<> if CMD:OUT$ type CMD:ERR$ type then
   s" the child's lookup cases pass in their namespaces" T-LABEL
   CMD:OUT$ T-OK$ STR:CONTAINS? TTRUE
   rc 0 T= ;

public

: RUN ( -- )
   T-RESET
   [: SPAWN ;] CMD:WITH-COMMAND
   T-REPORT ;

;package

HTTPC-LOOKUP-TEST:RUN
