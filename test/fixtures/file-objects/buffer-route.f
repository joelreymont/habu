\ buffer-route.f - adds an HTTP route at top level: the build is rejected
\ LINKER:E-BUFFER-RESERVED at this file, whose end leaves http-router.f's
\ private ROUTE-METHOD-A reserved.
require src/lib/net/http-response.f
require src/lib/net/http-router.f

package FILE-OBJECTS-BUFFER-ROUTE
: UP ( -- ) s" GET" s" /hi" [: nip s" hello" HTTP:BODY! ;] HTTP:ROUTE ;
UP

global
: MAIN ( -- ) s" routed" type ;
;package
