\ pg-identity-test.f - PG:IDENTITY-CONNECT against a live PostgreSQL server and
\ a stand-in for Azure's metadata service on a loopback port. test/db/pg-cluster.f
\ runs this file with the cluster's conninfo as its one script argument; the
\ cluster signs habu_pw in by password, so a connect as habu_pw succeeds only
\ when the token is the password. The stand-in answers 400 unless asked for
\ Azure PostgreSQL's resource.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/bearer.f
require src/lib/net/test-bearer.f
require src/lib/pg.f
require src/lib/pg-identity.f

package PG-IDENTITY-TEST
private

$7F000001 constant LOOPBACK
500 constant IDLE-MS

TYPED-VARIABLE CFG HTTP:config
variable PORT                       \ the stand-in's port, across its stop
variable STATUS                     \ what the stand-in answers: 200 with the token
TYPED-VARIABLE ORIGIN ^VEC:vector<u8>
TYPED-VARIABLE PW-INFO ^VEC:vector<u8>  \ the conninfo, signing in as habu_pw

: TOKEN$ ( -- str ) s" habu-identity-token" ;

: SERVE-ON ( n -- )
   {: port:n :}
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

: RESOURCE-ASKED? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   asked s" resource" v HTTP:PARAM+
   v VEC:BYTES s" https://ossrdbms-aad.database.windows.net" STR:= and
   v VEC:DELETE ;

: IMDS-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked RESOURCE-ASKED? 0= if answer 400 HTTP:STATUS! exit then
   STATUS @ 200 <> if answer STATUS @ HTTP:STATUS! exit then
   answer S\" {\"access_token\":\"habu-identity-token\",\"expires_in\":\"3600\"}"
   HTTP:BODY! ;

: TEXT ( str -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: s:str v:^ :}
   s v VEC:APPEND  v ;

: SQL ( PG:connection str -- ) [: ;] PG:WITH-RESULT ;

: SUPER ( -- PG:connection )
   0 SCRIPT-ARGV$ s" " PG:CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr PG:E-CONNECT throw ENDOF
   ;MATCH ;

: ROLE ( -- )
   SUPER {: c :}
   c s" drop role if exists habu_pw" SQL
   SB-RESET s" create role habu_pw login password '" SB-APPEND
   TOKEN$ SB-APPEND s" '" SB-APPEND SB$ TEXT {: v:^ :}
   c v VEC:BYTES SQL  v VEC:DELETE
   c PG:CLOSE ;

: ROLE-DROP ( -- )
   SUPER {: c :}
   c s" drop role habu_pw" SQL
   c PG:CLOSE ;

: SIGNED-IN? ( PG:connect-result -- bool )
   MATCH PG:connect-result
      connected OF PG:CLOSE true ENDOF
      rejected OF type cr false ENDOF
   ;MATCH ;

: IDENTITY ( -- bool )
   PW-INFO @ VEC:BYTES ORIGIN @ VEC:BYTES PG:IDENTITY-CONNECT SIGNED-IN? ;

\ BEARER keeps a 200's token for the origin, so the 200 case runs last. The
\ stand-in takes a port and stops, so the first case finds nothing listening.
: CASES ( -- )
   0 SERVE-ON  HTTP:PORT PORT !  HTTP:STOP
   SB-RESET s" http://127.0.0.1:" SB-APPEND PORT @ FMT:SB-U SB$ TEXT ORIGIN !
   s" a metadata service that does not answer fails the connect" T-LABEL
   [: IDENTITY drop ;] PG:E-CONNECT TTHROWSQ
   PORT @ SERVE-ON
   s" a metadata service's 503 fails the connect" T-LABEL
   503 STATUS !
   [: IDENTITY drop ;] PG:E-CONNECT TTHROWSQ
   s" a metadata service's 400 is thrown as it is" T-LABEL
   400 STATUS !
   [: IDENTITY drop ;] BEARER:E-REJECTED TTHROWSQ
   s" the identity's token signs in as the password" T-LABEL
   200 STATUS !
   IDENTITY TTRUE
   HTTP:STOP ;

: MAIN ( -- )
   SB-RESET 0 SCRIPT-ARGV$ SB-APPEND s"  user=habu_pw" SB-APPEND SB$ TEXT
   PW-INFO !
   TEST-BEARER:NO-BOUNDS
   HTTP:ROUTES-RESET
   s" GET" s" /metadata/identity/oauth2/token" [: IMDS-ROUTE ;] HTTP:ROUTE
   ROLE
   [: CASES ;] [: ROLE-DROP ;] finally ;

T-RESET
MAIN
T-REPORT

;package
