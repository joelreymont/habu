\ pg-identity.f - a PostgreSQL connect signed in with the host's Azure managed
\ identity, reopening package PG so that a program that never signs in this
\ way does not load BEARER.
\ STORAGE CLASS. None: the token's copy lives for one call.

require src/lib/heap.f
require src/lib/vector.f
require src/lib/pg.f
require src/lib/net/bearer.f

package PG
private

\ The Entra resource Azure Database for PostgreSQL takes tokens for.
: IDENTITY-RESOURCE$ ( -- str ) s" https://ossrdbms-aad.database.windows.net" ;

: IDENTITY-TOKEN+ ( str ^VEC:vector<u8> -- )
   {: o:str buf:^ :}
   [: o IDENTITY-RESOURCE$ buf BEARER:IDENTITY-TOKEN ;] catch {: code:n :}
   code BEARER:E-TRANSFER =  code BEARER:E-UNAVAILABLE = or if
      E-CONNECT throw
   then
   code 0<> if code throw then ;

public

\ CONNECT to the conninfo with the host's managed identity token for Azure
\ Database for PostgreSQL as the password, asked of the metadata service at
\ the origin (BEARER:IMDS$ on Azure). The copy taken for the connect is wiped
\ and freed on every path. No answer (BEARER:E-TRANSFER) or a status a later
\ ask may change (BEARER:E-UNAVAILABLE) throws E-CONNECT, as a connect that
\ cannot complete does, so a caller that connects again treats a metadata
\ outage as a failed connect; BEARER:E-REJECTED and BEARER:E-RESPONSE are
\ thrown as they are.
: IDENTITY-CONNECT ( str str -- connect-result )
   {: info:str o:str :}
   HEAP:WIPING VEC:NEW-BYTES {: buf:^ :}
   [: o buf IDENTITY-TOKEN+  info buf VEC:BYTES CONNECT ;]
   [: buf VEC:DELETE ;] finally ;

;package
