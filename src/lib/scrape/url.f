split-str
\ scrape/url.f - an address a run builds, the name at the end of a published
\ address, a reference resolved on the address the last answer came from and a
\ form body a run posts, each in the bound run (IN-RUN). URL$, FILE-NAME$ and
\ RESOLVE$ answer copies held until IN-RUN's quotation ends (KEEP$); FORM$
\ holds until the run's next FORM-RESET or FORM+FIELD.
require src/lib/prelude.f
require src/lib/error.f
require src/lib/heap.f
require src/lib/log.f
require src/lib/string.f
require src/lib/uri.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/scrape/address.f
require src/lib/scrape/run.f

package SCRAPE-URL

private

\ SCRAPE-RUN's private run state and fault line, which a run's addresses,
\ names and forms live in and fail through.
EXPORT SCRAPE-RUN:CUR
EXPORT SCRAPE-RUN:RUN-URL
EXPORT SCRAPE-RUN:RUN-FORM
EXPORT SCRAPE-RUN:HELD-VEC
EXPORT SCRAPE-RUN:FAULT-LINE
EXPORT SCRAPE-RUN:SAID+
EXPORT SCRAPE-RUN:FOLLOWED+

: URL-V ( -- ^VEC:vector<u8> )    CUR RUN-URL 0 HELD-VEC ;
: FORM-V ( -- ^VEC:vector<u8> )   CUR RUN-FORM 0 HELD-VEC ;

\ The text the quotation appends to a vector of its own, kept (KEEP$).
: KEPT-FROM ( [ ^VEC:vector<u8> -- ] -- str ) {: x :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v x execute  v VEC:BYTES SCRAPE-RUN:KEEP$ ;] [: v VEC:DELETE ;] finally ;

public

: URL-RESET ( -- )
   URL-V 0 VEC:RESIZE ;

: URL$ ( -- str )   URL-V VEC:BYTES SCRAPE-RUN:KEEP$ ;

\ The part must not lie in the address being built.
: URL+ ( str -- )   URL-V VEC:APPEND ;

private

\ The address's last path segment %XX-decoded into the vector; E-FEED for a
\ `%` two hex digits do not follow.
: NAME-DECODED+ ( str ^VEC:vector<u8> -- ) {: a:^ u:n v:^ :}
   a u SCRAPE-ADDRESS:PATH-BYTES {: p:n :}
   a p SCRAPE-ADDRESS:SEGMENT-AT {: s:n :}
   [: a s + p s - v URI:UNESCAPE+ ;] catch {: code:n :}
   code E-URI-ESCAPE = if SCRAPE-RUN:E-FEED throw then
   code 0<> if code throw then ;

\ The ERROR line of an address whose last segment does not decode, then E-FEED.
: NAMELESS ( str -- ) {: a:^ u:n :}
   s" url" FAULT-LINE
   s" not a percent-encoded name: the last segment of " SAID+
   a  a u SCRAPE-ADDRESS:PATH-BYTES  SAID+  s" : " LOG:TEXT+
   SCRAPE-RUN:E-FEED LOG:CODE+  LOG:;LINE
   SCRAPE-RUN:E-FEED throw ;

public

\ The address's last path segment, decoded: data, never a filesystem path. One
\ that does not decode is an ERROR line naming the address, then E-FEED.
: FILE-NAME$ ( str -- str ) {: a:^ u:n :}
   [: [: ( ^VEC:vector<u8> -- ) a u rot NAME-DECODED+ ;] KEPT-FROM ;] catch {: code:n :}
   code 0= if exit then
   code SCRAPE-RUN:E-FEED <> if code throw then
   a u NAMELESS ;

\ Whether the address's last path segment has a type; FILE-NAME$'s failures
\ are its own.
: NAMEABLE? ( str -- bool )   FILE-NAME$ SCRAPE-ADDRESS:FILE-TYPE$ nip 0 > ;


\ The address a reference the site gave names on the address the last answer
\ came from, after every redirect; E-FEED for one naming no http(s) address.
: RESOLVE$ ( str -- str ) {: a:^ u:n :}
   [: ( ^VEC:vector<u8> -- ) a u rot FOLLOWED+ ;] KEPT-FROM ;


: FORM-RESET ( -- )
   FORM-V 0 VEC:RESIZE ;

\ One field, the name as given and the value encoded; neither may lie in the
\ body, whose growth may move it.
: FORM+FIELD ( str str -- ) {: na:^ nu:n va:^ vu:n :}
   FORM-V {: v:^ :}
   v VEC:COUNT 0 > if s" &" v VEC:APPEND then
   na nu v VEC:APPEND  s" =" v VEC:APPEND
   va vu >str v URI:QUERY-ENCODE ;

: FORM$ ( -- str )
   FORM-V VEC:BYTES ;

;package
