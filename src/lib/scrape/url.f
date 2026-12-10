split-str
\ scrape/url.f - an address a run builds, the name at the end of a published
\ address, a reference resolved on the last request's address and a form body
\ a run posts, each in the bound run (IN-RUN). The address URL$ answers, a name
\ FILE-NAME$ answers and an address RESOLVE$ answers hold until IN-RUN's
\ quotation ends (KEEP$); FORM$ until the run's next FORM-RESET or FORM+FIELD.
require src/lib/prelude.f
require src/lib/error.f
require src/lib/heap.f
require src/lib/html.f
require src/lib/log.f
require src/lib/string.f
require src/lib/uri.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/scrape/address.f
require src/lib/scrape/run.f

package SCRAPE

private

\ What platforms publish, measured: a Prozorro tender's document addresses
\ run to 194 bytes, and the longest name seen is 268 bytes of Cyrillic. A file
\ name is held whole up to 255 characters, what Windows, macOS and SharePoint
\ take in a name, at UTF-8's four bytes each.
$400 constant URL-BYTES           \ an address a run builds
$400 constant NAME-BYTES          \ a file name a platform published

: URL-V ( -- ^VEC:vector<u8> )    CUR RUN-URL URL-BYTES HELD-VEC ;
: FORM-V ( -- ^VEC:vector<u8> )   CUR RUN-FORM 0 HELD-VEC ;

\ The text the quotation appends to a vector of its own, kept (KEEP$).
: KEPT-FROM ( [ ^VEC:vector<u8> -- ] -- str ) {: x :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v x execute  v VEC:BYTES KEEP$ ;] [: v VEC:DELETE ;] finally ;

public

: URL-RESET ( -- )
   URL-V 0 VEC:RESIZE ;

\ The address built, held to the end of IN-RUN's quotation (KEEP$), so the
\ next one built leaves it as it is.
: URL$ ( -- str )   URL-V VEC:BYTES KEEP$ ;

private

\ The address being built, then its next part, up to the query: a line names
\ no query, which may hold a session or a key.
: BUILT+ ( str -- ) {: a:^ u:n :}
   URL-V VEC:BYTES {: ba:^ bu:n :}
   ba bu PATH-BYTES {: p:n :}
   ba p SAID+
   p bu < if exit then
   a a u PATH-BYTES SAID+ ;

public

\ A long address is refused before it is added: an ERROR line naming the
\ address up to its query, its length and the cap, then E-CAPACITY. The part
\ must not lie in the address being built.
: URL+ ( str -- ) {: a:^ u:n :}
   URL-V VEC:COUNT u + {: len:n :}
   len URL-BYTES > if
      s" url" FAULT-LINE
      s" an address built for a request runs to " SAID+  len SAID-INT+
      s"  bytes, past its cap of " SAID+  URL-BYTES SAID-INT+
      s" : " SAID+  a u BUILT+  s" : " LOG:TEXT+
      E-CAPACITY LOG:CODE+  LOG:;LINE
      E-CAPACITY throw
   then
   a u URL-V VEC:APPEND ;

private

\ The address's last path segment %XX-decoded into the vector: E-FEED for a
\ `%` two hex digits do not follow, E-CAPACITY past NAME-BYTES.
: NAME-DECODED+ ( str ^VEC:vector<u8> -- ) {: a:^ u:n v:^ :}
   a u PATH-BYTES {: p:n :}
   a p SEGMENT-AT {: s:n :}
   [: a s + p s - v URI:UNESCAPE+ ;] catch {: code:n :}
   code E-URI-ESCAPE = if E-FEED throw then
   code 0<> if code throw then
   v VEC:COUNT NAME-BYTES > if E-CAPACITY throw then ;

\ The ERROR line of an address whose last segment did not decode, then the
\ code that stopped it.
: NAMELESS ( str n -- ) {: a:^ u:n code:n :}
   s" url" FAULT-LINE
   code E-FEED = if
      s" not a percent-encoded name: " SAID+
   else
      s" decodes past its cap of " SAID+  NAME-BYTES SAID-INT+  s"  bytes: " SAID+
   then
   s" the last segment of " SAID+  a  a u PATH-BYTES  SAID+  s" : " LOG:TEXT+
   code LOG:CODE+  LOG:;LINE
   code throw ;

public

\ Its last path segment, decoded. The name is data, never a filesystem path.
\ A segment that does not decode, or decodes past NAME-BYTES, logs an ERROR
\ line naming the address and the code, then throws that code.
: FILE-NAME$ ( str -- str ) {: a:^ u:n :}
   [: [: ( ^VEC:vector<u8> -- ) a u rot NAME-DECODED+ ;] KEPT-FROM ;] catch {: code:n :}
   code 0= if exit then
   a u code NAMELESS ;


\ Whether the address's last path segment is a file name: no longer than
\ NAME-BYTES and with a type. FILE-NAME$'s failures are its own.
: NAMEABLE? ( str -- bool ) {: a:^ u:n :}
   a u PATH-BYTES {: p:n :}
   a p SEGMENT-AT {: s:n :}
   p s - NAME-BYTES > if false exit then
   a u FILE-NAME$ FILE-TYPE$ nip 0 > ;


\ The address a browser follows from a reference the site gave, such as a
\ link's href, on the last request's address; a reference that names no
\ http(s) address is E-FEED.
: RESOLVE$ ( str -- str ) {: a:^ u:n :}
   [: ( ^VEC:vector<u8> -- ) a u rot FOLLOWED+ ;] KEPT-FROM ;


: FORM-RESET ( -- )
   FORM-V 0 VEC:RESIZE ;

\ One field, `name=value` behind an `&` unless it is the first, the name as
\ given and the value encoded (URI:QUERY-ENCODE). The body's growth may move
\ it, so neither may lie in it.
: FORM+FIELD ( str str -- ) {: na:^ nu:n va:^ vu:n :}
   FORM-V {: v:^ :}
   v VEC:COUNT 0 > if s" &" v VEC:APPEND then
   na nu v VEC:APPEND  s" =" v VEC:APPEND
   va vu >str v URI:QUERY-ENCODE ;

: FORM$ ( -- str )
   FORM-V VEC:BYTES ;

private

: HIDDEN+ ( HTML:node -- ) {: x:HTML:node :}
   x s" name" HTML:ATTR$ drop  x s" value" HTML:ATTR$ drop  FORM+FIELD ;

public

\ Every hidden input with a name in the markup, a page or a form of one, added
\ to the form being built in document order, by its name and its value, empty
\ for none, character references read.
: FORM-INPUTS ( str -- ) {: a:^ u:n :}
   a u >str s" " >str HTML:OPEN-LOSSY {: d:HTML:document :}
   [: d HTML:ROOT
      s" //input[@name][translate(@type,'HIDEN','hiden')='hidden']"
      [: HIDDEN+ ;] HTML:EACH ;]
   [: d HTML:DELETE ;] finally ;

;package
