split-str
\ scrape/address.f - the parts of an address a fetcher reads and the address a
\ browser follows from a reference. HOST$, PATH$, PATH-BYTES and TARGET-PATH$
\ split on `/`, `?` and `#` themselves rather than through URI, which answers
\ otherwise on addresses sites send: it keeps a host's final dot, rejects a
\ relative reference and keeps the query in a request's target.
\ STORAGE CLASS. CALLER-OWNED: every answer but JOINED+'s is a part of the
\ text given; JOINED+ appends to the caller's vector.
require src/lib/prelude.f
require src/lib/error.f
require src/lib/adt/option.f
require src/lib/span.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/uri.f

package SCRAPE

private

$3F constant QUERY-BYTE
$23 constant FRAGMENT-BYTE
$40 constant AT-BYTE
$3A constant COLON-BYTE
$2F constant SLASH-BYTE
$2E constant DOT-BYTE
$26 constant AMP-BYTE
$3D constant EQUALS-BYTE

\ What ends an absolute address's scheme and starts its host.
: SCHEME-END$ ( -- str ) s" ://" ;


\ The part of an address before its first byte c, or all of it.
: BEFORE-BYTE ( str n -- str ) {: a:^ u:n c:n :}
   a u c STR:INDEX-OF MATCH option
      none OF u ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: len:n :}
   a len ;


\ How far into an authority its host starts: past its last `@`, or 0.
: PAST-LAST-AT ( str -- n ) {: a:^ u:n :}
   0 begin
      a over + over u swap - AT-BYTE STR:INDEX-OF MATCH option
         none OF false ENDOF
         some OF IDX>N + 1+ true ENDOF
      ;MATCH
   while repeat ;


\ Where an address's host starts: after the scheme and any user information,
\ a possible credential ending at the last `@` before the first `/`, `?` or `#`.
: HOST-AT ( str -- n ) {: a:^ u:n :}
   a u SCHEME-END$ STR:FIND-SUB MATCH option
      none OF 0 ENDOF
      some OF IDX>N 3 + ENDOF
   ;MATCH {: from:n :}
   a from + u from - SLASH-BYTE BEFORE-BYTE QUERY-BYTE BEFORE-BYTE
   FRAGMENT-BYTE BEFORE-BYTE PAST-LAST-AT from + ;

public

\ An address's length up to its query or fragment and no further: its path,
\ and how much of it a diagnostic may name, because a query may carry a
\ session or a key.
: PATH-BYTES ( str -- n ) {: a:^ u:n :}
   a u QUERY-BYTE STR:INDEX-OF MATCH option
      none OF u ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: q:n :}
   a q FRAGMENT-BYTE STR:INDEX-OF MATCH option
      none OF q ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

private

\ The path of an address whose host starts at from: from the host's first `/`
\ up to the query or fragment, empty at the path's end when there is none.
: PATH-FROM ( str n -- str ) {: a:^ u:n from:n :}
   a u PATH-BYTES {: end:n :}
   from end > if a end + 0 exit then
   a from + end from - SLASH-BYTE BEFORE-BYTE nip from + {: at:n :}
   a at + end at - ;

\ A host without the one final dot a fully qualified name may end with.
: NO-FINAL-DOT ( str -- str ) {: a:^ u:n :}
   u 0= if a u exit then
   a u + 1 - c@ DOT-BYTE = if a u 1 - exit then
   a u ;

public

\ An address's path, from where its host and port end up to its query or
\ fragment.
: PATH$ ( str -- str ) {: a:^ u:n :}
   a u  a u HOST-AT  PATH-FROM ;

\ The host an address goes to, without the port, the path after it or a
\ final dot, so `a.b.` and `a.b` are one host.
: HOST$ ( str -- str ) {: a:^ u:n :}
   a u HOST-AT {: from:n :}
   a from + u from - PATH-BYTES {: len:n :}
   a from + len SLASH-BYTE BEFORE-BYTE COLON-BYTE BEFORE-BYTE
   NO-FINAL-DOT ;

\ The path a location names, absolute, relative to the scheme or to the host, up
\ to its query or fragment; empty for one relative to the page or naming no path.
: TARGET-PATH$ ( str -- str ) {: a:^ u:n :}
   a u s" //" STR:STARTS-WITH? if a u 2 PATH-FROM exit then
   a u s" /" STR:STARTS-WITH? if a u 0 PATH-FROM exit then
   a u HOST-AT 0= if a 0 exit then
   a u PATH$ ;


\ Where the last segment of an address's path starts. An absolute address's
\ path starts at the first slash after its host, so one with no such slash has
\ no segment and this is its end: a host is never a file name.
: SEGMENT-AT ( str -- n ) {: a:^ u:n :}
   a u SCHEME-END$ STR:FIND-SUB MATCH option
      none OF 0 ENDOF
      some OF IDX>N SCHEME-END$ nip + ENDOF
   ;MATCH {: from:n :}
   from 0 > if u else 0 then
   u from ?do a i + c@ SLASH-BYTE = if drop i 1+ then loop ;


\ The bytes after a name's last dot, at their place in it; a name with no
\ dot has none.
: FILE-TYPE$ ( str -- str ) {: a:^ u:n :}
   u 0 ?do
      a u i - 1- + c@ DOT-BYTE = if a u i - + i unloop exit then
   loop
   a 0 ;

private

\ The address's query: after its first `?` up to its fragment; empty, and
\ false, for an address with none.
: QUERY-PART ( str -- str bool ) {: a:^ u:n :}
   a u FRAGMENT-BYTE BEFORE-BYTE nip {: fu:n :}
   a fu QUERY-BYTE STR:INDEX-OF MATCH option
      none OF a 0 false exit ENDOF
      some OF IDX>N 1+ ENDOF
   ;MATCH {: q:n :}
   a q + fu q - true ;

\ The value of the field if the text is `name=value`.
: FIELD-VALUE ( str str -- str bool ) {: fa:^ fu:n ka:^ ku:n :}
   fu ku > if
      fa ku ka ku STR:=  fa ku + c@ EQUALS-BYTE = and if
         fa ku + 1+ fu ku - 1- true exit
      then
   then
   fa 0 false ;

public

\ The value of the first field of the address's query called name, still
\ percent-encoded, and true; empty and false when no field has that name.
: QUERY$ ( str str -- str bool ) {: ka:^ ku:n :}
   QUERY-PART 0= if false exit then {: qa:^ qu:n :}
   0 begin
      {: at:n :}
      qa qu AMP-BYTE at STR:SPLIT-NEXT {: fa:^ fu:n next:n found:bool :}
      found 0= if qa 0 false exit then
      fa fu ka ku FIELD-VALUE if true exit then 2drop
      next
   again ;


\ The segment of the address's path right after the prefix, up to the next
\ `/`: `/procurements/<id>/tab` after `/procurements/` is `<id>`. Empty when
\ the path does not start with the prefix.
: AFTER-PATH$ ( str str -- str ) {: a:^ u:n pa:^ pu:n :}
   a u PATH$ {: sa:^ su:n :}
   sa su pa pu STR:STARTS-WITH? 0= if sa 0 exit then
   sa pu + su pu - SLASH-BYTE BEFORE-BYTE ;


\ Appends the address a browser follows from the reference on the base, an
\ http(s) address: one relative to the base's directory, host or scheme is
\ joined to it, its dot segments removed. Neither may lie in the vector. A
\ reference or base that names no http(s) address throws URI:RESOLVE's code.
: JOINED+ ( str str ^VEC:vector<u8> -- ) {: ra:^ ru:n ba:^ bu:n v:^ :}
   v VEC:COUNT {: at:n :}
   bu ru + 1+ {: most:n :}
   v at most + VEC:RESIZE
   v VEC:BYTES drop at + most SPAN:MAKE {: out :}
   ba bu >str  ra ru >str  out URI:RESOLVE {: len:n :}
   v at len + VEC:RESIZE ;

;package
