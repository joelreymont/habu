\ address-test.f - scrape/address.f's parts of an address and its join, on
\ addresses sites send.
\ Run: bin/hb --load src/lib/scrape/address-test.f
require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/test/assert.f
require src/lib/scrape/address.f

package SCRAPE-ADDRESS-TEST

private

: HOST-CASES ( -- )
   s" a host's final dot is dropped" T-LABEL
   s" https://mpo-krakow.logintrade.net./x" SCRAPE:HOST$
   s" mpo-krakow.logintrade.net" T$=
   s" a host is read past user information and before its port" T-LABEL
   s" https://u:p@h.org:8443/a?b=@c" SCRAPE:HOST$ s" h.org" T$= ;

: PATH-CASES ( -- )
   s" a path stops at `?`, a slash in the query left out" T-LABEL
   s" https://h/a/b?x=/c/d" SCRAPE:PATH$ s" /a/b" T$=
   s" ... and at `#`" T-LABEL
   s" https://h/a/b#/c" SCRAPE:PATH$ s" /a/b" T$=
   s" an address with no path has an empty one" T-LABEL
   s" https://h?x=/c" SCRAPE:PATH$ STR:LEN 0 T=
   s" PATH-BYTES counts up to the query" T-LABEL
   s" https://h/a?q=1" SCRAPE:PATH-BYTES 11 T= ;

: TARGET-CASES ( -- )
   s" a relative Location's path is read from it alone" T-LABEL
   s" /dir/b?q=1" SCRAPE:TARGET-PATH$ s" /dir/b" T$=
   s" //o.org/p?x" SCRAPE:TARGET-PATH$ s" /p" T$=
   s" https://h/p/q?x" SCRAPE:TARGET-PATH$ s" /p/q" T$=
   s" a Location relative to the page names no path" T-LABEL
   s" b?q=1" SCRAPE:TARGET-PATH$ STR:LEN 0 T= ;

: NAME-CASES ( -- )
   s" the last segment starts after the path's last `/`" T-LABEL
   s" https://h/d/f.pdf?x=/y" {: a:str :}
   a SCRAPE:PATH-BYTES {: p:n :}
   a STR:DATA p >str SCRAPE:SEGMENT-AT 12 T=
   s" a host is never a file name" T-LABEL
   s" https://h.pdf" SCRAPE:SEGMENT-AT 13 T=
   s" a file's type follows its last dot" T-LABEL
   s" a.b.pdf" SCRAPE:FILE-TYPE$ s" pdf" T$=
   s" a name with no dot has none" T-LABEL
   s" readme" SCRAPE:FILE-TYPE$ STR:LEN 0 T= ;

: QUERY-CASES ( -- )
   s" a query field is found still encoded" T-LABEL
   s" https://h/p?a=1&b=x%20y#c=2" s" b" SCRAPE:QUERY$ TTRUE s" x%20y" T$=
   s" a field only a longer name starts with is absent" T-LABEL
   s" https://h/p?ab=1" s" a" SCRAPE:QUERY$ TFALSE drop
   s" a field in the fragment is absent" T-LABEL
   s" https://h/p?a=1#c=2" s" c" SCRAPE:QUERY$ TFALSE drop
   s" an address with no query has no field" T-LABEL
   s" https://h/p" s" a" SCRAPE:QUERY$ TFALSE drop ;

: AFTER-CASES ( -- )
   s" the segment after a path prefix" T-LABEL
   s" https://h/procurements/42/tab" s" /procurements/" SCRAPE:AFTER-PATH$
   s" 42" T$=
   s" ... up to the query" T-LABEL
   s" https://h/procurements/42?x=/y" s" /procurements/" SCRAPE:AFTER-PATH$
   s" 42" T$=
   s" a path that does not start with the prefix has none" T-LABEL
   s" https://h/a/procurements/42" s" /procurements/" SCRAPE:AFTER-PATH$
   STR:LEN 0 T= ;

TYPED-VARIABLE OUT ^VEC:vector<u8>

: JOINED$ ( str str -- str )
   OUT @ 0 VEC:RESIZE  OUT @ SCRAPE:JOINED+  OUT @ VEC:BYTES ;

: REFUSED ( -- )   s" mailto:a@b" s" https://h/a" JOINED$ drop ;

: JOIN-CASES ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT !
   s" a relative Location joins the base's directory" T-LABEL
   s" b?q=1" s" https://h/dir/a" JOINED$ s" https://h/dir/b?q=1" T$=
   s" a base's slash in its query is no directory" T-LABEL
   s" e" s" https://h/a/b?x=/c/d" JOINED$ s" https://h/a/e" T$=
   s" a host's final dot is kept" T-LABEL
   s" z" s" https://mpo-krakow.logintrade.net./x/y" JOINED$
   s" https://mpo-krakow.logintrade.net./x/z" T$=
   s" a path from the root, from the scheme and with dot segments" T-LABEL
   s" /root" s" http://h:8080/a/b" JOINED$ s" http://h:8080/root" T$=
   s" //o.org/p" s" https://h/a" JOINED$ s" https://o.org/p" T$=
   s" ../d/./e" s" https://h/a/b/c" JOINED$ s" https://h/a/d/e" T$=
   s" a reference that names no http address is refused" T-LABEL
   [: REFUSED ;] E-URI-HTTP TTHROWSQ
   OUT @ VEC:DELETE ;

public

: RUN ( -- )
   T-RESET
   HOST-CASES PATH-CASES TARGET-CASES NAME-CASES
   QUERY-CASES AFTER-CASES JOIN-CASES
   T-REPORT
   s" scrape-address-test: ok" type cr ;

;package

SCRAPE-ADDRESS-TEST:RUN
