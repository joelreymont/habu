\ url-test.f - scrape/url.f's builders, names, references and forms in a run,
\ its requests to an HTTP server on a free loopback port in this process;
\ nothing reaches the internet.
\ Run: bin/hb --load src/lib/scrape/url-test.f
require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/test/assert.f
require src/lib/net/curl.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/http.f
require src/lib/scrape/run.f
require src/lib/scrape/url.f

package SCRAPE-URL-TEST

private

$7F000001 constant LOOPBACK

TYPED-VARIABLE CFG HTTP:config

: PAGE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" page" HTTP:BODY! ;

: MOVED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 302 HTTP:STATUS!
   answer s" Location" s" /dir/a?x=/y" HTTP:HEADER! ;

: SERVE ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /dir/a" [: PAGE ;] HTTP:ROUTE
   s" GET" s" /moved" [: MOVED ;] HTTP:ROUTE
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   1000 >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

\ The server's address of a path, in a vector of its own.
: URL ( str -- ^VEC:vector<u8> ) {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" http://127.0.0.1:" v VEC:APPEND
   HTTP:PORT FMT:INT$ v VEC:APPEND
   path v VEC:APPEND
   v ;


\ ---- addresses built ---------------------------------------------------------

: BUILD-CASES ( -- )
   s" an address is built of its parts" T-LABEL
   SCRAPE-URL:URL-RESET  s" https://h/a" SCRAPE-URL:URL+
   s" ?q=1" SCRAPE-URL:URL+
   SCRAPE-URL:URL$ {: first:str :}
   first s" https://h/a?q=1" T$=
   s" an address built stays as the next one is built" T-LABEL
   SCRAPE-URL:URL-RESET  s" https://h/b" SCRAPE-URL:URL+  SCRAPE-URL:URL$ drop
   first s" https://h/a?q=1" T$= ;


\ ---- names -------------------------------------------------------------------

: BAD-NAME ( -- )   s" https://h/d/a%2.pdf" SCRAPE-URL:FILE-NAME$ drop ;

: NAME-CASES ( -- )
   s" a name is the last segment, decoded, up to the query" T-LABEL
   s" https://h/d/a%20b.pdf?x=/c%20" SCRAPE-URL:FILE-NAME$ s" a b.pdf" T$=
   s" a segment that does not decode is the feed's fault" T-LABEL
   [: BAD-NAME ;] SCRAPE-RUN:E-FEED TTHROWSQ
   s" a segment with a type is nameable" T-LABEL
   s" https://h/d/a.pdf" SCRAPE-URL:NAMEABLE? TTRUE
   s" an empty segment and a host alone are not" T-LABEL
   s" https://h/d/" SCRAPE-URL:NAMEABLE? TFALSE
   s" https://h.pdf" SCRAPE-URL:NAMEABLE? TFALSE ;


\ ---- references --------------------------------------------------------------

: REFUSED ( -- )   s" mailto:a@b" SCRAPE-URL:RESOLVE$ drop ;

: RESOLVE-CASES ( -- )
   s" /moved" URL {: v:^ :}
   v VEC:BYTES SCRAPE-RUN:GET$ s" page" T$=
   v VEC:DELETE
   s" a relative reference joins the directory the page came from" T-LABEL
   s" b?q=1" SCRAPE-URL:RESOLVE$  s" /dir/b?q=1" URL {: want:^ :}
   want VEC:BYTES T$=  want VEC:DELETE
   s" ... its dot segments removed" T-LABEL
   s" ../c" SCRAPE-URL:RESOLVE$  s" /c" URL {: up:^ :}
   up VEC:BYTES T$=  up VEC:DELETE
   s" a reference that names no http address is the feed's fault" T-LABEL
   [: REFUSED ;] SCRAPE-RUN:E-FEED TTHROWSQ ;


\ ---- forms -------------------------------------------------------------------

: FORM-CASES ( -- )
   s" a form's values are encoded and its names given" T-LABEL
   SCRAPE-URL:FORM-RESET
   s" a" s" x y&z" SCRAPE-URL:FORM+FIELD  s" b" s" " SCRAPE-URL:FORM+FIELD
   SCRAPE-URL:FORM$ s" a=x%20y%26z&b=" T$= ;


: CASES ( -- )
   0 SCRAPE-RUN:PACING!
   BUILD-CASES NAME-CASES RESOLVE-CASES FORM-CASES ;

public

: RUN ( -- )
   T-RESET
   CURL:LOOP-START
   SERVE
   SCRAPE-RUN:RUN-OPEN {: r :}
   r [: CASES ;] SCRAPE-RUN:IN-RUN
   r SCRAPE-RUN:RUN-CLOSE
   HTTP:STOP
   CURL:LOOP-STOP
   T-REPORT
   s" scrape-url-test: ok" type cr ;

;package

SCRAPE-URL-TEST:RUN
