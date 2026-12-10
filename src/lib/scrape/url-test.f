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

: SERVE ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /dir/a" [: PAGE ;] HTTP:ROUTE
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

: LONG ( -- )
   SCRAPE:URL-RESET
   s" https://h/" SCRAPE:URL+
   65 0 ?do s" abcdefghijklmnop" SCRAPE:URL+ loop ;

: BUILD-CASES ( -- )
   s" an address is built of its parts" T-LABEL
   SCRAPE:URL-RESET  s" https://h/a" SCRAPE:URL+  s" ?q=1" SCRAPE:URL+
   SCRAPE:URL$ {: first:str :}
   first s" https://h/a?q=1" T$=
   s" an address built stays as the next one is built" T-LABEL
   SCRAPE:URL-RESET  s" https://h/b" SCRAPE:URL+  SCRAPE:URL$ drop
   first s" https://h/a?q=1" T$=
   s" an address past its cap is refused" T-LABEL
   [: LONG ;] SCRAPE:E-CAPACITY TTHROWSQ ;


\ ---- names -------------------------------------------------------------------

: BAD-NAME ( -- )   s" https://h/d/a%2.pdf" SCRAPE:FILE-NAME$ drop ;

: NAME-CASES ( -- )
   s" a name is the last segment, decoded, up to the query" T-LABEL
   s" https://h/d/a%20b.pdf?x=/c%20" SCRAPE:FILE-NAME$ s" a b.pdf" T$=
   s" a segment that does not decode is the feed's fault" T-LABEL
   [: BAD-NAME ;] SCRAPE:E-FEED TTHROWSQ
   s" a segment with a type is nameable" T-LABEL
   s" https://h/d/a.pdf" SCRAPE:NAMEABLE? TTRUE
   s" an empty segment and a host alone are not" T-LABEL
   s" https://h/d/" SCRAPE:NAMEABLE? TFALSE
   s" https://h.pdf" SCRAPE:NAMEABLE? TFALSE ;


\ ---- references --------------------------------------------------------------

: REFUSED ( -- )   s" mailto:a@b" SCRAPE:RESOLVE$ drop ;

: RESOLVE-CASES ( -- )
   s" /dir/a?x=/y" URL {: v:^ :}
   v VEC:BYTES SCRAPE:GET$ s" page" T$=
   v VEC:DELETE
   s" a relative reference joins the last request's directory" T-LABEL
   s" b?q=1" SCRAPE:RESOLVE$  s" /dir/b?q=1" URL {: want:^ :}
   want VEC:BYTES T$=  want VEC:DELETE
   s" ... its dot segments removed" T-LABEL
   s" ../c" SCRAPE:RESOLVE$  s" /c" URL {: up:^ :}
   up VEC:BYTES T$=  up VEC:DELETE
   s" a reference that names no http address is the feed's fault" T-LABEL
   [: REFUSED ;] SCRAPE:E-FEED TTHROWSQ ;


\ ---- forms -------------------------------------------------------------------

: FORM-CASES ( -- )
   s" a form's values are encoded and its names given" T-LABEL
   SCRAPE:FORM-RESET
   s" a" s" x y&z" SCRAPE:FORM+FIELD  s" b" s" " SCRAPE:FORM+FIELD
   SCRAPE:FORM$ s" a=x%20y%26z&b=" T$=
   s" the hidden inputs with a name are added, their references read" T-LABEL
   SCRAPE:FORM-RESET
   s\" <form><input type=\"hidden\" name=\"st\" value=\"a&amp;b\">"
   SCRAPE:FORM-INPUTS
   s\" <input type=\"text\" name=\"q\" value=\"t\"><input type=\"HIDDEN\" name=\"ev\"><input type=\"hidden\" value=\"x\"></form>"
   SCRAPE:FORM-INPUTS
   SCRAPE:FORM$ s" st=a%26b&ev=" T$=
   s" markup with no hidden input adds nothing" T-LABEL
   SCRAPE:FORM-RESET
   s\" <form><input name=\"q\" value=\"t\"></form>" SCRAPE:FORM-INPUTS
   SCRAPE:FORM$ STR:LEN 0 T= ;


: CASES ( -- )
   0 SCRAPE:PACING!
   BUILD-CASES NAME-CASES RESOLVE-CASES FORM-CASES ;

public

: RUN ( -- )
   T-RESET
   CURL:LOOP-START
   SERVE
   SCRAPE:RUN-OPEN {: r :}
   r [: CASES ;] SCRAPE:IN-RUN
   r SCRAPE:RUN-CLOSE
   HTTP:STOP
   CURL:LOOP-STOP
   T-REPORT
   s" scrape-url-test: ok" type cr ;

;package

SCRAPE-URL-TEST:RUN
