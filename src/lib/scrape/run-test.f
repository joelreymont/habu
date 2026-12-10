\ run-test.f - scrape/run.f's run record and requests against an HTTP server
\ on a free loopback port in this process; nothing reaches the internet. The
\ CURL loop and the server start before the cases and stop after them.
\ Run: bin/hb --load src/lib/scrape/run-test.f
require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/time.f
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

package SCRAPE-RUN-TEST

private

$7F000001 constant LOOPBACK
-9981 s" the run test's FAIL case threw it" ERROR:CODE E-RUN-TEST

TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE A-URL ^VEC:vector<u8>   \ the address each task asks for
TYPED-VARIABLE B-URL ^VEC:vector<u8>
TYPED-VARIABLE A-RUN ^SCRAPE:run
TYPED-VARIABLE B-RUN ^SCRAPE:run
variable STEP                  \ atomic: how far the two tasks have gone
variable A-CODE                \ what each task's checks found wrong, 0 for nothing
variable B-CODE
$100000 TASK:TASK TASK-A
$100000 TASK:TASK TASK-B


\ ---- the server ----------------------------------------------------------------

: PAGE-A ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" X-Kept" s" yes" HTTP:HEADER!
   answer s" page a" HTTP:BODY! ;

: PAGE-B ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer s" page b" HTTP:BODY! ;

\ The posted body answered whole.
: ECHO ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer asked HTTP:BODY$ HTTP:BODY! ;

\ A redirect to a page named relative to this one.
: MOVED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 302 HTTP:STATUS!
   answer s" Location" s" b?q=1" HTTP:HEADER! ;

: SERVE ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /dir/a" [: PAGE-A ;] HTTP:ROUTE
   s" GET" s" /dir/b" [: PAGE-B ;] HTTP:ROUTE
   s" GET" s" /dir/moved" [: MOVED ;] HTTP:ROUTE
   s" POST" s" /echo" [: ECHO ;] HTTP:ROUTE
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


\ ---- one run ---------------------------------------------------------------------

: GET-CASE ( -- )
   s" a GET answers the page" T-LABEL
   A-URL @ VEC:BYTES SCRAPE:GET$ s" page a" T$=
   s" a kept header is read by name in any case" T-LABEL
   s" x-kept" SCRAPE:HEADER$ TTRUE s" yes" T$=
   s" HEADERS$ is the whole block it is read from" T-LABEL
   SCRAPE:HEADERS$ s" X-Kept: yes" STR:CONTAINS-CI? TTRUE
   s" a field the block lacks is none" T-LABEL
   s" x-absent" SCRAPE:HEADER$ TFALSE STR:LEN 0 T=
   s" the note names the host, the path and the status" T-LABEL
   SCRAPE:LAST-REQUEST$ s" 127.0.0.1:" STR:STARTS-WITH? TTRUE
   SCRAPE:LAST-REQUEST$ s" /dir/a (HTTP 200)" STR:ENDS-WITH? TTRUE ;

: POST-CASE ( -- )
   s" a POST sends its body and answers the page" T-LABEL
   s" /echo" URL {: v:^ :}
   v VEC:BYTES s" {}" SCRAPE:POST-JSON$ s" {}" T$=
   v VEC:DELETE ;

: REDIRECT-CASE ( -- )
   s" UNFOLLOWED$ answers the redirect's status" T-LABEL
   s" /dir/moved" URL {: v:^ :}
   v VEC:BYTES SCRAPE:UNFOLLOWED$ 302 T= drop
   s" a relative Location is joined to the request's address" T-LABEL
   SCRAPE:LOCATION$  s" /dir/b?q=1" URL {: want:^ :}  want VEC:BYTES T$=
   want VEC:DELETE
   v VEC:DELETE ;

: FAILING ( -- )
   s" tag" s" the page names no tender" E-RUN-TEST SCRAPE:FAIL ;

: FAIL-CASE ( -- )
   s" FAIL throws its code" T-LABEL
   [: FAILING ;] E-RUN-TEST TTHROWSQ
   s" FAIL's words are the run's last fault" T-LABEL
   SCRAPE:LAST-FAULT$ s" tag: the page names no tender" T$= ;

: KEPT-AT ( -- n )
   s" kept text" SCRAPE:KEEP$ STR:DATA NULL-PTR - ;

: ARENA-CASE ( ^SCRAPE:run -- ) {: r :}
   s" KEEP$ copies the text" T-LABEL
   r [: s" kept" SCRAPE:KEEP$ s" kept" T$= ;] SCRAPE:IN-RUN
   s" a run's arena is freed as IN-RUN ends" T-LABEL
   r [: KEPT-AT ;] SCRAPE:IN-RUN
   r [: KEPT-AT ;] SCRAPE:IN-RUN T= ;

: ONE-RUN ( -- )
   SCRAPE:RUN-OPEN {: r :}
   r [: 0 SCRAPE:PACING! GET-CASE POST-CASE REDIRECT-CASE FAIL-CASE ;] SCRAPE:IN-RUN
   r ARENA-CASE
   r SCRAPE:RUN-CLOSE ;


\ ---- two runs in two tasks -------------------------------------------------------

: STEP-AT ( n -- )
   begin dup STEP atomic@ > while 1 >MS TASK:WAIT-MS drop repeat drop ;

\ A's page read, then B's request made, then A's page read again: one buffer
\ shared between the runs would hold B's page by then.
: A-STEPS ( -- )
   A-URL @ VEC:BYTES SCRAPE:GET$ {: page:str :}
   1 STEP atomic!  2 STEP-AT
   page s" page a" STR:= 0= if 1 A-CODE ! then
   SCRAPE:LAST-REQUEST$ s" /dir/a (HTTP 200)" STR:ENDS-WITH? 0= if 2 A-CODE ! then ;

: A-WORK ( -- )
   A-RUN @ [: A-STEPS ;] SCRAPE:IN-RUN ;

: B-WORK ( -- )
   1 STEP-AT
   B-RUN @ [:
      B-URL @ VEC:BYTES SCRAPE:GET$ s" page b" STR:= 0= if 1 B-CODE ! then
   ;] SCRAPE:IN-RUN
   2 STEP atomic! ;

: TWO-RUNS ( -- )
   s" two runs in two tasks keep their own pages and notes" T-LABEL
   0 STEP !  0 A-CODE !  0 B-CODE !
   SCRAPE:RUN-OPEN A-RUN !  SCRAPE:RUN-OPEN B-RUN !
   s" /dir/a" URL A-URL !  s" /dir/b" URL B-URL !
   [: A-WORK ;] TASK-A TASK:ACTIVATE
   [: B-WORK ;] TASK-B TASK:ACTIVATE
   TASK-A TASK:JOIN drop  TASK-B TASK:JOIN drop
   A-CODE @ 0 T=  B-CODE @ 0 T=
   A-URL @ VEC:DELETE  B-URL @ VEC:DELETE
   A-RUN @ SCRAPE:RUN-CLOSE  B-RUN @ SCRAPE:RUN-CLOSE ;


public

: RUN ( -- )
   T-RESET
   CURL:LOOP-START
   SERVE
   s" /dir/a" URL A-URL !
   ONE-RUN
   A-URL @ VEC:DELETE
   TWO-RUNS
   HTTP:STOP
   CURL:LOOP-STOP
   T-REPORT
   s" scrape-run-test: ok" type cr ;

;package

SCRAPE-RUN-TEST:RUN
