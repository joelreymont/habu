\ clearance-test.f - CLEARANCE:CLEAR driving the Chrome test/browser/find-chrome.f
\ finds against Habu's HTTP server on 127.0.0.1, addressed as a.localhost,
\ which Chrome resolves to loopback itself: a domain cookie needs a host name.
\ /open answers 200: open. /challenge answers 403 with cf-mitigated:
\ challenge, an HttpOnly cookie and a script that, only while
\ navigator.webdriver is false, loads /other twice in a frame from localhost,
\ whose answer sets a host-only cookie for localhost, then sets a host-only
\ cookie, one with Domain=a.localhost, the site's own cookie and cf_clearance
\ as Cloudflare does, a domain cookie, Secure, SameSite=None and Partitioned,
\ and reloads; the reload carrying the cookie is answered 200: cleared, and
\ neither its header lines nor the User-Agent the server saw naming
\ HeadlessChrome. Every cookie but the site's is named as Cloudflare names its
\ own. Its cookie lines hold cf_clearance as a domain cookie and Secure,
\ the one set with Domain=a.localhost as a domain cookie, the page's
\ host-only one and localhost's cookie, which the frame's second request
\ carried, host-only, and the HttpOnly one marked #HttpOnly_, and none holds
\ the site's. Chrome takes Secure cookies over http from localhost and its
\ subdomains, which it holds secure contexts.
\ /open is sent the Accept-Language Chrome makes of the override's,
\ en-US,en;q=0.9. The limit starts at the navigation: a limit of 0, whose
\ deadline is its start, ends after the page's setup and by the
\ navigation's start, as CLEAR's record holds them. /worker
\ answers the 403 with a page that registers a service worker, which asks
\ for /worker-saw as it starts, then sets cf_clearance and reloads: cleared,
\ the worker's request naming Chrome, not HeadlessChrome. /answering
\ registers a service worker that answers the reload itself: CLEAR throws
\ CHROME:E-COMMAND, Chrome having sent no headers for that answer. /hints
\ answers a request without sec-ch-ua-bitness a 403 whose Critical-CH asks for
\ it, and one with it 200: Chrome sends the first again by itself, stating no
\ headers, so CLEAR goes there once more and hands over that line too. /held
\ always answers the 403, with no script: held at the limit.
\ /quiet reads the request and writes nothing until the case ends: CLEAR
\ throws CLEARANCE:E-SILENT at the limit, its reason naming Page.navigate and
\ the 0 ms its wait was given.
\ /box answers the 403 with a page that puts a frame from 127.0.0.1, another
\ site, which Chrome runs in a process of its own, in a closed shadow root;
\ the frame shows a checkbox in a closed shadow root BOX-MS after it loads,
\ past one of CLEAR's looks, and each click on it asks /box-click, which
\ counts it and whether it was trusted. Only a trusted click makes the frame
\ post 'ok' to the page, which sets cf_clearance and reloads: CLEAR ticks the
\ box once and answers cleared, cf_clearance in its cookie lines. /box-stands'
\ frame never posts 'ok': held at the limit, the box clicked once.
\ /crashing answers the 403 with a script that fetches /crash, whose handler
\ SIGKILLs the renderers of Chrome's group: the page crashes, and CLEAR throws
\ CHROME:E-COMMAND naming the crash. /frame-crashing
\ answers the box's 403 with a frame, showing no checkbox, that fills 512 MiB
\ and fetches /crash-frame, whose handler SIGKILLs the one renderer of
\ Chrome's group holding more than 256 MiB, the frame's: CLEAR looks no more
\ in the crashed frame and answers held at the limit. /frame-reviving is
\ /frame-crashing whose page, once the frame's renderer is killed, resets the
\ frame's src, which then serves the box: CLEAR looks in the reloaded frame,
\ ticks the box and answers cleared. All three on Linux only, whose
\ /proc names each process's group, type and resident size. Once the server
\ stops, its port is bound by nothing: CLEAR of it throws CHROME:E-NAVIGATE.
\ After each CLEAR no live process of Chrome's group and no /tmp directory of
\ its is left.
\ HELD, STANDS and FELL drive CLEAR's machine themselves, in a Chrome they
\ open and close: each steps it until what must come before the limit came,
\ then puts its deadline in the past and drives it on, so the loop takes the
\ limit's transition and no clock decides what it reads. LATE and QUIET give
\ a limit of 0, which ends Page.navigate's wait at once. Every other case runs
\ CLEAR with no limit: a regression hangs, named by its WAIT line.
\ Chrome is a suite requirement (docs/bootstrap.md "Requirements"); it runs
\ sandboxed, which a host restricting user namespaces must allow it.
\ Run: bin/hb --load src/lib/browser/clearance-test.f

\ Off on Windows: CHROME kills Chrome's process group and makes its profile
\ under /tmp, which only POSIX has.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/fs-mutate.f
require src/lib/ffi-abi.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/time.f
require src/lib/task.f
require src/lib/process-tree.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/reason.f
require src/lib/test/assert.f
require src/lib/test-fsm.f
require src/lib/browser/chrome.f
require src/lib/browser/clearance.f
require test/browser/find-chrome.f

package CLEARANCE-TEST
private
EXPORT CLEARANCE:NEW
EXPORT CLEARANCE:FREE
EXPORT CLEARANCE:SETUP
EXPORT CLEARANCE:GO
EXPORT CLEARANCE:STEP
EXPORT CLEARANCE:LOOK
EXPORT CLEARANCE:DRIVE
EXPORT CLEARANCE:HANDED
EXPORT CLEARANCE:STAGE?
EXPORT CLEARANCE:STAGE-CHALLENGED
EXPORT CLEARANCE:STAGE-TICKED
EXPORT CLEARANCE:STATE-FRAMES
EXPORT CLEARANCE:FRAME-LIFE
EXPORT CLEARANCE:LIFE-CRASHED
EXPORT CLEARANCE:LIFE-EQ
EXPORT CLEARANCE:STATE-DEADLINE
EXPORT CLEARANCE:STATE-START

$7F000001 constant LOOPBACK
500 constant IDLE-MS
1500 constant BOX-MS
$40000 constant FAT-KB                  \ 256 MiB: far past a renderer's own
256 constant SEEN-CAP

PATH-CAP BUFFER: EXE
variable EXE-U
PATH-CAP BUFFER: WRAP                   \ Chrome behind a script that notes its pid
variable WRAP-U
PATH-CAP BUFFER: PID-FILE
variable PID-U
variable SHOT-N                         \ renderers /crash-frame killed
variable RSS-KB                         \ the resident size RSS read
variable CLICK-N                        \ clicks /box-click counted
variable TRUSTED-N                      \ those of them trusted
TASK:SEMAPHORE HUSH                     \ holds /quiet's handler
TASK:SEMAPHORE ASKED                    \ the worker's fetch reached /worker-saw
SEEN-CAP BUFFER: SEEN                   \ the User-Agent the cleared request sent
variable SEEN-U
SEEN-CAP BUFFER: LANG                   \ the Accept-Language /open was sent
variable LANG-U
32 BUFFER: PID-TEXT
variable DIR-N
variable HINTS-N                        \ the requests for /hints
variable OTHER-SEEN                     \ localhost's cookie came back to /other
variable PORT-N                         \ the server's port, kept past its stop
variable OUT-N                          \ THROWN's or a driven case's outcome, else -1
TYPED-VARIABLE CFG HTTP:config
TYPED-VARIABLE JAR ^VEC:vector<u8>
TYPED-VARIABLE HEADS ^VEC:vector<u8>
TYPED-VARIABLE ADDR ^VEC:vector<u8>
TYPED-VARIABLE TEXT ^VEC:vector<u8>
TYPED-VARIABLE PREFIX ^VEC:vector<u8>
TYPED-VARIABLE WHY ^VEC:vector<u8>      \ the text of the last CLEAR's throw
TYPED-VARIABLE PROC ^VEC:vector<u8>     \ a /proc path, in the server's task
9 constant SIGKILL
$10000 constant CMD-CAP
CMD-CAP BUFFER: CMD                     \ a process's command line

PROCESS-SYMBOLS
FUNCTION: GETPGID getpgid ( n -- i32 ) ;FUNCTION

: PAGE ( HTTP:response str -- )
   {: r:HTTP:response body:str :}
   r s" Content-Type" s" text/html; charset=utf-8" HTTP:HEADER!
   r body HTTP:BODY! ;

: CHALLENGE ( HTTP:response str -- )
   {: r:HTTP:response body:str :}
   r 403 HTTP:STATUS!
   r s" cf-mitigated" s" challenge" HTTP:HEADER!
   r body PAGE ;

: SOLVER ( -- str )
   s\" <html><body><script>if(navigator.webdriver===false){var n=0,f=document.createElement('iframe');f.onload=function(){if(++n<2){f.src=f.src;return}document.cookie='_cfuvid=1; path=/';document.cookie='__cflb=1; domain=a.localhost; path=/';document.cookie='site=1; domain=a.localhost; path=/';document.cookie='cf_clearance=ok; domain=a.localhost; path=/; Secure; SameSite=None; Partitioned';location.reload()};f.src='http://localhost:'+location.port+'/other';document.body.appendChild(f)}</script></body></html>" ;

: OPEN-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   q s" Accept-Language" HTTP:HEADER-OF$ {: lang:str found:bool :}
   lang STR:LEN SEEN-CAP min {: k:n :}
   found if lang STR:DATA LANG k BYTE-COPY k LANG-U ! then
   r s" <html><body>open</body></html>" PAGE ;

\ /hints: open to a request that names the machine's bitness.
: HINTS-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   1 HINTS-N +!
   q s" Sec-CH-UA-Bitness" HTTP:HEADER-OF$ nip if
      r s" <html><body>open</body></html>" PAGE exit
   then
   r s" Accept-CH" s" Sec-CH-UA-Bitness" HTTP:HEADER!
   r s" Critical-CH" s" Sec-CH-UA-Bitness" HTTP:HEADER!
   r s" <html><body>held</body></html>" CHALLENGE ;

: HELD-PAGE ( HTTP:request HTTP:response -- )
   nip  s" <html><body>held</body></html>" CHALLENGE ;

\ Writes nothing until the case lets it go; its connection's task alone
\ waits.
: QUIET-PAGE ( HTTP:request HTTP:response -- )
   2drop  HUSH TASK:WAIT-SEM ;

\ A challenge whose script asks for /crash once the page runs.
: CRASHING-PAGE ( HTTP:request HTTP:response -- )
   nip
   s" <html><body><script>fetch('/crash')</script></body></html>"
   CHALLENGE ;

\ localhost's frame: sets a cookie for that host, noting when it came back.
: OTHER-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   q s" __cfruid" HTTP:COOKIE-OF$ {: v:str held:bool :}
   held if true OTHER-SEEN ! then
   r s" Set-Cookie" s" __cfruid=1; Path=/; Secure; SameSite=None; Partitioned"
   HTTP:HEADER!
   r s" <html><body>other</body></html>" PAGE ;

: SAW ( HTTP:request -- )
   s" User-Agent" HTTP:HEADER-OF$ {: ua:str found:bool :}
   found 0= if 0 SEEN-U ! exit then
   ua STR:LEN SEEN-CAP min {: k:n :}
   ua STR:DATA SEEN k BYTE-COPY  k SEEN-U ! ;

: CHALLENGE-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   q s" cf_clearance" HTTP:COOKIE-OF$ {: v:str cleared:bool :}
   cleared 0= if
      r s" Set-Cookie" s" __cf_bm=1; Path=/; HttpOnly" HTTP:HEADER!
      r SOLVER CHALLENGE exit
   then
   q SAW
   r s" <html><body>cleared</body></html>" PAGE ;

\ The pid the last Chrome's script wrote, which leads Chrome's group.
: BROWSER ( -- n )
   PID-FILE PID-U @ >str PID-TEXT 32 FS:READ-ALL {: k:n :}
   PID-TEXT k >str STR:TRIM STR:>NUMBER? MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The command line of the process /proc names, its arguments NUL-ended;
\ empty once the process is gone.
: COMMAND$ ( str -- str )
   {: name:str :}
   PROC @ {: v:^ :}
   v 0 VEC:RESIZE
   s" /proc/" v VEC:APPEND  name v VEC:APPEND  s" /cmdline" v VEC:APPEND
   [: v VEC:BYTES CMD CMD-CAP FS:READ-ALL ;] catch {: code:n :}
   code 0<> if drop s" " exit then
   CMD swap >str ;

\ The pid of the process /proc names when it is a renderer of the last
\ Chrome, else 0.
: RENDERER ( str -- n )
   {: name:str :}
   name STR:>NUMBER? MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH {: pid:n :}
   pid 0 > 0= if 0 exit then
   pid GETPGID BROWSER = 0= if 0 exit then
   name COMMAND$ s" --type=renderer" STR:CONTAINS? 0= if 0 exit then
   pid ;

\ SIGKILLs the process /proc names when it is a renderer of the last Chrome.
: SHOOT ( str -- )
   RENDERER {: pid:n :}
   pid 0<> if pid SIGKILL kill drop then ;

\ The digits of a VmRSS line, into RSS-KB.
: RSS-LINE ( str -- )
   {: line:str :}
   line s" VmRSS:" STR:STARTS-WITH? 0= if exit then
   0 line STR:LEN 0 ?do
      line STR:DATA i + c@ dup STR:DIGIT? if
         STR:DIGIT-VALUE swap 10 * +
      else drop then
   loop RSS-KB ! ;

\ The resident size in kB of the process /proc names; 0 once it is gone.
: RSS ( str -- n )
   {: name:str :}
   0 RSS-KB !
   PROC @ {: v:^ :}
   v 0 VEC:RESIZE
   s" /proc/" v VEC:APPEND  name v VEC:APPEND  s" /status" v VEC:APPEND
   [: v VEC:BYTES CMD CMD-CAP FS:READ-ALL ;] catch {: code:n :}
   code 0<> if drop 0 exit then
   CMD swap >str STR:LF [: RSS-LINE ;] STR:EACH-SPLIT
   RSS-KB @ ;

\ SIGKILLs the process /proc names when it is a renderer of the last Chrome
\ holding more than FAT-KB: the frame of /crashing-frame alone does.
: SHOOT-FAT ( str -- )
   {: name:str :}
   name RENDERER {: pid:n :}
   pid 0= if exit then
   name RSS FAT-KB > 0= if exit then
   1 SHOT-N +!
   pid SIGKILL kill drop ;

\ /crash: the page asking for it crashes.
: KILLER ( HTTP:request HTTP:response -- )
   drop drop
   s" /proc" [: SHOOT ;] FS-LIST:EACH ;

\ /crash-frame: the frame asking for it, which holds FAT-KB and more,
\ crashes; the page, holding far less, does not.
: FRAME-KILLER ( HTTP:request HTTP:response -- )
   drop drop
   s" /proc" [: SHOOT-FAT ;] FS-LIST:EACH ;

\ A script that registers the service worker at the path and, once it is
\ ready, sets cf_clearance and reloads.
: WORKER$ ( str -- str )
   {: path:str :}
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s" <html><body><script>navigator.serviceWorker.register('" v VEC:APPEND
   path v VEC:APPEND
   s" ').then(function(){return navigator.serviceWorker.ready})" v VEC:APPEND
   s" .then(function(){document.cookie='cf_clearance=ok; path=/';" v VEC:APPEND
   s" location.reload()})</script></body></html>" v VEC:APPEND
   v VEC:BYTES ;

\ /worker: a challenge whose page registers /worker.js, cleared once the
\ reload carries the cookie.
: WORKER-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   q s" cf_clearance" HTTP:COOKIE-OF$ {: v:str cleared:bool :}
   cleared 0= if r s" /worker.js" WORKER$ CHALLENGE exit then
   r s" <html><body>cleared</body></html>" PAGE ;

: SCRIPT ( HTTP:response str -- )
   {: r:HTTP:response body:str :}
   r s" Content-Type" s" text/javascript" HTTP:HEADER!
   r body HTTP:BODY! ;

\ A service worker that asks for /worker-saw as it starts.
: WORKER-JS ( HTTP:request HTTP:response -- )
   nip s" fetch('/worker-saw')" SCRIPT ;

: WORKER-SAW ( HTTP:request HTTP:response -- )
   drop SAW  ASKED TASK:SIGNAL-SEM ;

\ /answering: a challenge whose page registers /answering.js, which answers the
\ reload itself, from no network request.
: ANSWERING-PAGE ( HTTP:request HTTP:response -- )
   nip  s" /answering.js" WORKER$ CHALLENGE ;

: ANSWERING-JS ( HTTP:request HTTP:response -- )
   nip
   s\" self.oninstall=function(){self.skipWaiting()};self.onactivate=function(e){e.waitUntil(clients.claim())};self.onfetch=function(e){if(e.request.mode==='navigate')e.respondWith(new Response('<html><body>served</body></html>',{headers:{'content-type':'text/html'}}))}"
   SCRIPT ;

\ The box's challenge page, its frame f at the path; the second string is
\ script the page runs after it.
: BOX$ ( str str -- str )
   {: frame:str more:str :}
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" <html><body><div id=h></div><script>var f=document.createElement('iframe');" v VEC:APPEND
   s" f.style.cssText='position:absolute;left:40px;top:60px;width:300px;height:65px;border:0';" v VEC:APPEND
   s" f.src='http://127.0.0.1:'+location.port+'" v VEC:APPEND  frame v VEC:APPEND
   s" ';document.getElementById('h').attachShadow({mode:'closed'}).appendChild(f);" v VEC:APPEND
   more v VEC:APPEND
   s" addEventListener('message',function(e){if(e.data!=='ok')return;document.cookie='cf_clearance=ok; path=/';" v VEC:APPEND
   s" location.reload()})</script></body></html>" v VEC:APPEND
   v VEC:BYTES ;

: BOXED-WITH ( HTTP:request HTTP:response str str -- )
   {: q:HTTP:request r:HTTP:response frame:str more:str :}
   q s" cf_clearance" HTTP:COOKIE-OF$ {: v:str cleared:bool :}
   cleared 0= if r frame more BOX$ CHALLENGE exit then
   r s" <html><body>cleared</body></html>" PAGE ;

: BOXED ( HTTP:request HTTP:response str -- ) s" " BOXED-WITH ;

: BOX-PAGE ( HTTP:request HTTP:response -- ) s" /box-frame" BOXED ;

: STANDS-PAGE ( HTTP:request HTTP:response -- )
   s" /box-frame?stands" BOXED ;

\ /frame-crashing: the box's challenge page, its frame /crashing-frame.
: FALLING-PAGE ( HTTP:request HTTP:response -- )
   s" /crashing-frame" BOXED ;

\ Once /fell answers 1, resets f's src until its frame says it was shown, 500
\ ms apart, doubling: a reset before Chrome sees the crash is lost, and the
\ crash fires f's onload for the reset it cuts; one too soon cuts a reload.
: REVIVE$ ( -- str )
   s" var shot=0,wait=500,again=0,poll=setInterval(function(){fetch('/fell').then(function(r){return r.text()}).then(function(t){if(t!=='1'||shot)return;shot=1;clearInterval(poll);var next=function(){again=setTimeout(function(){f.src=f.src;wait*=2;next()},wait)};addEventListener('message',function(e){if(e.data==='shown')clearTimeout(again)});next();f.src=f.src})},100);" ;

\ /frame-reviving: the box's challenge page, its frame /reviving-frame,
\ whose src it resets once /crash-frame killed the frame's renderer.
: REVIVING-PAGE ( HTTP:request HTTP:response -- )
   s" /reviving-frame" REVIVE$ BOXED-WITH ;

\ /fell: 1 once /crash-frame killed a renderer, else 0.
: FELL-PAGE ( HTTP:request HTTP:response -- )
   nip SHOT-N @ 0 > if s" 1" else s" 0" then PAGE ;

\ A frame that fills twice FAT-KB, then asks for /crash-frame.
: CRASHING-FRAME ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s" <html><body><script>window.fat=new Uint8Array(" v VEC:APPEND
   FAT-KB 2 * 1024 * FMT:INT$ v VEC:APPEND
   s" ).fill(1);fetch('/crash-frame')</script></body></html>" v VEC:APPEND
   r v VEC:BYTES PAGE ;

\ The frame posts 'shown' to the page as it loads, and 'ok' only once
\ /box-click has answered, so the click is counted before the page reloads.
: FRAME-PAGE ( HTTP:request HTTP:response -- )
   {: q:HTTP:request r:HTTP:response :}
   q HTTP:QUERY$ s" stands" STR:= {: stands:bool :}
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" <html><body><div id=h></div><script>parent.postMessage('shown','*');setTimeout(function(){" v VEC:APPEND
   s" var r=document.getElementById('h').attachShadow({mode:'closed'});" v VEC:APPEND
   s" r.innerHTML='<label><input type=checkbox>Verify you are human</label>';" v VEC:APPEND
   s" r.querySelector('input').addEventListener('click',function(e){var t=e.isTrusted;" v VEC:APPEND
   s" fetch('/box-click?trusted='+t).then(function(){if(t&&" v VEC:APPEND
   stands if s" false" else s" true" then v VEC:APPEND
   s" )parent.postMessage('ok','*')})})}," v VEC:APPEND
   BOX-MS FMT:INT$ v VEC:APPEND
   s" )</script></body></html>" v VEC:APPEND
   r v VEC:BYTES PAGE ;

\ /reviving-frame: CRASHING-FRAME until /crash-frame killed a renderer, then
\ the box's frame.
: REVIVING-FRAME ( HTTP:request HTTP:response -- )
   SHOT-N @ 0= if CRASHING-FRAME exit then
   FRAME-PAGE ;

: CLICK ( HTTP:request HTTP:response -- )
   drop  1 CLICK-N +!
   HTTP:QUERY$ s" trusted=true" STR:= if 1 TRUSTED-N +! then ;

: SERVE ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /open" [: OPEN-PAGE ;] HTTP:ROUTE
   s" GET" s" /challenge" [: CHALLENGE-PAGE ;] HTTP:ROUTE
   s" GET" s" /held" [: HELD-PAGE ;] HTTP:ROUTE
   s" GET" s" /quiet" [: QUIET-PAGE ;] HTTP:ROUTE
   s" GET" s" /worker" [: WORKER-PAGE ;] HTTP:ROUTE
   s" GET" s" /worker.js" [: WORKER-JS ;] HTTP:ROUTE
   s" GET" s" /worker-saw" [: WORKER-SAW ;] HTTP:ROUTE
   s" GET" s" /answering" [: ANSWERING-PAGE ;] HTTP:ROUTE
   s" GET" s" /hints" [: HINTS-PAGE ;] HTTP:ROUTE
   s" GET" s" /answering.js" [: ANSWERING-JS ;] HTTP:ROUTE
   s" GET" s" /other" [: OTHER-PAGE ;] HTTP:ROUTE
   s" GET" s" /crashing" [: CRASHING-PAGE ;] HTTP:ROUTE
   s" GET" s" /crash" [: KILLER ;] HTTP:ROUTE
   s" GET" s" /box" [: BOX-PAGE ;] HTTP:ROUTE
   s" GET" s" /box-stands" [: STANDS-PAGE ;] HTTP:ROUTE
   s" GET" s" /box-frame" [: FRAME-PAGE ;] HTTP:ROUTE
   s" GET" s" /box-click" [: CLICK ;] HTTP:ROUTE
   s" GET" s" /frame-crashing" [: FALLING-PAGE ;] HTTP:ROUTE
   s" GET" s" /crashing-frame" [: CRASHING-FRAME ;] HTTP:ROUTE
   s" GET" s" /crash-frame" [: FRAME-KILLER ;] HTTP:ROUTE
   s" GET" s" /frame-reviving" [: REVIVING-PAGE ;] HTTP:ROUTE
   s" GET" s" /reviving-frame" [: REVIVING-FRAME ;] HTTP:ROUTE
   s" GET" s" /fell" [: FELL-PAGE ;] HTTP:ROUTE
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START
   HTTP:PORT PORT-N ! ;

\ The path's address on the server at the host, in ADDR.
: HOST-URL ( str str -- str )
   {: host:str path:str :}
   ADDR @ {: v:^ :}
   v 0 VEC:RESIZE
   s" http://" v VEC:APPEND  host v VEC:APPEND  s" :" v VEC:APPEND
   PORT-N @ FMT:INT$ v VEC:APPEND  path v VEC:APPEND
   v VEC:BYTES ;

: URL ( str -- str ) s" a.localhost" swap HOST-URL ;

\ chrome-<pid>- in PREFIX: how each directory this engine's chromes use starts.
: PREFIX! ( -- )
   PREFIX @ {: v:^ :}
   v 0 VEC:RESIZE
   s" chrome-" v VEC:APPEND  getpid FMT:INT$ v VEC:APPEND  s" -" v VEC:APPEND ;

: DIRS ( -- n )
   0 DIR-N !
   s" /tmp" [: PREFIX @ VEC:BYTES STR:STARTS-WITH? if 1 DIR-N +! then ;]
   FS-LIST:EACH
   DIR-N @ ;

\ A script that writes its pid, which exec gives Chrome, then runs Chrome.
: WRAP! ( str -- )
   {: dir:str :}
   dir s" chrome" WRAP FS:JOIN-PATH WRAP-U !
   dir s" pid" PID-FILE FS:JOIN-PATH PID-U !
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" #!/bin/sh\necho $$ > '" v VEC:APPEND  PID-FILE PID-U @ >str v VEC:APPEND
   s\" '\nexec '" v VEC:APPEND  EXE EXE-U @ >str v VEC:APPEND
   s\" ' \"$@\"\n" v VEC:APPEND
   WRAP WRAP-U @ >str v VEC:BYTES FS:WRITE-ALL
   WRAP WRAP-U @ >str FS:CHMOD-X ;

: OUTCOME>N ( CLEARANCE:outcome -- n )
   MATCH CLEARANCE:outcome
      cleared OF 0 ENDOF
      open OF 1 ENDOF
      held OF 2 ENDOF
   ;MATCH ;

\ Nothing of the last Chrome left, and as many of the engine's directories in
\ /tmp as before it.
: LEFT ( n -- )
   {: before:n :}
   BROWSER {: pid:n :}
   s" the script noted Chrome's pid" T-LABEL
   pid 0 > TTRUE
   s" after CLEAR no live process of Chrome's group is left" T-LABEL
   pid PROC-TREE:GROUP-LIVE? TFALSE
   s" after CLEAR no directory of Chrome's is left in /tmp" T-LABEL
   DIRS before T= ;

\ CLEAR of the path with no limit, its outcome; nothing of Chrome left.
: CLEARED ( str -- n )
   {: path:str :}
   JAR @ 0 VEC:RESIZE  HEADS @ 0 VEC:RESIZE
   DIRS {: before:n :}
   WRAP WRAP-U @ >str  path URL  TIME:FOREVER  JAR @ HEADS @  CLEARANCE:CLEAR
   OUTCOME>N {: o:n :}
   before LEFT
   o ;

\ CLEAR of the address within the limit, the code it threw, else 0; its
\ outcome in OUT-N, the throw's text in WHY; nothing of Chrome left.
: THROWN ( str ms -- n )
   {: url:str limit:ms :}
   JAR @ 0 VEC:RESIZE  HEADS @ 0 VEC:RESIZE  WHY @ 0 VEC:RESIZE
   -1 OUT-N !
   DIRS {: before:n :}
   [: WRAP WRAP-U @ >str url limit JAR @ HEADS @ CLEARANCE:CLEAR
      OUTCOME>N OUT-N ! ;]
   catch {: code:n :}
   code REASON:TEXT$ WHY @ VEC:APPEND
   before LEFT
   code ;

\ The engine's directories in /tmp, then a Chrome for a case that drives
\ CLEAR's machine, the vectors emptied and no outcome in OUT-N.
: LAUNCH ( -- n CHROME:chrome )
   JAR @ 0 VEC:RESIZE  HEADS @ 0 VEC:RESIZE  WHY @ 0 VEC:RESIZE
   -1 OUT-N !
   DIRS
   WRAP WRAP-U @ >str CHROME:OPEN-SANDBOXED ;

\ The case's body, then free, which frees its record: the code they threw,
\ else 0, its text in WHY; then the Chrome closed and nothing of it left.
: DRIVEN ( n CHROME:chrome [ -- ] [ -- ] -- n )
   {: before:n c:CHROME:chrome body free :}
   [: body free finally ;] catch {: code:n :}
   code REASON:TEXT$ WHY @ VEC:APPEND
   c CHROME:CLOSE
   before LEFT
   code ;

: OPENED ( -- )
   0 LANG-U !
   s" /open" CLEARED
   s" a page answered 200 at once is open" T-LABEL
   1 T=
   s" the page was sent the override's Accept-Language" T-LABEL
   LANG LANG-U @ >str s" en-US,en;q=0.9" T$= ;

\ A reading taken once the page was set up, then, as the record holds them,
\ the deadline of a limit of 0, which is when the limit started, and the
\ navigation's start: the limit starts after the first and by the last.
: BEGUN ( n n n -- )
   {: ready:n deadline:n start:n :}
   s" the limit starts after the page's setup, which Chrome's launch precedes"
   T-LABEL
   ready deadline <= TTRUE
   s" the limit starts by the navigation's start" T-LABEL
   deadline start <= TTRUE ;

\ A limit of 0 ends Page.navigate's wait at once: E-SILENT; /quiet, which
\ never answers, makes a wait that ignored the limit hang.
: LATE ( -- )
   LAUNCH {: before:n c:CHROME:chrome :}
   c 0 >MS NEW {: s:^ :}
   before c
   [: s SETUP  TIME:MONO-NS
      [: s s" /quiet" URL GO ;] catch
      swap s STATE-DEADLINE @ s STATE-START @ BEGUN
      throw ;]
   [: s FREE ;] DRIVEN {: code:n :}
   HUSH TASK:SIGNAL-SEM
   s" a limit of 0 on a site that answers nothing throws E-SILENT" T-LABEL
   code CLEARANCE:E-SILENT T= ;

\ Whether a cookie line starts with the text.
: LINE? ( str -- bool )
   {: want:str :}
   JAR @ VEC:BYTES want STR:STARTS-WITH? if true exit then
   TEXT @ {: v:^ :}
   v 0 VEC:RESIZE  STR:LF v VEC:PUSH c!  want v VEC:APPEND
   JAR @ VEC:BYTES v VEC:BYTES STR:CONTAINS? ;

: SOLVED ( -- )
   false OTHER-SEEN !
   s" /challenge" CLEARED
   s" a challenge the page's script solves is cleared" T-LABEL
   0 T=
   s" Chrome held localhost's cookie: the frame's second request carried it"
   T-LABEL
   OTHER-SEEN @ TTRUE
   s" cf_clearance's line is a.localhost's domain cookie, Secure" T-LABEL
   s\" .a.localhost\tTRUE\t/\tTRUE\t0\tcf_clearance\t" LINE? TTRUE
   s" localhost's cookie's line is host-only" T-LABEL
   s\" localhost\tFALSE\t/\tTRUE\t0\t__cfruid\t" LINE? TTRUE
   s" an HttpOnly cookie's line starts #HttpOnly_" T-LABEL
   s\" #HttpOnly_a.localhost\tFALSE\t/\tFALSE\t0\t__cf_bm\t" LINE? TTRUE
   s" the site's own cookie writes no line" T-LABEL
   JAR @ VEC:BYTES s\" \tsite\t" STR:CONTAINS? TFALSE
   s" the page's host-only cookie's line is host-only" T-LABEL
   s\" a.localhost\tFALSE\t/\tFALSE\t0\t_cfuvid\t" LINE? TTRUE
   s" the line of the cookie set with Domain=a.localhost is a domain cookie's"
   T-LABEL
   s\" .a.localhost\tTRUE\t/\tFALSE\t0\t__cflb\t" LINE? TTRUE
   s" the header lines hold the user-agent and sec-ch-ua lines" T-LABEL
   HEADS @ VEC:BYTES s" user-agent: Mozilla/" STR:CONTAINS? TTRUE
   HEADS @ VEC:BYTES s\" \nsec-ch-ua: " STR:CONTAINS? TTRUE
   s" no header line names HeadlessChrome" T-LABEL
   HEADS @ VEC:BYTES s" HeadlessChrome" STR:CONTAINS? TFALSE
   s" the server saw a User-Agent naming Chrome, not HeadlessChrome" T-LABEL
   SEEN SEEN-U @ >str s" Chrome/" STR:CONTAINS? TTRUE
   SEEN SEEN-U @ >str s" HeadlessChrome" STR:CONTAINS? TFALSE ;

\ /held stepped until its challenge is read, then the limit's transition.
: HELD ( -- )
   LAUNCH {: before:n c:CHROME:chrome :}
   c TIME:FOREVER NEW {: s:^ :}
   before c
   [: s SETUP  s s" /held" URL GO
      begin s STAGE-CHALLENGED STAGE? 0= while s STEP drop repeat
      s STATE-START @ s STATE-DEADLINE !  s DRIVE
      s JAR @ HEADS @ HANDED OUTCOME>N OUT-N ! ;]
   [: s FREE ;] DRIVEN {: code:n :}
   s" a challenge that stands to the limit is held" T-LABEL
   code 0 T=
   OUT-N @ 2 T=
   s" held writes no cookie or header line" T-LABEL
   JAR @ VEC:COUNT 0 T=
   HEADS @ VEC:COUNT 0 T= ;

: TICKED ( -- )
   0 CLICK-N !  0 TRUSTED-N !
   s" /box" CLEARED
   s" a challenge whose frame shows a checkbox is cleared once CLEAR ticks it"
   T-LABEL
   0 T=
   s" the checkbox was clicked once, and the click was trusted" T-LABEL
   CLICK-N @ 1 T=
   TRUSTED-N @ 1 T=
   s" the cookie lines hold cf_clearance" T-LABEL
   JAR @ VEC:BYTES s\" \tcf_clearance\t" STR:CONTAINS? TTRUE ;

\ /box-stands stepped until its box is ticked and the click reached
\ /box-click, then the limit's transition.
: STANDS ( -- )
   0 CLICK-N !
   LAUNCH {: before:n c:CHROME:chrome :}
   c TIME:FOREVER NEW {: s:^ :}
   before c
   [: s SETUP  s s" /box-stands" URL GO
      begin s STAGE-TICKED STAGE? CLICK-N @ 0 > and 0= while
         s STEP drop
      repeat
      s STATE-START @ s STATE-DEADLINE !  s DRIVE
      s JAR @ HEADS @ HANDED OUTCOME>N OUT-N ! ;]
   [: s FREE ;] DRIVEN {: code:n :}
   s" a challenge that stands after its checkbox is ticked is held" T-LABEL
   code 0 T=
   OUT-N @ 2 T=
   s" the checkbox was clicked once" T-LABEL
   CLICK-N @ 1 T= ;

: QUIET ( -- )
   s" /quiet" URL 0 >MS THROWN {: code:n :}
   HUSH TASK:SIGNAL-SEM
   s" a site that answers nothing throws E-SILENT" T-LABEL
   code CLEARANCE:E-SILENT T=
   s" its text names Page.navigate" T-LABEL
   WHY @ VEC:BYTES s" Page.navigate" STR:CONTAINS? TTRUE
   s" its text states the limit of 0 it was given" T-LABEL
   WHY @ VEC:BYTES s" within 0 ms" STR:CONTAINS? TTRUE ;

: CRASH ( -- )
   s" /crashing" URL TIME:FOREVER THROWN {: code:n :}
   s" a page that crashes throws E-COMMAND" T-LABEL
   code CHROME:E-COMMAND T=
   s" the crash's text names it" T-LABEL
   WHY @ VEC:BYTES s" crashed" STR:CONTAINS? TTRUE ;

\ /frame-crashing stepped until its challenge is read and its frame's crash
\ is held, then a look, which passes the crashed frame by, and the limit's
\ transition: a look in that frame would wait out COMMAND-MS and throw.
: FELL ( -- )
   0 SHOT-N !
   LAUNCH {: before:n c:CHROME:chrome :}
   c TIME:FOREVER NEW {: s:^ :}
   before c
   [: s SETUP  s s" /frame-crashing" URL GO
      begin
         false s STATE-FRAMES @ dup VEC:COUNT 0 ?do
            dup i VEC:AT FRAME-LIFE @ LIFE-CRASHED LIFE-EQ rot or swap
         loop drop
         s STAGE-CHALLENGED STAGE? and 0=
      while s STEP drop repeat
      s LOOK
      s STATE-START @ s STATE-DEADLINE !  s DRIVE
      s JAR @ HEADS @ HANDED OUTCOME>N OUT-N ! ;]
   [: s FREE ;] DRIVEN {: code:n :}
   s" the frame's renderer, and it alone, was killed" T-LABEL
   SHOT-N @ 1 T=
   s" a challenge whose frame crashes throws nothing" T-LABEL
   code 0 T=
   s" it is held" T-LABEL
   OUT-N @ 2 T= ;

: REVIVED ( -- )
   0 SHOT-N !  0 CLICK-N !
   s" /frame-reviving" URL TIME:FOREVER THROWN {: code:n :}
   s" the frame's renderer, and it alone, was killed" T-LABEL
   SHOT-N @ 1 T=
   s" a challenge whose crashed frame reloads with a checkbox is cleared once CLEAR ticks it"
   T-LABEL
   code 0 T=
   OUT-N @ 0 T=
   s" the reloaded frame's checkbox was clicked once" T-LABEL
   CLICK-N @ 1 T= ;

: REFUSED ( -- )
   s" /open" URL TIME:FOREVER THROWN
   s" a navigation to a port bound by nothing throws E-NAVIGATE" T-LABEL
   CHROME:E-NAVIGATE T= ;

: WORKED ( -- )
   0 SEEN-U !
   s" /worker" CLEARED
   \ The worker's request is its own fetch, unordered with the reload, so
   \ the case waits for it; a hang is named by the suite's WAIT line.
   ASKED TASK:WAIT-SEM
   s" a challenge whose page starts a service worker is cleared" T-LABEL
   0 T=
   s" the service worker's request names Chrome, not HeadlessChrome" T-LABEL
   SEEN SEEN-U @ >str s" Chrome/" STR:CONTAINS? TTRUE
   SEEN SEEN-U @ >str s" HeadlessChrome" STR:CONTAINS? TFALSE ;

: UNSENT ( -- )
   s" /answering" URL TIME:FOREVER THROWN {: code:n :}
   s" an answer no request was sent for throws E-COMMAND" T-LABEL
   code CHROME:E-COMMAND T=
   s" its text says Chrome stated no headers it sent" T-LABEL
   WHY @ VEC:BYTES s" no headers it sent" STR:CONTAINS? TTRUE ;

: HINTED ( -- )
   0 HINTS-N !
   s" /hints" CLEARED
   s" a page that first asks Chrome for more hints is open" T-LABEL
   1 T=
   s" the lines handed over hold the hint it asked for" T-LABEL
   HEADS @ VEC:BYTES s" sec-ch-ua-bitness: " STR:CONTAINS? TTRUE
   s" the page was asked for by Chrome twice and once more" T-LABEL
   HINTS-N @ 3 T= ;

: SERVED ( -- )
   0 HUSH TASK:SEMAPHORE-INIT
   0 ASKED TASK:SEMAPHORE-INIT
   SERVE
   [: OPENED HINTED LATE SOLVED WORKED UNSENT HELD QUIET TICKED STANDS
      HB-TARGET-LINUX? if CRASH FELL REVIVED then ;]
   [: HTTP:STOP  HUSH TASK:SEMAPHORE-DESTROY  ASKED TASK:SEMAPHORE-DESTROY ;]
   finally ;

: CASES ( -- )
   s" clearance-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir WRAP!
   [: SERVED REFUSED ;] [: FS:CLEANUP-RUN ;] finally ;

\ The STAGES table is spec/ClearanceTable.tla whole, so a model that reads
\ that file reads the code's machine. It needs no Chrome.
: TABLE ( -- )
   s" STAGES is the table spec/ClearanceTable.tla holds" T-LABEL
   s" src/lib/browser/clearance.f" s" STAGES" s" Clearance"
   TEST-FSM:TABLE-IS-MODEL ;

: RUN ( -- )
   TABLE
   EXE TEST-CHROME:FIND EXE-U !
   EXE-U @ 0= if
      s\" Chrome is installed: docs/bootstrap.md \"Requirements\"" T-LABEL
      false TTRUE exit
   then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW JAR !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HEADS !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ADDR !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TEXT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PREFIX !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WHY !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PROC !
   PREFIX!
   CASES ;

T-RESET
RUN
T-REPORT

;package
[then]
