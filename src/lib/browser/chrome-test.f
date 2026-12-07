\ chrome-test.f - CHROME driving the Chrome test/browser/find-chrome.f finds,
\ over its debugging pipe: a page target made and attached in flat mode, 1+1
\ evaluated in its session, a 3 MB reply, a SEND past its limit and the SEND
\ after it, the attach event that SEND queued delivered by EVENT, an unknown
\ method's E-COMMAND naming the method and Chrome's message, a quiet EVENT's
\ false, and neither a member of Chrome's process group nor its /tmp directory
\ left after CLOSE, of a killed Chrome too, whose fd turns readable and whose
\ SENDs and EVENT are E-CLOSED. An OPEN with no descriptor free states its
\ cause and leaves no directory.
\ Chrome is a suite requirement (docs/bootstrap.md "Requirements").
\ Run: bin/hb --load src/lib/browser/chrome-test.f

\ Off on Windows: CHROME kills Chrome's process group and makes its profile
\ under /tmp, which only POSIX has.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/error.f
require src/lib/string.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-env.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/test/assert.f
require src/lib/test/fd-limit.f
require src/lib/browser/chrome.f
require test/browser/find-chrome.f

package CHROME-TEST
private

100 constant QUIET-MS
300 constant HANG-MS                    \ the limit of a SEND that never answers

PATH-CAP BUFFER: EXE
variable EXE-U
variable BROWSER                        \ Chrome's pid, its group's id
variable DIR-N
TYPED-VARIABLE PARAMS ^VEC:vector<u8>
TYPED-VARIABLE SID ^VEC:vector<u8>
TYPED-VARIABLE GOT ^VEC:vector<u8>
TYPED-VARIABLE PREFIX ^VEC:vector<u8>
TYPED-VARIABLE CUR JSON:cursor
TYPED-VARIABLE CUR2 JSON:cursor

\ chrome-<pid>- in PREFIX: how each directory this engine's chromes use starts.
: PREFIX! ( -- )
   PREFIX @ {: v:^ :}
   v 0 VEC:RESIZE
   s" chrome-" v VEC:APPEND  getpid FMT:INT$ v VEC:APPEND  s" -" v VEC:APPEND ;

\ The count of this engine's chrome-<pid> directories in /tmp.
: DIRS ( -- n )
   0 DIR-N !
   s" /tmp" [: PREFIX @ VEC:BYTES STR:STARTS-WITH? if 1 DIR-N +! then ;]
   FS-LIST:EACH
   DIR-N @ ;

: GROUP ( -- n ) BROWSER @ negate 0 kill-errno ;

\ kill(2) of group 0 would signal this engine's own group.
: KILL-BROWSER ( -- )
   BROWSER @ 0 > 0= if exit then
   BROWSER @ negate >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop ;

: NUMBER ( str -- n )
   CUR2 swap JSON:READ-INIT JSON:READ-NEXT drop
   JSON:READ-INT >r JSON:READ-CLOSE r> ;

\ The decoded text of the string member, in the vector.
: TEXT-MEMBER ( str str ^VEC:vector<u8> -- str )
   {: text:str key:str v:^ :}
   text key CUR JSON:READ-MEMBER$ {: raw:str :}
   CUR raw JSON:READ-INIT JSON:READ-NEXT drop
   v JSON:READ-STR drop JSON:READ-CLOSE
   v VEC:BYTES ;

: PROCESS ( str -- )
   {: one:str :}
   one s" type" CUR2 JSON:READ-MEMBER$ s\" \"browser\"" STR:= 0= if exit then
   one s" id" CUR2 JSON:READ-MEMBER$ NUMBER BROWSER ! ;

\ The browser process's id in SystemInfo.getProcessInfo's result, in BROWSER.
: BROWSER! ( str -- )
   {: result:str :}
   0 BROWSER !
   result s" processInfo" CUR JSON:READ-MEMBER$ {: list:str :}
   CUR list JSON:READ-INIT JSON:READ-NEXT drop
   begin JSON:READ-NEXT JSON:T-OBJ = while JSON:READ-VALUE-SPAN$ PROCESS repeat
   JSON:READ-FINISH
   s" SystemInfo.getProcessInfo names the browser process" T-LABEL
   BROWSER @ 0 > TTRUE ;

\ A page target, attached in flat mode: its session id in SID.
: ATTACH ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" " s" Target.createTarget" s\" {\"url\":\"about:blank\"}"
   PROCESS:WAIT-FOREVER CHROME:SEND
   s" targetId" CUR JSON:READ-MEMBER$ {: target:str :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"targetId\":" v VEC:APPEND  target v VEC:APPEND
   s\" ,\"flatten\":true}" v VEC:APPEND
   c s" " s" Target.attachToTarget" v VEC:BYTES
   PROCESS:WAIT-FOREVER CHROME:SEND s" sessionId" SID @ TEXT-MEMBER drop ;

: TWO ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c SID @ VEC:BYTES s" Runtime.evaluate" s\" {\"expression\":\"1+1\"}"
   PROCESS:WAIT-FOREVER CHROME:SEND s" result" CUR JSON:READ-MEMBER$
   s" value" CUR JSON:READ-MEMBER$ s" 2" T$= ;

: EVALUATE ( CHROME:chrome -- )
   s" Runtime.evaluate 1+1 in the page's session answers 2" T-LABEL
   TWO ;

: BIG ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" a 3 MB reply arrives whole" T-LABEL
   c SID @ VEC:BYTES s" Runtime.evaluate"
   s\" {\"expression\":\"'x'.repeat(3000000)\"}"
   PROCESS:WAIT-FOREVER CHROME:SEND s" result" CUR JSON:READ-MEMBER$
   s" value" CUR JSON:READ-MEMBER$ STR:LEN 3000002 T= ;

: HANG ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c SID @ VEC:BYTES s" Runtime.evaluate"
   s\" {\"expression\":\"new Promise(()=>{})\",\"awaitPromise\":true}"
   HANG-MS >MS CHROME:SEND drop ;

: LATE ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" a SEND with no reply within its limit is E-FS-TIMEOUT" T-LABEL
   [: c HANG ;] E-FS-TIMEOUT TTHROWSQ
   s" after a timeout, 1+1 in the same session still answers 2" T-LABEL
   c TWO ;

: ATTACHED ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c PROCESS:WAIT-FOREVER CHROME:EVENT
   {: sid:str method:str params:str ok:bool :}
   s" EVENT answers the attach event SEND queued" T-LABEL
   ok TTRUE
   method s" Target.attachedToTarget" T$=
   s" the attach event is the browser's" T-LABEL
   sid s" " T$=
   s" the attach event names the page's session" T-LABEL
   params s" sessionId" GOT @ TEXT-MEMBER SID @ VEC:BYTES T$= ;

: UNKNOWN ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   [: c s" " s" Habu.unknown" s" {}" PROCESS:WAIT-FOREVER CHROME:SEND drop ;]
   catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   s" an unknown method is E-COMMAND" T-LABEL
   code CHROME:E-COMMAND T=
   s" E-COMMAND's reason names the method" T-LABEL
   why s" Habu.unknown" STR:CONTAINS? TTRUE
   s" E-COMMAND's reason holds Chrome's message" T-LABEL
   why s" wasn't found" STR:CONTAINS? TTRUE ;

: QUIET ( CHROME:chrome -- )
   QUIET-MS >MS CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   s" EVENT with nothing pending answers false" T-LABEL
   ok TFALSE
   method s" " T$= ;

: BODY ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" " s" SystemInfo.getProcessInfo" s" {}"
   PROCESS:WAIT-FOREVER CHROME:SEND BROWSER!
   s" Chrome leads its own process group" T-LABEL
   GROUP 0 T=
   c ATTACH
   c EVALUATE
   c BIG
   c LATE
   c ATTACHED
   c UNKNOWN
   c QUIET ;

: VERSION ( CHROME:chrome -- )
   s" " s" Browser.getVersion" s" {}"
   PROCESS:WAIT-FOREVER CHROME:SEND drop ;

\ Chrome's browser process, in BROWSER, and its whole group SIGKILLed.
: SHOOT ( CHROME:chrome -- )
   s" " s" SystemInfo.getProcessInfo" s" {}"
   PROCESS:WAIT-FOREVER CHROME:SEND BROWSER!
   KILL-BROWSER ;

: SHOT ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" a SEND to a killed Chrome is E-CLOSED" T-LABEL
   [: c VERSION ;] CHROME:E-CLOSED TTHROWSQ
   s" the next SEND to a killed Chrome is E-CLOSED too" T-LABEL
   [: c VERSION ;] CHROME:E-CLOSED TTHROWSQ ;

: HUNG-UP ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" CHROME:FD is a read end" T-LABEL
   c CHROME:FD FD>N FD:F-GETFL 0 fcntl 3 and 0 T=
   s" a killed Chrome's FD turns readable" T-LABEL
   c CHROME:FD PROCESS:WAIT-FOREVER MS>N FD:READABLE-WITHIN TTRUE ;

: EVENTLESS ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" EVENT on a killed Chrome is E-CLOSED" T-LABEL
   [: c PROCESS:WAIT-FOREVER CHROME:EVENT drop drop drop drop ;]
   CHROME:E-CLOSED TTHROWSQ ;

\ A Chrome of its own: the case kills it, while CASES' Chrome checks the clean
\ CLOSE.
: KILLED ( -- )
   DIRS {: before:n :}
   EXE EXE-U @ >str CHROME:OPEN {: c:CHROME:chrome :}
   [: c SHOOT c HUNG-UP c EVENTLESS c SHOT ;] catch {: code:n :}
   s" CLOSE of a killed Chrome throws nothing" T-LABEL
   [: c CHROME:CLOSE ;] catch 0 T=
   code 0<> if code throw then
   s" after CLOSE no process of the killed Chrome's group is left" T-LABEL
   GROUP PROCESS:ESRCH# negate T=
   s" CLOSE removes a killed Chrome's directory, its temp entries in it" T-LABEL
   DIRS before T= ;

: STARVED ( -- )
   DIRS {: before:n :}
   FD-LIMIT:SOFT {: own:n :}
   0 FD-LIMIT:SOFT!
   [: EXE EXE-U @ >str CHROME:OPEN drop ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   own FD-LIMIT:SOFT!
   s" an OPEN with no descriptor free is E-PROC-SPAWN and states why" T-LABEL
   code E-PROC-SPAWN T=
   t s" cannot open the null device for Chrome: " STR:STARTS-WITH? TTRUE
   t FS:EMFILE FS:ERRNO$ STR:ENDS-WITH? TTRUE
   s" it leaves no directory" T-LABEL
   DIRS before T= ;

: CASES ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PARAMS !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SID !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW GOT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PREFIX !
   PREFIX!
   STARVED
   DIRS {: before:n :}
   EXE EXE-U @ >str CHROME:OPEN {: c:CHROME:chrome :}
   s" OPEN makes one directory under /tmp" T-LABEL
   DIRS before 1+ T=
   [: c BODY ;] [: c CHROME:CLOSE ;] finally
   s" after CLOSE no process of Chrome's group is left" T-LABEL
   GROUP PROCESS:ESRCH# negate T=
   s" CLOSE removes the directory" T-LABEL
   DIRS before T=
   KILLED ;

: RUN ( -- )
   EXE TEST-CHROME:FIND EXE-U !
   EXE-U @ 0= if
      s\" Chrome is installed: docs/bootstrap.md \"Requirements\"" T-LABEL
      false TTRUE exit
   then
   CASES ;

T-RESET
RUN
T-REPORT

;package
[then]
