\ chrome-test.f - CHROME driving the Chrome test/browser/find-chrome.f finds,
\ over its debugging pipe: a page target made and attached in flat mode, 1+1
\ evaluated in its session, on Linux the browser process in this engine's
\ cgroup, a 3 MB reply, a SEND past its limit and the SEND after it, the
\ attach event that SEND queued delivered by EVENT, an unknown method's
\ E-COMMAND naming the method and Chrome's message, the error reply to a
\ WRITE of it dropped by the SEND after it, a quiet EVENT's false,
\ and neither a live member of Chrome's process group nor its /tmp directory
\ left after CLOSE, of a killed Chrome too, whose fd turns readable and whose
\ SENDs and EVENT are E-CLOSED. The clean launch writes no line of Chrome's
\ on this engine's stderr and states its output in no failure; a SEND of more
\ than the pipe holds to a fake that reads no command is E-CLOSED stating so,
\ logged; a Chrome that rejects --remote-debugging-pipe at once fails
\ the first SEND with E-CLOSED stating Chrome's own line, and a fake that
\ never answers times out stating its line. EVENT answers an event queued
\ while a SEND waited before one read after the SEND's reply. A SEND whose
\ session detaches is E-COMMAND at once, naming the method and the detach,
\ which EVENT answers, and so is one whose target crashes, naming the crash;
\ another session's detach ends no SEND. An OPEN with no descriptor free states its cause and
\ leaves no directory.
\ A SEND on a session whose detach, or crash with no reload after it, came
\ while another's command waited is E-COMMAND at once, naming the detach or
\ the crash.
\ SEND, EVENT and CLOSE end at their limits on a fake Chrome that always has
\ more to read. On Linux
\ OPEN-SANDBOXED's Chrome states on chrome://sandbox that it is adequately
\ sandboxed, and its one GPU process runs under a seccomp filter.
\ CHROME's WAITS table is spec/ChromeTable.tla whole.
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
require src/lib/fs-mutate.f
require src/lib/span.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-tree.f
require src/lib/process-env.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/arena.f
require src/lib/test/assert.f
require src/lib/test-fsm.f
require src/lib/test/stderr.f
require src/lib/test/fd-limit.f
require src/lib/browser/chrome.f
require test/browser/find-chrome.f
require src/lib/time.f
require src/lib/test/wait.f

package CHROME-TEST
private

100 constant QUIET-MS
300 constant HANG-MS                    \ the limit of a SEND that never answers
10000 constant DETACH-MS               \ the ceiling of a call on a GONE$ fake

300000 constant LONG-LEN                \ more than a pipe or several reads take
512 constant CG-CAP                     \ more than a /proc/<pid>/cgroup holds
CG-CAP BUFFER: CG-OWN
CG-CAP BUFFER: CG-BROWSER
8192 constant STATUS-CAP                \ more than a /proc/<pid>/status holds
STATUS-CAP BUFFER: STATUS
variable STATUS-U
65536 constant CMD-CAP                  \ more than Chrome's command lines hold
CMD-CAP BUFFER: CMD
variable GPU-N                          \ GPU processes found in Chrome's group
variable FILTERED-N                     \ those of them with Seccomp: 2
\ How long Chrome's GPU process may take to filter itself once chrome://sandbox
\ answers: it starts beside the page and filters itself only once it has
\ started, which took 1.6 s at a load of 155 on spark (2026-12-17).
30000 constant GPU-MS

PATH-CAP BUFFER: EXE
variable EXE-U
PATH-CAP BUFFER: FAKE                   \ a fake Chrome's program
variable FAKE-U
PATH-CAP BUFFER: WROTE                  \ what the fake Chrome wrote
variable WROTE-U
PATH-CAP BUFFER: DEAF                   \ a fake Chrome that reads no command
variable DEAF-U
PATH-CAP BUFFER: SHUN                   \ a Chrome given no debugging pipe
variable SHUN-U
PATH-CAP BUFFER: GONE                   \ a fake Chrome whose session detaches
variable GONE-U
PATH-CAP BUFFER: ERR                    \ where the clean launch's stderr goes
variable ERR-U
variable FOREIGN-N
variable BROWSER                        \ Chrome's pid, its group's id
variable DIR-N
TYPED-VARIABLE PARAMS ^VEC:vector<u8>
TYPED-VARIABLE SID ^VEC:vector<u8>
TYPED-VARIABLE GOT ^VEC:vector<u8>
TYPED-VARIABLE PREFIX ^VEC:vector<u8>
TYPED-VARIABLE CG-PATH ^VEC:vector<u8>
TYPED-VARIABLE PID-PATH ^VEC:vector<u8>
TYPED-VARIABLE ENTRY ^VEC:vector<u8>    \ a status line's first field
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

: LIVE? ( -- bool ) BROWSER @ PROC-TREE:GROUP-LIVE? ;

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

\ Linux: the browser process's cgroup is this engine's, so its caller's caps
\ hold it and it stops with its caller's scope.
: SAME-CGROUP ( -- )
   HB-TARGET-LINUX? 0= if exit then
   CG-PATH @ {: v:^ :}
   v 0 VEC:RESIZE
   s" /proc/" v VEC:APPEND  BROWSER @ FMT:INT$ v VEC:APPEND
   s" /cgroup" v VEC:APPEND
   v VEC:BYTES CG-BROWSER CG-CAP FS:READ-ALL {: n:n :}
   s" /proc/self/cgroup" CG-OWN CG-CAP FS:READ-ALL {: m:n :}
   s" the browser process stays in this engine's cgroup" T-LABEL
   CG-BROWSER n >str CG-OWN m >str T$= ;

\ A page target made with the params, attached in flat mode: its session id
\ in SID.
: ATTACH ( CHROME:chrome str -- )
   {: c:CHROME:chrome made:str :}
   c s" " s" Target.createTarget" made TIME:FOREVER CHROME:SEND
   s" targetId" CUR JSON:READ-MEMBER$ {: target:str :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"targetId\":" v VEC:APPEND  target v VEC:APPEND
   s\" ,\"flatten\":true}" v VEC:APPEND
   c s" " s" Target.attachToTarget" v VEC:BYTES
   TIME:FOREVER CHROME:SEND s" sessionId" SID @ TEXT-MEMBER drop ;

: TWO ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c SID @ VEC:BYTES s" Runtime.evaluate" s\" {\"expression\":\"1+1\"}"
   TIME:FOREVER CHROME:SEND s" result" CUR JSON:READ-MEMBER$
   s" value" CUR JSON:READ-MEMBER$ s" 2" T$= ;

: EVALUATE ( CHROME:chrome -- )
   s" Runtime.evaluate 1+1 in the page's session answers 2" T-LABEL
   TWO ;

: BIG ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" a 3 MB reply arrives whole" T-LABEL
   c SID @ VEC:BYTES s" Runtime.evaluate"
   s\" {\"expression\":\"'x'.repeat(3000000)\"}"
   TIME:FOREVER CHROME:SEND s" result" CUR JSON:READ-MEMBER$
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
   c TIME:FOREVER CHROME:EVENT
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
   [: c s" " s" Habu.unknown" s" {}" TIME:FOREVER CHROME:SEND drop ;]
   catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   s" an unknown method is E-COMMAND" T-LABEL
   code CHROME:E-COMMAND T=
   s" CHROME: Habu.unknown: " {: lead:str :}
   s" E-COMMAND's reason opens with CHROME and the method" T-LABEL
   why lead STR:STARTS-WITH? TTRUE
   s" E-COMMAND's reason holds Chrome's message after the method" T-LABEL
   why STR:LEN lead STR:LEN > TTRUE ;

\ The error reply to the written method comes before the SEND's own.
: WRITTEN ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" " s" Habu.unknown" s" {}" 5000 >MS CHROME:WRITE
   s" a SEND after a WRITE Chrome rejects answers its own reply" T-LABEL
   c s" " s" Browser.getVersion" s" {}" 5000 >MS CHROME:SEND
   s" product" STR:CONTAINS? TTRUE ;

: QUIET ( CHROME:chrome -- )
   QUIET-MS >MS CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   s" EVENT with nothing pending answers false" T-LABEL
   ok TFALSE
   method s" " T$= ;

: BODY ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" " s" SystemInfo.getProcessInfo" s" {}"
   TIME:FOREVER CHROME:SEND BROWSER!
   s" Chrome leads its own process group" T-LABEL
   LIVE? TTRUE
   SAME-CGROUP
   c s\" {\"url\":\"about:blank\"}" ATTACH
   c EVALUATE
   c BIG
   c LATE
   c ATTACHED
   c UNKNOWN
   c WRITTEN
   c QUIET ;

: VERSION ( CHROME:chrome -- )
   s" " s" Browser.getVersion" s" {}"
   TIME:FOREVER CHROME:SEND drop ;

\ Chrome's browser process, in BROWSER, and its whole group SIGKILLed.
: SHOOT ( CHROME:chrome -- )
   s" " s" SystemInfo.getProcessInfo" s" {}"
   TIME:FOREVER CHROME:SEND BROWSER!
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
   c CHROME:FD TIME:FOREVER MS>N FD:READABLE-WITHIN TTRUE ;

: EVENTLESS ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" EVENT on a killed Chrome is E-CLOSED" T-LABEL
   [: c TIME:FOREVER CHROME:EVENT drop drop drop drop ;]
   CHROME:E-CLOSED TTHROWSQ ;

\ A Chrome of its own: the case kills it, while CLEAN's checks the clean CLOSE.
: KILLED ( -- )
   DIRS {: before:n :}
   EXE EXE-U @ >str CHROME:OPEN {: c:CHROME:chrome :}
   [: c SHOOT c HUNG-UP c EVENTLESS c SHOT ;] catch {: code:n :}
   s" CLOSE of a killed Chrome throws nothing" T-LABEL
   [: c CHROME:CLOSE ;] catch 0 T=
   code 0<> if code throw then
   s" after CLOSE no live process of the killed Chrome's group is left" T-LABEL
   LIVE? TFALSE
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

: FAKE$ ( -- str ) FAKE FAKE-U @ >str ;
: WROTE$ ( -- str ) WROTE WROTE-U @ >str ;

\ It writes a line of its own, then an event, takes every command, answers
\ none and stays after Browser.close.
: FAKE! ( str -- )
   {: dir:str :}
   dir s" chrome" FAKE FS:JOIN-PATH FAKE-U !
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" #!/bin/sh\necho fake-line >&2\n" v VEC:APPEND
   s\" printf '{\"method\":\"Fake.up\"}\\0' >&4\n" v VEC:APPEND
   s\" exec cat <&3 >/dev/null\n" v VEC:APPEND
   FAKE$ v VEC:BYTES FS:WRITE-ALL
   FAKE$ FS:CHMOD-X ;

\ One long event, then the reply to the first command.
: WROTE! ( str -- )
   {: dir:str :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"method\":\"Fake.long\",\"params\":{\"text\":\"" v VEC:APPEND
   [char] x v LONG-LEN VEC:EXTEND SPAN:FILL
   s\" \"}}\z{\"id\":1,\"result\":{}}\z" v VEC:APPEND
   dir s" wrote" WROTE FS:JOIN-PATH WROTE-U !
   WROTE$ v VEC:BYTES FS:WRITE-ALL ;

\ Puts the file in the place of CHROME's end of the pipe: a writer can let a
\ pipe run dry between two reads, and a file is always ready.
: READS ( CHROME:chrome str -- )
   {: c:CHROME:chrome path:str :}
   c CHROME:FD FD>N {: own:n :}
   path FS:>PATHZ FS:O-RDONLY 0 open {: n:n :}
   n 0 < if E-FS-OPEN throw then
   n own dup2 n close
   own <> if E-FS-IO throw then ;

: LOOK ( CHROME:chrome -- str bool )
   0 >MS CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   method ok ;

: LIMITS ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c WROTE$ READS
   s" a SEND past its limit is E-FS-TIMEOUT with more to read" T-LABEL
   [: c s" " s" Fake.ask" s" {}" 0 >MS CHROME:SEND drop ;]
   E-FS-TIMEOUT TTHROWSQ
   s" an EVENT past its limit answers false with more to read" T-LABEL
   c LOOK dup TFALSE
   s" later EVENTs answer the event once it is whole" T-LABEL
   begin 0= while drop c LOOK repeat
   s" Fake.long" T$= ;

\ Its event comes after its line, so a SEND it then never answers times out
\ stating that line.
: MUTE ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c TIME:FOREVER CHROME:EVENT drop drop drop drop
   [: c s" " s" Fake.ask" s" {}" 0 >MS CHROME:SEND drop ;] catch
   {: code:n :}
   code REASON:TEXT$ {: why:str :}
   s" a Chrome that never answered times out stating its line" T-LABEL
   code E-FS-TIMEOUT T=
   why s" fake-line" STR:CONTAINS? TTRUE ;

\ DRAIN never meets an end of file in /dev/zero.
: BUSY ( -- )
   DIRS {: before:n :}
   FAKE$ CHROME:OPEN {: c:CHROME:chrome :}
   [: c MUTE  c LIMITS ;]
   [: c s" /dev/zero" READS  c CHROME:CLOSE ;] finally
   s" CLOSE ends with always more to read, and removes the directory" T-LABEL
   DIRS before T= ;

: FAKED ( -- )
   s" fake-chrome" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   [: dir FAKE!  dir WROTE!  BUSY ;] [: FS:CLEANUP-RUN ;] finally ;

\ A shell running Chrome with fds 3 and 4 closed, so it rejects its debugging
\ pipe at once. Its cat holds both until every writer of Chrome's output has
\ ended, Google's launcher relaying it through cats that outlive Chrome, so the
\ line is in Chrome's output file before the pipe closes.
: SHUN! ( str -- )
   {: dir:str :}
   dir s" shun" SHUN FS:JOIN-PATH SHUN-U !
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" #!/bin/sh\n'" v VEC:APPEND  EXE EXE-U @ >str v VEC:APPEND
   s\" ' \"$@\" 2>&1 3<&- 4>&- | cat\n" v VEC:APPEND
   SHUN SHUN-U @ >str v VEC:BYTES FS:WRITE-ALL
   SHUN SHUN-U @ >str FS:CHMOD-X ;

\ The failure's text in GOT, read before CLOSE can state another.
: REJECTED ( -- )
   SHUN SHUN-U @ >str CHROME:OPEN {: c:CHROME:chrome :}
   [: c VERSION ;] catch {: code:n :}
   GOT @ {: v:^ :}
   v 0 VEC:RESIZE  code REASON:TEXT$ v VEC:APPEND
   c CHROME:CLOSE
   s" a Chrome that rejects its switches at once fails SEND, E-CLOSED" T-LABEL
   code CHROME:E-CLOSED T=
   s" the failure states Chrome's own line" T-LABEL
   v VEC:BYTES s" Remote debugging pipe file descriptors are not open"
   STR:CONTAINS? TTRUE ;

: SHUNNED ( -- )
   s" shun-chrome" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   [: dir SHUN!  REJECTED ;] [: FS:CLEANUP-RUN ;] finally ;

: GONE$ ( -- str ) GONE GONE-U @ >str ;

\ The detach of session S1, which Chrome writes on the browser's session.
: DETACH$ ( -- str )
   s\" {\"method\":\"Target.detachedFromTarget\",\"params\":{\"sessionId\":\"S1\"}}" ;

\ The crash of session S1's target, which Chrome writes on S1 itself.
: CRASH$ ( -- str )
   s\" {\"method\":\"Inspector.targetCrashed\",\"sessionId\":\"S1\",\"params\":{}}" ;

\ The detach of S1, then the replies to the first and second commands.
: DETACH-REPLY$ ( -- str )
   s\" {\"method\":\"Target.detachedFromTarget\",\"params\":{\"sessionId\":\"S1\"}}\\0{\"id\":1,\"result\":{}}\\0{\"id\":2,\"result\":{}}" ;

\ The crash of S1, then the replies to the first and second commands.
: CRASH-REPLY$ ( -- str )
   s\" {\"method\":\"Inspector.targetCrashed\",\"sessionId\":\"S1\",\"params\":{}}\\0{\"id\":1,\"result\":{}}\\0{\"id\":2,\"result\":{}}" ;

\ The crash of S1, its reload, then the replies to the first and second
\ commands.
: REVIVE-REPLY$ ( -- str )
   s\" {\"method\":\"Inspector.targetCrashed\",\"sessionId\":\"S1\",\"params\":{}}\\0{\"method\":\"Inspector.targetReloadedAfterCrash\",\"sessionId\":\"S1\",\"params\":{}}\\0{\"id\":1,\"result\":{}}\\0{\"id\":2,\"result\":{}}" ;

\ An event, the reply to the first command, then another event.
: AFTER-REPLY$ ( -- str )
   s\" {\"method\":\"Fake.first\",\"params\":{}}\\0{\"id\":1,\"result\":{}}\\0{\"method\":\"Fake.second\",\"params\":{}}" ;

\ The fake at GONE$: on the first command's first byte it writes the messages,
\ NUL-ended, on fd 4 and ends; a reader without fd 4 takes Browser.close.
: GONE! ( str -- )
   {: messages:str :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" #!/bin/sh\ndd bs=1 count=1 <&3 >/dev/null 2>&1\n" v VEC:APPEND
   s" printf '" v VEC:APPEND  messages v VEC:APPEND
   s\" \\0' >&4\ncat <&3 >/dev/null 4>&- &\n" v VEC:APPEND
   GONE$ v VEC:BYTES FS:WRITE-ALL
   GONE$ FS:CHMOD-X ;

\ A SEND on S1 is E-COMMAND, its reason naming the method and the end, as
\ "detached" or "crashed".
: ENDED ( CHROME:chrome str -- )
   {: c:CHROME:chrome end:str :}
   [: c s" S1" s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop ;] catch
   {: code:n :}
   code REASON:TEXT$ {: why:str :}
   s" a SEND whose session ends is E-COMMAND" T-LABEL
   code CHROME:E-COMMAND T=
   s" its reason names the method and the end" T-LABEL
   why s" Fake.ask" STR:CONTAINS? TTRUE
   why end STR:CONTAINS? TTRUE ;

\ S1's detach ends a SEND on S1, and EVENT then answers the detach.
: DETACHED ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" detached" ENDED
   c 0 >MS CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   s" EVENT then answers the detach" T-LABEL
   ok TTRUE
   method s" Target.detachedFromTarget" T$= ;

\ S1's end, read while S2's command waits, ends the next SEND on S1 at
\ once: sent, it would take the fake's reply.
: EARLIER ( CHROME:chrome str -- )
   {: c:CHROME:chrome end:str :}
   c s" S2" s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop
   c end ENDED ;

\ S1's crash and then its reload, read while S2's command waits, end no
\ SEND on S1: it is answered.
: REVIVED ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" S2" s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop
   [: c s" S1" s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop ;] catch
   {: code:n :}
   s" a SEND on a session whose crash and reload are queued is answered"
   T-LABEL
   code 0 T= ;

\ Another session's detach, queued, ends no SEND: it reads on to the end the
\ fake's exit makes.
: KEPT ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   s" another session's detach ends no SEND" T-LABEL
   [: c s" S2" s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop ;]
   CHROME:E-CLOSED TTHROWSQ ;

\ The next EVENT within DETACH-MS answers an event with the method.
: ANSWERS ( CHROME:chrome str -- )
   {: c:CHROME:chrome want:str :}
   c DETACH-MS >MS CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   method want T$=
   ok TTRUE ;

\ The event read while a SEND waited is queued, and EVENT answers it before
\ the event read from the pipe after the SEND's reply.
: ORDERED ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s" " s" Fake.ask" s" {}" DETACH-MS >MS CHROME:SEND drop
   s" EVENT first answers the event queued while a SEND waited" T-LABEL
   c s" Fake.first" ANSWERS
   s" EVENT then answers the event read after the SEND's reply" T-LABEL
   c s" Fake.second" ANSWERS ;

: PARTING ( [ CHROME:chrome -- ] -- )
   {: case :}
   GONE$ CHROME:OPEN {: c:CHROME:chrome :}
   [: c case execute ;] [: c CHROME:CLOSE ;] finally ;

: PARTED ( -- )
   s" gone-chrome" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" gone" GONE FS:JOIN-PATH GONE-U !
   [: AFTER-REPLY$ GONE!  ['] ORDERED PARTING
      DETACH$ GONE!  ['] DETACHED PARTING  ['] KEPT PARTING
      CRASH$ GONE!  [: s" crashed" ENDED ;] PARTING
      DETACH-REPLY$ GONE!  [: s" detached" EARLIER ;] PARTING
      CRASH-REPLY$ GONE!  [: s" crashed" EARLIER ;] PARTING
      REVIVE-REPLY$ GONE!  ['] REVIVED PARTING ;]
   [: FS:CLEANUP-RUN ;] finally ;

\ A line LOG wrote starts with its stamp, `YYYY-MM-DDTHH:MM:SSZ `.
: LOGGED? ( str -- bool )
   {: t:str :}
   t STR:LEN 21 < if false exit then
   t STR:DATA 4 + c@ 45 =
   t STR:DATA 19 + c@ 90 = and
   t STR:DATA 20 + c@ STR:SPACE = and ;

: TALLY ( str -- )
   {: t:str :}
   t STR:LEN 0= if exit then
   t LOGGED? if exit then
   1 FOREIGN-N +! ;

\ The count of the text's lines LOG did not write.
: FOREIGN ( str -- n )
   0 FOREIGN-N !
   STR:LF [: TALLY ;] STR:EACH-SPLIT
   FOREIGN-N @ ;

: CLEAN ( -- )
   DIRS {: before:n :}
   EXE EXE-U @ >str CHROME:OPEN {: c:CHROME:chrome :}
   s" OPEN makes one directory under /tmp" T-LABEL
   DIRS before 1+ T=
   [: c BODY ;] [: c CHROME:CLOSE ;] finally
   s" after CLOSE no live process of Chrome's group is left" T-LABEL
   LIVE? TFALSE
   s" CLOSE removes the directory" T-LABEL
   DIRS before T= ;

\ The clean launch with this engine's stderr in the file ERR names.
: CAPTURED ( ^ARENA:arena -- )
   {: a:^ :}
   [: CLEAN ;] ERR ERR-U @ >str a STDERR:CAPTURING {: code:n err:str :}
   s" the clean launch writes no line of Chrome's on our stderr" T-LABEL
   err FOREIGN 0 T=
   s" no failure the clean launch meets states Chrome's output" T-LABEL
   err s" its last output" STR:CONTAINS? TFALSE
   s" a method Chrome rejects logs no line" T-LABEL
   err s" Habu.unknown" STR:CONTAINS? TFALSE
   s" a SEND past its limit logs no line" T-LABEL
   err s" no reply within the time limit" STR:CONTAINS? TFALSE
   code 0<> if code throw then ;

: DEAF$ ( -- str ) DEAF DEAF-U @ >str ;

\ It holds the debugging pipe and reads none of it.
: DEAF! ( str -- )
   {: dir:str :}
   dir s" deaf" DEAF FS:JOIN-PATH DEAF-U !
   DEAF$ s\" #!/bin/sh\nexec sleep 600\n" FS:WRITE-ALL
   DEAF$ FS:CHMOD-X ;

\ A SEND of more than the pipe holds; its failure's text in GOT, read before
\ CLOSE can state another, and its code thrown on.
: STUFFED ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"text\":\"" v VEC:APPEND
   [char] x v LONG-LEN VEC:EXTEND SPAN:FILL
   s\" \"}" v VEC:APPEND
   [: c s" " s" Fake.ask" v VEC:BYTES QUIET-MS >MS CHROME:SEND drop ;] catch
   {: code:n :}
   GOT @ {: g:^ :}
   g 0 VEC:RESIZE  code REASON:TEXT$ g VEC:APPEND
   code throw ;

: STUFF ( -- )
   DEAF$ CHROME:OPEN {: c:CHROME:chrome :}
   [: c STUFFED ;] [: c CHROME:CLOSE ;] finally ;

\ STUFF with this engine's stderr in the file ERR names.
: DEAFENED ( ^ARENA:arena -- )
   {: a:^ :}
   [: STUFF ;] ERR ERR-U @ >str a STDERR:CAPTURING {: code:n err:str :}
   s" a SEND Chrome takes no command of is E-CLOSED" T-LABEL
   code CHROME:E-CLOSED T=
   s" its reason says Chrome took no command" T-LABEL
   GOT @ VEC:BYTES s" took no command" STR:CONTAINS? TTRUE
   s" a command Chrome does not take logs a line saying so" T-LABEL
   err s" took no command" STR:CONTAINS? TTRUE ;

: QUIET-LAUNCH ( -- )
   s" chrome-stderr" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" err" ERR FS:JOIN-PATH ERR-U !
   dir DEAF!
   ARENA:NEW {: a:^ :}
   [: a CAPTURED  a DEAFENED ;] [: a ARENA:RELEASE  FS:CLEANUP-RUN ;] finally ;

\ The id of chrome://sandbox's context in the page's session, borrowed until
\ the next EVENT: the first such context Runtime.enable announces.
: CONTEXT ( CHROME:chrome -- str )
   {: c:CHROME:chrome :}
   c TIME:FOREVER CHROME:EVENT {: sid:str method:str params:str ok:bool :}
   method s" Runtime.executionContextCreated" STR:=
   sid SID @ VEC:BYTES STR:= and 0= if c RECURSE exit then
   params s" context" CUR JSON:READ-MEMBER$ {: ctx:str :}
   ctx s" origin" CUR JSON:READ-MEMBER$ s\" \"chrome://sandbox\"" STR:=
   0= if c RECURSE exit then
   ctx s" id" CUR JSON:READ-MEMBER$ ;

\ Runtime.evaluate's params in PARAMS, in the context with the id:
\ chrome://sandbox's text once its script has written a verdict, adequate or
\ not. Its body may not be parsed yet: the target answers before it commits.
: VERDICT ( str -- str )
   {: id:str :}
   PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"expression\":\"new Promise(r=>{const f=()=>{const t=document.body?document.body.innerText:'';/adequately/.test(t)?r(t):setTimeout(f,50)};f()})\"" v VEC:APPEND
   s\" ,\"awaitPromise\":true,\"contextId\":" v VEC:APPEND
   id v VEC:APPEND  s" }" v VEC:APPEND
   v VEC:BYTES ;

\ The verdict is read in chrome://sandbox's own context, since the target
\ answers before its document commits and the default context may be another.
: REPORT ( CHROME:chrome -- )
   {: c:CHROME:chrome :}
   c s\" {\"url\":\"chrome://sandbox\"}" ATTACH
   c SID @ VEC:BYTES s" Runtime.enable" s" {}" TIME:FOREVER CHROME:SEND drop
   c CONTEXT VERDICT {: params:str :}
   c SID @ VEC:BYTES s" Runtime.evaluate" params TIME:FOREVER CHROME:SEND
   s" result" CUR JSON:READ-MEMBER$ s" value" GOT @ TEXT-MEMBER
   s" OPEN-SANDBOXED's Chrome states it is adequately sandboxed" T-LABEL
   s" You are adequately sandboxed." STR:CONTAINS? TTRUE ;

\ /proc/<pid>/<file> in PID-PATH.
: PID-FILE ( str str -- str )
   {: pid:str file:str :}
   PID-PATH @ {: v:^ :}
   v 0 VEC:RESIZE
   s" /proc/" v VEC:APPEND  pid v VEC:APPEND
   s" /" v VEC:APPEND  file v VEC:APPEND
   v VEC:BYTES ;

\ The line's first field after the key, in ENTRY, when the line starts with it.
: ENTRY-LINE ( str str -- )
   {: line:str key:str :}
   line key STR:STARTS-WITH? 0= if exit then
   line key STR:LEN  line STR:LEN key STR:LEN - STR:SLICE
   STR:TRIM STR:TAB STR:CUT {: first:str rest:str tab:bool :}
   first ENTRY @ VEC:APPEND ;

\ The first field of the status line that starts with the key.
: ENTRY$ ( str str -- str )
   {: text:str key:str :}
   ENTRY @ 0 VEC:RESIZE
   text STR:LF [: key ENTRY-LINE ;] STR:EACH-SPLIT
   ENTRY @ VEC:BYTES ;

: STATUS$ ( -- str ) STATUS STATUS-U @ >str ;

: STATUS@ ( str -- )
   s" status" PID-FILE STATUS STATUS-CAP FS:READ-ALL STATUS-U ! ;

\ NSpgid's first field is the group in this /proc's pid namespace, whatever
\ namespace Chrome's sandbox gave the process.
: MEMBER? ( -- bool )
   STATUS$ s" NSpgid:" ENTRY$  BROWSER @ FMT:INT$ STR:= ;

: GPU-CMD? ( str -- bool )
   s" cmdline" PID-FILE CMD CMD-CAP FS:READ-ALL {: n:n :}
   CMD n >str s" --type=gpu-process" STR:CONTAINS? ;

\ Whether the process is Chrome's GPU process, its status in STATUS.
: GPU? ( str -- bool )
   {: pid:str :}
   pid STATUS@
   MEMBER? 0= if false exit then
   pid GPU-CMD? ;

\ Seccomp 2 is its filter mode, the sandbox's; 0 is no filter.
: FILTERED ( -- )
   1 GPU-N +!
   STATUS$ s" Seccomp:" ENTRY$ s" 2" STR:= if 1 FILTERED-N +! then ;

\ A process that ended since /proc was listed has no files left to read, and
\ is passed over.
: VISIT ( str -- )
   {: pid:str :}
   pid STR:DIGITS? 0= if exit then
   [: pid GPU? if FILTERED then ;] catch drop ;

\ GPU-N and FILTERED-N in one listing of /proc.
: GPU-READ ( -- )
   0 GPU-N !  0 FILTERED-N !
   s" /proc" [: VISIT ;] FS-LIST:EACH ;

\ Whether a reading finds one GPU process and it filtered, or the deadline
\ passed. Until the GPU process filters itself it shows Seccomp: 0, and the
\ broker it forks first still holds its command line.
: GPU-SETTLED? ( n -- n bool )
   {: deadline:n :}
   deadline
   GPU-READ
   GPU-N @ 1 =  FILTERED-N @ 1 = and if true exit then
   deadline TIME:LEFT MS>N 0= ;

\ The GPU process is the member of the group BROWSER leads whose command line
\ holds --type=gpu-process; the last reading is checked.
: GPU-SANDBOX ( CHROME:chrome -- )
   s" " s" SystemInfo.getProcessInfo" s" {}"
   TIME:FOREVER CHROME:SEND BROWSER!
   GPU-MS >MS TIME:DEADLINE ['] GPU-SETTLED? TEST-WAIT:POLL drop
   s" OPEN-SANDBOXED's Chrome runs one GPU process" T-LABEL
   GPU-N @ 1 T=
   s" OPEN-SANDBOXED's GPU process shows Seccomp: 2 in its status" T-LABEL
   FILTERED-N @ GPU-N @ T= ;

\ Linux only: chrome://sandbox is Linux Chrome's page.
: SANDBOXED ( -- )
   HB-TARGET-LINUX? 0= if exit then
   EXE EXE-U @ >str CHROME:OPEN-SANDBOXED {: c:CHROME:chrome :}
   [: c REPORT  c GPU-SANDBOX ;] [: c CHROME:CLOSE ;] finally ;

: CASES ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PARAMS !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SID !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW GOT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PREFIX !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW CG-PATH !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PID-PATH !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ENTRY !
   PREFIX!
   STARVED
   FAKED
   QUIET-LAUNCH
   KILLED
   SHUNNED
   PARTED
   SANDBOXED ;

\ A model that reads spec/ChromeTable.tla reads the code's machine; this case
\ needs no Chrome.
: TABLE ( -- )
   s" WAITS is the table spec/ChromeTable.tla holds" T-LABEL
   s" src/lib/browser/chrome.f" s" WAITS" s" Chrome"
   TEST-FSM:TABLE-IS-MODEL ;

: RUN ( -- )
   TABLE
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
