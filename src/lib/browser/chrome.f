\ chrome.f - a Chrome DevTools Protocol client of one headless Chrome over its
\ debugging pipe (--remote-debugging-pipe), which opens no port to other local
\ processes: Chrome reads commands on its fd 3 and writes replies and events
\ on its fd 4, each message one JSON object ended by a NUL byte.
\ https://chromedevtools.github.io/devtools-protocol/
\ STORAGE CLASS. CALLER-OWNED: each chrome's record, its vectors and its JSON
\ cursor, from OPEN until CLOSE, used by one task at a time; the module keeps
\ no state.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/fd-lock.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/spawn.f
require src/lib/process.f
require src/lib/process-tree.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/reason.f
require src/lib/log.f
require src/lib/time.f
require src/lib/fsm.f

package CHROME
public
-10120 constant E-FIRST
-10129 constant E-LAST
-10120 s" Chrome failed a command or its page: it answered a command with an error, the page crashed or its session detached, or it stated a document's answer without the headers it sent; the reason names which"
   ERROR:CODE E-COMMAND
-10121 s" Chrome's debugging pipe is closed or broken: Chrome exited or crashed, or a write or read on the pipe failed"
   ERROR:CODE E-CLOSED
-10122 s" Chrome sent a message that is no CDP message: no JSON object, an id that is no integer, a method or sessionId that is no string, or neither a reply nor an event"
   ERROR:CODE E-MESSAGE
-10123 s" Chrome could not load the address: Page.navigate stated an error, which the reason gives"
   ERROR:CODE E-NAVIGATE

\ One headless Chrome, from OPEN until CLOSE.
NEWTYPE chrome

private

\ How far the launch got: spawned until a SEND gets its reply, live after;
\ broken once a pipe write or read failed, which can leave part of a frame.
ENUM phase DERIVE eq fresh null dir spawned live broken ;ENUM

\ WAITS's states and the inputs its rows sense.
ENUM wait DERIVE eq first polled out ;ENUM
ENUM look ready quiet late ;ENUM
ENUM glance ready quiet ;ENUM

STRUCTURE state DERIVE addr
   FIELD phase phase
   FIELD pid n          \ Chrome's and its group's; 0 before the spawn
   FIELD to fd          \ our end of Chrome's fd 3
   FIELD from fd        \ our end of Chrome's fd 4
   FIELD child-in fd    \ Chrome's fd 3, open until the spawn
   FIELD child-out fd   \ Chrome's fd 4, open until the spawn
   FIELD null fd        \ Chrome's fd 0, open until the spawn
   FIELD log fd         \ Chrome's fd 1 and 2, open until the spawn
   FIELD id n
   FIELD spent n        \ inbox bytes the last answer borrows
   FIELD taken n        \ queue bytes the last answer borrows
   FIELD scanned n      \ inbox bytes known to hold no NUL
   FIELD wait wait      \ WAITS's state in the SEND or EVENT under way
   FIELD deadline n     \ that call's deadline, mono-ns
   FIELD dir ^VEC:vector<u8>
   FIELD inbox ^VEC:vector<u8>
   FIELD queue ^VEC:vector<u8>
   FIELD request ^VEC:vector<u8>
   FIELD method ^VEC:vector<u8>
   FIELD session ^VEC:vector<u8>
   FIELD awaited ^VEC:vector<u8>  \ the session of the command SEND awaits
   FIELD text ^VEC:vector<u8>
   FIELD tail ^VEC:vector<u8>
   FIELD reply-id n     \ the parsed message's id, -1 for none
   FIELD params str     \ params, result and error: as written
   FIELD result str
   FIELD error str
   FIELD cursor JSON:cursor
   FIELD writer JSON:writer
;STRUCTURE

HEAP STATES state

CAST: >CHROME ( ^state -- chrome )
CAST: CHROME> ( chrome -- ^state )

$10000 constant CHUNK                   \ the bytes one read asks for
1000 constant CLOSE-MS                  \ the Browser.close write's limit
5000 constant EXIT-MS                   \ Chrome's own exit after Browser.close
32 constant EPIPE
\ The most bytes of Chrome's output a failure states: 2 KiB holds Chrome's
\ last line, which says why it stopped, and lines before it in one log line.
2048 constant TAIL-MAX

: STATED ( str str n -- )
   {: what:str why:str code:n :}
   REASON:OPEN  s" CHROME: " REASON:APPEND  what REASON:APPEND
   s" : " REASON:APPEND  why REASON:VISIBLE
   code REASON:STOP ;

: FAULT ( str str n -- )
   {: what:str why:str code:n :}
   LOG:ERROR s" chrome" LOG:LINE
   what LOG:TEXT+  s" : " LOG:TEXT+  why LOG:TEXT+
   LOG:;LINE
   what why code STATED ;

: BAD ( str -- ) s" message" swap E-MESSAGE FAULT ;

: MARK-BROKEN ( ^state -- ) construct phase broken swap STATE-PHASE ! ;


: VEC-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ A fresh record holds no descriptor: its zero fds would name stdin.
: BLANK ( ^state -- )
   {: s:^ :}
   construct phase fresh s STATE-PHASE !
   PROCESS:NO-FD >FD {: none:fd :}
   none s STATE-TO !  none s STATE-FROM !
   none s STATE-CHILD-IN !  none s STATE-CHILD-OUT !
   none s STATE-NULL !  none s STATE-LOG ! ;

: VECTORS ( ^state -- )
   {: s:^ :}
   VEC-NEW s STATE-DIR !  VEC-NEW s STATE-INBOX !
   VEC-NEW s STATE-QUEUE !  VEC-NEW s STATE-REQUEST !
   VEC-NEW s STATE-METHOD !  VEC-NEW s STATE-SESSION !
   VEC-NEW s STATE-AWAITED !
   VEC-NEW s STATE-TEXT !  VEC-NEW s STATE-TAIL ! ;

\ In /tmp: Chrome's singleton socket is its TMPDIR plus 45 bytes
\ (/org.chromium.Chromium.XXXXXX/SingletonSocket), and sun_path holds 108
\ (104 on macOS). The room is reserved so nothing fails after mkdir.
: DIR-NEW ( ^state -- )
   {: s:^ :}
   s STATE-DIR @ PATH-CAP VEC:RESERVE
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s" chrome-" v VEC:APPEND  getpid FMT:INT$ v VEC:APPEND
   s" /tmp" v VEC:BYTES FS:MKTEMP-DIR-IN s STATE-DIR @ VEC:APPEND ;

\ An open for Chrome failed, its errno in FS:ERRNO; the text says which.
: OPEN-STOP ( str -- )
   {: what:str :}
   FS:ERRNO FS:ERRNO$ {: why:str :}
   REASON:OPEN  what REASON:APPEND  why REASON:APPEND
   E-PROC-SPAWN REASON:STOP ;

\ /dev/null for Chrome's fd 0, marked close-on-exec under FD-LOCK. The
\ phase is null from the open on, whichever step then throws.
: NULL-OPEN ( ^state -- ^state )
   {: s:^ :}
   s\" /dev/null\z" STR:DATA FS:O-RDWR 0 open {: n:n :}
   n 0 < if s" cannot open the null device for Chrome: " OPEN-STOP then
   construct phase null s STATE-PHASE !
   n >FD s STATE-NULL !
   n >FD FD:FD-CLOEXEC!
   s ;

\ The path of Chrome's output file, in its directory, in the text vector.
: LOG-PATH ( ^state -- str )
   {: s:^ :}
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s STATE-DIR @ VEC:BYTES v VEC:APPEND  s" /output.log" v VEC:APPEND
   v VEC:BYTES ;

\ Chrome's output file for its fd 1 and 2, close-on-exec under FD-LOCK.
: LOG-OPEN ( ^state -- ^state )
   {: s:^ :}
   s LOG-PATH FS:>PATHZ FS:O-WRONLY FS:O-CREAT or FS:MODE-0644 open
   {: n:n :}
   n 0 < if s" cannot open Chrome's output file: " OPEN-STOP then
   n >FD s STATE-LOG !
   n >FD FD:FD-CLOEXEC!
   s ;

\ The last TAIL-MAX bytes of Chrome's output file and the byte before them,
\ in the tail vector.
: TAIL-READ ( ^state -- )
   {: s:^ :}
   s LOG-PATH {: path:str :}
   path FS:FILE-SIZE {: size:n :}
   size TAIL-MAX 1+ min {: k:n :}
   s STATE-TAIL @ {: v:^ :}
   v 0 VEC:RESIZE  v k VEC:EXTEND-N SPAN:$ {: dst:str :}
   path size k - dst STR:DATA k FS:READ-AT ;

\ Chrome's last output, trailing blanks cut; past TAIL-MAX, from its first
\ whole line, else the last TAIL-MAX bytes of its one line.
: TAIL$ ( ^state -- str )
   {: s:^ :}
   s STATE-TAIL @ VEC:BYTES {: raw:str :}
   raw STR:RTRIM {: t:str :}
   raw STR:LEN TAIL-MAX <= if t exit then
   t STR:LF STR:CUT {: before:str after:str found:bool :}
   found if after exit then
   t STR:LEN TAIL-MAX > if t 1 TAIL-MAX STR:SLICE exit then
   t ;

\ The byte, an LF written ` | ` so the lines read as one.
: BYTE+ ( u8 ^VEC:vector<u8> -- )
   {: b:u8 v:^ :}
   b STR:LF = if s"  | " v VEC:APPEND exit then
   b v VEC:PUSH c! ;

: LINES+ ( str ^VEC:vector<u8> -- )
   {: t:str v:^ :}
   t STR:LEN 0 ?do t STR:DATA i + c@ v BYTE+ loop ;

\ A failure's why, in the text vector, with Chrome's last output after it,
\ else why that could not be read; why lies outside the text vector.
: TOLD ( ^state str -- str )
   {: s:^ why:str :}
   [: s TAIL-READ ;] catch {: code:n :}
   code REASON:CAUGHT$ {: lost:str :}
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE  why v VEC:APPEND
   code 0<> if
      s" ; its output could not be read: " v VEC:APPEND
      lost v VEC:APPEND  v VEC:BYTES exit
   then
   s TAIL$ {: t:str :}
   t STR:LEN 0<> if s" ; its last output: " v VEC:APPEND  t v LINES+ then
   v VEC:BYTES ;

: CLOSED ( ^state -- )
   {: s:^ :}
   s" pipe"  s s" Chrome closed its debugging pipe" TOLD  E-CLOSED FAULT ;

: PIPES ( ^state -- )
   {: s:^ :}
   FD:PIPE s STATE-TO !  s STATE-CHILD-IN !
   FD:PIPE s STATE-CHILD-OUT !  s STATE-FROM ! ;


\ The two switches that name the profile, built in the text vector.
: DIR-ARGS ( ^state -- str str )
   {: s:^ :}
   s STATE-DIR @ VEC:BYTES {: dir:str :}
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s" --user-data-dir=" v VEC:APPEND  dir v VEC:APPEND
   v VEC:COUNT {: cut:n :}
   s" --breakpad-dump-location=" v VEC:APPEND  dir v VEC:APPEND
   v VEC:BYTES {: all:str :}
   all STR:DATA cut >str
   all STR:DATA cut + all STR:LEN cut - >str ;

\ --password-store=basic keeps the profile's cookie key out of the desktop
\ keyring, whose locked prompt would hold every page load. --disable-extensions
\ keeps out the extensions a machine installs in every new profile, whose tabs
\ take the foreground and leave the page hidden, where it draws no frames;
\ --disable-background-networking keeps Chrome's own requests off the network.
\ --no-sandbox, unless sandboxed, lets Chrome start on a host that forbids the
\ user namespace its sandbox needs, as Ubuntu does, which otherwise stops it.
\ --disable-blink-features=AutomationControlled keeps navigator.webdriver
\ false: a page reads it, and a challenge page holds a browser that sets it.
\ Sandboxed, --use-gl=disabled keeps graphics threads out of the GPU process,
\ whose seccomp filter Chrome skips with only a warning when the process holds
\ more than one thread as its sandbox starts; --gpu-sandbox-failures-fatal=yes
\ ends a GPU process whose filter still fails rather than run it unfiltered.
: SWITCHES ( PROCESS:request bool -- PROCESS:request )
   {: sandboxed:bool :}
   s" --headless=new" PROCESS:ARG
   sandboxed 0= if s" --no-sandbox" PROCESS:ARG then
   s" --disable-blink-features=AutomationControlled" PROCESS:ARG
   s" --no-first-run" PROCESS:ARG
   s" --no-default-browser-check" PROCESS:ARG
   s" --password-store=basic" PROCESS:ARG
   s" --disable-extensions" PROCESS:ARG
   s" --disable-background-networking" PROCESS:ARG
   sandboxed if
      s" --use-gl=disabled" PROCESS:ARG
      s" --gpu-sandbox-failures-fatal=yes" PROCESS:ARG
      exit
   then
   \ WebGPU on SwiftShader, for OPEN only: with these switches Chrome's GPU
   \ process runs with no seccomp filter.
   s" --enable-unsafe-webgpu" PROCESS:ARG
   s" --use-angle=swiftshader" PROCESS:ARG
   s" --disable-gpu-sandbox" PROCESS:ARG ;

\ On Linux Chrome's WebGPU runs on Vulkan, and without SwiftShader's Vulkan a
\ WebGPU canvas finds no shared image backing and stays black.
: LINUX-GPU ( PROCESS:request -- PROCESS:request )
   s" --enable-features=Vulkan,WebGPU" PROCESS:ARG
   s" --use-vulkan=swiftshader" PROCESS:ARG
   s" --use-webgpu-adapter=swiftshader" PROCESS:ARG ;

: SHUT ( ^fd -- )
   {: cell:^ :}
   cell @ FD>N {: n:n :}
   n 0 < if exit then
   n close
   PROCESS:NO-FD >FD cell ! ;

\ Chrome gets no session bus: on one, its browser moves into a systemd scope of
\ its own, leaving its caller's cgroup: the caller's caps and stop miss it.
: SPAWN ( ^state str bool -- )
   {: s:^ path:str sandboxed:bool :}
   s DIR-ARGS {: data:str dump:str :}
   path PROCESS:NEW
   \ The directory is Chrome's TMPDIR too, so its temp entries go with it.
   s" TMPDIR" s STATE-DIR @ VEC:BYTES PROCESS:ENV
   s" DBUS_SESSION_BUS_ADDRESS" s" disabled:" PROCESS:ENV
   sandboxed SWITCHES
   HB-TARGET-LINUX? sandboxed 0= and if LINUX-GPU then
   s" --disable-updater-scheduler" PROCESS:ARG
   dump PROCESS:ARG
   s" --remote-debugging-pipe" PROCESS:ARG
   data PROCESS:ARG
   s" about:blank" PROCESS:ARG
   0 >FD s STATE-NULL @ PROCESS:FD
   \ Chrome writes errors on every launch, the bus's among them; the caller sees
   \ them only when Chrome dies, never answers or takes no Browser.close (TOLD).
   1 >FD s STATE-LOG @ PROCESS:FD
   2 >FD s STATE-LOG @ PROCESS:FD
   3 >FD s STATE-CHILD-IN @ PROCESS:FD
   4 >FD s STATE-CHILD-OUT @ PROCESS:FD
   PROCESS:SPAWN PID>N s STATE-PID !
   construct phase spawned s STATE-PHASE !
   s STATE-CHILD-IN SHUT
   s STATE-CHILD-OUT SHUT
   s STATE-NULL SHUT
   s STATE-LOG SHUT ;

\ /dev/null opens before the directory is made: removing the directory takes a
\ descriptor, which SHUT-ALL's close of /dev/null then frees.
: LAUNCH ( ^state str bool -- ^state str bool )
   {: s:^ path:str sandboxed:bool :}
   s VECTORS
   s [: NULL-OPEN ;] FD-LOCK:WITH drop
   s DIR-NEW
   construct phase dir s STATE-PHASE !
   s [: LOG-OPEN ;] FD-LOCK:WITH drop
   s PIPES
   s path sandboxed SPAWN
   s path sandboxed ;


\ The command, its id the next, then its NUL, in the request vector.
: REQUEST ( ^state str str str -- )
   {: s:^ sid:str method:str params:str :}
   s STATE-ID @ 1+ s STATE-ID !
   s STATE-WRITER s STATE-REQUEST @ JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" id" s STATE-ID @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" method" method JSON:WRITE-FIELD-S
   sid STR:LEN 0<> if JSON:WRITE-COMMA s" sessionId" sid JSON:WRITE-FIELD-S then
   JSON:WRITE-COMMA s" params" params JSON:WRITE-FIELD-RAW
   JSON:WRITE-OBJECT-END
   JSON:CLOSE
   0 s STATE-REQUEST @ VEC:PUSH c! ;

: PUT ( ^state n -- ^state n )
   {: s:^ deadline:n :}
   s STATE-TO @ {: f:fd :}
   s STATE-REQUEST @ VEC:BYTES {: req:str :}
   f [: f req deadline FD:WRITE-FULL-UNTIL ;] FD:WITH-NOSIGPIPE
   s deadline ;

\ A write Chrome's closed fd 3 rejects, or one Chrome has not taken whole by
\ the deadline, breaks the pipe, which may then hold part of a command: both
\ are E-CLOSED and logged, and every later SEND, WRITE and EVENT is E-CLOSED
\ through INTACT.
: POST ( ^state n -- )
   {: s:^ deadline:n :}
   s deadline [: PUT ;] catch {: code:n :} drop drop
   code 0= if exit then
   s MARK-BROKEN
   code E-FS-IO = FS:ERRNO EPIPE = and if s CLOSED then
   code E-FS-TIMEOUT = if
      s" pipe" s" Chrome took no command within the time limit" E-CLOSED FAULT
   then
   s" pipe" s" the write failed" code FAULT ;

\ params must be one JSON object: any other text could hold the NUL that
\ ends a message.
: CHECK-PARAMS ( ^state str -- )
   {: s:^ params:str :}
   s STATE-CURSOR params JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE
      REASON:OPEN s" CHROME: params is no JSON object" REASON:APPEND
      JSON:E-MEMBER REASON:STOP
   then
   JSON:READ-FINISH ;


\ The offset of the first NUL in the inbox, else -1.
: NUL-AT ( ^state -- n )
   {: s:^ :}
   s STATE-INBOX @ VEC:BYTES {: b:str :}
   s STATE-SCANNED @ begin dup b STR:LEN < while
      dup b STR:DATA + c@ 0= if exit then
      1+
   repeat
   s STATE-SCANNED !  -1 ;

\ One read of what Chrome wrote onto the inbox's end.
: FILL ( ^state -- )
   {: s:^ :}
   s STATE-INBOX @ {: v:^ :}
   v VEC:COUNT {: old:n :}
   v CHUNK VEC:EXTEND {: room :}
   s STATE-FROM @ FD>N room read {: k:n :}
   v old k 0 max + VEC:RESIZE-N
   k 0= if s MARK-BROKEN s CLOSED then
   k 0 < if s MARK-BROKEN s" pipe" s" the read failed" E-FS-IO FAULT then ;

\ Whether Chrome's fd 4 turns readable before the call's deadline. A failed
\ poll moved no bytes: no MARK-BROKEN.
: READY? ( ^state -- bool )
   {: s:^ :}
   [: s STATE-FROM @  s STATE-DEADLINE @ TIME:LEFT MS>N
      FD:READABLE-WITHIN ;] catch
   {: code:n :}
   code 0<> if s" pipe" s" the wait failed" E-FS-IO FAULT then ;

: GLANCE ( ^state -- glance )
   READY? if construct glance ready exit then  construct glance quiet ;

: LOOK ( ^state -- look )
   {: s:^ :}
   s STATE-DEADLINE @ mono-ns <= if construct look late exit then
   s READY? if construct look ready exit then  construct look quiet ;

\ One SEND's or EVENT's wait for Chrome's next whole message. Its first poll
\ looks even at a passed deadline, so EVENT 0 ms reads what Chrome wrote; a
\ later one stops at the deadline, so a Chrome that keeps writing cannot hold
\ the wait past it.
FSM:DEFINE WAITS ( ^state ) wait look
   IN first  GLANCE ( glance )
      ready  FILL  >polled
      quiet  -     >out
   IN polled  LOOK
      ready  FILL  >polled
      quiet  -     >out
      late   -     >out
   FINAL out  -
;DEFINE

\ The length of the next message at the inbox's front, -1 once the wait is
\ out with none whole.
: NEXT ( ^state -- n )
   {: s:^ :}
   begin s NUL-AT dup 0< while
      drop
      s s STATE-WAIT @ WAITS-STEP drop  dup s STATE-WAIT !
      construct wait out WAIT-EQ if -1 exit then
   repeat ;

: DROP-FRONT ( ^VEC:vector<u8> n -- )
   {: v:^ k:n :}
   k 0= if exit then
   v VEC:BYTES {: b:str :}
   b STR:DATA k + b STR:DATA b STR:LEN k - BYTE-COPY
   v b STR:LEN k - VEC:RESIZE-N ;

: DROP-SPENT ( ^state -- )
   {: s:^ :}
   s STATE-INBOX @ s STATE-SPENT @ DROP-FRONT
   0 s STATE-SPENT !  0 s STATE-SCANNED ! ;

\ Ends the borrow of the last answer.
: SETTLE ( ^state -- )
   {: s:^ :}
   s DROP-SPENT
   s STATE-QUEUE @ s STATE-TAKEN @ DROP-FRONT
   0 s STATE-TAKEN ! ;


: CLEAR-MESSAGE ( ^state -- )
   {: s:^ :}
   -1 s STATE-REPLY-ID !
   s" " s STATE-PARAMS !  s" " s STATE-RESULT !  s" " s STATE-ERROR !
   s STATE-METHOD @ 0 VEC:RESIZE
   s STATE-SESSION @ 0 VEC:RESIZE ;

: ID! ( JSON:reader ^state -- JSON:reader )
   {: s:^ :}
   JSON:READ-NEXT JSON:T-INT <> if s" an id that is no integer" BAD then
   JSON:READ-INT s STATE-REPLY-ID ! ;

: TEXT! ( JSON:reader ^VEC:vector<u8> -- JSON:reader )
   {: v:^ :}
   JSON:READ-NEXT JSON:T-STR <> if s" a method or sessionId that is no string" BAD then
   v JSON:READ-STR drop ;

: VALUE$ ( JSON:reader -- JSON:reader str )
   JSON:READ-NEXT drop JSON:READ-ANY-SPAN$ ;

: MEMBER ( JSON:reader ^state -- JSON:reader )
   {: s:^ :}
   s" id" JSON:READ-STR-EQ? if s ID! exit then
   s" method" JSON:READ-STR-EQ? if s STATE-METHOD @ TEXT! exit then
   s" sessionId" JSON:READ-STR-EQ? if s STATE-SESSION @ TEXT! exit then
   s" params" JSON:READ-STR-EQ? if VALUE$ s STATE-PARAMS ! exit then
   s" result" JSON:READ-STR-EQ? if VALUE$ s STATE-RESULT ! exit then
   s" error" JSON:READ-STR-EQ? if VALUE$ s STATE-ERROR ! exit then
   JSON:READ-NEXT drop JSON:READ-SKIP-VALUE ;

\ A reply holds an id and a result or an error; an event a method and no id.
: KIND-CHECK ( ^state -- )
   {: s:^ :}
   s STATE-REPLY-ID @ 0< if
      s STATE-METHOD @ VEC:COUNT 0= if s" neither an id nor a method" BAD then
      exit
   then
   s STATE-RESULT @ STR:LEN s STATE-ERROR @ STR:LEN or 0= if
      s" a reply with neither result nor error" BAD
   then ;

: MEMBERS ( ^state str -- )
   {: s:^ text:str :}
   s STATE-CURSOR text JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if JSON:READ-CLOSE s" no JSON object" BAD then
   begin JSON:READ-NEXT JSON:T-KEY = while s MEMBER repeat
   JSON:READ-FINISH ;

: PARSE ( ^state str -- )
   {: s:^ text:str :}
   s CLEAR-MESSAGE
   [: s text MEMBERS ;] catch {: code:n :}
   code E-JSON-READ-LAST >= code E-JSON-READ-FIRST <= and if
      s" text that is no JSON" BAD
   then
   code 0<> if code throw then
   s KIND-CHECK ;

\ The next message from the pipe, parsed and spent; false once the deadline
\ passes with none whole. A message that fails to parse stays spent.
: RECEIVE ( ^state -- bool )
   {: s:^ :}
   s NEXT {: k:n :}
   k 0< if false exit then
   k 1+ s STATE-SPENT !
   s  s STATE-INBOX @ VEC:BYTES STR:DATA k >str  PARSE
   true ;

: QUEUE ( ^state -- )
   {: s:^ :}
   s STATE-INBOX @ VEC:BYTES STR:DATA s STATE-SPENT @ >str
   s STATE-QUEUE @ VEC:APPEND
   s DROP-SPENT ;

\ Parses the queued event at the offset; the offset past it.
: PEEK ( ^state n -- n )
   {: s:^ at:n :}
   s STATE-QUEUE @ VEC:BYTES STR:DATA at + {: q:^ :}
   0 begin dup q + c@ 0<> while 1+ repeat {: k:n :}
   s q k >str PARSE
   at k + 1+ ;

\ The queue's first event, parsed and taken.
: DEQUEUE ( ^state -- )
   {: s:^ :}
   s 0 PEEK s STATE-TAKEN ! ;

\ Chrome's error.message, decoded into the text vector, else error as written.
: MESSAGE$ ( ^state -- str )
   {: s:^ :}
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s STATE-CURSOR s STATE-ERROR @ JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ = if
      s" message" JSON:READ-FIND-KEY if
         JSON:READ-TOKEN JSON:T-STR = if v JSON:READ-STR drop then
      then
   then
   JSON:READ-CLOSE
   v VEC:COUNT 0= if s STATE-ERROR @ exit then
   v VEC:BYTES ;

: SPAWNED? ( ^state -- bool )
   STATE-PHASE @ construct phase spawned PHASE-EQ ;

\ No reply within the limit, its milliseconds stated on the throw and not
\ logged: callers go on from it. Before any SEND got its reply, the launch
\ failed and the text holds Chrome's last output.
: SILENT ( ^state str ms -- )
   {: s:^ method:str limit:ms :}
   s SPAWNED? if s s" " TOLD else s" " then {: told:str :}
   REASON:OPEN  s" CHROME: " REASON:APPEND  method REASON:APPEND
   s" : no reply within " REASON:APPEND  limit MS>N FMT:INT$ REASON:APPEND
   s"  ms" REASON:APPEND  told REASON:VISIBLE
   E-FS-TIMEOUT REASON:STOP ;

\ Whether the params object's sessionId is the string.
: NAMES? ( JSON:reader str -- JSON:reader bool )
   {: sid:str :}
   JSON:READ-NEXT JSON:T-OBJ <> if false exit then
   s" sessionId" JSON:READ-FIND-KEY 0= if false exit then
   JSON:READ-TOKEN JSON:T-STR <> if false exit then
   sid JSON:READ-STR-EQ? ;

\ Whether the event read is the method on the session, false on the browser's.
: ON? ( ^state str str -- bool )
   {: s:^ sid:str method:str :}
   sid STR:LEN 0= if false exit then
   s STATE-METHOD @ VEC:BYTES method STR:= 0= if false exit then
   s STATE-SESSION @ VEC:BYTES sid STR:= ;

\ Whether the event read is the crash of the session's target.
: CRASH? ( ^state str -- bool ) s" Inspector.targetCrashed" ON? ;

\ Whether the event read ends the session's command, which then gets no
\ reply: its detach or its target's crash, never on the browser's own session.
: ENDED? ( ^state str -- bool )
   {: s:^ sid:str :}
   sid STR:LEN 0= if false exit then
   s sid CRASH? if true exit then
   s STATE-METHOD @ VEC:BYTES
   s" Target.detachedFromTarget" STR:= 0= if false exit then
   s STATE-CURSOR s STATE-PARAMS @ JSON:READ-INIT
   sid NAMES? {: hit:bool :}
   JSON:READ-CLOSE hit ;

\ E-COMMAND for the method, stated and not logged, naming its end: the
\ target's crash when the bool is true, else the session's detach.
: ENDS ( str bool -- )
   {: method:str crashed:bool :}
   crashed if s" its target crashed before the reply"
   else s" its session detached before the reply" then {: why:str :}
   method why E-COMMAND STATED ;

\ Queues the event read; throws through ENDS when it ends the session's
\ command.
: QUEUED ( ^state str str -- )
   {: s:^ sid:str method:str :}
   s sid ENDED? {: ended:bool :}
   s QUEUE
   ended 0= if exit then
   method s sid CRASH? ENDS ;

\ Whether the session's target stands crashed after the queued event read,
\ given whether it did before: its crash crashes it and its reload revives
\ it; its detach throws through ENDS.
: CRASHED? ( ^state str str bool -- bool )
   {: s:^ sid:str method:str before:bool :}
   s sid ENDED? if
      s sid CRASH? 0= if method false ENDS then
      true exit
   then
   s sid s" Inspector.targetReloadedAfterCrash" ON? if false exit then
   before ;

\ Throws through ENDS when the queue holds the session's detach, or its
\ crash with no reload after it: no command there would run.
: UNENDED ( ^state str str -- )
   {: s:^ sid:str method:str :}
   s STATE-QUEUE @ VEC:COUNT {: len:n :}
   false 0 begin dup len < while
      s swap PEEK swap
      >r s sid method r> CRASHED? swap
   repeat
   drop
   if method true ENDS then ;

\ Reads until the reply to the last command, queueing events; any other
\ reply, as the late one to a SEND that ran out of time, is dropped.
: AWAIT ( ^state str str ms -- str )
   {: s:^ sid:str method:str limit:ms :}
   begin
      s RECEIVE 0= if s method limit SILENT then
      s STATE-REPLY-ID @ s STATE-ID @ <>
   while
      s STATE-REPLY-ID @ 0< if s sid method QUEUED else s DROP-SPENT then
   repeat
   construct phase live s STATE-PHASE !
   s STATE-ERROR @ STR:LEN 0<> if method s MESSAGE$ E-COMMAND STATED then
   s STATE-RESULT @ ;


: KILL-GROUP ( n -- )
   negate >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop ;

\ PUT, not POST: a Chrome that is gone is no failure here.
: ASK-CLOSE ( ^state -- ^state )
   {: s:^ :}
   s s" " s" Browser.close" s" {}" REQUEST
   s CLOSE-MS >MS TIME:DEADLINE PUT drop ;

\ Browser.close written, else false: Chrome is gone or does not read.
: SENT? ( ^state -- bool )
   {: s:^ :}
   s [: ASK-CLOSE ;] catch {: code:n :} drop
   code 0= ;

\ Logs Chrome's last output: Browser.close found no Chrome to take it.
: GONE ( ^state -- ^state )
   {: s:^ :}
   s s" Chrome took no Browser.close: it was gone or did not read" TOLD
   {: why:str :}
   LOG:ERROR s" chrome" LOG:LINE  s" close: " LOG:TEXT+  why LOG:TEXT+
   LOG:;LINE
   s ;

\ SENT?, logging Chrome's last output when Browser.close found no Chrome to
\ take it; a rejected allocation loses that line, as LOG loses its own.
: CLOSING ( ^state -- bool )
   {: s:^ :}
   s SENT? if true exit then
   s [: GONE ;] catch drop drop
   false ;

: SHUT-ALL ( ^state -- )
   {: s:^ :}
   s STATE-TO SHUT  s STATE-FROM SHUT
   s STATE-CHILD-IN SHUT  s STATE-CHILD-OUT SHUT
   s STATE-NULL SHUT  s STATE-LOG SHUT ;

\ Reads and drops what Chrome writes until EOF or the deadline, so a Chrome
\ writing events nobody reads cannot block its own exit.
: DRAIN ( ^state n -- ^state )
   {: s:^ deadline:n :}
   s STATE-INBOX @ {: v:^ :}
   v 0 VEC:RESIZE
   v CHUNK VEC:EXTEND {: room :}
   begin
      s STATE-FROM @ deadline TIME:LEFT MS>N FD:READABLE-WITHIN
   while
      s STATE-FROM @ FD>N room read
      dup 0 < if drop E-FS-IO throw then
      0= deadline mono-ns <= or if s exit then
   repeat
   s ;

\ Reaps Chrome, after EXIT-MS for one that took Browser.close and at once for
\ one that did not; one still running then is killed with its group.
: REAP ( ^state n bool -- ^state )
   {: s:^ deadline:n sent:bool :}
   s STATE-PID @ >PID {: p:pid :}
   p sent if deadline TIME:LEFT else 0 >MS then PROCESS:WAIT-BOUNDED
   MATCH PROCESS:ending
      exited OF drop ENDOF
      signaled OF drop ENDOF
      timeout OF
         s STATE-PID @ KILL-GROUP  p TIME:FOREVER PROCESS:WAIT-BOUNDED drop
      ENDOF
   ;MATCH
   s ;

\ SIGKILLs the group's helpers until none is live, however late the host gives
\ each a CPU to end on. Their new parent may take seconds more to reap them.
: EMPTY-GROUP ( ^state -- ^state )
   {: s:^ :}
   s STATE-PID @ {: g:n :}
   begin g PROC-TREE:GROUP-LIVE? while
      g KILL-GROUP
      1 >MS TASK:SLEEP
   repeat
   0 s STATE-PID !
   s ;

: DIR-REMOVE ( ^state -- ^state )
   {: s:^ :}
   s STATE-DIR @ VEC:BYTES FS:REMOVE-TREE
   s STATE-DIR @ 0 VEC:RESIZE
   s ;

\ Runs one step of END, logging its failure, which it throws on.
: STEP ( ^state [ ^state -- ^state ] -- )
   {: s:^ body :}
   s body catch {: code:n :} drop
   code 0= if exit then
   LOG:ERROR s" chrome" LOG:LINE  s" close: " LOG:TEXT+  code LOG:CODE+
   LOG:;LINE
   code throw ;

\ END's steps run one after another, each whatever the ones before threw, and
\ the first failure is thrown.
: GROUP-STEPS ( ^state -- )
   {: s:^ :}
   s SHUT-ALL
   [: s [: EMPTY-GROUP ;] STEP ;] [: s [: DIR-REMOVE ;] STEP ;] finally ;

\ The pipes stay open until Chrome is reaped: Chrome logs errors when they
\ close first.
: REAP-STEPS ( ^state n bool -- )
   {: s:^ deadline:n sent:bool :}
   [: s [: deadline sent REAP ;] STEP ;] [: s GROUP-STEPS ;] finally ;

\ The steps after the spawn; sent says Browser.close was written.
: END-SPAWNED ( ^state bool -- )
   {: s:^ sent:bool :}
   EXIT-MS >MS TIME:DEADLINE {: deadline:n :}
   [: sent if s [: deadline DRAIN ;] STEP then ;]
   [: s deadline sent REAP-STEPS ;] finally ;

: FREE ( ^state -- )
   {: s:^ :}
   s STATE-CURSOR JSON:READ-DISPOSE
   s STATE-DIR @ VEC:DELETE  s STATE-INBOX @ VEC:DELETE
   s STATE-QUEUE @ VEC:DELETE  s STATE-REQUEST @ VEC:DELETE
   s STATE-METHOD @ VEC:DELETE  s STATE-SESSION @ VEC:DELETE
   s STATE-AWAITED @ VEC:DELETE
   s STATE-TEXT @ VEC:DELETE  s STATE-TAIL @ VEC:DELETE
   s STATES-RELEASE ;

: END-PHASE ( ^state -- )
   {: s:^ :}
   s STATE-PHASE @ MATCH phase
      fresh OF ENDOF
      null OF s SHUT-ALL ENDOF
      dir OF s SHUT-ALL  s [: DIR-REMOVE ;] STEP ENDOF
      spawned OF s s CLOSING END-SPAWNED ENDOF
      live OF s s CLOSING END-SPAWNED ENDOF
      broken OF s false END-SPAWNED ENDOF
   ;MATCH ;

\ Ends a record in any state OPEN or a throw left it in.
: END ( ^state -- )
   {: s:^ :}
   [: s END-PHASE ;] [: s FREE ;] finally ;

\ Ends a record whose launch threw code n, and throws n on; END logs what it
\ meets.
: END-FAILED ( ^state n -- )
   {: s:^ code:n :}
   [: code throw ;] [: s END ;] finally ;

\ E-CLOSED in broken, unlogged: the break was logged when it happened.
: INTACT ( ^state -- )
   STATE-PHASE @ construct phase broken PHASE-EQ 0= if exit then
   REASON:OPEN  s" CHROME: pipe: the pipe broke earlier" REASON:APPEND
   E-CLOSED REASON:STOP ;

\ OPEN, sandboxed or not.
: OPENING ( str bool -- chrome )
   {: path:str sandboxed:bool :}
   STATES-NEW {: s:^ :}
   s BLANK
   s path sandboxed [: LAUNCH ;] catch {: code:n :} drop drop drop
   code 0<> if s code END-FAILED then
   s >CHROME ;

public

\ Launches headless Chrome at the path, its profile, TMPDIR and fd 1 and 2's
\ file in a new /tmp directory, fd 0 on /dev/null; a throw leaves nothing.
: OPEN ( str -- chrome ) false OPENING ;

\ OPEN with Chrome's sandbox, for pages from the internet. The host must let
\ that Chrome make user namespaces: on Ubuntu an AppArmor profile with `userns`
\ for its path, else Chrome stops at launch.
: OPEN-SANDBOXED ( str -- chrome ) true OPENING ;


\ Sends method and params object to the session, the browser's when empty;
\ the result within ms, borrowed until the next call. No reply within ms
\ throws E-FS-TIMEOUT, its reason naming the method and ms, and leaves the
\ Chrome usable; a command Chrome answers with an error throws E-COMMAND, its
\ reason naming the method and Chrome's message, and so does one whose
\ session detaches, or whose target crashes, before its reply, its reason
\ naming the method and the detach or the crash; one whose session's detach,
\ or its target's crash with no reload after it, was read but not yet
\ answered by EVENT is not written.
\ Neither logs a line: the caller that ends on it logs. A command Chrome does
\ not take within ms breaks the pipe: E-CLOSED, logged, its reason naming the
\ pipe.
: SEND ( chrome str str str ms -- str )
   {: c:chrome sid:str method:str params:str limit:ms :}
   c CHROME> {: s:^ :}
   s INTACT
   limit TIME:DEADLINE {: deadline:n :}
   deadline s STATE-DEADLINE !  construct wait first s STATE-WAIT !
   s params CHECK-PARAMS
   \ The session and params, which may be an earlier answer's, are copied
   \ before SETTLE.
   s sid method params REQUEST
   s STATE-AWAITED @ {: v:^ :}
   v 0 VEC:RESIZE  sid v VEC:APPEND
   s SETTLE
   s v VEC:BYTES method UNENDED
   s deadline POST
   s v VEC:BYTES method limit AWAIT ;

\ Writes method and params object to the session, the browser's when empty,
\ within ms, and answers without awaiting the reply, which is dropped when it
\ comes, as a late reply to SEND is. Chrome takes a session's commands in the
\ order written, though it may answer them out of that order. A command Chrome
\ does not take within ms breaks the pipe: E-CLOSED, logged, its reason
\ naming the pipe.
: WRITE ( chrome str str str ms -- )
   {: c:chrome sid:str method:str params:str limit:ms :}
   c CHROME> {: s:^ :}
   s INTACT
   limit TIME:DEADLINE {: deadline:n :}
   s params CHECK-PARAMS
   s sid method params REQUEST
   s SETTLE
   s deadline POST ;

\ The next event, queued first, then within ms: session, method and params,
\ borrowed until the next call, and true; else three empty strings and false.
: EVENT ( chrome ms -- str str str bool )
   {: c:chrome limit:ms :}
   c CHROME> {: s:^ :}
   s INTACT
   s SETTLE
   s STATE-QUEUE @ VEC:COUNT 0= if
      limit TIME:DEADLINE {: deadline:n :}
      deadline s STATE-DEADLINE !  construct wait first s STATE-WAIT !
      begin
         s RECEIVE 0= if s" " s" " s" " false exit then
         s STATE-REPLY-ID @ 0< 0=
      while s DROP-SPENT repeat
   else
      s DEQUEUE
   then
   s STATE-SESSION @ VEC:BYTES  s STATE-METHOD @ VEC:BYTES
   s STATE-PARAMS @  true ;


\ Our end of Chrome's fd 4, open until CLOSE, to poll, never read. A message
\ SEND or EVENT already read does not show: call EVENT 0 ms until false first.
: FD ( chrome -- fd ) CHROME> STATE-FROM @ ;


\ Ends Chrome, killing it after CLOSE-MS and EXIT-MS, and its process group, and
\ removes its directory; every step runs and the first failure is thrown.
: CLOSE ( chrome -- ) CHROME> END ;

;package
