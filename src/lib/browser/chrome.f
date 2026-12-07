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
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/reason.f
require src/lib/log.f

package CHROME
public
-10120 constant E-FIRST
-10129 constant E-LAST
-10120 s" Chrome answered a command with an error: the reason names the method and Chrome's message"
   ERROR:CODE E-COMMAND
-10121 s" Chrome's debugging pipe is closed or broken: Chrome exited or crashed, or a write or read on the pipe failed"
   ERROR:CODE E-CLOSED
-10122 s" Chrome sent a message that is no CDP message: no JSON object, an id that is no integer, a method or sessionId that is no string, or neither a reply nor an event"
   ERROR:CODE E-MESSAGE

\ One headless Chrome, from OPEN until CLOSE.
NEWTYPE chrome

private

\ How far OPEN got; broken once a write or read on the pipe failed, which can
\ leave part of a frame in it.
ENUM phase DERIVE eq fresh null dir live broken ;ENUM

STRUCTURE state DERIVE addr
   FIELD phase phase
   FIELD pid n          \ Chrome's and its group's; 0 before the spawn
   FIELD to fd          \ our end of Chrome's fd 3
   FIELD from fd        \ our end of Chrome's fd 4
   FIELD child-in fd    \ Chrome's fd 3, open until the spawn
   FIELD child-out fd   \ Chrome's fd 4, open until the spawn
   FIELD null fd        \ Chrome's fd 0 and 1, open until the spawn
   FIELD id n
   FIELD spent n        \ inbox bytes the last answer borrows
   FIELD taken n        \ queue bytes the last answer borrows
   FIELD scanned n      \ inbox bytes known to hold no NUL
   FIELD dir ^VEC:vector<u8>
   FIELD inbox ^VEC:vector<u8>
   FIELD queue ^VEC:vector<u8>
   FIELD request ^VEC:vector<u8>
   FIELD method ^VEC:vector<u8>
   FIELD session ^VEC:vector<u8>
   FIELD text ^VEC:vector<u8>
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
5000 constant GROUP-MS                  \ the group's end after SIGKILL
32 constant EPIPE

: FAULT ( str str n -- )
   {: what:str why:str code:n :}
   LOG:ERROR s" chrome" LOG:LINE
   what LOG:TEXT+  s" : " LOG:TEXT+  why LOG:TEXT+
   LOG:;LINE
   REASON:OPEN  s" CHROME: " REASON:APPEND  what REASON:APPEND
   s" : " REASON:APPEND  why REASON:VISIBLE
   code REASON:STOP ;

: BAD ( str -- ) s" message" swap E-MESSAGE FAULT ;

: CLOSED ( -- )
   s" pipe" s" Chrome closed its debugging pipe" E-CLOSED FAULT ;

: MARK-BROKEN ( ^state -- ) construct phase broken swap STATE-PHASE ! ;


: VEC-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ A fresh record holds no descriptor: its zero fds would name stdin.
: BLANK ( ^state -- )
   {: s:^ :}
   construct phase fresh s STATE-PHASE !
   PROCESS:NO-FD >FD {: none:fd :}
   none s STATE-TO !  none s STATE-FROM !
   none s STATE-CHILD-IN !  none s STATE-CHILD-OUT !
   none s STATE-NULL ! ;

: VECTORS ( ^state -- )
   {: s:^ :}
   VEC-NEW s STATE-DIR !  VEC-NEW s STATE-INBOX !
   VEC-NEW s STATE-QUEUE !  VEC-NEW s STATE-REQUEST !
   VEC-NEW s STATE-METHOD !  VEC-NEW s STATE-SESSION !
   VEC-NEW s STATE-TEXT ! ;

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

\ The null device's open failed, its errno in FS:ERRNO.
: NULL-STOP ( -- )
   FS:ERRNO FS:ERRNO$ {: why:str :}
   REASON:OPEN
   s" cannot open the null device for Chrome: " REASON:APPEND
   why REASON:APPEND
   E-PROC-SPAWN REASON:STOP ;

\ /dev/null for Chrome's fd 0 and 1, marked close-on-exec under FD-LOCK. The
\ phase is null from the open on, whichever step then throws.
: NULL-OPEN ( ^state -- ^state )
   {: s:^ :}
   s\" /dev/null\z" STR:DATA FS:O-RDWR 0 open {: n:n :}
   n 0 < if NULL-STOP then
   construct phase null s STATE-PHASE !
   n >FD s STATE-NULL !
   n >FD FD:FD-CLOEXEC!
   s ;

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
\ --no-sandbox lets Chrome start on a host that forbids the user namespace its
\ sandbox needs, as Ubuntu does, which otherwise stops it.
: SWITCHES ( PROCESS:request -- PROCESS:request )
   s" --headless=new" PROCESS:ARG
   s" --no-sandbox" PROCESS:ARG
   s" --no-first-run" PROCESS:ARG
   s" --no-default-browser-check" PROCESS:ARG
   s" --password-store=basic" PROCESS:ARG
   s" --disable-extensions" PROCESS:ARG
   s" --disable-background-networking" PROCESS:ARG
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

\ The directory is Chrome's TMPDIR too, so its temp entries go with it.
: SPAWN ( ^state str -- )
   {: s:^ path:str :}
   s DIR-ARGS {: data:str dump:str :}
   path PROCESS:NEW
   s" TMPDIR" s STATE-DIR @ VEC:BYTES PROCESS:ENV
   SWITCHES
   HB-TARGET-LINUX? if LINUX-GPU then
   s" --disable-updater-scheduler" PROCESS:ARG
   dump PROCESS:ARG
   s" --remote-debugging-pipe" PROCESS:ARG
   data PROCESS:ARG
   s" about:blank" PROCESS:ARG
   0 >FD s STATE-NULL @ PROCESS:FD
   1 >FD s STATE-NULL @ PROCESS:FD
   3 >FD s STATE-CHILD-IN @ PROCESS:FD
   4 >FD s STATE-CHILD-OUT @ PROCESS:FD
   PROCESS:SPAWN PID>N s STATE-PID !
   construct phase live s STATE-PHASE !
   s STATE-CHILD-IN SHUT
   s STATE-CHILD-OUT SHUT
   s STATE-NULL SHUT ;

\ /dev/null opens before the directory is made: removing the directory takes a
\ descriptor, which SHUT-ALL's close of /dev/null then frees.
: LAUNCH ( ^state str -- ^state str )
   {: s:^ path:str :}
   s VECTORS
   s [: NULL-OPEN ;] FD-LOCK:WITH drop
   s DIR-NEW
   construct phase dir s STATE-PHASE !
   s PIPES
   s path SPAWN
   s path ;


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

\ A write Chrome's closed fd 3 rejects is E-CLOSED.
: POST ( ^state n -- )
   {: s:^ deadline:n :}
   s deadline [: PUT ;] catch {: code:n :} drop drop
   code 0= if exit then
   s MARK-BROKEN
   code E-FS-IO = FS:ERRNO EPIPE = and if CLOSED then
   code E-FS-TIMEOUT = if
      s" pipe" s" Chrome took no command within the time limit" code FAULT
   then
   s" pipe" s" the write failed" code FAULT ;

\ params must be one JSON object: any other text could hold the NUL that
\ ends a message.
: CHECK-PARAMS ( ^state str -- )
   {: s:^ params:str :}
   s STATE-CURSOR params JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE
      REASON:OPEN s" CHROME:SEND: params is no JSON object" REASON:APPEND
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
   v old k 0 max + VEC:RESIZE
   k 0= if s MARK-BROKEN CLOSED then
   k 0 < if s MARK-BROKEN s" pipe" s" the read failed" E-FS-IO FAULT then ;

\ Whether Chrome's fd 4 turns readable before the deadline. A poll moves no
\ bytes, so its failure leaves the record unbroken.
: READY? ( ^state n -- bool )
   {: s:^ deadline:n :}
   [: s STATE-FROM @ deadline PROCESS:LEFT-MS MS>N FD:READABLE-WITHIN ;] catch
   {: code:n :}
   code 0<> if s" pipe" s" the wait failed" E-FS-IO FAULT then ;

\ The length of the next message at the inbox's front, -1 once the deadline
\ passes with none whole.
: NEXT ( ^state n -- n )
   {: s:^ deadline:n :}
   begin s NUL-AT dup 0< while
      drop
      s deadline READY? 0= if -1 exit then
      s FILL
   repeat ;

: DROP-FRONT ( ^VEC:vector<u8> n -- )
   {: v:^ k:n :}
   k 0= if exit then
   v VEC:BYTES {: b:str :}
   b STR:DATA k + b STR:DATA b STR:LEN k - BYTE-COPY
   v b STR:LEN k - VEC:RESIZE ;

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
: RECEIVE ( ^state n -- bool )
   {: s:^ deadline:n :}
   s deadline NEXT {: k:n :}
   k 0< if false exit then
   k 1+ s STATE-SPENT !
   s  s STATE-INBOX @ VEC:BYTES STR:DATA k >str  PARSE
   true ;

: QUEUE ( ^state -- )
   {: s:^ :}
   s STATE-INBOX @ VEC:BYTES STR:DATA s STATE-SPENT @ >str
   s STATE-QUEUE @ VEC:APPEND
   s DROP-SPENT ;

\ The queue's first event, parsed and taken.
: DEQUEUE ( ^state -- )
   {: s:^ :}
   s STATE-QUEUE @ VEC:BYTES STR:DATA {: q:^ :}
   0 begin dup q + c@ 0<> while 1+ repeat {: k:n :}
   k 1+ s STATE-TAKEN !
   s q k >str PARSE ;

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

\ Reads until the reply to the last command, queueing events; any other
\ reply, as the late one to a SEND that ran out of time, is dropped.
: AWAIT ( ^state n str -- str )
   {: s:^ deadline:n method:str :}
   begin
      s deadline RECEIVE 0= if
         method s" no reply within the time limit" E-FS-TIMEOUT FAULT
      then
      s STATE-REPLY-ID @ s STATE-ID @ <>
   while
      s STATE-REPLY-ID @ 0< if s QUEUE else s DROP-SPENT then
   repeat
   s STATE-ERROR @ STR:LEN 0<> if method s MESSAGE$ E-COMMAND FAULT then
   s STATE-RESULT @ ;


: KILL-GROUP ( n -- )
   negate >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop ;

\ Whether no process is left in the group; Darwin answers EPERM, not ESRCH,
\ while its last members are unreaped zombies.
: GONE? ( n -- bool )
   negate 0 kill-errno PROCESS:ESRCH# negate = ;

\ PUT, not POST: a Chrome that is gone is no failure here.
: ASK-CLOSE ( ^state -- ^state )
   {: s:^ :}
   s s" " s" Browser.close" s" {}" REQUEST
   s CLOSE-MS >MS PROCESS:DEADLINE-AT PUT drop ;

\ Browser.close written, else false: Chrome is gone or does not read.
: SENT? ( ^state -- bool )
   {: s:^ :}
   s [: ASK-CLOSE ;] catch {: code:n :} drop
   code 0= ;

: SHUT-ALL ( ^state -- )
   {: s:^ :}
   s STATE-TO SHUT  s STATE-FROM SHUT
   s STATE-CHILD-IN SHUT  s STATE-CHILD-OUT SHUT
   s STATE-NULL SHUT ;

\ Reads and drops what Chrome writes until EOF or the deadline, so a Chrome
\ writing events nobody reads cannot block its own exit.
: DRAIN ( ^state n -- ^state )
   {: s:^ deadline:n :}
   s STATE-INBOX @ {: v:^ :}
   v 0 VEC:RESIZE
   v CHUNK VEC:EXTEND {: room :}
   begin
      s STATE-FROM @ deadline PROCESS:LEFT-MS MS>N FD:READABLE-WITHIN
   while
      s STATE-FROM @ FD>N room read
      dup 0 < if drop E-FS-IO throw then
      0= if s exit then
   repeat
   s ;

: WAIT-KILLED ( pid -- )
   GROUP-MS >MS PROCESS:WAIT-BOUNDED
   MATCH PROCESS:ending
      exited OF drop ENDOF
      signaled OF drop ENDOF
      timeout OF E-PROC-TIMEOUT throw ENDOF
   ;MATCH ;

\ Reaps Chrome, after EXIT-MS for one that took Browser.close and at once for
\ one that did not; one still running then is killed with its group.
: REAP ( ^state n bool -- ^state )
   {: s:^ deadline:n sent:bool :}
   s STATE-PID @ >PID {: p:pid :}
   p sent if deadline PROCESS:LEFT-MS else 0 >MS then PROCESS:WAIT-BOUNDED
   MATCH PROCESS:ending
      exited OF drop ENDOF
      signaled OF drop ENDOF
      timeout OF s STATE-PID @ KILL-GROUP  p WAIT-KILLED ENDOF
   ;MATCH
   s ;

\ SIGKILLs what is left of the group, Chrome's helpers, until none is left;
\ E-PROC-TIMEOUT past GROUP-MS.
: EMPTY-GROUP ( ^state -- ^state )
   {: s:^ :}
   s STATE-PID @ {: g:n :}
   GROUP-MS >MS PROCESS:DEADLINE-AT {: deadline:n :}
   begin g GONE? 0= while
      g KILL-GROUP
      deadline PROCESS:LEFT-MS MS>N 0= if E-PROC-TIMEOUT throw then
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
   EXIT-MS >MS PROCESS:DEADLINE-AT {: deadline:n :}
   [: sent if s [: deadline DRAIN ;] STEP then ;]
   [: s deadline sent REAP-STEPS ;] finally ;

: FREE ( ^state -- )
   {: s:^ :}
   s STATE-CURSOR JSON:READ-DISPOSE
   s STATE-DIR @ VEC:DELETE  s STATE-INBOX @ VEC:DELETE
   s STATE-QUEUE @ VEC:DELETE  s STATE-REQUEST @ VEC:DELETE
   s STATE-METHOD @ VEC:DELETE  s STATE-SESSION @ VEC:DELETE
   s STATE-TEXT @ VEC:DELETE
   s STATES-RELEASE ;

: END-PHASE ( ^state -- )
   {: s:^ :}
   s STATE-PHASE @ MATCH phase
      fresh OF ENDOF
      null OF s SHUT-ALL ENDOF
      dir OF s SHUT-ALL  s [: DIR-REMOVE ;] STEP ENDOF
      live OF s s SENT? END-SPAWNED ENDOF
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

\ WAIT-FOREVER's deadline is the largest cell, which mono-ns never reaches.
: DEADLINE-AT ( ms -- n )
   {: limit:ms :}
   limit MS>N PROCESS:WAIT-FOREVER MS>N = if MEM-MAX-N exit then
   limit PROCESS:DEADLINE-AT ;

public

\ Launches headless Chrome at the path, its profile and TMPDIR in a new /tmp
\ directory, fd 0 and 1 on /dev/null and fd 2 ours; a throw leaves nothing.
: OPEN ( str -- chrome )
   {: path:str :}
   STATES-NEW {: s:^ :}
   s BLANK
   s path [: LAUNCH ;] catch {: code:n :} drop drop
   code 0<> if s code END-FAILED then
   s >CHROME ;


\ Sends method and params object to the session, the browser's when empty;
\ the result within ms, else E-FS-TIMEOUT, borrowed until the next call.
: SEND ( chrome str str str ms -- str )
   {: c:chrome sid:str method:str params:str limit:ms :}
   c CHROME> {: s:^ :}
   s INTACT
   limit DEADLINE-AT {: deadline:n :}
   s params CHECK-PARAMS
   \ The session and params, which may be an earlier answer's, are copied
   \ before SETTLE.
   s sid method params REQUEST
   s SETTLE
   s deadline POST
   s deadline method AWAIT ;


\ The next event, queued first, then within ms: session, method and params,
\ borrowed until the next call, and true; else three empty strings and false.
: EVENT ( chrome ms -- str str str bool )
   {: c:chrome limit:ms :}
   c CHROME> {: s:^ :}
   s INTACT
   s SETTLE
   s STATE-QUEUE @ VEC:COUNT 0= if
      limit DEADLINE-AT {: deadline:n :}
      begin
         s deadline RECEIVE 0= if s" " s" " s" " false exit then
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


\ Ends Chrome and its process group, bounded by CLOSE-MS, EXIT-MS and GROUP-MS,
\ and removes its directory; every step runs and the first failure is thrown.
: CLOSE ( chrome -- ) CHROME> END ;

;package
