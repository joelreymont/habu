\ clearance.f - CLEARANCE: a headless Chrome loads an address behind
\ Cloudflare's check and answers whether the check let it through, with the
\ cookies and request header lines that carry its clearance to an HTTP client.
\ Chrome runs sandboxed with navigator.webdriver false (CHROME's switches), and
\ every target it makes, the page, its frames and their workers, sends a
\ User-Agent and client hints naming Chrome, never HeadlessChrome: each child
\ is attached paused (Target.setAutoAttach, waitForDebuggerOnStart), given the
\ override, then let run.
\ CLEAR's machine is the STAGES table, which MOVE steps on each cue.
\ THE MAIN FRAME'S DOCUMENT ANSWERS decide, one EVENT loop to the deadline:
\   waiting     no answer yet: a 403 with cf-mitigated: challenge is
\               challenged, any other answer decides open
\   refused     as waiting, once Page.navigate stated an error: with no
\               answer in the events Chrome already wrote, E-NAVIGATE
\   challenged  an answer without cf-mitigated decides cleared
\   decided     open or cleared, until the headers Chrome sent on the hop
\               that answer answered are held: done
\ At the deadline challenged answers held; waiting and decided throw
\ E-FS-TIMEOUT. In any stage before done, the page's crash
\ (Inspector.targetCrashed) or its session's detach throws E-COMMAND.
\ The headers each hop of a request sent are held by its requestId until the
\ request is known to be no main-frame document, in whatever order Chrome
\ writes its requestWillBeSent, requestWillBeSentExtraInfo and
\ responseReceived events.
\ STORAGE CLASS. CALLER-OWNED: the two vectors CLEAR appends to. SCOPE-OWNED:
\ one CLEAR runs one Chrome from start to close and its record, freed however
\ CLEAR ends; the module keeps no state outside a call.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/reason.f
require src/lib/log.f
require src/lib/time.f
require src/lib/fmt.f
require src/lib/fsm.f
require src/lib/browser/chrome.f

package CLEARANCE
public

ENUM outcome cleared open held ;ENUM

private

ENUM stage DERIVE eq waiting refused challenged decided done ;ENUM

\ What moves STAGES. refusal: the navigation's reply states its failure. A
\ main-frame document's answer: challenge, a 403 cf-mitigated marks a
\ challenge; marked, any other answer cf-mitigated marks; plain, one it does
\ not; marked-bare and plain-bare, those when Chrome states that the hop
\ answered sent no headers or the request is known to be other. held: the
\ deciding request's last hop's lines are held. expired: the deadline passed,
\ or no event came within the wait. crash and detach: the page's crash and
\ its session's detach.
ENUM cue refusal challenge marked marked-bare plain plain-bare held expired
   crash detach ;ENUM

\ What CLEAR knows of a request: unseen while only the headers it sent came;
\ document or other once Network.requestWillBeSent states its type and frame;
\ decisive once its answer decided and Chrome states that the answer's hop
\ sent headers.
ENUM known DERIVE eq unseen document other decisive ;ENUM

\ A request by its id: the user-agent and sec-ch-ua lines its last hop sent,
\ none once it is known to be other; the hops whose sent headers came, and
\ the hops Chrome states it sends them for.
STRUCTURE req DERIVE addr
   FIELD id ^VEC:vector<u8>
   FIELD lines ^VEC:vector<u8>
   FIELD known known
   FIELD sent n
   FIELD hops n
;STRUCTURE

STRUCTURE state DERIVE addr
   FIELD chrome CHROME:chrome
   FIELD stage stage
   FIELD cue cue          \ the one MOVE steps STAGES on
   FIELD verdict outcome
   FIELD limit ms       \ CLEAR's, from the navigation on
   FIELD deadline n
   FIELD session ^VEC:vector<u8>  \ the page's
   FIELD frame ^VEC:vector<u8>    \ the page's main frame
   FIELD override ^VEC:vector<u8> \ the user-agent override's params
   FIELD params ^VEC:vector<u8>
   FIELD request ^VEC:vector<u8>  \ the deciding answer's request
   FIELD id ^VEC:vector<u8>       \ the request an event names
   FIELD reqs ^VEC:vector<req>    \ each request an event named
   FIELD child ^VEC:vector<u8>    \ an attached child's session
   FIELD agent ^VEC:vector<u8>
   FIELD text ^VEC:vector<u8>
   FIELD name ^VEC:vector<u8>
   FIELD error ^VEC:vector<u8>    \ Page.navigate's errorText
   FIELD cursor JSON:cursor
   FIELD inner JSON:cursor
   FIELD writer JSON:writer
;STRUCTURE

HEAP STATES state

\ Every command but Page.navigate is answered by Chrome alone, never by the
\ network.
5000 constant COMMAND-MS
9 constant HINT-LEN                     \ the bytes of "sec-ch-ua"

: VEC-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: VECTORS ( ^state -- )
   {: s:^ :}
   VEC-NEW s STATE-SESSION !  VEC-NEW s STATE-FRAME !
   VEC-NEW s STATE-OVERRIDE !  VEC-NEW s STATE-PARAMS !
   VEC-NEW s STATE-REQUEST !  VEC-NEW s STATE-ID !
   HEAP:ALLOCATOR 0 [type] req VEC:NEW s STATE-REQS !
   VEC-NEW s STATE-CHILD !
   VEC-NEW s STATE-AGENT !  VEC-NEW s STATE-TEXT !
   VEC-NEW s STATE-NAME !  VEC-NEW s STATE-ERROR ! ;

: FORGET ( ^req -- )
   {: r:^ :}
   r REQ-ID @ VEC:DELETE  r REQ-LINES @ VEC:DELETE ;

: FORGET-ALL ( ^VEC:vector<req> -- )
   {: v:^ :}
   v NULL-PTR = if exit then
   v VEC:COUNT 0 ?do v i VEC:AT FORGET loop
   v VEC:DELETE ;

: FREE ( ^state -- )
   {: s:^ :}
   s STATE-CURSOR JSON:READ-DISPOSE  s STATE-INNER JSON:READ-DISPOSE
   s STATE-SESSION @ VEC:DELETE  s STATE-FRAME @ VEC:DELETE
   s STATE-OVERRIDE @ VEC:DELETE  s STATE-PARAMS @ VEC:DELETE
   s STATE-REQUEST @ VEC:DELETE  s STATE-ID @ VEC:DELETE
   s STATE-REQS @ FORGET-ALL  s STATE-CHILD @ VEC:DELETE
   s STATE-AGENT @ VEC:DELETE  s STATE-TEXT @ VEC:DELETE
   s STATE-NAME @ VEC:DELETE  s STATE-ERROR @ VEC:DELETE
   s STATES-RELEASE ;

: STAGE? ( ^state stage -- bool ) swap STATE-STAGE @ STAGE-EQ ;


\ The object text's string member, decoded, appended to the vector; nothing
\ when the text has no such member.
: MEMBER+ ( ^JSON:cursor str str ^VEC:vector<u8> -- )
   {: c:^ text:str key:str v:^ :}
   c text JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ = if
      key JSON:READ-FIND-KEY if
         JSON:READ-TOKEN JSON:T-STR = if v JSON:READ-STR-APPEND then
      then
   then
   JSON:READ-CLOSE ;

\ The member decoded into the vector, replacing what it held.
: MEMBER$ ( ^JSON:cursor str str ^VEC:vector<u8> -- str )
   {: c:^ text:str key:str v:^ :}
   v 0 VEC:RESIZE  c text key v MEMBER+  v VEC:BYTES ;

: INT-MEMBER ( ^JSON:cursor str str -- n )
   {: c:^ text:str key:str :}
   text key c JSON:READ-MEMBER$ {: raw:str :}
   c raw JSON:READ-INIT JSON:READ-NEXT drop
   JSON:READ-INT {: k:n :} JSON:READ-CLOSE k ;

\ On the member named, in any case, its value read next; else at the end.
: SEEK ( JSON:reader ^state str -- JSON:reader bool )
   {: s:^ want:str :}
   begin JSON:READ-NEXT JSON:T-KEY = while
      s STATE-NAME @ JSON:READ-STR want STR:=CI if true exit then
      JSON:READ-NEXT drop JSON:READ-SKIP-VALUE
   repeat
   false ;

\ The headers object's value for the name, in any case, in the text vector;
\ false when it has none.
: HEADER$ ( ^state str str -- str bool )
   {: s:^ heads:str want:str :}
   s STATE-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   s STATE-INNER heads JSON:READ-INIT JSON:READ-NEXT drop
   s want SEEK if
      JSON:READ-NEXT drop v JSON:READ-STR drop JSON:READ-CLOSE
      v VEC:BYTES true exit
   then
   JSON:READ-FINISH  v VEC:BYTES false ;

\ Whether the object text's member is true.
: FLAG? ( ^JSON:cursor str str -- bool )
   {: c:^ one:str key:str :}
   one key c JSON:READ-MEMBER$ s" true" STR:= ;


: SAME? ( ^req str -- bool ) swap REQ-ID @ VEC:BYTES STR:= ;

\ The index of the request with the id, else -1.
: INDEX ( ^VEC:vector<req> str -- n )
   {: v:^ id:str :}
   v VEC:COUNT 0 ?do
      v i VEC:AT id SAME? if i unloop exit then
   loop
   -1 ;

\ A new request with the id, unseen.
: ADD ( ^VEC:vector<req> str -- ^req )
   {: v:^ id:str :}
   v VEC:PUSH {: r:^ :}
   VEC-NEW r REQ-ID !  id r REQ-ID @ VEC:APPEND
   VEC-NEW r REQ-LINES !
   construct known unseen r REQ-KNOWN !
   r ;

\ The request with the id, added when none is held; the address lasts until
\ the next request is added.
: FIND-REQ ( ^state str -- ^req )
   {: s:^ id:str :}
   s STATE-REQS @ {: v:^ :}
   v id INDEX {: k:n :}
   k 0< if v id ADD exit then
   v k VEC:AT ;

\ The request the event's params name.
: REQ-OF ( ^state str -- ^req )
   {: s:^ params:str :}
   s  s STATE-CURSOR params s" requestId" s STATE-ID @ MEMBER$  FIND-REQ ;


\ Where the text names HeadlessChrome, else -1.
: HEADLESS-AT ( str -- n )
   s" HeadlessChrome" STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ The text with HeadlessChrome named Chrome, in the agent vector.
: AGENT$ ( ^state str -- str )
   {: s:^ ua:str :}
   ua HEADLESS-AT {: at:n :}
   s" Headless" STR:LEN {: cut:n :}
   s STATE-AGENT @ {: v:^ :}
   v 0 VEC:RESIZE
   at 0< if ua v VEC:APPEND  v VEC:BYTES exit then
   ua STR:DATA at >str v VEC:APPEND
   ua STR:DATA at + cut +  ua STR:LEN at - cut -  >str v VEC:APPEND
   v VEC:BYTES ;

: BRAND ( ^JSON:writer str str -- ^JSON:writer )
   {: name:str version:str :}
   JSON:WRITE-OBJECT-START
   s" brand" name JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" version" version JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

: BRANDS ( ^JSON:writer str str str -- ^JSON:writer )
   {: key:str other:str own:str :}
   key JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   s" Not)A;Brand" other BRAND JSON:WRITE-COMMA
   s" Chromium" own BRAND
   JSON:WRITE-ARRAY-END ;

\ What a desktop Chrome on Linux states of itself, Chrome's own version in it.
: METADATA ( ^JSON:writer str str -- ^JSON:writer )
   {: major:str full:str :}
   s" userAgentMetadata" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" brands" s" 99" major BRANDS JSON:WRITE-COMMA
   s" fullVersionList" s" 99.0.0.0" full BRANDS JSON:WRITE-COMMA
   s" platform" s" Linux" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" platformVersion" s" 6.8.0" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" architecture" s" x86" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" model" s" " JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" mobile" false JSON:WRITE-FIELD-BOOL JSON:WRITE-COMMA
   s" bitness" s" 64" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" wow64" false JSON:WRITE-FIELD-BOOL
   JSON:WRITE-OBJECT-END ;

\ The override's params from the agent and the full version, in override.
: OVERRIDE! ( ^state str str -- )
   {: s:^ ua:str full:str :}
   full [char] . STR:CUT {: major:str rest:str dotted:bool :}
   s STATE-WRITER s STATE-OVERRIDE @ JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" userAgent" ua JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" acceptLanguage" s" en-US,en" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" platform" s" Linux x86_64" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   major full METADATA
   JSON:WRITE-OBJECT-END
   JSON:CLOSE ;

: COMMAND ( ^state str str str -- str )
   {: s:^ sid:str method:str params:str :}
   s STATE-CHROME @ sid method params COMMAND-MS >MS CHROME:SEND ;

: COMMAND! ( ^state str str str -- ) COMMAND drop ;

\ Browser.getVersion's agent and product read into the override.
: VERSION ( ^state -- )
   {: s:^ :}
   s s" " s" Browser.getVersion" s" {}" COMMAND {: got:str :}
   s STATE-CURSOR got s" product" s STATE-NAME @ MEMBER$ drop
   s STATE-CURSOR got s" userAgent" s STATE-TEXT @ MEMBER$ {: ua:str :}
   s STATE-NAME @ VEC:BYTES [char] / STR:CUT {: who:str full:str slash:bool :}
   s  s ua AGENT$  full OVERRIDE! ;


\ The params of an attach to the target the text's targetId names.
: ATTACH$ ( ^state str -- str )
   {: s:^ made:str :}
   made s" targetId" s STATE-CURSOR JSON:READ-MEMBER$ {: id:str :}
   s STATE-PARAMS @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"flatten\":true,\"targetId\":" v VEC:APPEND  id v VEC:APPEND
   s" }" v VEC:APPEND
   v VEC:BYTES ;

: AUTO$ ( -- str )
   s\" {\"autoAttach\":true,\"waitForDebuggerOnStart\":true,\"flatten\":true}" ;

\ The command written to the session, its reply unawaited.
: WRITE ( ^state str str str -- )
   {: s:^ sid:str method:str params:str :}
   s STATE-CHROME @ sid method params COMMAND-MS >MS CHROME:WRITE ;

\ The override on the session, each command carried by send: the page's
\ awaited, so a rejection throws at once, a child's written unawaited; a
\ page's or frame's children attach paused.
: DRESS ( ^state str bool [ ^state str str str -- ] -- )
   {: s:^ sid:str framed:bool send :}
   s STATE-OVERRIDE @ VEC:BYTES {: o:str :}
   framed 0= if s sid s" Network.setUserAgentOverride" o send execute exit then
   s sid s" Emulation.setUserAgentOverride" o send execute
   s sid s" Target.setAutoAttach" AUTO$ send execute ;

\ A new page, attached, dressed and reporting its network events.
: PAGE ( ^state -- )
   {: s:^ :}
   s s" " s" Target.createTarget" s\" {\"url\":\"about:blank\"}" COMMAND
   {: made:str :}
   s s" " s" Target.attachToTarget" s made ATTACH$ COMMAND {: got:str :}
   s STATE-CURSOR got s" sessionId" s STATE-SESSION @ MEMBER$ {: sid:str :}
   s sid s" Network.enable" s" {}" COMMAND!
   s sid true ['] COMMAND! DRESS ;

\ What Chrome states when a navigation fails, thrown.
: REFUSED ( ^state -- )
   {: s:^ :}
   s STATE-ERROR @ VEC:BYTES {: why:str :}
   REASON:OPEN  s" CLEARANCE: Page.navigate: " REASON:APPEND
   why REASON:VISIBLE  CHROME:E-NAVIGATE REASON:STOP ;


\ The child's dressing and its release, written unawaited: Chrome takes them
\ in order, and a service worker answers its dressing only once it runs. Its
\ session is in the child vector.
: RELEASE ( ^state bool -- )
   {: s:^ framed:bool :}
   s STATE-CHILD @ VEC:BYTES {: sid:str :}
   s sid framed ['] WRITE DRESS
   s sid s" Runtime.runIfWaitingForDebugger" s" {}" WRITE ;

\ A child attached paused, dressed and released. One that rejects a method,
\ or is gone before its commands are taken, as a frame its page removes, is
\ no failure: their replies are dropped.
: CHILD ( ^state str -- )
   {: s:^ params:str :}
   s STATE-CURSOR params s" sessionId" s STATE-CHILD @ MEMBER$ drop
   params s" targetInfo" s STATE-CURSOR JSON:READ-MEMBER$ {: info:str :}
   s STATE-CURSOR info s" type" s STATE-TEXT @ MEMBER$ {: kind:str :}
   kind s" page" STR:= kind s" iframe" STR:= or {: framed:bool :}
   s framed RELEASE ;


\ A failure an event states, thrown with the code.
: THROWN ( str n -- )
   {: why:str code:n :}
   REASON:OPEN  s" CLEARANCE: " REASON:APPEND  why REASON:APPEND
   code REASON:STOP ;

\ A failure an event states, logged and thrown with the code.
: FAIL ( str n -- )
   {: why:str code:n :}
   LOG:ERROR s" clearance" LOG:LINE  why LOG:TEXT+  LOG:;LINE
   why code THROWN ;

\ Time run out, thrown unlogged: callers go on from it.
: LATE ( str -- ) E-FS-TIMEOUT THROWN ;

\ Whether the lines of the request's last hop are held: Chrome writes a
\ request's sent headers in the order of its hops.
: LAST-HOP? ( ^req -- bool )
   {: r:^ :}
   r REQ-SENT @ r REQ-HOPS @ = ;

\ The verdict of the answer that decides. Its request, the one the event
\ named, is the deciding one, and decisive: Chrome stated that the hop it
\ answered sent headers.
: DECIDE ( ^state outcome -- )
   {: s:^ o:outcome :}
   o s STATE-VERDICT !
   s STATE-ID @ VEC:BYTES {: id:str :}
   s STATE-REQUEST @ {: v:^ :}
   v 0 VEC:RESIZE  id v VEC:APPEND
   s id FIND-REQ {: r:^ :}
   1 r REQ-HOPS +!  construct known decisive r REQ-KNOWN ! ;

: OPENED ( ^state -- ) construct outcome open DECIDE ;
: CLEARED ( ^state -- ) construct outcome cleared DECIDE ;

\ Done when the deciding request's lines are already held, else decided.
: SETTLED ( ^state -- stage )
   {: s:^ :}
   s s STATE-REQUEST @ VEC:BYTES FIND-REQ LAST-HOP? if
      construct stage done exit
   then
   construct stage decided ;

\ An answer that would decide but whose hop Chrome states sent no headers, or
\ whose request is known to be other: no lines of that hop will be held, which
\ is thrown at once.
: UNSTATED ( ^state -- )
   drop s" Chrome stated no headers it sent for the document it answered"
   CHROME:E-COMMAND FAIL ;

: SILENT ( ^state -- )
   drop s" no document answered within the time limit" LATE ;

: UNSENT ( ^state -- )
   drop s" Chrome stated no headers it sent for the document" LATE ;

\ The challenge stood to the deadline.
: STANDS ( ^state -- ) construct outcome held swap STATE-VERDICT ! ;

: CRASHED ( ^state -- )
   drop s" the page crashed (Inspector.targetCrashed)" CHROME:E-COMMAND FAIL ;

: DETACHED ( ^state -- )
   drop s" the page's session detached: its target crashed or closed"
   CHROME:E-COMMAND FAIL ;

: CUE ( ^state -- cue ) STATE-CUE @ ;

\ A refused navigation still decides on an answer the events Chrome already
\ wrote hold. An answer once decided moves nothing, nor does a cue a stage
\ never gets, as refusal after waiting or held before decided.
FSM:DEFINE STAGES ( ^state ) stage cue
   IN waiting  CUE
      refusal      -         >refused
      challenge    -         >challenged
      marked       OPENED    SETTLED
      marked-bare  UNSTATED  >waiting
      plain        OPENED    SETTLED
      plain-bare   UNSTATED  >waiting
      held         -         >waiting
      expired      SILENT    >waiting
      crash        CRASHED   >waiting
      detach       DETACHED  >waiting
   IN refused  CUE
      refusal      -         >refused
      challenge    -         >challenged
      marked       OPENED    SETTLED
      marked-bare  UNSTATED  >refused
      plain        OPENED    SETTLED
      plain-bare   UNSTATED  >refused
      held         -         >refused
      expired      REFUSED   >refused
      crash        CRASHED   >refused
      detach       DETACHED  >refused
   IN challenged  CUE
      refusal      -         >challenged
      challenge    -         >challenged
      marked       -         >challenged
      marked-bare  -         >challenged
      plain        CLEARED   SETTLED
      plain-bare   UNSTATED  >challenged
      held         -         >challenged
      expired      STANDS    >done
      crash        CRASHED   >challenged
      detach       DETACHED  >challenged
   IN decided  CUE
      refusal      -         >decided
      challenge    -         >decided
      marked       -         >decided
      marked-bare  -         >decided
      plain        -         >decided
      plain-bare   -         >decided
      held         -         >done
      expired      UNSENT    >decided
      crash        CRASHED   >decided
      detach       DETACHED  >decided
   FINAL done  -
;DEFINE

\ STAGES stepped on the cue from the stage held.
: MOVE ( ^state cue -- )
   {: s:^ c:cue :}
   c s STATE-CUE !
   s s STATE-STAGE @ STAGES-STEP drop  s STATE-STAGE ! ;

: NAVIGATE ( ^state str -- )
   {: s:^ url:str :}
   s STATE-WRITER s STATE-PARAMS @ JSON:OPEN
   JSON:WRITE-OBJECT-START s" url" url JSON:WRITE-FIELD-S JSON:WRITE-OBJECT-END
   JSON:CLOSE
   s STATE-CHROME @ s STATE-SESSION @ VEC:BYTES s" Page.navigate"
   s STATE-PARAMS @ VEC:BYTES  s STATE-DEADLINE @ TIME:LEFT CHROME:SEND
   {: got:str :}
   s STATE-CURSOR got s" frameId" s STATE-FRAME @ MEMBER$ drop
   s STATE-CURSOR got s" errorText" s STATE-ERROR @ MEMBER$ STR:LEN 0<>
   if s construct cue refusal MOVE then ;


: CHALLENGE? ( ^state str -- bool )
   {: s:^ response:str :}
   s STATE-INNER response s" status" INT-MEMBER 403 = 0= if false exit then
   response s" headers" s STATE-INNER JSON:READ-MEMBER$ {: heads:str :}
   s heads s" cf-mitigated" HEADER$ {: v:str found:bool :}
   found v s" challenge" STR:= and ;

: MITIGATED? ( ^state str -- bool )
   {: s:^ response:str :}
   response s" headers" s STATE-INNER JSON:READ-MEMBER$ {: heads:str :}
   s heads s" cf-mitigated" HEADER$ {: v:str found:bool :}
   found ;

\ Whether the response is a Document of the main frame.
: MAIN? ( ^state str -- bool )
   {: s:^ params:str :}
   s STATE-CURSOR params s" type" s STATE-TEXT @ MEMBER$
   s" Document" STR:= 0= if false exit then
   s STATE-CURSOR params s" frameId" s STATE-TEXT @ MEMBER$
   s STATE-FRAME @ VEC:BYTES STR:= ;

\ Whether Chrome states that the hop the answer answered sent headers: never
\ for a request known to be other. The request's id is left in the id vector.
: STATED? ( ^state str -- bool )
   {: s:^ params:str :}
   s params REQ-OF REQ-KNOWN @ construct known other KNOWN-EQ 0=
   s STATE-CURSOR params s" hasExtraInfo" FLAG? and ;

\ A main-frame document's answer, as its cue.
: ANSWER ( ^state str -- )
   {: s:^ params:str :}
   s params MAIN? 0= if exit then
   params s" response" s STATE-CURSOR JSON:READ-MEMBER$ {: r:str :}
   s r CHALLENGE? if s construct cue challenge MOVE exit then
   s r MITIGATED? {: marked:bool :}
   s params STATED? {: stated:bool :}
   marked if
      stated if s construct cue marked MOVE exit then
      s construct cue marked-bare MOVE exit
   then
   stated if s construct cue plain MOVE exit then
   s construct cue plain-bare MOVE ;


\ The name, lower-cased, and the value, decoded, as one line on the vector.
: LINE+ ( JSON:reader str ^VEC:vector<u8> -- JSON:reader )
   {: name:str v:^ :}
   name STR:LEN 0 ?do name STR:DATA i + c@ STR:ASCII-LOWER v VEC:PUSH c! loop
   s" : " v VEC:APPEND
   JSON:READ-NEXT drop v JSON:READ-STR-APPEND
   STR:LF v VEC:PUSH c! ;

: HINT? ( str -- bool )
   {: name:str :}
   name s" user-agent" STR:=CI if true exit then
   name STR:LEN HINT-LEN < if false exit then
   name STR:DATA HINT-LEN >str s" sec-ch-ua" STR:=CI ;

\ The member at the reader, a line on the vector when it is a hint, else
\ skipped.
: HEAD+ ( JSON:reader ^state ^VEC:vector<u8> -- JSON:reader )
   {: s:^ v:^ :}
   s STATE-NAME @ JSON:READ-STR {: name:str :}
   name HINT? if name v LINE+ exit then
   JSON:READ-NEXT drop JSON:READ-SKIP-VALUE ;

\ The user-agent and sec-ch-ua lines of the headers object, in the vector.
: LINES! ( ^state str ^VEC:vector<u8> -- )
   {: s:^ heads:str v:^ :}
   v 0 VEC:RESIZE
   s STATE-INNER heads JSON:READ-INIT JSON:READ-NEXT drop
   begin JSON:READ-NEXT JSON:T-KEY = while s v HEAD+ repeat
   JSON:READ-FINISH ;

\ Network.requestWillBeSent, once per hop: the first states what the request
\ is, and each after a redirect whether Chrome sends the headers the hop
\ before it sent. A request known to be other lets its lines go.
: WILL ( ^state str -- )
   {: s:^ params:str :}
   s params REQ-OF {: r:^ :}
   s STATE-CURSOR params s" redirectHasExtraInfo" FLAG? if 1 r REQ-HOPS +! then
   r REQ-KNOWN @ construct known unseen KNOWN-EQ 0= if exit then
   s params MAIN? if construct known document r REQ-KNOWN ! exit then
   construct known other r REQ-KNOWN !
   r REQ-LINES @ dup 0 VEC:RESIZE 0 VEC:TRIM ;

\ Network.requestWillBeSentExtraInfo: the headers a hop of the request sent,
\ held as its lines unless it is known to be other; held, the cue, once they
\ are the decisive request's last hop's.
: SENT ( ^state str -- )
   {: s:^ params:str :}
   s params REQ-OF {: r:^ :}
   1 r REQ-SENT +!
   r REQ-KNOWN @ construct known other KNOWN-EQ if exit then
   params s" headers" s STATE-CURSOR JSON:READ-MEMBER$ {: heads:str :}
   s heads r REQ-LINES @ LINES!
   r REQ-KNOWN @ construct known decisive KNOWN-EQ 0= if exit then
   r LAST-HOP? if s construct cue held MOVE then ;

\ Whether the params name the page's session.
: PAGE? ( ^state str -- bool )
   {: s:^ params:str :}
   s STATE-CURSOR params s" sessionId" s STATE-TEXT @ MEMBER$
   s STATE-SESSION @ VEC:BYTES STR:= ;

\ The page's session's detach comes on the browser's session. Runs only
\ before done, so the page's crash or detach throws in any stage.
: ON-EVENT ( ^state str str str -- )
   {: s:^ sid:str method:str params:str :}
   method s" Target.attachedToTarget" STR:= if
      sid STR:LEN 0<> if s params CHILD then exit
   then
   method s" Target.detachedFromTarget" STR:= if
      s params PAGE? if s construct cue detach MOVE then exit
   then
   sid s STATE-SESSION @ VEC:BYTES STR:= 0= if exit then
   method s" Inspector.targetCrashed" STR:= if
      s construct cue crash MOVE exit
   then
   method s" Network.requestWillBeSent" STR:= if s params WILL exit then
   method s" Network.responseReceived" STR:= if s params ANSWER exit then
   method s" Network.requestWillBeSentExtraInfo" STR:= if s params SENT then ;


\ None once the navigation was refused, so the refusal is thrown once no event
\ is waiting; else the time left.
: WAIT ( ^state -- ms )
   {: s:^ :}
   s construct stage refused STAGE? if 0 >MS exit then  s STATE-DEADLINE @ TIME:LEFT ;

: STEP ( ^state -- )
   {: s:^ :}
   s STATE-DEADLINE @ mono-ns <= if s construct cue expired MOVE exit then
   s STATE-CHROME @ s WAIT CHROME:EVENT
   {: sid:str method:str params:str ok:bool :}
   ok if s sid method params ON-EVENT exit then
   s construct cue expired MOVE ;


\ The field, a tab, appended to the vector.
: FIELD+ ( str ^VEC:vector<u8> -- )
   {: text:str v:^ :}
   text v VEC:APPEND  STR:TAB v VEC:PUSH c! ;

: BOOL$ ( bool -- str ) if s" TRUE" else s" FALSE" then ;

\ The cookie's expiry in whole seconds since the epoch, 0 for a session cookie.
: EXPIRY ( ^JSON:cursor str -- n )
   {: c:^ one:str :}
   c one s" session" FLAG? if 0 exit then
   one s" expires" c JSON:READ-MEMBER$ {: raw:str :}
   c raw JSON:READ-INIT JSON:READ-NEXT drop
   JSON:READ-FLOAT {: r:r :} JSON:READ-CLOSE r f>s ;

: HOLDS? ( str n -- bool )
   STR:INDEX-OF MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Whether the text would split the cookie's line: a tab, CR or LF in it.
: SPLITS? ( str -- bool )
   {: text:str :}
   text STR:TAB HOLDS?  text STR:CR HOLDS? or  text STR:LF HOLDS? or ;

\ The cookie not handed over, and why, logged.
: SKIPPED ( str str -- )
   {: name:str why:str :}
   LOG:WARN s" clearance" LOG:LINE
   s" cookie not handed over: " LOG:TEXT+  name LOG:TEXT+
   s" : " LOG:TEXT+  why LOG:TEXT+  LOG:;LINE ;

\ Whether the cookie is Cloudflare's, its name starting cf_, __cf or _cf: only
\ those carry a clearance, and a site's own belong to Chrome's visit.
: CLOUDFLARE? ( str -- bool )
   {: name:str :}
   name s" cf_" STR:STARTS-WITH?
   name s" __cf" STR:STARTS-WITH? or
   name s" _cf" STR:STARTS-WITH? or ;

\ Whether curl would take the cookie's line as Chrome holds the cookie; when
\ not, says why in a log line.
: WHOLE? ( str str -- bool )
   {: name:str value:str :}
   name SPLITS? value SPLITS? or if
      name s" a tab, CR or LF in its name or value would split its line"
      SKIPPED false exit
   then
   true ;

\ The cookie as one Netscape cookie-file line, as CURL:COOKIES+ writes one and
\ CURL:COOKIE+ takes it: the domain, after #HttpOnly_ for an httpOnly cookie;
\ TRUE for a domain cookie, whose domain Chrome starts with a dot, FALSE for a
\ host-only one; the path; Secure; the expiry; the name and the value,
\ tab-separated and ended by LF. A cookie not Cloudflare's, or one curl would
\ misread, writes nothing.
: COOKIE+ ( ^state str ^VEC:vector<u8> -- )
   {: s:^ one:str v:^ :}
   s STATE-INNER {: c:^ :}
   v VEC:COUNT {: start:n :}
   c one s" httpOnly" FLAG? if s" #HttpOnly_" v VEC:APPEND then
   c one s" domain" s STATE-TEXT @ MEMBER$ {: domain:str :}
   domain v FIELD+
   domain s" ." STR:STARTS-WITH? BOOL$ v FIELD+
   c one s" path" s STATE-NAME @ MEMBER$ v FIELD+
   c one s" secure" FLAG? BOOL$ v FIELD+
   c one EXPIRY FMT:INT$ v FIELD+
   c one s" name" s STATE-NAME @ MEMBER$ {: name:str :}
   c one s" value" s STATE-TEXT @ MEMBER$ {: value:str :}
   name CLOUDFLARE? 0= if v start VEC:RESIZE-N exit then
   name value WHOLE? 0= if v start VEC:RESIZE-N exit then
   name v FIELD+  value v VEC:APPEND
   STR:LF v VEC:PUSH c! ;

: ONE+ ( JSON:reader ^state ^VEC:vector<u8> -- JSON:reader )
   {: s:^ jar:^ :}
   JSON:READ-VALUE-SPAN$ {: one:str :}
   s one jar COOKIE+ ;

\ Each of Cloudflare's cookies Chrome holds, from Storage.getCookies, not
\ Network.getCookies, which leaves out a partitioned (CHIPS) cookie set for a
\ domain, as cf_clearance is. One with a tab, CR or LF in its name or value,
\ which curl would misread, is logged as not handed over instead.
: COOKIES+ ( ^state ^VEC:vector<u8> -- )
   {: s:^ jar:^ :}
   s s" " s" Storage.getCookies" s" {}" COMMAND {: got:str :}
   got s" cookies" s STATE-CURSOR JSON:READ-MEMBER$ {: list:str :}
   s STATE-CURSOR list JSON:READ-INIT JSON:READ-NEXT drop
   begin JSON:READ-NEXT JSON:T-OBJ = while s jar ONE+ repeat
   JSON:READ-FINISH ;

\ The cookies and the deciding request's lines that carry the verdict.
: HAND ( ^state ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: s:^ jar:^ heads:^ :}
   s jar COOKIES+
   s s STATE-REQUEST @ VEC:BYTES FIND-REQ {: r:^ :}
   r REQ-LINES @ VEC:BYTES heads VEC:APPEND ;

: FOLLOW ( ^state str ^VEC:vector<u8> ^VEC:vector<u8> -- outcome )
   {: s:^ url:str jar:^ heads:^ :}
   s VECTORS
   s VERSION
   s PAGE
   s STATE-LIMIT @ TIME:DEADLINE s STATE-DEADLINE !
   s url NAVIGATE
   begin s construct stage done STAGE? 0= while s STEP repeat
   s STATE-VERDICT @ MATCH outcome
      held OF ENDOF
      cleared OF s jar heads HAND ENDOF
      open OF s jar heads HAND ENDOF
   ;MATCH
   s STATE-VERDICT @ ;

: CLEARING ( CHROME:chrome ms str ^VEC:vector<u8> ^VEC:vector<u8> -- outcome )
   {: c:CHROME:chrome limit:ms url:str jar:^ heads:^ :}
   STATES-NEW {: s:^ :}
   c s STATE-CHROME !  limit s STATE-LIMIT !
   construct stage waiting s STATE-STAGE !
   [: s url jar heads FOLLOW ;] [: s FREE ;] finally ;

public

\ Loads the address in the Chrome at the path, sandboxed, within the limit,
\ which starts as the page is sent to the address: Chrome's launch, which
\ the first command waits on, and each command that sets the page up are
\ bounded by their own few seconds. Answers cleared once Cloudflare's
\ challenge gave way to the page, open when the first answer was no
\ challenge, held when the challenge still stands at the limit. For cleared
\ and open, appends to the first vector one Netscape cookie-file line, as
\ CURL:COOKIE+ takes it, for each of Cloudflare's cookies Chrome holds (a name
\ starting cf_, __cf or _cf), and to the second the `user-agent` and
\ `sec-ch-ua*` lines Chrome sent on the document's request, as `name: value`,
\ each line ended by LF.
\ No document answer within the limit, or none of its sent headers, throws
\ E-FS-TIMEOUT; a navigation Chrome states failed, CHROME:E-NAVIGATE; an
\ answer Chrome states it sent no headers for, or the page's crash or detach
\ before CLEAR answers, CHROME:E-COMMAND; a fault of Chrome's its CHROME code.
\ A timeout, of whatever CLEAR waited on, and E-NAVIGATE log no line: their
\ reasons say why, for the caller to log.
\ Chrome is closed however CLEAR ends.
: CLEAR ( str str ms ^VEC:vector<u8> ^VEC:vector<u8> -- outcome )
   {: path:str url:str limit:ms jar:^ heads:^ :}
   path CHROME:OPEN-SANDBOXED {: c:CHROME:chrome :}
   [: c limit url jar heads CLEARING ;] [: c CHROME:CLOSE ;] finally ;

;package
