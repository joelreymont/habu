\ model-shared-test.f - the one copy MODEL's open calls hold of each text they
\ share: a property of tasks that take and give back drawn texts at once, the
\ setters and CLOSE that hold and release one, the journal input a discarded
\ request gives back, the chunk a chat reads its reply through, and, on Linux,
\ the memory of calls that wait for a reply and of calls that read one. It takes
\ MODEL's private words with EXPORT. A peer task reads each request whole,
\ answers the one chat and starts each waiting call's reply.
\ Run: bin/hb --load src/lib/net/model-shared-test.f
require src/core/exit-status.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/byte-buffer.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/map-core.f
require src/lib/net/curl.f
require src/lib/net/event-stream.f
require src/lib/net/model.f
require src/lib/net/tcp4.f
require src/lib/net/test-model.f
require src/lib/property.f
require src/lib/secret.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/vector.f

package MODEL-SHARED-TEST
using MODEL
private
EXPORT MODEL:CHAT-CHUNK
EXPORT MODEL:CHUNK-BUF
EXPORT MODEL:CHUNK-BYTES
EXPORT MODEL:CHUNK-MOST
EXPORT MODEL:CLEAR-REPLY
EXPORT MODEL:EVENT-TYPE-COUNT
EXPORT MODEL:HELD
EXPORT MODEL:N>SHARED
EXPORT MODEL:SHARED>N
EXPORT MODEL:SHARED-MAP
EXPORT MODEL:SHARED-USES
EXPORT MODEL:REQUEST-JOURNAL
EXPORT MODEL:REQUEST-SYSTEM
EXPORT MODEL:REQUEST
EXPORT MODEL:SHARED$
EXPORT MODEL:SHARED-GIVE
EXPORT MODEL:SHARED-KEY$
EXPORT MODEL:SHARED-TAKE
EXPORT MODEL:STREAM
EXPORT MODEL:STREAM-DECODER
EXPORT MODEL:STREAM-SSE
EXPORT MODEL:SYSTEM$

\ ---- takers: tasks that hold and give back drawn texts ----

4 constant TAKERS
5 constant TEXTS-DRAWN
2 TEXTS-DRAWN * constant FORMS-DRAWN    \ each text quoted and as given
60 constant OPS-MOST

: DRAWN-TEXT ( n -- str )
   {: k:n :}
   k 0 = if s" a" exit then
   k 1 = if S\" say \qb\q" exit then
   k 2 = if s" ccccccccccccccccccccccccccccccc" exit then
   k 3 = if s" ddddddddddddddddddddddddddddddd" exit then
   s" [1,2]" ;

: DRAWN-QUOTED ( n -- str )
   {: k:n :}
   k 0 = if S\" \qa\q" exit then
   k 1 = if S\" \qsay \\\qb\\\q\q" exit then
   k 2 = if S\" \qccccccccccccccccccccccccccccccc\q" exit then
   k 3 = if S\" \qddddddddddddddddddddddddddddddd\q" exit then
   S\" \q[1,2]\q" ;

\ Form f is text f / 2, quoted when f is odd.
: FORM-QUOTED? ( n -- bool ) 1 and 0<> ;
: FORM-GIVEN$ ( n -- str ) 2 / DRAWN-TEXT ;
: FORM-KEPT$ ( n -- str )
   {: f:n :}
   f FORM-QUOTED? if f 2 / DRAWN-QUOTED else f 2 / DRAWN-TEXT then ;

\ text: the held text's address (SHARED>N), whose type is MODEL's own.
STRUCTURE hold DERIVE addr
   FIELD form n
   FIELD text n
;STRUCTURE

\ An op of ops: a form to take, or below 0 a hold to give back.
STRUCTURE taker DERIVE addr
   FIELD call ^call
   FIELD ops ^VEC:vector<n>
   FIELD holds ^VEC:vector<hold>
;STRUCTURE

TAKERS TYPED-BUFFER TAKER-LIST taker
variable NEXT-TAKER          \ atomic: the next task's taker
variable TAKER-FAULTS        \ atomic: a text that read wrong, or a throw
TYPED-VARIABLE ENDING? bool  \ the tasks give every hold back

: HOLD-RIGHT? ( ^hold -- bool )
   {: h :}
   h HOLD-TEXT @ N>SHARED SHARED$ h HOLD-FORM @ FORM-KEPT$ STR:= ;

: HOLDS-CHECK ( ^taker -- )
   TAKER-HOLDS @ {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT HOLD-RIGHT? 0= if 1 TAKER-FAULTS atomic-add drop then
   loop ;

: TAKE-FORM ( n ^taker -- )
   {: f:n k :}
   f FORM-GIVEN$ f FORM-QUOTED? k TAKER-CALL @ SHARED-TAKE SHARED>N {: t:n :}
   k TAKER-HOLDS @ VEC:PUSH {: h :}
   f h HOLD-FORM !  t h HOLD-TEXT ! ;

\ The last hold takes the place of the one given back.
: GIVE-HOLD ( n ^taker -- )
   TAKER-HOLDS @ {: idx:n v:^ :}
   v VEC:COUNT 0= if exit then
   v VEC:COUNT 1- {: last:n :}
   v idx v VEC:COUNT mod VEC:AT {: h :}
   h HOLD-TEXT @ {: t:n :}
   v last VEC:AT HOLD-FORM @ h HOLD-FORM !
   v last VEC:AT HOLD-TEXT @ h HOLD-TEXT !
   v last VEC:RESIZE-N
   t N>SHARED SHARED-GIVE ;

: TAKER-OP ( n ^taker -- )
   {: op:n k :}
   op 0 < if op negate k GIVE-HOLD else op k TAKE-FORM then
   k HOLDS-CHECK ;

: TAKER-TURN ( ^taker -- ^taker )
   {: k :}
   ENDING? @ if
      begin k TAKER-HOLDS @ VEC:COUNT 0 > while 0 k GIVE-HOLD k HOLDS-CHECK repeat
   else
      k TAKER-OPS @ VEC:COUNT 0 ?do k TAKER-OPS @ i VEC:AT @ k TAKER-OP loop
   then
   k ;

: TAKER-TASK ( -- )
   1 NEXT-TAKER atomic-add TAKER-LIST [: TAKER-TURN ;] catch {: code:n :} drop
   code 0<> if 1 TAKER-FAULTS atomic-add drop then
   0 TASK:RETURN ;

: JOINED ( ^n -- )
   {: t:^ :}
   t TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop 1 TAKER-FAULTS atomic-add drop ENDOF
   ;MATCH
   t TASK:FREE ;

TAKERS TYPED-BUFFER TASK-LIST ^n

: TAKERS-RUN ( bool -- )
   ENDING? !
   0 NEXT-TAKER atomic!
   TAKERS 0 do $10000 TASK:NEW i TASK-LIST ! loop
   TAKERS 0 do ['] TAKER-TASK i TASK-LIST @ TASK:ACTIVATE loop
   TAKERS 0 do i TASK-LIST @ JOINED loop ;

: DRAW-OPS ( ^taker -- )
   TAKER-OPS @ {: v:^ :}
   v 0 VEC:RESIZE
   begin
      v VEC:COUNT OPS-MOST < if OPS-MOST PROP:MORE? else false then
   while
      FORMS-DRAWN PROP:RND% 5 PROP:RND% 2 < if 1+ negate then
      v VEC:PUSH !
   repeat ;

\ The holders of form f in every taker, each of which holds t, 0 for none.
: HOLDERS ( n n -- n )
   {: f:n t:n :}
   0 TAKERS 0 do
      i TAKER-LIST TAKER-HOLDS @ {: v:^ :}
      v VEC:COUNT 0 ?do
         v i VEC:AT {: h :}
         h HOLD-FORM @ f = if
            t 0= if s" a held text is off the map" PROP:FAIL then
            h HOLD-TEXT @ t <> if s" two copies of one text" PROP:FAIL then
            1+
         then
      loop
   loop ;

\ The text the map holds for form f, 0 for none.
: MAPPED ( n -- n )
   {: f:n :}
   SHARED-MAP @ NULL-PTR = if 0 exit then
   f FORM-GIVEN$ f FORM-QUOTED? 0 TAKER-LIST TAKER-CALL @ SHARED-KEY$ {: key:str :}
   SHARED-MAP @ key MAP:GET MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The map holds form f exactly while a taker does, with as many uses.
: FORM-CHECK ( n -- )
   {: f:n :}
   f MAPPED {: t:n :}
   f t HOLDERS {: held:n :}
   t 0= if 0 else
      t N>SHARED SHARED-USES @ dup 0= if s" an unheld text stays" PROP:FAIL then
   then
   held s" a text's uses" PROP:AGREE ;

: FORMS-CHECK ( -- )
   TAKER-FAULTS atomic@ 0<> if s" a held text read wrong" PROP:FAIL then
   FORMS-DRAWN 0 do i FORM-CHECK loop ;

: TAKERS-HOLD? ( -- bool )
   0 TAKER-FAULTS atomic!
   TAKERS 0 do i TAKER-LIST DRAW-OPS loop
   false TAKERS-RUN
   [: FORMS-CHECK ;] catch {: code:n :}
   true TAKERS-RUN
   code 0<> if code throw then
   FORMS-CHECK
   true ;

: NEW-CALL ( -- ^call )
   HEAP:ALLOCATOR [type] call ALLOC:NEW {: c :}
   NULLABLE:NONE c MODEL-CALL:ARENA MODEL-ALLOCATION:BASE !
   c MODEL:OPEN c ;

: DROP-CALL ( ^call -- )
   {: c :}
   c MODEL:CLOSE  HEAP:ALLOCATOR c ALLOC:DELETE ;

TYPED-VARIABLE TAKER-RUN PROP:config

: TEST-TAKERS ( -- )
   TAKERS 0 do
      i TAKER-LIST {: k :}
      NEW-CALL k TAKER-CALL !
      HEAP:ALLOCATOR 0 [type] n VEC:NEW k TAKER-OPS !
      HEAP:ALLOCATOR 0 [type] hold VEC:NEW k TAKER-HOLDS !
   loop
   s" a text is one copy, whole while a task holds it and gone with its last" T-LABEL
   200 TAKER-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED TAKER-RUN PROP-CONFIG:SEED !
   TAKER-RUN [: TAKERS-HOLD? ;] PROP:CHECK TTRUE
   TAKERS 0 do
      i TAKER-LIST {: k :}
      k TAKER-CALL @ DROP-CALL
      k TAKER-OPS @ VEC:DELETE
      k TAKER-HOLDS @ VEC:DELETE
   loop ;

\ ---- the calls that hold a text ----

61440 constant TEXT-LEN
307200 constant TOLD-LEN

: PROSE ( n -- ^VEC:vector<u8> )
   {: len:n :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   begin v VEC:COUNT len < while
      s" A part's fixing is given for each case, as it stands. " v VEC:APPEND
   repeat
   v len VEC:RESIZE-N
   v ;

: SYSTEM-USES ( ^call -- n )
   REQUEST REQUEST-SYSTEM @ MATCH nullable
      none OF 0 ENDOF
      some OF SHARED-USES @ ENDOF
   ;MATCH ;

: TEST-HOLDERS ( -- )
   NEW-CALL {: one :}
   NEW-CALL {: two :}
   TEXT-LEN PROSE {: v:^ :}
   v VEC:BYTES one SYSTEM!
   v VEC:BYTES two CACHE-SYSTEM!
   s" two calls given one text hold one copy" T-LABEL
   one SYSTEM-USES 2 T=
   one SYSTEM$ STR:DATA two SYSTEM$ STR:DATA = TTRUE
   one PARTS-RESET  v VEC:BYTES one TEXT+
   s" a part of the same text is that copy" T-LABEL
   two SYSTEM-USES 3 T=
   one PARTS-RESET
   s" PARTS-RESET gives the parts' texts back" T-LABEL
   two SYSTEM-USES 2 T=
   s" another" one SYSTEM!
   s" a setter gives back the text it replaces" T-LABEL
   two SYSTEM-USES 1 T=
   one SYSTEM-USES 1 T=
   v VEC:BYTES true two SHARED-KEY$ {: key:str :}
   s" a text a call holds is on the map" T-LABEL
   SHARED-MAP @ key MAP:HAS? TTRUE
   v VEC:BYTES true one SHARED-KEY$ {: kept:str :}
   two DROP-CALL
   s" CLOSE frees the text its call held last" T-LABEL
   SHARED-MAP @ kept MAP:HAS? TFALSE
   one DROP-CALL
   v VEC:DELETE ;

\ ---- the peer ----

$10000 constant PEER-CAP
128 constant BACKLOG        \ past the calls sent at once
PEER-CAP BUFFER: PEER-BUF    \ what the peer reads, each read over the last
TYPED-VARIABLE PEER-LISTENER TCP4:listener
TYPED-VARIABLE PEER-TASK ^n
variable PEER-SEEN           \ atomic: the requests read whole
TYPED-VARIABLE REPLY-TEXT ^VEC:vector<u8>
TYPED-VARIABLE TOLD ^VEC:vector<u8>
TYPED-VARIABLE URL-TEXT ^VEC:vector<u8>

: SENT-OK ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH ;

\ Listens on a port of its own and names it in URL-TEXT.
: PEER-OPEN ( -- )
   $7F000001 TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND MATCH TCP4:bind-result
      bound OF ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH {: l:TCP4:listener :}
   l BACKLOG TCP4:LISTEN SENT-OK
   l PEER-LISTENER !
   l TCP4:LOCAL MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N nip ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH {: port:n :}
   URL-TEXT @ 0 VEC:RESIZE
   s" http://127.0.0.1:" URL-TEXT @ VEC:APPEND
   port FMT:INT$ URL-TEXT @ VEC:APPEND
   s" /v1" URL-TEXT @ VEC:APPEND ;

: PEER-ACCEPT ( -- TCP4:connection )
   PEER-LISTENER @ TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF 2drop ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH ;

\ One read, past the first n bytes of PEER-BUF; the bytes it took.
: PEER-READ ( TCP4:connection n -- n )
   {: conn:TCP4:connection at:n :}
   conn PEER-BUF at + PEER-CAP at - TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BUF:BLEN>N ENDOF
      closed OF drop E-TRANSPORT throw ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH ;

\ The bytes of the request's head once PEER-BUF's first n hold it, else 0.
: HEAD-LEN ( n -- n )
   {: got:n :}
   PEER-BUF got >str S\" \r\n\r\n" STR:FIND-SUB MATCH option
      none OF 0 ENDOF
      some OF IDX>N 4 + ENDOF
   ;MATCH ;

\ The number the text starts with after its blanks.
: LEADING-N ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b STR:DIGIT? if 10 * b [char] 0 - + else b 32 <> if leave then then
   loop ;

: LINE-N ( str str -- n )
   {: s:str name:str :}
   s name STR:FIND-SUB MATCH option
      none OF -1 throw ENDOF
      some OF IDX>N name STR:LEN + ENDOF
   ;MATCH {: at:n :}
   s STR:DATA at + s STR:LEN at - >str LEADING-N ;

\ Reads the connection's request to the last byte its head declares.
: PEER-REQUEST ( TCP4:connection -- )
   {: conn:TCP4:connection :}
   0 begin dup conn swap PEER-READ + dup HEAD-LEN 0= while repeat {: got:n :}
   got HEAD-LEN {: head:n :}
   PEER-BUF head >str s" Content-Length:" LINE-N head + got -
   begin dup 0 > while conn 0 PEER-READ - repeat drop
   1 PEER-SEEN atomic-add drop ;

: PEER-START ( [ -- ] -- )
   {: xt :}
   0 PEER-SEEN atomic!
   PEER-OPEN
   $10000 TASK:NEW PEER-TASK !
   xt PEER-TASK @ TASK:ACTIVATE ;

: PEER-END ( -- )
   PEER-TASK @ JOINED
   PEER-LISTENER @ TCP4:CLOSE-LISTENER SENT-OK
   s" the peer read its requests" T-LABEL
   TAKER-FAULTS atomic@ 0 T= ;

\ ---- the calls it is sent ----

1000 constant OWN-LEN        \ each call's own text

: STORE-READ ( str str ^VEC:vector<u8> -- bool )
   {: dest:^ :} 2drop s" k" dest VEC:APPEND true ;
: STORE-WRITE ( str str str -- ) 2drop drop SECRET:E-CONFIG throw ;
: STORE-ERASE ( str str -- bool ) 2drop SECRET:E-CONFIG throw ;

: MISSES ( n str ^VEC:vector<u8> -- bool ) drop 2drop false ;
: NO-PUT ( n str str -- ) 2drop drop ;

\ Builds on the call a chat with OWN-LEN bytes of its own.
: BUILD ( n ^call -- )
   {: k:n c :}
   s" test-generation" c GENERATION-MODEL!
   URL-TEXT @ VEC:BYTES c BASE-URL!
   s" t" s" key" c API-KEY!
   0 ['] MISSES ['] NO-PUT c JOURNAL!
   s" Say what the source says." c SYSTEM!
   S\" {\qtype\q:\qobject\q}" c SCHEMA!
   c PARTS-RESET
   TOLD @ VEC:BYTES c CACHE-TEXT+
   OWN-LEN PROSE {: own:^ :}
   [char] A k 26 / + >U8 own 0 VEC:AT c!
   [char] A k 26 mod + >U8 own 1 VEC:AT c!
   own VEC:BYTES c TEXT+
   own VEC:DELETE ;

\ Sends the chat BUILD builds.
: ASK ( n ^call -- )
   {: k:n c :}
   k c BUILD  c START ;

\ ---- the journal input of a request no one sends ----

: JOURNAL-HELD? ( ^call -- bool )
   REQUEST REQUEST-JOURNAL MODEL-ALLOCATION:BASE @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

: TEST-JOURNAL ( -- )
   NEW-CALL {: c :}
   0 c BUILD  c JOURNAL-INPUT$ drop
   s" a finished request holds its journal input" T-LABEL
   c JOURNAL-HELD? TTRUE
   c PARTS-RESET
   s" a discarded request gives its journal input back" T-LABEL
   c JOURNAL-HELD? 0= TTRUE
   c DROP-CALL ;

\ ---- the chunk a chat reads its reply through ----

: CHUNK-CAP ( ^call -- n ) CHUNK-BUF BUF:CAP@ BUF:BLEN>N ;

\ A completed reply many of a chat's first reads long.
: LONG-REPLY ( -- )
   16 CHUNK-MOST * PROSE {: v:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: content:^ :}
   S\" {\qanswer\q:\q" content VEC:APPEND
   v VEC:BYTES content VEC:APPEND
   S\" \q}" content VEC:APPEND
   S\" HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n"
   REPLY-TEXT @ VEC:APPEND
   content VEC:BYTES REPLY-TEXT @ TEST-MODEL:COMPLETED+
   content VEC:DELETE  v VEC:DELETE ;

: ANSWERING ( -- )
   PEER-ACCEPT {: conn:TCP4:connection :}
   conn PEER-REQUEST
   conn REPLY-TEXT @ VEC:BYTES TCP4:WRITE SENT-OK
   conn TCP4:CLOSE SENT-OK
   0 TASK:RETURN ;

: ANSWERED ( ^call -- )
   {: c :}
   0 c ASK  c AWAIT ;

\ Takes a read of n bytes of a comment, which a stream may send at any length,
\ and checks the room the next read gets.
: READ-CHECK ( n n ^call -- )
   {: got:n room:n c :}
   [char] : c CHUNK-BUF HELD got SPAN:TAKE SPAN:FILL
   200 CURL:>HTTP-STATUS got c CHAT-CHUNK drop
   c CHUNK-CAP room T= ;

: READS-CHECK ( ^call -- )
   {: c :}
   c STREAM STREAM-SSE SSE:OPEN {: d:SSE:decoder :}
   d OPTION:SOME c STREAM STREAM-DECODER !
   s" a read that leaves room in the chunk keeps it" T-LABEL
   CHUNK-BYTES 1- CHUNK-BYTES c READ-CHECK
   s" one that fills it widens the next" T-LABEL
   CHUNK-BYTES CHUNK-MOST c READ-CHECK
   s" which stays wide while reads need it" T-LABEL
   CHUNK-BYTES 1+ CHUNK-MOST c READ-CHECK
   CHUNK-MOST CHUNK-MOST c READ-CHECK
   s" and is narrow again after one that does not" T-LABEL
   CHUNK-BYTES CHUNK-BYTES c READ-CHECK
   CHUNK-BYTES CHUNK-MOST c READ-CHECK
   OPTION:NONE c STREAM STREAM-DECODER !
   d SSE:CLOSE ;

: TEST-CHUNK ( -- )
   NEW-CALL {: c :}
   c READS-CHECK
   s" the next request waits with a narrow chunk" T-LABEL
   c CLEAR-REPLY drop  c CHUNK-CAP CHUNK-BYTES T=
   LONG-REPLY
   ['] ANSWERING PEER-START
   c [: ANSWERED ;] CURL:WITH-LOOP
   PEER-END
   s" a landed chat's chunk is narrow again" T-LABEL
   c CHUNK-CAP CHUNK-BYTES T=
   c DROP-CALL ;

\ ---- the memory of waiting and reading calls ----

HB-TARGET-LINUX? [if]
8 constant FIRST-CALLS       \ sent before the measure starts
64 constant MORE-CALLS       \ the calls measured
FIRST-CALLS MORE-CALLS + constant ALL-CALLS
41000 constant CALL-MOST     \ what one may hold beyond its own text; it holds 34800
15000 constant READ-MOST     \ what reading its reply's text may add; it adds 8288
49152 constant LARGE-LEN     \ the text in each of the reply's first two events

\ The bytes of the process's own memory now resident.
: OWN-BYTES ( -- n )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /proc/self/smaps_rollup" v FS:READ-GROWING+ drop
   v VEC:BYTES s" Anonymous:" LINE-N 1024 *
   v VEC:DELETE ;

$100000 constant REGION      \ BLOCK-HEAP's mapping, whose blocks it notes
$10000 constant PLACES       \ a power of 2, past the addresses a run notes
PLACES 2 * TYPED-BUFFER PLACE n   \ each an address and the bytes held there
variable TAKEN               \ atomic: the bytes held at all the places

CAST: HOOK>N ( [ n n n n n n n n n n -- ] -- n )
CAST: >CELL ( n -- ^n )

\ The cell of the bytes held at the address, whose place is the first from its
\ own on that has it or is free. Only the thread that holds the bytes uses it.
: HELD-AT ( n -- ^n )
   {: at:n :}
   PLACES 0 do
      at 4 rshift i + PLACES 1- and {: k:n :}
      0 at k 2 * PLACE atomic-cas {: had:n :}
      had 0=  had at =  or if k 2 * 1+ PLACE unloop exit then
   loop
   s" model-shared-test: raise PLACES" EXIT-STATUS:FAILURE die ;

: NOTE-HELD ( n n -- )
   {: at:n bytes:n :}
   at HELD-AT {: cell:^ :}
   bytes cell @ - TAKEN atomic-add drop
   bytes cell ! ;

\ The word PROVIDED-XT:MEMORY-CELL calls: TAKEN is the bytes of the heap's
\ blocks and of the mappings, which hold BUF's larger buffers, but for the
\ heap's regions. A block in a mapping of its own counts twice, and libcurl's
\ own memory not at all.
: NOTED ( n n n n n n n n n n -- )
   2drop {: kind:n a0:n a1:n a2:n a3:n a4:n a5:n answer:n :}
   kind PROVIDED-XT:MEM-BLOCK = if a0 a1 NOTE-HELD exit then
   kind PROVIDED-XT:MEM-MREMAP = if
      a0 0 NOTE-HELD  answer a2 NOTE-HELD exit
   then
   kind PROVIDED-XT:MEM-MAP-ANON =  a0 REGION <>  and if
      answer a0 NOTE-HELD exit
   then
   kind PROVIDED-XT:MEM-MUNMAP =  a1 REGION <>  and if a0 0 NOTE-HELD then ;

: NOTES! ( n -- ) DATA-VA PROVIDED-XT:MEMORY-CELL + >CELL ! ;

\ Writes every place, so that none adds to OWN-BYTES later.
: NOTES-START ( -- )
   PLACES 2 * 0 do 0 i PLACE ! loop
   0 TAKEN atomic!
   ['] NOTED HOOK>N NOTES! ;

TYPED-VARIABLE CALLS ^VEC:vector<^call>
TYPED-VARIABLE CONNS ^VEC:vector<TCP4:connection>
variable EVENTS-READ         \ atomic: by all the calls; -1 until the peer may send

\ Appends an event of the type whose response, of the status, holds the text.
: LARGE+ ( str str str ^VEC:vector<u8> -- )
   {: type:str status:str text:str v:^ :}
   S\" data: {\qtype\q:\q" v VEC:APPEND  type v VEC:APPEND
   S\" \q,\qresponse\q:{\qid\q:\qresp_1\q,\qstatus\q:\q" v VEC:APPEND
   status v VEC:APPEND
   S\" \q,\qinstructions\q:\q" v VEC:APPEND  text v VEC:APPEND
   S\" \q}}\n\n" v VEC:APPEND ;

\ REPLY-TEXT holds a reply's head and first two events, each of LARGE-LEN of
\ text.
: REPLY-START ( -- )
   LARGE-LEN PROSE {: text:^ :}
   REPLY-TEXT @ {: v:^ :}
   v 0 VEC:RESIZE
   S\" HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n"
   v VEC:APPEND
   s" response.created" s" queued" text VEC:BYTES v LARGE+
   s" response.in_progress" s" in_progress" text VEC:BYTES v LARGE+
   text VEC:DELETE ;

: READ-WAIT ( n -- ) [: dup EVENTS-READ atomic@ <= ;] TEST-WAIT:POLL drop ;

\ Sends the text of n events to each connection, to one once the calls have
\ read all sent before it, the events of earlier rounds included.
: SEND-EACH ( str n n -- )
   {: text:str events:n earlier:n :}
   ALL-CALLS 0 do
      earlier i events * + READ-WAIT
      CONNS @ i VEC:AT @ text TCP4:WRITE SENT-OK
   loop ;

\ Reads every call's request, then starts every reply and ends none.
: HOLDING ( -- )
   ALL-CALLS 0 do
      PEER-ACCEPT dup CONNS @ VEC:PUSH ! PEER-REQUEST
   loop
   REPLY-TEXT @ VEC:BYTES 2 0 SEND-EACH
   S\" data: {\qtype\q:\qresponse.output_text.delta\q,\qdelta\q:\qa\q}\n\n"
   1 2 ALL-CALLS * SEND-EACH
   0 TASK:RETURN ;

\ Waits until the peer has read n requests whole, so each of those calls has
\ sent all it has and waits for its reply.
: CALLS-WAIT ( n -- )
   {: sent:n :}
   PEER-SEEN sent PEER-TASK @ TEST-WAIT:FOR-CELL ;

: ASK-MORE ( n -- )
   0 ?do
      NEW-CALL {: c :}
      c CALLS @ VEC:PUSH !
      CALLS @ VEC:COUNT c ASK
   loop ;

: ENDED ( ^call -- )
   {: c :}
   c CANCEL drop
   c [: dup AWAIT ;] catch {: code:n :} drop
   code E-CANCELLED T=
   c DROP-CALL ;

\ Takes what every call holds and publishes how many events they have read,
\ each call's three of a type of its own. One that landed throws its fault.
: CALLS-SERVE ( -- n )
   0 CALLS @ VEC:COUNT 0 ?do
      CALLS @ i VEC:AT @ {: c :}
      c SERVE if c AWAIT then
      c EVENT-TYPE-COUNT +
   loop
   dup EVENTS-READ atomic! ;

: READING-CASE ( -- )
   TAKEN atomic@ {: before:n :}
   [: CALLS-SERVE 3 ALL-CALLS * = ;] TEST-WAIT:POLL
   TAKEN atomic@ before - ALL-CALLS / {: each:n :}
   s" a call that reads text holds at most READ-MOST beyond a waiting one" T-LABEL
   each READ-MOST > if each READ-MOST T= then ;

: WAITING-CASE ( -- )
   FIRST-CALLS ASK-MORE  FIRST-CALLS CALLS-WAIT
   OWN-BYTES {: before:n :}
   MORE-CALLS ASK-MORE  ALL-CALLS CALLS-WAIT
   OWN-BYTES before - MORE-CALLS / {: each:n :}
   s" a waiting call holds at most CALL-MOST beyond its own text" T-LABEL
   each CALL-MOST OWN-LEN + > if each CALL-MOST T= then
   s" the calls' one text is held once" T-LABEL
   TOLD @ VEC:BYTES true CALLS @ 0 VEC:AT @ SHARED-KEY$ {: key:str :}
   SHARED-MAP @ key MAP:GET MATCH option
      none OF 0 ENDOF
      some OF N>SHARED SHARED-USES @ ENDOF
   ;MATCH ALL-CALLS T=
   READING-CASE
   s" a call given up lands E-CANCELLED" T-LABEL
   CALLS @ VEC:COUNT 0 ?do CALLS @ i VEC:AT @ ENDED loop ;

: TEST-WAITING ( -- )
   HEAP:ALLOCATOR 0 [type] ^call VEC:NEW CALLS !
   HEAP:ALLOCATOR 0 [type] TCP4:connection VEC:NEW CONNS !
   -1 EVENTS-READ atomic!
   REPLY-START
   ['] HOLDING PEER-START
   NOTES-START
   [: [: WAITING-CASE ;] CURL:WITH-LOOP ;] [: 0 NOTES! ;] finally
   PEER-END
   CONNS @ VEC:COUNT 0 ?do CONNS @ i VEC:AT @ TCP4:CLOSE drop loop
   CONNS @ VEC:DELETE  CALLS @ VEC:DELETE ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-WAITING ( -- ) ;
[then]

: SHARED-TEST ( -- )
   T-RESET
   TEST-TAKERS
   TEST-HOLDERS
   [: STORE-READ ;] [: STORE-WRITE ;] [: STORE-ERASE ;] SECRET:STORE!
   TOLD-LEN PROSE TOLD !
   HEAP:ALLOCATOR VEC:NEW-BYTES URL-TEXT !
   HEAP:ALLOCATOR VEC:NEW-BYTES REPLY-TEXT !
   s" http://127.0.0.1:1/v1" URL-TEXT @ VEC:APPEND
   TEST-JOURNAL
   TEST-CHUNK
   TEST-WAITING
   TOLD @ VEC:DELETE  URL-TEXT @ VEC:DELETE  REPLY-TEXT @ VEC:DELETE
   T-REPORT ;

SHARED-TEST

;package
