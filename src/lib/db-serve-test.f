\ db-serve-test.f - DB:SERVE over a unix socket in TEST-SOCKET:DIR, each
\ session on a task of the
\ test's that accepts one connection, driven by a raw-frame client of the
\ test's own that speaks protocol 5 over page version 2: a create, its HELLO
\ partly in the early bytes, over a pages file a create cut short left with
\ no root, then an attach; a second attach refused busy,
\ then granted once the first connection has ended; a HELLO of another
\ protocol, one of another protocol and a length no HELLO of this one has,
\ and one of another page version each refused with the server's
\ numbers, as is a HELLO of protocol 1, 2 or 4; a bad name
\ refused; PIN answered with the root
\ file's record and FETCH of FETCH-PAGES pages with the pages file's bytes; UNPIN, after which
\ a FETCH of its token is a violation, as is a FETCH past its pin's end and
\ one of more than FETCH-PAGES pages, each ending the
\ session, which the client reads as the end of stream; a connection
\ dropped while pinned gives back its pair's descriptor, its maps and the
\ store's lock as its session ends. The writer: TURN granted with the root
\ file's record, PAGES then COMMIT committed at the next generation, a
\ second TURN after END granted at once with the new root, which a new
\ attach pins and fetches; END after PAGES with no COMMIT leaves the last
\ commit, the pages file cut back to its end; a PIN that joins the pair the
\ writer holds, still held after END, leaves the next TURN granted (the
\ writer's own descriptor keeps no lock); END while the TURN waits
\ behind the collector (which waits for the writer lock the test holds)
\ cancels it, the session serving on (Linux only: the TURN is sent once a
\ thread is blocked in flock(2)); a COMMIT with a bad checksum, of a
\ wrong generation or of a root below the last page, and PAGES with a page
\ failing SEALED or of too many slots, each end the session, a COMMIT's
\ writer task's throw
\ waking the connection's wait for the next frame, and
\ leave the store's record as it was; a connection dropped while holding,
\ and a throw in the writer's body during a later PAGES (a page failing
\ SEALED), each give back the store's lock, every pin's descriptor and
\ map, and the turn: a new attach is granted a TURN; so does a session's
\ task halted and killed as HTTP:STOP halts and kills it, at once, its end
\ line naming the halt, one halted while its client reads none of the
\ FETCHED it asked for included.
\ The server's stop: an idle pinned session whose stopping test answers
\ true, woken as HTTP:STOP's WAKE-LIVE wakes it, ends well within the
\ stop's grace, releases everything and logs its end at info as at the
\ server's stop; a session holding the turn, so woken, logs that it serves
\ on, and does until halted, then logs the halt; a stop's wake that comes
\ while a frame is partly read leaves that frame served, then the idle session
\ asks its stopping test again and ends at the server's stop. The other
\ cases' sessions pass a stopping test that answers false. An attach at
\ once after a session's end, its end read and its release held open
\ (the test holds DB's MAP-GATE), waits for that release and is granted.
\ A PIN and a TURN of a store of the page form before each end the session
\ as DB:E-FORMAT.
\ Then the client, DB:ATTACH and its kin, against DB:SERVE behind a task
\ that reads the upgrade's request as Zen's route does, each route stating
\ the socket and this process's uid: CREATE-SERVED makes beta, its request
\ bearing Host: localhost and the token, and a second is E-STORE-NAME, as a
\ bad name is; a route stating another uid makes ATTACH, CREATE-SERVED and
\ DROP-SERVED each E-PEER, saying whose the socket is, and its server,
\ which reads to the end, reads no byte; a route to an absent socket is
\ E-SESSION naming it, and one whose path holds a CR or lacks its leading
\ '/', or whose socket is relative, 200 bytes or empty, E-ROUTE before
\ connecting;
\ db-property-test's
\ random operations and their oracle, with bodies and a collection under a
\ pinned snapshot, run through sessions on a local store and on beta
\ attached, both agreeing with the oracle and every answer the same;
\ START-GC on it is E-STATE; bodies longer than a FETCH block, put before
\ beta was attached, read whole under a snapshot once other commits put
\ others at their keys and a collection dropped them, and those others read
\ after it; a second ATTACH answers false, then true once
\ the first DETACHes, which closes its caches, after which SNAPSHOT, WRITE,
\ START-GC and DETACH on it are E-STATE, and once configured as a local
\ store it reads again; a local database configured with empty paths is
\ E-PATH for SNAPSHOT and for WRITE before it makes any file, no lock file
\ in the working directory among them; a snapshot opened during another
\ task's UPDATE, so its PIN joins the pair the server's writer holds, held
\ across that task's next UPDATE, which commits, and reading the store as
\ it was before both; DB:AWAIT-COMMIT in a task's DB:WAKE-ON-COMMIT
\ scope on an attached database answers false after that task's own
\ UPDATE, and another task's UPDATE ends its wait with no deadline;
\ DETACH with a snapshot open is E-STATE, as
\ is DETACH while a task holds the local writer turn, as a writer does
\ before it sends TURN, which closes once that task gives the turn back
\ (DB's WITH-TURN, which the test exports), logging no loss; a snapshot's
\ open, made while DETACH waits to decide whether it closes, is E-STATE
\ and DETACH closes (Linux only: the case reads the threads blocked on
\ each gate); a halt in a TURN's wait (the writer lock held by the test's
\ own writer), once the server's debug line shows the TURN read, sends END,
\ and the next TURN is granted; a halt first due as an UPDATE's commit
\ sends its pages sends END and no COMMIT: the session serves on and the
\ store keeps its last commit; a halted task's cleanup reads the store,
\ its requests answered, not abandoned; the server's task halted while a
\ TURN so waits makes that call E-SESSION, a store fault, and the session
\ ends only once the test's writer gives the lock back (Linux: the halt
\ made once the server waits in flock(2), the session seen not ended
\ before), and every later call is E-SESSION; a 403 answer to the upgrade
\ is E-DENIED naming the status line, no store fault, while a connection
\ the route closes unanswered and a mismatch of protocol are E-SESSION,
\ the mismatch naming both sides' numbers; a server that reads the upgrade's
\ request and answers nothing makes ATTACH E-SESSION, saying it did not
\ answer, once UPGRADE-MS has
\ passed and well before UPGRADE-MS more, and a halt of the client's task
\ while ATTACH waits for HELLO's answer from a server that sent the 101
\ and answers nothing ends it within a second, the connection closed;
\ DB:LOST? of a local database is false, and of an attached one false
\ while its session is live and true soon after the server's stop ends
\ it, its client making no call and logging the loss once at warn, with
\ the store's name and why, which its DETACH adds nothing to; an ATTACH at
\ once after a DETACH, the DETACHed session held until DETACH waits for
\ its end, is granted. DROP-SERVED of a store
\ written and detached removes its directory and a CREATE-SERVED of the
\ name makes it anew, empty; one while another session holds the store is
\ E-BUSY and leaves it whole; one of a name no store has is E-STORE-NAME;
\ one at once after a DETACH of the store, its session so held, succeeds. A
\ write whose tree pages come before its first body commits and reads back,
\ and one of those pages damaged on its way ends the session. A
\ DETACH while the session's collector verifies the store (Linux), copies
\ it or checks the new tree ends that step: its files as they were, no
\ pair left, nothing published, no warning.
\ A drop at once after such a DETACH succeeds, with no collector warning,
\ and the store made again attaches empty, with no pair of that
\ collection. COPY-SERVED of a store while another session holds
\ its writer turn, its transaction open, makes a copy that reads, attached,
\ the store's last commit before it, its bodies past one of the server's
\ copy chunks; a copy onto a store's name, and onto one another session
\ holds, is E-STORE-NAME and leaves both whole; a copy of a name no store
\ has is E-STORE-NAME and makes no directory; a DROP-SERVED of the copy
\ leaves its source whole. A create, and a copy, onto a directory a drop
\ cut short left, a pages file and a collection's pair's pages file in it
\ and no root, leave none of its files; the store attaches, takes writes
\ and is collected with no collector warning. Last, as Zen serves it: a
\ store made, attached, written and read, detached and dropped through
\ DB:SERVE in the route of the HTTP server's own unix listener, which the
\ route reads the request came over.
\ Descriptors and maps are counted on Linux only.
\ Run: bin/hb --load src/lib/db-serve-test.f
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/socket.f
require src/lib/adt/result.f
require src/lib/db.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/lib/net/http-arena.f
require src/lib/net/http.f
require src/lib/net/http-request.f
require src/lib/net/http-router.f
require src/lib/process.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f
require src/lib/fs-list.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/string.f
require src/lib/le.f
require src/lib/test/stderr.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/log.f
require src/lib/test/wait.f
require src/lib/time.f
require src/lib/vector.f

package DB-SERVE-TEST

EXPORT DB:WITH-TURN
EXPORT DB:GUARDED
EXPORT DB:DATABASE-SERVED
EXPORT DB:DATABASE-GATE
EXPORT DB:REMOTE-GATE
EXPORT DB:UPGRADE-MS
\ The lock a session's release takes as it drops its database's map, while
\ listed as releasing and holding the store's flock: tests hold it to keep
\ a release open.
EXPORT DB:MAP-GATE
EXPORT DB:DATA
EXPORT DB:COMMITTED-END

$7F000001 constant LOOPBACK
\ The wire this client speaks.
5 constant PROTOCOL
2 constant PAGE-VERSION
1 constant HELLO-KIND
2 constant WELCOME-KIND
3 constant REFUSED-KIND
4 constant PIN-KIND
5 constant PINNED-KIND
6 constant UNPIN-KIND
7 constant FETCH-KIND
8 constant FETCHED-KIND
9 constant TURN-KIND
10 constant GRANTED-KIND
11 constant PAGES-KIND
12 constant COMMIT-KIND
13 constant COMMITTED-KIND
14 constant END-KIND
$5A42505041474531 constant PAGE-MAGIC
$5A4250524F4F5431 constant ROOT-MAGIC
\ The one entry of each leaf page the writer cases send.
5 constant LEAF-KEY
55 constant LEAF-VALUE
\ The most slots a FETCH asks for.
128 constant FETCH-PAGES
\ The most slots a PAGES holds, and one more.
8 constant CHUNK-PAGES
CHUNK-PAGES 1+ constant MOST-PAGES
1 constant ATTACH-OP
2 constant CREATE-OP
1 constant MISMATCH-REASON
3 constant EXISTS-REASON
4 constant BUSY-REASON
5 constant NAME-REASON
512 constant PAGE-BYTES
48 constant ROOT-BYTES
\ The HELLO bytes the create's task reads before DB:SERVE, as an HTTP
\ server reads past the request: the head and part of the body.
9 constant EARLY-BYTES
1048576 constant FILE-CAP

CAST: BLEN>N ( NUMBER:byte-len -- n )

variable LISTENER
variable CLIENT       \ the client's connection
variable HELD         \ the first attach's connection while another runs
variable FOUND        \ descriptors found on the pages file
variable STOP-ASKED   \ what SERVE-STOPPABLE's stopping test answers
create DIR PATH-CAP allot
variable DIR-U
create SOCK-DIR PATH-CAP allot
variable SOCK-DIR-U
create SOCK-AT PATH-CAP allot
variable SOCK-U
create STORE-AT PATH-CAP allot
variable STORE-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create FD-AT PATH-CAP allot
create LOG-AT PATH-CAP allot
create LINK PATH-CAP allot
create OUT 1024 allot
create IN FILE-CAP allot
create FILE FILE-CAP allot
create ROOT-FILE 64 allot
create EARLY 16 allot
create BODY-BYTES 4096 allot
create RAW DB:HANDLE-BYTES allot
create PAGES-OUT MOST-PAGES PAGE-BYTES * 16 + allot
create SAVED ROOT-BYTES allot
variable REC-TREE     \ the last PINNED's or GRANTED's record: tree id,
variable REC-GEN      \ generation and root page, its end
variable REC-END
variable LOCKED       \ the test's own writer holds the writer lock
variable UNLOCK       \ and gives it back once this is set
TYPED-VARIABLE STORE DB:database
1048576 TASK:TASK FIRST-TASK
1048576 TASK:TASK SECOND-TASK
1048576 TASK:TASK LOCK-TASK

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOCK-DIR$ ( -- str ) SOCK-DIR SOCK-DIR-U @ >str ;
\ The socket the test's sessions are accepted from.
: SOCK$ ( -- str ) SOCK-AT SOCK-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: STOP ( str -- ) EXIT-STATUS:FAILURE die ;
\ A fresh private directory of stores, the paths of its store alpha, and
\ TEST-SOCKET:DIR kept with the path of the socket in it.
: SETUP ( -- )
   s" hb-db-serve" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" alpha" STORE-AT FS:JOIN-PATH STORE-U !
   STORE-AT STORE-U @ >str s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   STORE-AT STORE-U @ >str s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   TEST-SOCKET:DIR {: sock:str :}
   sock STR:DATA SOCK-DIR sock STR:LEN BYTE-COPY sock STR:LEN SOCK-DIR-U !
   SOCK-DIR$ s" s" SOCK-AT FS:JOIN-PATH SOCK-U ! ;

: OK? ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" a socket call failed" STOP ENDOF
   ;MATCH ;
\ The listener each session's task accepts its connection from.
: LISTEN ( -- )
   SOCK$ UNIX:BIND MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N LISTENER ! ENDOF
      failed OF drop s" bind failed" STOP ENDOF
   ;MATCH
   LISTENER @ TCP4:>LISTENER 4 TCP4:LISTEN OK? ;
: ACCEPTED ( -- TCP4:connection )
   LISTENER @ TCP4:>LISTENER TCP4:ACCEPT MATCH TCP4:accept-result
      accepted OF drop drop ENDOF
      failed OF drop s" accept failed" STOP ENDOF
   ;MATCH ;
\ A session's task: one connection accepted and served.
: SERVE-ONE ( -- ) ACCEPTED s" " DIR$ [: false ;] DB:SERVE 0 TASK:RETURN ;
\ As SERVE-ONE, its stopping test answering STOP-ASKED.
: SERVE-STOPPABLE ( -- )
   ACCEPTED s" " DIR$ [: STOP-ASKED @ 0<> ;] DB:SERVE 0 TASK:RETURN ;
\ As SERVE-ONE, the first EARLY-BYTES the client sent read first and given
\ to DB:SERVE as the bytes the HTTP server read past the request.
: SERVE-EARLY ( -- )
   ACCEPTED {: conn:TCP4:connection :}
   conn EARLY EARLY-BYTES TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop ENDOF
      closed OF drop s" no early bytes came" STOP ENDOF
      failed OF drop s" the early bytes' read failed" STOP ENDOF
   ;MATCH
   conn EARLY EARLY-BYTES >str DIR$ [: false ;] DB:SERVE 0 TASK:RETURN ;
: JOINED ( ^n -- )
   TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop s" a session's task failed" T-FAIL-AS ENDOF
   ;MATCH ;

: CONN ( -- TCP4:connection ) CLIENT @ TCP4:>CONNECTION ;
: CONNECT ( -- )
   SOCK$ UNIX:CONNECT MATCH TCP4:connect-result
      connected OF TCP4:CONNECTION>N CLIENT ! ENDOF
      failed OF drop s" connect failed" STOP ENDOF
   ;MATCH ;
: HANG-UP ( -- ) CONN TCP4:CLOSE OK? ;
: SEND ( n -- ) {: len:n :} CONN OUT len >str TCP4:WRITE OK? ;
: HEAD! ( u8 n -- ) {: kind:u8 len:n :} kind OUT c! len OUT 1 + LE:U32! ;
: FIELD! ( n n -- ) {: v:n at:n :} v OUT 5 + at + LE:U64! ;
: HELLO ( n n u8 str -- ) {: protocol:n version:n op:u8 name:str :}
   HELLO-KIND 18 name STR:LEN + HEAD!
   protocol 0 FIELD! version 8 FIELD! op OUT 21 + c!
   name STR:LEN >U8 OUT 22 + c!
   name STR:DATA OUT 23 + name STR:LEN BYTE-COPY
   23 name STR:LEN + SEND ;
\ PIN, UNPIN or TURN for id.
: REQUEST ( u8 n -- ) {: kind:u8 id:n :} kind 8 HEAD! id 0 FIELD! 13 SEND ;
: FETCH ( n n n n -- ) {: id:n token:n first:n count:n :}
   FETCH-KIND 32 HEAD!
   id 0 FIELD! token 8 FIELD! first 16 FIELD! count 24 FIELD! 37 SEND ;

\ n bytes read into IN at offset at; false at the end of stream.
: TAKE ( n n -- bool ) {: at:n len:n :}
   CONN IN at + len TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop true ENDOF
      closed OF drop false ENDOF
      failed OF drop s" a client read failed" T-FAIL-AS false ENDOF
   ;MATCH ;
: RESPONSE$ ( -- str )
   S\" HTTP/1.1 101 Switching Protocols\r\nUpgrade: habu-db\r\nConnection: Upgrade\r\n\r\n" ;
\ The 101 DB:SERVE writes before any frame.
: SWITCHED ( -- )
   RESPONSE$ STR:LEN {: n:n :} 0 n TAKE TTRUE IN n >str RESPONSE$ T$= ;
\ The next frame read into IN: its kind and body length; -1 0 at the end
\ of stream.
: ANSWER ( -- n n )
   0 5 TAKE 0= if -1 0 exit then
   IN c@ IN 1 + LE:U32@ {: kind:n len:n :}
   5 len TAKE 0= if -1 0 exit then kind len ;
: BODY@ ( n -- n ) IN 5 + + LE:U64@ ;
\ The server has ended the session: the client reads the end of stream.
: ENDED ( -- ) 0 1 TAKE TFALSE ;
: WELCOMED ( -- ) ANSWER 0 T= WELCOME-KIND T= ;
: REFUSED ( n -- ) {: reason:n :}
   ANSWER 17 T= REFUSED-KIND T=
   IN 5 + c@ reason T= 1 BODY@ PROTOCOL T= 9 BODY@ PAGE-VERSION T= ;
\ A session of task's opened with a HELLO for op on name, its 101 read.
: OPEN ( ^n n n u8 str -- ) {: task:^n protocol:n version:n op:u8 name:str :}
   ['] SERVE-ONE task TASK:ACTIVATE
   CONNECT protocol version op name HELLO SWITCHED ;
: ATTACH ( ^n -- ) PROTOCOL PAGE-VERSION ATTACH-OP s" alpha" OPEN ;
\ PIN for id answered: its token.
: PINNED ( n -- n ) {: id:n :}
   PIN-KIND id REQUEST ANSWER 16 ROOT-BYTES + T= PINNED-KIND T=
   0 BODY@ id T= 8 BODY@ ;
\ The root record the last PINNED holds: its root page is its end.
: RECORD$ ( -- str ) IN 5 + 16 + ROOT-BYTES >str ;
: END@ ( -- n ) IN 5 + 16 + 32 + LE:U64@ ;

\ The record the last PINNED or GRANTED holds: its tree, generation and
\ end kept, its bytes in SAVED.
: KEEP ( -- )
   RECORD$ {: r:str :} r STR:DATA SAVED ROOT-BYTES BYTE-COPY
   r STR:DATA 16 + LE:U64@ REC-TREE !  r STR:DATA 24 + LE:U64@ REC-GEN !
   END@ REC-END ! ;
: SAVED$ ( -- str ) SAVED ROOT-BYTES >str ;
\ TURN for id granted: its token, its record kept.
: GRANTED ( n -- n ) {: id:n :}
   TURN-KIND id REQUEST ANSWER 16 ROOT-BYTES + T= GRANTED-KIND T=
   0 BODY@ id T= KEEP 8 BODY@ ;
\ The checksum of a root record and of a page of version 1, FNV-1a, of n
\ bytes at p.
: FNV ( ^u8 n -- n ) {: p:^u8 len:n :}
   $CBF29CE484222325 len 0 ?do p i + c@ xor $100000001B3 * loop ;
\ A sealed leaf of the kept tree at p for page id, its one entry the
\ leaf's key and value: a page of version 1, which a store still takes.
: LEAF ( n ^u8 -- ) {: id:n p:^u8 :}
   PAGE-BYTES 0 ?do 0 p i + c! loop
   PAGE-MAGIC p LE:U64! 1 p 8 + LE:U64! REC-TREE @ p 16 + LE:U64!
   id p 24 + LE:U64! 1 p 32 + LE:U64!
   LEAF-KEY p 40 + LE:U64! LEAF-VALUE p 48 + LE:U64!
   p PAGE-BYTES 8 - FNV p PAGE-BYTES 8 - + LE:U64! ;
\ PAGES-OUT's frame of count slots sent.
: SEND-PAGES-OUT ( n -- ) {: count:n :}
   PAGES-KIND >U8 PAGES-OUT c!  count PAGE-BYTES * 8 + PAGES-OUT 1 + LE:U32!
   CONN PAGES-OUT 13 count PAGE-BYTES * + >str TCP4:WRITE OK? ;
\ PAGES of count leaves from page id first; page bad, unless 0, has its
\ first byte changed after it was sealed.
: PAGES ( n n n -- ) {: first:n count:n bad:n :}
   first PAGES-OUT 5 + LE:U64!
   count 0 ?do first i + PAGES-OUT 13 + i PAGE-BYTES * + LEAF loop
   bad 0<> if
      PAGES-OUT 13 + bad first - PAGE-BYTES * + {: q:^u8 :} q c@ 1 xor >U8 q c!
   then
   count SEND-PAGES-OUT ;
\ COMMIT for id of a record of the kept tree at generation gen and root
\ page root, its checksum broken when bad.
: COMMIT-FRAME ( n n n bool -- ) {: id:n gen:n root:n bad:bool :}
   COMMIT-KIND 56 HEAD! id 0 FIELD!
   ROOT-MAGIC 8 FIELD! 1 16 FIELD! REC-TREE @ 24 FIELD!
   gen 32 FIELD! root 40 FIELD!
   OUT 13 + 40 FNV bad if 1 xor then 48 FIELD!
   61 SEND ;
\ COMMITTED for id: its generation.
: COMMITTED ( n -- n ) {: id:n :}
   ANSWER 16 T= COMMITTED-KIND T= 0 BODY@ id T= 8 BODY@ ;
: END-FRAME ( -- ) END-KIND 0 HEAD! 5 SEND ;

\ Bodies across more pages than one FETCH asks for, and plain values
\ at keys below 0, where a store holding bodies takes them.
: SEED ( -- )
   [: 20 1 do i 41 BODY-BYTES 4096 >str DB:PUT-BODY loop
      200 100 do i negate i 7 * DB:PUT loop ;] DB:WITH-TRANSACTION ;

\ This process's descriptors on alpha's pages file, read through
\ /proc/self/fd; one closed while the listing runs is not counted.
: FD-ENTRY ( str -- ) {: name:str :}
   s" /proc/self/fd" name FD-AT FS:JOIN-PATH {: n:n :}
   0 [: drop FD-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
   {: code:n :}
   code 0<> if drop exit then
   LINK swap >str s" /alpha/pages" STR:ENDS-WITH? if 1 FOUND +! then ;
: HELD-FDS ( -- n )
   0 FOUND ! s" /proc/self/fd" [: FD-ENTRY ;] FS-LIST:EACH FOUND @ ;
\ This process's mappings of the pages file, /proc/self/maps read whole.
: MAPPINGS ( -- n )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /proc/self/maps" v FS:READ-FILE+ TTRUE
   v VEC:BYTES PAGES$ STR:COUNT-SUB
   v VEC:DELETE ;

\ The create meets a pages file with no root, as a create cut short between
\ the two leaves it.
: CREATE-CASE ( -- )
   s" a create over a rootless pages file, its HELLO partly early" T-LABEL
   STORE-AT STORE-U @ >str FS:MAKE-DIR  PAGES$ 384 FS:CREATE-NEW FD>N OS-FILE:CLOSE
   ['] SERVE-EARLY FIRST-TASK TASK:ACTIVATE
   CONNECT PROTOCOL PAGE-VERSION CREATE-OP s" alpha" HELLO SWITCHED
   WELCOMED ENDED HANG-UP FIRST-TASK JOINED
   ROOT$ FS:EXISTS? TTRUE
   RAW PAGES$ ROOT$ ['] SEED DB:WITH-WRITER ;
\ PIN gives the root file's record; FETCH of FETCH-PAGES of its pages
\ gives the pages file's bytes. Answers the pin's token.
: FETCH-CASE ( -- n )
   s" PIN and FETCH of an attached store" T-LABEL
   7 PINNED {: token:n :}
   ROOT$ ROOT-FILE 64 FS:READ-ALL ROOT-BYTES T=
   RECORD$ ROOT-FILE ROOT-BYTES >str T$=
   END@ {: end:n :}
   end FETCH-PAGES > TTRUE
   FETCH-PAGES PAGE-BYTES * {: bytes:n :}
   8 token 1 FETCH-PAGES FETCH
   ANSWER bytes 8 + T= FETCHED-KIND T= 0 BODY@ 8 T=
   PAGES$ FILE FILE-CAP FS:READ-ALL end PAGE-BYTES * T=
   IN 13 + bytes >str FILE bytes >str STR:= TTRUE
   token ;
\ A second attach while the first is open is refused busy.
: BUSY-CASE ( -- )
   s" a second attach refused busy" T-LABEL
   CLIENT @ HELD !
   SECOND-TASK ATTACH BUSY-REASON REFUSED ENDED HANG-UP SECOND-TASK JOINED
   HELD @ CLIENT ! ;
\ UNPIN keeps the session; a FETCH of a token no pin holds then ends it.
: UNPIN-CASE ( n -- ) {: token:n :}
   s" UNPIN, then a FETCH of its token" T-LABEL
   UNPIN-KIND 7 REQUEST
   9 PINNED token T=
   UNPIN-KIND 9 REQUEST
   10 token 1 1 FETCH ENDED HANG-UP FIRST-TASK JOINED ;
\ The first connection ended: an attach is granted, and dropped while
\ pinned it gives back its pair's descriptor, maps and lock at once.
: DROP-CASE ( -- )
   s" granted once the first has ended; dropped while pinned" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   1 PINNED drop
   HB-TARGET-LINUX? if HELD-FDS 0 > TTRUE then
   HANG-UP FIRST-TASK JOINED
   HB-TARGET-LINUX? if HELD-FDS 0 T= MAPPINGS 0 T= then ;
: PAST-END-CASE ( -- )
   s" a FETCH past its pin's end" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   2 PINNED {: token:n :} END@ {: end:n :}
   3 token end 2 FETCH ENDED HANG-UP FIRST-TASK JOINED ;
\ The store's end lies past FETCH-PAGES pages (FETCH-CASE), so only the
\ count breaks the FETCH.
: FETCH-CAP-CASE ( -- )
   s" a FETCH of more than FETCH-PAGES pages" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   4 PINNED {: token:n :}
   5 token 1 FETCH-PAGES 1+ FETCH ENDED HANG-UP FIRST-TASK JOINED ;
: COMMIT-CASE ( -- )
   s" TURN, PAGES and COMMIT committed; a second TURN after END" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   11 GRANTED drop
   ROOT$ ROOT-FILE 64 FS:READ-ALL ROOT-BYTES T=  SAVED$ ROOT-FILE ROOT-BYTES >str T$=
   REC-END @ 1+ {: root:n :}  REC-GEN @ {: gen:n :}
   root 1 0 PAGES  12 gen 1+ root false COMMIT-FRAME
   12 COMMITTED gen 1+ T=
   END-FRAME
   13 GRANTED drop REC-GEN @ gen 1+ T= REC-END @ root T=
   END-FRAME HANG-UP FIRST-TASK JOINED
   s" a new attach reads the committed root" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   14 PINNED {: token:n :} KEEP REC-GEN @ gen 1+ T= REC-END @ root T=
   15 token root 1 FETCH ANSWER PAGE-BYTES 8 + T= FETCHED-KIND T=
   IN 13 + 40 + LE:U64@ LEAF-KEY T= IN 13 + 48 + LE:U64@ LEAF-VALUE T=
   HANG-UP FIRST-TASK JOINED ;
\ END after PAGES with no COMMIT: the last commit's record pinned, and the
\ pages file cut back to its end.
: ABORT-CASE ( -- )
   s" END without COMMIT leaves the last commit" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   21 GRANTED drop REC-END @ {: end:n :}
   end 1+ 3 0 PAGES END-FRAME
   22 PINNED drop RECORD$ SAVED$ T$=
   PAGES$ FILE FILE-CAP FS:READ-ALL end PAGE-BYTES * T=
   HANG-UP FIRST-TASK JOINED ;
\ A TURN granted while no pin holds the selected pair, then a PIN of it,
\ still held after END: the next TURN is granted.
: JOIN-CASE ( -- )
   s" a PIN joining the writer's pair, held past END; the next TURN" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   26 GRANTED drop 27 PINNED drop END-FRAME
   28 GRANTED drop END-FRAME HANG-UP FIRST-TASK JOINED ;
\ The test's own writer, on the store's files: it holds the writer lock
\ until UNLOCK is set.
: LOCK-HOLD ( -- )
   1 LOCKED ! begin UNLOCK @ 0= while 10 >MS TASK:SLEEP repeat ;
: LOCK-HOLDER ( -- )
   STORE [: [: LOCK-HOLD ;] DB:WRITE ;] DB:WITH-SESSION 0 TASK:RETURN ;
HB-TARGET-LINUX? [if]
\ The writer lock held, the session's collector, which takes the turn and
\ then the lock on its first pass, and the TURN wait; END cancels the TURN,
\ a PIN is answered, and once the lock is free a TURN is granted. The TURN
\ is sent once a thread is blocked in flock(2): the collector, holding the
\ turn, so the TURN's writer waits for the turn, where END's halt is
\ served. A writer that took the turn first would wait in flock(2), where
\ a halt waits for the lock, and the PIN would wait for the release.
: WAIT-CASE ( -- )
   s" END while the TURN waits behind the collector" T-LABEL
   PAGES$ ROOT$ STORE DB:CONFIGURE
   0 LOCKED ! 0 UNLOCK ! ['] LOCK-HOLDER LOCK-TASK TASK:ACTIVATE
   begin LOCKED @ 0= while 10 >MS TASK:SLEEP repeat
   FIRST-TASK ATTACH WELCOMED
   [: TEST-WAIT:FLOCK-BLOCKED 0<> ;] TEST-WAIT:POLL
   TURN-KIND 31 REQUEST END-FRAME
   32 PINNED drop
   1 UNLOCK ! LOCK-TASK JOINED
   \ Drops the map STORE keeps from its writer, which RELEASED would count.
   PAGES$ ROOT$ STORE DB:CONFIGURE
   33 GRANTED drop END-FRAME HANG-UP FIRST-TASK JOINED ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in, so nothing orders the TURN
\ after the collector's wait for the lock: the case is Linux's.
: WAIT-CASE ( -- ) ;
[then]
\ A session granted a TURN, its record kept.
: OPENED ( -- ) FIRST-TASK ATTACH WELCOMED 41 GRANTED drop ;
\ The session ended by the server; a new attach then pins the record the
\ ended one was granted.
: UNCHANGED ( -- )
   ENDED HANG-UP FIRST-TASK JOINED
   FIRST-TASK ATTACH WELCOMED 49 PINNED drop RECORD$ SAVED$ T$=
   HANG-UP FIRST-TASK JOINED ;
: CHECK-CASES ( -- )
   s" COMMIT with a bad checksum" T-LABEL
   OPENED REC-END @ 1+ 1 0 PAGES 42 REC-GEN @ 1+ REC-END @ 1+ true COMMIT-FRAME
   UNCHANGED
   s" COMMIT of a wrong generation" T-LABEL
   OPENED REC-END @ 1+ 1 0 PAGES 42 REC-GEN @ 2 + REC-END @ 1+ false COMMIT-FRAME
   UNCHANGED
   s" COMMIT of a root below the last page" T-LABEL
   OPENED REC-END @ 1+ 2 0 PAGES 42 REC-GEN @ 1+ REC-END @ 1+ false COMMIT-FRAME
   UNCHANGED
   s" PAGES with a page failing SEALED" T-LABEL
   OPENED REC-END @ 1+ 1 REC-END @ 1+ PAGES
   UNCHANGED
   s" PAGES of more than CHUNK-PAGES slots" T-LABEL
   OPENED REC-END @ 1+ MOST-PAGES 0 PAGES
   UNCHANGED ;
\ The session's end left no descriptor or map of the pages file, and a new
\ attach is granted a TURN at the record the ended one was granted.
: RELEASED ( -- )
   HB-TARGET-LINUX? if HELD-FDS 0 T= MAPPINGS 0 T= then
   FIRST-TASK ATTACH WELCOMED 71 PINNED drop RECORD$ SAVED$ T$=
   72 GRANTED drop END-FRAME HANG-UP FIRST-TASK JOINED ;
: HOLD-DROP-CASE ( -- )
   s" a connection dropped while holding gives back the turn, lock and pins" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   51 PINNED drop 52 GRANTED drop
   REC-END @ 1+ 1 0 PAGES
   HB-TARGET-LINUX? if HELD-FDS 0 > TTRUE then
   HANG-UP FIRST-TASK JOINED RELEASED ;
: PAGES-THROW-CASE ( -- )
   s" a throw in the writer during PAGES gives back the turn, lock and pins" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   61 PINNED drop 62 GRANTED drop
   REC-END @ {: end:n :}
   end 1+ CHUNK-PAGES 0 PAGES
   end CHUNK-PAGES + 1+ CHUNK-PAGES end CHUNK-PAGES 2 * + PAGES
   ENDED HANG-UP FIRST-TASK JOINED RELEASED ;
\ A session pinned and holding the turn, its task halted and killed as
\ HTTP:STOP does a connection's: before its client reads anything, the end
\ line, read under a capture of fd 2, names the halt, and RELEASED holds; the
\ halted session's client then reads the end of stream.
: HALT-CASE ( -- )
   s" a session's task halted gives back the turn, lock and pins at once" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   81 PINNED drop 82 GRANTED drop
   HB-TARGET-LINUX? if HELD-FDS 0 > TTRUE then
   DIR$ s" halt.log" LOG-AT FS:JOIN-PATH {: n:n :}
   LOG-AT n >str STDERR:CAPTURE
   [: FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL ;] [: STDERR:;CAPTURE ;] finally
   LOG-AT n >str FILE FILE-CAP FS:READ-ALL {: len:n :}
   FILE len >str s" ended by a halt of its task" STR:COUNT-SUB 1 T=
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !
   ENDED HANG-UP ;
\ FETCHes a client sends at once, their answers, 1 MiB, more than its
\ socket holds.
16 constant UNREAD-FETCHES
\ The answer bytes the client's socket holds unread.
: UNREAD ( -- n )
   CONN TCP4:UNREAD MATCH TCP4:queue-result
      queued OF BLEN>N ENDOF
      failed OF drop s" the socket's unread bytes could not be asked" STOP ENDOF
   ;MATCH ;
\ Whether some have come and 20 ms bring no more: the server's send waits
\ for room.
: STALLED? ( -- bool )
   UNREAD {: had:n :} 20 >MS TASK:SLEEP  had 0 > UNREAD had = and ;
\ A pinned session whose client sends UNREAD-FETCHES FETCHes and reads
\ none of their answers, its task halted and killed once its send waits for
\ room, ends, so KILL returns, and RELEASED holds.
: UNREAD-HALT-CASE ( -- )
   s" a halt ends a session whose client reads none of its FETCHED" T-LABEL
   FIRST-TASK ATTACH WELCOMED
   83 PINNED {: token:n :} KEEP
   UNREAD-FETCHES 0 do 84 i + token 1 FETCH-PAGES FETCH loop
   [: STALLED? ;] TEST-WAIT:POLL
   FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !  HANG-UP ;
\ A SERVE-STOPPABLE session on FIRST-TASK attached, the stop not yet asked.
: ATTACH-STOPPABLE ( -- )
   0 STOP-ASKED !
   ['] SERVE-STOPPABLE FIRST-TASK TASK:ACTIVATE
   CONNECT PROTOCOL PAGE-VERSION ATTACH-OP s" alpha" HELLO SWITCHED WELCOMED ;
\ The stop asked, and FIRST-TASK woken as HTTP:STOP's WAKE-LIVE wakes a
\ connection's task.
: STOP-WAKE ( -- ) 1 STOP-ASKED !  FIRST-TASK dup TASK:WAKE TASK:QUEUE-WAKE ;
\ The path of the log file name in the directory of stores.
: LOG$ ( str -- str ) {: name:str :} DIR$ name LOG-AT FS:JOIN-PATH LOG-AT swap >str ;
\ How often the text occurs in the log file at path.
: LOGGED ( str str -- n ) {: path:str text:str :}
   path FILE FILE-CAP FS:READ-ALL {: len:n :} FILE len >str text STR:COUNT-SUB ;
\ A wait for FIRST-TASK's end of at most five seconds, a ceiling under
\ HTTP:STOP's 10 s grace, after which only its halt would end a session
\ that did not end by itself.
: DONE-SOON ( -- )
   mono-ns {: t0:n :}
   begin FIRST-TASK TASK:DONE? 0= mono-ns t0 - 5000000000 < and while
      1 >MS TASK:SLEEP
   repeat ;
: STOPPED-SOON ( -- ) STOP-WAKE DONE-SOON ;
\ An idle pinned session, woken with its stopping test true, ends by
\ itself within STOPPED-SOON's ceiling (it is halted only if it has not),
\ its end line at info, and RELEASED holds; its client then reads the end
\ of stream.
: STOP-CASE ( -- )
   s" an idle pinned session ends at the server's stop at once" T-LABEL
   ATTACH-STOPPABLE 91 PINNED drop KEEP
   HB-TARGET-LINUX? if HELD-FDS 0 > TTRUE then
   s" stop.log" LOG$ STDERR:CAPTURE
   ['] STOPPED-SOON [: STDERR:;CAPTURE ;] finally
   FIRST-TASK TASK:DONE? dup TTRUE
   if FIRST-TASK JOINED else FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL then
   s" stop.log" LOG$ s" info served-store: session end, store alpha" LOGGED 1 T=
   s" stop.log" LOG$ s" , ended at the server's stop" LOGGED 1 T=
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !
   ENDED HANG-UP ;
\ Waits for the server's debug line holding text in the log file at path.
: LINE-READ ( str str -- ) {: path:str text:str :}
   [: path text LOGGED 0<> ;] TEST-WAIT:POLL ;
\ The server's debug line for a wake of alpha's session that leaves it
\ serving, read in the log file at path.
: WOKEN-READ ( str -- )
   s" woken with a writer in flight, store alpha" LINE-READ ;
\ A session holding the turn, woken with its stopping test true, logs at
\ debug that it serves on, once it has taken the wake with no frame in
\ flight, and does (a PIN sent after that line is answered) until halted
\ and killed as in HALT-CASE, then logs the halt, and RELEASED holds.
: HOLD-STOP-CASE ( -- )
   s" a session holding the turn serves on past the server's stop until halted" T-LABEL
   ATTACH-STOPPABLE 101 PINNED drop 102 GRANTED drop
   s" hold-stop.log" LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!  STOP-WAKE  s" hold-stop.log" LOG$ WOKEN-READ
      s" hold-stop.log" LOG$ s" woken with a writer in flight, store alpha" LOGGED 1 T=
      103 PINNED drop FIRST-TASK TASK:DONE? TFALSE
      FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL ;]
   [: LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally
   s" hold-stop.log" LOG$ s" ended by a halt of its task" LOGGED 1 T=
   s" hold-stop.log" LOG$ s" server's stop" LOGGED 0 T=
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !
   ENDED HANG-UP ;
\ A stop's wake that comes while a frame is in flight, once the server's
\ debug line says its first two bytes are read, and before the rest is
\ sent, finds the session past a frame's start, so it ends none, whether
\ taken while the rest is awaited or dropped as AIO's WAKE-WAIT drops one
\ that comes in the pass that finds bytes; once that PIN is answered the
\ session, QUIET?, asks its stopping test again and ends within
\ DONE-SOON's ceiling, at the server's stop, with no second wake; RELEASED
\ holds.
: STOP-FRAME-CASE ( -- )
   s" a stop's wake during a frame ends the idle session once it is served" T-LABEL
   ATTACH-STOPPABLE 111 PINNED drop
   PIN-KIND 8 HEAD! 112 0 FIELD!
   s" stop-frame.log" LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!  CONN OUT 2 >str TCP4:WRITE OK?
      s" stop-frame.log" LOG$ s" frame head partly read, store alpha, 2 of 5" LINE-READ
      s" stop-frame.log" LOG$ s" frame head partly read, store alpha, 2 of 5" LOGGED 1 T=
      STOP-WAKE  CONN OUT 2 + 11 >str TCP4:WRITE OK?
      ANSWER 16 ROOT-BYTES + T= PINNED-KIND T= 0 BODY@ 112 T=
      DONE-SOON ;] [: LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally
   FIRST-TASK TASK:DONE? dup TTRUE
   if FIRST-TASK JOINED else FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL then
   s" stop-frame.log" LOG$ s" , ended at the server's stop" LOGGED 1 T=
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !
   ENDED HANG-UP ;
: REFUSED-CASE ( n n u8 str n -- ) {: protocol:n version:n op:u8 name:str reason:n :}
   FIRST-TASK protocol version op name OPEN
   reason REFUSED ENDED HANG-UP FIRST-TASK JOINED ;
\ A HELLO of protocol and page version whose body is those numbers alone.
: NUMBERS-HELLO ( n n -- ) {: protocol:n version:n :}
   HELLO-KIND 16 HEAD! protocol 0 FIELD! version 8 FIELD! 21 SEND ;
\ An attach by a client of an earlier protocol on page version version.
: EARLIER ( n n -- ) {: protocol:n version:n :}
   protocol version ATTACH-OP s" alpha" MISMATCH-REASON REFUSED-CASE ;
: REFUSALS ( -- )
   s" earlier protocols refused: 1 and 2 on page version 1, 4 on 2" T-LABEL
   1 1 EARLIER  2 1 EARLIER  4 2 EARLIER
   s" another protocol refused" T-LABEL
   PROTOCOL 1+ PAGE-VERSION ATTACH-OP s" alpha" MISMATCH-REASON REFUSED-CASE
   s" another protocol's HELLO of a length no HELLO of this one has refused" T-LABEL
   ['] SERVE-ONE FIRST-TASK TASK:ACTIVATE
   CONNECT PROTOCOL 1+ PAGE-VERSION NUMBERS-HELLO SWITCHED
   MISMATCH-REASON REFUSED ENDED HANG-UP FIRST-TASK JOINED
   s" another page version refused" T-LABEL
   PROTOCOL PAGE-VERSION 1+ ATTACH-OP s" alpha" MISMATCH-REASON REFUSED-CASE
   s" a bad name refused" T-LABEL
   PROTOCOL PAGE-VERSION ATTACH-OP s" Bad_Name" NAME-REASON REFUSED-CASE ;

variable MAPS-TAKEN   \ the test's task holds MAP-GATE
variable ANSWERED     \ the request a hold waits for is answered
\ The server's line for a session's wait for another's release (DB's
\ LOCK-STORE), of store rho.
: RELEASE-WAIT$ ( -- str ) s" waiting for a release, store rho" ;
\ LOCK-TASK's body: MAP-GATE held until release.log holds RELEASE-WAIT$
\ or ANSWERED is set.
: MAPS-HOLD ( -- )
   MAP-GATE TASK:GET  1 MAPS-TAKEN !
   [: s" release.log" LOG$ RELEASE-WAIT$ LOGGED 0<> ANSWERED @ 0<> or ;]
   TEST-WAIT:POLL
   MAP-GATE TASK:RELEASE  0 TASK:RETURN ;
\ An attach session of rho ended by its client's end of stream, which then
\ reads the server's end, while the test holds MAP-GATE: the release,
\ listed as releasing, waits for MAP-GATE with the store's flock held. An
\ attach of rho made then waits for that release, logging the wait, and is
\ granted once the hold ends at that line. A server that refused it busy
\ instead would end the hold by its answer and fail the case.
: RELEASE-CASE ( -- )
   s" an attach at once after a session's end waits for its release" T-LABEL
   FIRST-TASK PROTOCOL PAGE-VERSION CREATE-OP s" rho" OPEN WELCOMED ENDED HANG-UP
   FIRST-TASK JOINED
   FIRST-TASK PROTOCOL PAGE-VERSION ATTACH-OP s" rho" OPEN WELCOMED
   0 MAPS-TAKEN !  0 ANSWERED !
   s" release.log" LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!
      ['] MAPS-HOLD LOCK-TASK TASK:ACTIVATE
      MAPS-TAKEN 1 LOCK-TASK TEST-WAIT:FOR-CELL
      CONN TCP4:SENDING TCP4:SHUTDOWN OK?  ENDED HANG-UP
      SECOND-TASK PROTOCOL PAGE-VERSION ATTACH-OP s" rho" OPEN
      ANSWER ;]
   [: 1 ANSWERED !  LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally
   {: kind:n len:n :}
   LOCK-TASK JOINED  FIRST-TASK JOINED
   kind WELCOME-KIND T= len 0 T=
   s" release.log" LOG$ RELEASE-WAIT$ LOGGED 1 T=
   HANG-UP SECOND-TASK JOINED ;

\ ---- DB:ATTACH, DB:DETACH and DB:CREATE-SERVED against DB:SERVE ----
\ The client's route, cache directory and bearer token, and its stores.
TYPED-VARIABLE ROUTE DB:route
create CACHE-DIR PATH-CAP allot
variable CACHE-DIR-U
create BETA-DIR PATH-CAP allot
create BETA-PAGES PATH-CAP allot
variable BETA-PAGES-U
create BETA-ROOT PATH-CAP allot
variable BETA-ROOT-U
create LOCAL-PAGES PATH-CAP allot
variable LOCAL-PAGES-U
create LOCAL-ROOT PATH-CAP allot
variable LOCAL-ROOT-U
create REQUEST-HEAD 4096 allot
variable REQUEST-U
create READ-OUT 8192 allot
TYPED-VARIABLE SERVED DB:database
TYPED-VARIABLE OTHER DB:database
TYPED-VARIABLE LOCAL DB:database
TYPED-VARIABLE HOLDER DB:database
1048576 TASK:TASK CLIENT-TASK
: CACHE-DIR$ ( -- str ) CACHE-DIR CACHE-DIR-U @ >str ;
: BETA-PAGES$ ( -- str ) BETA-PAGES BETA-PAGES-U @ >str ;
: BETA-ROOT$ ( -- str ) BETA-ROOT BETA-ROOT-U @ >str ;
: LOCAL-PAGES$ ( -- str ) LOCAL-PAGES LOCAL-PAGES-U @ >str ;
: LOCAL-ROOT$ ( -- str ) LOCAL-ROOT LOCAL-ROOT-U @ >str ;
: TOKEN$ ( -- str ) s" test-token-1" ;
HB-TARGET-WINDOWS? 0= [if] : OWN-UID ( -- n ) PROCESS:EUID ; [then]
\ Windows has no user ids, so CASES runs no client case there.
HB-TARGET-WINDOWS? [if] : OWN-UID ( -- n ) 0 ; [then]
\ The route at path on the socket named, served by uid.
: ROUTE! ( str n str ^DB:route -- ) {: socket:str uid:n path:str at:^DB:route :}
   socket at DB-ROUTE:SOCKET !  uid at DB-ROUTE:UID !  path at DB-ROUTE:PATH ! ;
\ The route to the listener's socket, the cache directory and the paths of
\ store beta and of the local store the oracle runs on beside it.
: CLIENT-SETUP ( -- )
   SOCK$ OWN-UID s" /client-store" ROUTE ROUTE!
   DIR$ s" cache" CACHE-DIR FS:JOIN-PATH CACHE-DIR-U !  CACHE-DIR$ FS:MAKE-DIR
   DIR$ s" beta" BETA-DIR FS:JOIN-PATH {: n:n :}
   BETA-DIR n >str s" pages" BETA-PAGES FS:JOIN-PATH BETA-PAGES-U !
   BETA-DIR n >str s" root" BETA-ROOT FS:JOIN-PATH BETA-ROOT-U !
   DIR$ s" local-pages" LOCAL-PAGES FS:JOIN-PATH LOCAL-PAGES-U !
   DIR$ s" local-root" LOCAL-ROOT FS:JOIN-PATH LOCAL-ROOT-U ! ;

\ The upgrade's request head read a byte at a time through its blank line,
\ as an HTTP server reads it before it hands the connection over.
: READ-REQUEST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   0 begin
      dup REQUEST-HEAD + {: at:^u8 :}
      conn at 1 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
      MATCH TCP4:read-result
         data OF drop ENDOF
         closed OF drop s" the upgrade's request ended early" STOP ENDOF
         failed OF drop s" the upgrade's request could not be read" STOP ENDOF
      ;MATCH
      1+ dup 4 >= if REQUEST-HEAD over + 4 - 4 >str S\" \r\n\r\n" STR:= else false then
   until REQUEST-U ! ;
: REQUEST$ ( -- str ) REQUEST-HEAD REQUEST-U @ >str ;
\ A session's task as Zen's route runs one: the request read, then DB:SERVE.
: SERVE-HTTP ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn s" " DIR$ [: false ;] DB:SERVE 0 TASK:RETURN ;
\ The client's line for DETACH's wait for the server's end (DB's
\ AWAIT-READER).
: END-WAIT$ ( -- str ) s" awaiting the server's end, store " ;
\ As SERVE-HTTP, its stopping test holding the session at each frame's
\ start until held.log holds END-WAIT$ or ANSWERED is set: the session
\ reads its client's end of stream only once DETACH waits for it, or once
\ the request made after DETACH is answered.
: SERVE-HTTP-HELD ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn s" " DIR$
   [: [: s" held.log" LOG$ END-WAIT$ LOGGED 0<> ANSWERED @ 0<> or ;] TEST-WAIT:POLL
      false ;] DB:SERVE 0 TASK:RETURN ;
: WRITE-ALL ( TCP4:connection str -- ) TCP4:WRITE OK? ;
\ A server of another kind: its answer to the upgrade a 403.
: SERVE-FORBIDDEN ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn S\" HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n" WRITE-ALL
   conn TCP4:CLOSE OK? 0 TASK:RETURN ;
\ A route that closes the connection without answering the upgrade.
: SERVE-CLOSED ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn TCP4:CLOSE OK? 0 TASK:RETURN ;
\ A server of protocol 2: the upgrade granted, then HELLO for beta refused
\ as a mismatch, naming protocol 2 on page version 1.
: SERVE-MISMATCH ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn RESPONSE$ WRITE-ALL
   conn READ-OUT 27 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop ENDOF
      closed OF drop s" no HELLO came" STOP ENDOF
      failed OF drop s" HELLO could not be read" STOP ENDOF
   ;MATCH
   READ-OUT c@ HELLO-KIND T=  READ-OUT 13 + LE:U64@ PAGE-VERSION T=
   REFUSED-KIND >U8 READ-OUT c!  17 READ-OUT 1 + LE:U32!  MISMATCH-REASON >U8 READ-OUT 5 + c!
   2 READ-OUT 6 + LE:U64!  1 READ-OUT 14 + LE:U64!
   conn READ-OUT 22 >str WRITE-ALL
   conn TCP4:CLOSE OK? 0 TASK:RETURN ;

\ A server that accepts and reads its connection to the end, counting the
\ bytes in COUNTED.
variable COUNTED
: SERVE-COUNTED ( -- )
   ACCEPTED {: conn:TCP4:connection :}
   0 COUNTED !
   begin
      conn READ-OUT 1 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
      MATCH TCP4:read-result
         data OF drop 1 COUNTED +! false ENDOF
         closed OF drop true ENDOF
         failed OF drop s" the counted read failed" STOP ENDOF
      ;MATCH
   until
   conn TCP4:CLOSE OK? 0 TASK:RETURN ;
\ The route to the listener's socket stating a uid other than this
\ process's, and the rejection it meets, built in SAID.
TYPED-VARIABLE STRANGER DB:route
create SAID 512 allot
variable SAID-U
: SAID+ ( str -- ) {: s:str :}
   s STR:DATA SAID SAID-U @ + s STR:LEN BYTE-COPY s STR:LEN SAID-U +! ;
\ The code is E-PEER stating that the socket is this process's, not
\ the stated uid's, and the server read no byte before the end.
: STRANGER-SAID ( n -- ) {: code:n :}
   code REASON:TEXT$ {: text:str :}
   0 SAID-U !
   s" the served store's socket " SAID+  SOCK$ SAID+
   s"  is served by uid " SAID+  OWN-UID FMT:INT$ SAID+
   s" , not the route's uid " SAID+  OWN-UID 1+ FMT:INT$ SAID+
   s" : nothing was sent; state the uid the server runs as, or stop the process that bound the socket"
   SAID+
   code DB:E-PEER T=  text SAID SAID-U @ >str T$=
   FIRST-TASK JOINED  COUNTED @ 0 T= ;

\ ---- the oracle: db-property-test's random operations, through sessions --
384 constant HALF
HALF 2 * constant WIDTH
32 constant TRANSACTIONS
32 constant STEPS
create LIVE WIDTH 2 * cells allot
create TRIAL WIDTH 2 * cells allot
create FROZEN WIDTH 2 * cells allot
variable DIGEST       \ every answer the store gave, mixed
CAST: MODEL-CELL ( ^u8 -- ^n )
: MIX ( n -- ) DIGEST @ xor $100000001B3 * DIGEST ! ;
: CHECK ( bool -- ) TTRUE ;
: SAME-BIT? ( bool bool -- bool ) if else 0= then ;
: COPY ( ^u8 ^u8 -- ) {: src:^ dest:^ :}
   WIDTH 2 * 0 do src i cells + MODEL-CELL @ dest i cells + MODEL-CELL ! loop ;
\ A model of no key.
: CLEAR-MODEL ( ^u8 -- ) {: model:^ :}
   WIDTH 2 * 0 do 0 model i cells + MODEL-CELL ! loop ;
: KEY ( n -- n ) HALF - ;
: CELL@ ( ^u8 n -- ^n ) HALF + 2 * cells + MODEL-CELL ;
: SET ( ^u8 n n bool -- ) {: model:^ key:n value:n present:bool :}
   model key CELL@ {: at:^n :}
   present if 1 else 0 then at ! value at cell+ ! ;
: POINT ( ^u8 n -- ) {: model:^ key:n :}
   model key CELL@ {: at:^n :}
   key DB:GET {: value:n present:bool :}
   present at @ 0<> SAME-BIT? CHECK  present bool>n MIX
   present if value MIX value at cell+ @ = CHECK then ;
: NEXT-KEY ( ^u8 n n -- n ) {: model:^ lo:n hi:n :}
   lo begin dup hi < while dup model swap CELL@ @ 0<> if exit then 1+ repeat ;
: MATCH-ENTRY ( ^u8 n n n n -- ^u8 n n ) {: model:^ next:n hi:n observed:n value:n :}
   model next hi NEXT-KEY {: expected:n :}
   observed MIX value MIX
   expected hi < observed expected = and CHECK
   model expected CELL@ cell+ @ value = CHECK
   model expected 1+ hi ;
: CHECK-RANGE ( ^u8 n n -- ) {: model:^ lo:n hi:n :}
   model lo hi lo hi ['] MATCH-ENTRY DB:RANGE
   NEXT-KEY hi >= CHECK ;
: CHECK-SEEK ( ^u8 n n -- ) {: model:^ lo:n hi:n :}
   model lo hi NEXT-KEY {: expect:n :}
   lo hi DB:SEEK {: key:n value:n present:bool :}
   expect hi < present SAME-BIT? CHECK
   present if key MIX value MIX key expect = CHECK model expect CELL@ cell+ @ value = CHECK then ;
: CHECK-ALL ( ^u8 -- ) {: model:^ :}
   DB:VERIFY  DB:COMMITS MIX
   model HALF negate HALF $8000000000000000 $7FFFFFFFFFFFFFFF
   ['] MATCH-ENTRY DB:RANGE NEXT-KEY HALF = CHECK
   $7FFFFFFFFFFFFFFF DB:GET 0= CHECK drop
   WIDTH 0 do model i KEY POINT loop
   model HALF HALF CHECK-SEEK
   model HALF HALF 1- CHECK-RANGE ;
: DRAW-KEY ( -- n ) WIDTH PROP:RND% KEY ;
\ Values are at most 0: the run's store takes bodies after it (PUT-BODIES),
\ and a store holding bodies reads a value above 0 at a key above 0 as a
\ body's position.
: DRAW-VALUE ( -- n ) 32769 PROP:RND% negate ;
: PUT-ONE ( n n -- ) {: key:n value:n :}
   key value DB:PUT TRIAL key value true SET TRIAL key POINT ;
: DEL-ONE ( n -- ) {: key:n :}
   key DB:DELETE dup bool>n MIX TRIAL key CELL@ @ 0<> SAME-BIT? CHECK
   TRIAL key 0 false SET TRIAL key POINT ;
: RANGE-ONE ( -- )
   DRAW-KEY DRAW-KEY {: a:n b:n :}
   a b min {: lo:n :} a b max 1+ {: hi:n :}
   TRIAL lo hi CHECK-RANGE TRIAL lo hi CHECK-SEEK ;
: EDIT ( -- )
   DRAW-KEY {: key:n :}
   5 PROP:RND% {: op:n :}
   op 2 < if key DRAW-VALUE PUT-ONE exit then
   op 2 = if key DEL-ONE exit then
   op 3 = if TRIAL key POINT exit then RANGE-ONE ;
: SNAP-CHECK ( ^DB:session ^u8 -- ) {: st:^DB:session model:^ :}
   st [: model CHECK-ALL ;] DB:SNAPSHOT ;
: INITIAL ( ^DB:session -- ) {: st:^DB:session :}
   st [: WIDTH 0 do i 1 and 0= if i KEY i 31 mod negate PUT-ONE then loop ;] DB:UPDATE
   TRIAL LIVE COPY  st LIVE SNAP-CHECK ;
\ One transaction of STEPS edits in DB:WRITE, committed or, one time in
\ three, aborted.
: TRANSACT ( ^DB:session -- ) {: st:^DB:session :}
   LIVE TRIAL COPY
   3 PROP:RND% 0= {: abort:bool :}
   st [: DB:TX-BEGIN
      STEPS 0 do EDIT loop TRIAL CHECK-ALL DB:CHANGED? bool>n MIX
      abort if DB:TX-ABORT else DB:COMMIT then ;] DB:WRITE
   abort 0= if TRIAL LIVE COPY then
   st LIVE SNAP-CHECK ;
: PERMUTE ( -- n n )
   WIDTH PROP:RND% 4 PROP:RND%
   dup 0= if drop 1 exit then
   dup 1 = if drop 5 exit then
   2 = if 7 else 11 then ;
: DRAIN ( ^DB:session -- ) {: st:^DB:session :}
   LIVE TRIAL COPY  PERMUTE {: start:n stride:n :}
   st [: WIDTH 0 do start i stride * + WIDTH mod KEY DEL-ONE loop ;] DB:UPDATE
   TRIAL LIVE COPY  st LIVE SNAP-CHECK ;
: REFILL ( ^DB:session -- ) {: st:^DB:session :}
   LIVE TRIAL COPY  PERMUTE {: start:n stride:n :}
   st [: WIDTH 0 do start i stride * + WIDTH mod KEY DRAW-VALUE PUT-ONE loop ;] DB:UPDATE
   TRIAL LIVE COPY  st LIVE SNAP-CHECK ;
\ Commits enough to make a collection worth its copy.
: CHURN ( ^DB:session -- ) {: st:^DB:session :}
   LIVE TRIAL COPY
   96 0 do st [: 16 0 do DRAW-KEY DRAW-VALUE PUT-ONE loop ;] DB:UPDATE loop
   TRIAL LIVE COPY ;
\ The selected pair's token the root file names: 0 for a root record.
: ROOT-TOKEN ( str -- n ) {: root:str :}
   root ROOT-FILE 64 FS:READ-ALL 32 = if ROOT-FILE 8 + LE:U64@ else 0 then ;
\ A collection has cut over from the pair at token.
: WAIT-CUTOVER ( str n -- ) {: root:str token:n :}
   [: root ROOT-TOKEN token <> ;] TEST-WAIT:POLL ;
\ A snapshot pinned with one key read, then commits while it is held, and
\ a collector started on the store's files through gc, after them, which
\ cuts over: the snapshot's view stays the pinned one, read after the
\ cutover, its pages fetched then on a served store.
: GC-FROZEN ( ^DB:database ^DB:database str -- )
   {: db:^DB:database gc:^DB:database root:str :}
   root ROOT-TOKEN {: before:n :}
   FROZEN 0 POINT
   db [: CHURN ;] DB:WITH-SESSION
   gc DB:START-GC
   [: root before WAIT-CUTOVER FROZEN CHECK-ALL ;] [: gc DB:STOP-GC ;] finally ;
\ The bodies the nine verbs read: three, across pages and FETCH blocks.
: BODY-BYTE ( n n -- u8 ) 7 * + 255 and >U8 ;
: BODY-FILL ( n n -- ) {: key:n size:n :}
   size 0 ?do key i BODY-BYTE BODY-BYTES i + c! loop ;
: BODY-SIZE ( n -- n ) dup 1001 = if drop 100 exit then 1002 = if 700 else 4000 then ;
: PUT-BODIES ( ^DB:session -- ) {: st:^DB:session :}
   st [: 1004 1001 do i i BODY-SIZE BODY-FILL i 3 BODY-BYTES i BODY-SIZE >str DB:PUT-BODY loop ;]
   DB:UPDATE ;
: RANGE-BYTES ( n n str -- n n ) {: key:n at:n s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ dup MIX key at i + BODY-BYTE = CHECK loop
   key at s STR:LEN + ;
: CHECK-BODY ( n -- ) {: key:n :}
   key DB:GET CHECK {: pos:n :}
   key pos DB:BODY-INFO {: kind:n size:n :}
   kind MIX size MIX  kind 3 = CHECK  size key BODY-SIZE = CHECK
   key pos READ-OUT 8192 DB:READ-BODY 2drop
   size 0 ?do READ-OUT i + c@ key i BODY-BYTE = CHECK loop
   key 50 key pos 50 size 60 - ['] RANGE-BYTES DB:BODY-RANGE 2drop ;
: CHECK-BODIES ( ^DB:session -- ) {: st:^DB:session :}
   st [: 1004 1001 do i CHECK-BODY loop ;] DB:SNAPSHOT ;
\ The whole run on db, whose store holds nothing, gc a local database on
\ its files: the digest of every answer it gave.
: PROPERTY ( ^DB:database ^DB:database str -- n )
   {: db:^DB:database gc:^DB:database root:str :}
   0 DIGEST !  PROP:DEFAULT-SEED TRANSACTIONS PROP:RUN-RESET
   LIVE CLEAR-MODEL TRIAL CLEAR-MODEL FROZEN CLEAR-MODEL
   db [: INITIAL ;] DB:WITH-SESSION
   TRANSACTIONS 0 do db [: TRANSACT ;] DB:WITH-SESSION loop
   db [: DRAIN ;] DB:WITH-SESSION  db [: REFILL ;] DB:WITH-SESSION
   LIVE FROZEN COPY
   db [: [: db gc root GC-FROZEN ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   db [: LIVE SNAP-CHECK ;] DB:WITH-SESSION
   db [: PUT-BODIES ;] DB:WITH-SESSION  db [: CHECK-BODIES ;] DB:WITH-SESSION
   DIGEST @ ;

\ ---- the cases ----
: CACHE-ENTRY ( str -- ) {: name:str :}
   s" /proc/self/fd" name FD-AT FS:JOIN-PATH {: n:n :}
   0 [: drop FD-AT n >str LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
   {: code:n :}
   code 0<> if drop exit then
   LINK swap >str s" /cache/" STR:COUNT-SUB 0<> if 1 FOUND +! then ;
\ This process's descriptors on files of the cache directory.
: CACHE-FDS ( -- n )
   0 FOUND ! s" /proc/self/fd" [: CACHE-ENTRY ;] FS-LIST:EACH FOUND @ ;
\ Routes no server is reached by: to a socket absent from the test's
\ directory, with paths that would split the upgrade's request line, and
\ with sockets no unix address holds.
TYPED-VARIABLE ABSENT DB:route
create ABSENT-AT PATH-CAP allot
variable ABSENT-U
: ABSENT$ ( -- str ) ABSENT-AT ABSENT-U @ >str ;
\ 200 bytes, past every target's sun_path.
create LONG-AT 200 allot
: LONG$ ( -- str )
   200 0 ?do [char] a LONG-AT i + c! loop  [char] / LONG-AT c!  LONG-AT 200 >str ;
: ROUTE-CASES ( -- )
   SOCK-DIR$ s" absent" ABSENT-AT FS:JOIN-PATH ABSENT-U !
   s" a route to an absent socket is E-SESSION naming the socket" T-LABEL
   ABSENT$ OWN-UID s" /client-store" ABSENT ROUTE!
   [: ABSENT s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch {: code:n :}
   code DB:E-SESSION T=
   0 SAID-U !  s" the served store's socket " SAID+  ABSENT$ SAID+
   s"  could not be connected" SAID+
   code REASON:TEXT$ SAID SAID-U @ >str STR:COUNT-SUB 1 T=
   s" an ATTACH whose route path holds a CR is E-ROUTE, nothing connected" T-LABEL
   ABSENT$ OWN-UID S\" /client-store\r" ABSENT ROUTE!
   [: ABSENT s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] DB:E-ROUTE TTHROWSQ
   s" a CREATE-SERVED whose route path lacks its leading '/' is E-ROUTE" T-LABEL
   ABSENT$ OWN-UID s" client-store" ABSENT ROUTE!
   [: ABSENT s" beta" TOKEN$ DB:CREATE-SERVED ;] DB:E-ROUTE TTHROWSQ
   s" an ATTACH whose route socket is relative is E-ROUTE, nothing connected" T-LABEL
   s" zen.sock" OWN-UID s" /client-store" ABSENT ROUTE!
   [: ABSENT s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] DB:E-ROUTE TTHROWSQ
   s" an ATTACH whose route socket is 200 bytes is E-ROUTE, nothing connected" T-LABEL
   LONG$ OWN-UID s" /client-store" ABSENT ROUTE!
   [: ABSENT s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] DB:E-ROUTE TTHROWSQ
   s" a CREATE-SERVED whose route socket is empty is E-ROUTE, nothing connected" T-LABEL
   s" " OWN-UID s" /client-store" ABSENT ROUTE!
   [: ABSENT s" beta" TOKEN$ DB:CREATE-SERVED ;] DB:E-ROUTE TTHROWSQ ;
: ATTACH-AS ( ^n ^DB:database -- bool ) {: task:^n db:^DB:database :}
   ['] SERVE-HTTP task TASK:ACTIVATE
   ROUTE s" beta" CACHE-DIR$ TOKEN$ db DB:ATTACH ;
: CREATE-SERVED-CASE ( -- )
   s" CREATE-SERVED makes beta, its upgrade bearing the token" T-LABEL
   ['] SERVE-HTTP FIRST-TASK TASK:ACTIVATE
   ROUTE s" beta" TOKEN$ DB:CREATE-SERVED FIRST-TASK JOINED
   BETA-ROOT$ FS:EXISTS? TTRUE
   REQUEST$ s" GET /client-store HTTP/1.1" STR:STARTS-WITH? TTRUE
   REQUEST$ S\" \r\nHost: localhost\r\n" STR:COUNT-SUB 1 T=
   REQUEST$ S\" \r\nAuthorization: Bearer test-token-1\r\n" STR:COUNT-SUB 1 T=
   REQUEST$ S\" \r\nUpgrade: habu-db\r\n" STR:COUNT-SUB 1 T=
   s" a second CREATE-SERVED of beta" T-LABEL
   ['] SERVE-HTTP FIRST-TASK TASK:ACTIVATE
   [: ROUTE s" beta" TOKEN$ DB:CREATE-SERVED ;] DB:E-STORE-NAME TTHROWSQ
   FIRST-TASK JOINED
   s" a bad name, rejected before connecting" T-LABEL
   [: ROUTE s" Beta" TOKEN$ DB:CREATE-SERVED ;] DB:E-STORE-NAME TTHROWSQ
   s" an ATTACH whose route states another uid" T-LABEL
   ['] SERVE-COUNTED FIRST-TASK TASK:ACTIVATE
   [: STRANGER s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch STRANGER-SAID
   s" a CREATE-SERVED whose route states another uid" T-LABEL
   ['] SERVE-COUNTED FIRST-TASK TASK:ACTIVATE
   [: STRANGER s" beta" TOKEN$ DB:CREATE-SERVED ;] catch STRANGER-SAID
   s" a DROP-SERVED whose route states another uid" T-LABEL
   ['] SERVE-COUNTED FIRST-TASK TASK:ACTIVATE
   [: STRANGER s" beta" TOKEN$ DB:DROP-SERVED ;] catch STRANGER-SAID ;
\ The oracle's run on a local store and on beta through DB:ATTACH: both
\ agree with the oracle, and the digests of every answer are equal.
: ORACLE-CASE ( -- )
   s" the oracle's run on a local store" T-LABEL
   RAW [: LOCAL-PAGES$ LOCAL-ROOT$ DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
   LOCAL-PAGES$ LOCAL-ROOT$ LOCAL DB:CONFIGURE
   LOCAL LOCAL LOCAL-ROOT$ PROPERTY {: local:n :}
   s" the oracle's run on beta, attached" T-LABEL
   FIRST-TASK SERVED ATTACH-AS TTRUE
   BETA-PAGES$ BETA-ROOT$ HOLDER DB:CONFIGURE
   SERVED HOLDER BETA-ROOT$ PROPERTY local T=
   HB-TARGET-LINUX? if CACHE-FDS 0 > TTRUE then
   s" START-GC on an attached database" T-LABEL
   [: SERVED DB:START-GC ;] DB:E-STATE TTHROWSQ ;
\ LONG-BODIES bodies from LONG-KEY on, each longer than a FETCH block's 64
\ KiB; a pass's bytes repeat at no power of two, so none of its blocks or
\ pieces is another's.
1101 constant LONG-KEY
3 constant LONG-BODIES
: LONG-SIZE ( n -- n ) LONG-KEY - 1+ 70000 * ;
: LONG-FILL ( n n -- ) {: key:n pass:n :}
   key LONG-SIZE 0 ?do i 251 mod key + pass 7 * + 255 and >U8 FILE i + c! loop ;
: LONG-PUTS ( n -- ) {: pass:n :}
   LONG-KEY LONG-BODIES + LONG-KEY do
      i pass LONG-FILL  i 3 FILE i LONG-SIZE >str DB:PUT-BODY
   loop ;
: LONG-READ ( n n -- ) {: key:n pass:n :}
   key DB:GET TTRUE {: pos:n :}
   key pos IN FILE-CAP DB:READ-BODY {: kind:n size:n :}
   kind 3 T=  size key LONG-SIZE T=
   key pass LONG-FILL  IN size >str FILE size >str STR:= TTRUE ;
: LONG-READS ( n -- ) {: pass:n :}
   LONG-KEY LONG-BODIES + LONG-KEY do i pass LONG-READ loop ;
: LONG-PASS ( n -- ) {: pass:n :}
   SERVED [: [: pass LONG-PUTS ;] DB:UPDATE ;] DB:WITH-SESSION ;
\ In a snapshot of pass 1: passes 2 to 4 committed and beta collected, then
\ pass 1 read, its slots fetched only now.
: LONG-HELD ( -- )
   BETA-ROOT$ ROOT-TOKEN {: before:n :}
   5 2 do i LONG-PASS loop
   HOLDER DB:START-GC
   [: BETA-ROOT$ before WAIT-CUTOVER 1 LONG-READS ;] [: HOLDER DB:STOP-GC ;] finally ;
: LONG-CASE ( -- )
   s" bodies longer than a FETCH block read under a snapshot" T-LABEL
   1 LONG-PASS
   SERVED DB:DETACH FIRST-TASK JOINED  FIRST-TASK SERVED ATTACH-AS TTRUE
   SERVED [: [: LONG-HELD ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   s" and those put after it" T-LABEL
   SERVED [: [: 4 LONG-READS ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ A second attach of beta answers false; true once the first detaches.
: BUSY-ATTACH-CASE ( -- )
   s" a second ATTACH of beta answers false" T-LABEL
   SECOND-TASK OTHER ATTACH-AS TFALSE SECOND-TASK JOINED
   s" true once the first DETACHes" T-LABEL
   SERVED DB:DETACH FIRST-TASK JOINED
   HB-TARGET-LINUX? if CACHE-FDS 0 T= then
   s" a detached database's calls, until attached again" T-LABEL
   [: SERVED [: [: ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;] DB:E-STATE TTHROWSQ
   [: SERVED [: [: ;] DB:WRITE ;] DB:WITH-SESSION ;] DB:E-STATE TTHROWSQ
   [: SERVED DB:START-GC ;] DB:E-STATE TTHROWSQ
   [: SERVED DB:DETACH ;] DB:E-STATE TTHROWSQ
   s" a detached database configured as a local store" T-LABEL
   LOCAL-PAGES$ LOCAL-ROOT$ SERVED DB:CONFIGURE
   SERVED [: [: 0 DB:GET 2drop ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   FIRST-TASK OTHER ATTACH-AS TTRUE
   s" DETACH with a snapshot open" T-LABEL
   OTHER [: [: [: OTHER DB:DETACH ;] DB:E-STATE TTHROWSQ ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION ;
\ A local database configured with empty paths: a SNAPSHOT is E-PATH before
\ it opens, and a WRITE before it makes a file, its lock file among them,
\ which an empty root names in the working directory. A lock file the WRITE
\ made is removed once seen, so a failing run leaves none behind.
: EMPTY-PATHS-CASE ( -- )
   s" a local database with empty paths: SNAPSHOT is E-PATH" T-LABEL
   s" " s" " HOLDER DB:CONFIGURE
   [: HOLDER [: [: ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;] DB:E-PATH TTHROWSQ
   s" a local database with empty paths: WRITE is E-PATH, making no lock file" T-LABEL
   s" .native-lock" FS:EXISTS? {: before:bool :}
   before TFALSE
   [: HOLDER [: [: ;] DB:WRITE ;] DB:WITH-SESSION ;] DB:E-PATH TTHROWSQ
   s" .native-lock" FS:EXISTS? {: made:bool :}
   made before 0= and if s" .native-lock" FS:REMOVE-FILE then
   made TFALSE ;
\ The local writer turn of OTHER held by the test's task until TURN-GO is
\ set, as a writer holds it from taking it to its TURN.
variable TURN-TAKEN
variable TURN-GO
: TURN-HOLD ( -- )
   OTHER [: 1 TURN-TAKEN !  [: TURN-GO @ 0<> ;] TEST-WAIT:POLL ;] WITH-TURN
   0 TASK:RETURN ;
\ DETACH while the task holds the turn is E-STATE; once it gives the turn
\ back DETACH closes, the session's end in the log and no loss, and
\ OTHER attaches again for the cases after.
: TURN-DETACH-CASE ( -- )
   s" DETACH while a task holds the local writer turn" T-LABEL
   0 TURN-TAKEN !  0 TURN-GO !  ['] TURN-HOLD SECOND-TASK TASK:ACTIVATE
   TURN-TAKEN 1 SECOND-TASK TEST-WAIT:FOR-CELL
   [: OTHER DB:DETACH ;] DB:E-STATE TTHROWSQ
   1 TURN-GO !  SECOND-TASK JOINED
   s" DETACH once the turn is given back" T-LABEL
   s" detach.log" LOG$ STDERR:CAPTURE
   [: OTHER DB:DETACH FIRST-TASK JOINED ;] [: STDERR:;CAPTURE ;] finally
   s" detach.log" LOG$ s" info served-store: session end, store beta" LOGGED 1 T=
   s" detach.log" LOG$ s" session lost" LOGGED 0 T=
   FIRST-TASK OTHER ATTACH-AS TTRUE ;
HB-TARGET-LINUX? [if]
\ A snapshot's open of OTHER after DETACH has decided to close it, met in
\ the window between the open's read of the served record and its count of
\ the handle: the session's gate (DB's GUARDED, which the test exports) is
\ held by the test's task, DETACH waits for it on the second task holding
\ db's gate, and the open, made once DETACH waits, waits behind it on db's
\ gate. Each wait is read as a thread blocked in futex(2) on a word of that
\ gate's record (TEST-WAIT:FUTEX-WAITERS), never as a count of every
\ thread's futex(2), which the session's own tasks raise as they park. The
\ test's task reads db's gate only once the main thread has ended its own
\ reads, as TEST-WAIT's buffers require.
variable GATE-TAKEN
variable GATE-GO      \ 1: the open is made, wait for it; 2: give the gate back
: SERVED-GATE ( -- ^u8 n ) OTHER DATABASE-SERVED @ REMOTE-GATE span> ;
: DB-GATE ( -- ^u8 n ) OTHER DATABASE-GATE span> ;
: GATE-HOLD ( -- )
   OTHER DATABASE-SERVED @
   [: 1 GATE-TAKEN !
      [: GATE-GO @ 0<> ;] TEST-WAIT:POLL
      GATE-GO @ 1 = if
         [: DB-GATE TEST-WAIT:FUTEX-WAITERS 0<> ;] TEST-WAIT:POLL
      then ;] GUARDED
   0 TASK:RETURN ;
: DETACH-OTHER ( -- ) OTHER DB:DETACH 0 TASK:RETURN ;
\ The open waits behind DETACH, which GATE-HOLD's last wait sees, then is
\ E-STATE, and DETACH closes; OTHER attaches again for the cases after.
: OPEN-DETACH-CASE ( -- )
   s" a snapshot's open while DETACH closes" T-LABEL
   0 GATE-TAKEN !  0 GATE-GO !
   ['] GATE-HOLD LOCK-TASK TASK:ACTIVATE
   [: GATE-TAKEN @ 0<> ;] TEST-WAIT:POLL
   ['] DETACH-OTHER SECOND-TASK TASK:ACTIVATE
   [: SERVED-GATE TEST-WAIT:FUTEX-WAITERS 0<> SECOND-TASK TASK:DONE? or ;] TEST-WAIT:POLL
   SECOND-TASK TASK:DONE? dup TFALSE if
      2 GATE-GO !  LOCK-TASK JOINED
   else
      1 GATE-GO !
      [: OTHER [: [: ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;] DB:E-STATE TTHROWSQ
      LOCK-TASK JOINED
   then
   SECOND-TASK JOINED  FIRST-TASK JOINED
   FIRST-TASK OTHER ATTACH-AS TTRUE ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in: the case is Linux's.
: OPEN-DETACH-CASE ( -- ) ;
[then]
\ The test's own writer on beta's files holds its writer lock until UNLOCK.
: BETA-HOLDER ( -- )
   HOLDER [: [: LOCK-HOLD ;] DB:WRITE ;] DB:WITH-SESSION 0 TASK:RETURN ;
: HOLD-LOCK ( -- )
   BETA-PAGES$ BETA-ROOT$ HOLDER DB:CONFIGURE
   0 LOCKED ! 0 UNLOCK ! ['] BETA-HOLDER LOCK-TASK TASK:ACTIVATE
   begin LOCKED @ 0= while 10 >MS TASK:SLEEP repeat ;
: FREE-LOCK ( -- ) 1 UNLOCK ! LOCK-TASK JOINED ;
\ The client's task: one UPDATE putting key with value, which waits in its
\ TURN while the writer lock is held. beta holds the oracle's bodies, so
\ these cases put their plain values at keys below 0.
variable WAIT-KEY
: TURN-WAITER ( -- )
   OTHER [: [: WAIT-KEY @ 1 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION 0 TASK:RETURN ;
\ Waits for the server's debug line for beta's TURN in the log file at path.
: TURN-READ ( str -- ) {: path:str :}
   [: path s" turn asked, store beta" LOGGED 0<> ;] TEST-WAIT:POLL ;
\ The client's task started on its UPDATE of key, and waited for until the
\ server has read its TURN: the server's debug line for it, fd 2 captured
\ into the log file name, shows the frame sent, so a halt that follows
\ meets the TURN's wait.
: WAIT-IN-TURN ( n str -- ) {: key:n name:str :}
   key WAIT-KEY !
   name LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!  ['] TURN-WAITER CLIENT-TASK TASK:ACTIVATE
      name LOG$ TURN-READ ;]
   [: LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally
   name LOG$ s" turn asked, store beta" LOGGED 1 T= ;
: OTHER-GET ( n -- n bool ) {: key:n :}
   OTHER [: [: key DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ A halt of the client's task in its TURN wait sends END; the next TURN is
\ granted once the lock is free, and only its write is committed.
: HALT-TURN-CASE ( -- )
   s" a halt during a TURN wait sends END; the next TURN is granted" T-LABEL
   HOLD-LOCK -501 s" halt-turn.log" WAIT-IN-TURN
   CLIENT-TASK TASK:HALT
   CLIENT-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH
   FREE-LOCK
   OTHER [: [: -502 2 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   -501 OTHER-GET TFALSE drop  -502 OTHER-GET TTRUE 2 T= ;
\ The client's task: an UPDATE putting key -505 whose body, halts
\ deferred, waits for the test's halt, so the halt is first due as the
\ commit sends its pages.
variable IN-BODY
: BODY-HALTED ( -- )
   TASK:DEFER-ENTER
   [: 1 IN-BODY !  [: TASK:HALT-PENDING? ;] TEST-WAIT:POLL ;]
   [: TASK:DEFER-LEAVE ;] finally ;
: PAGES-HALTER ( -- )
   OTHER [: [: -505 5 DB:PUT BODY-HALTED ;] DB:UPDATE ;] DB:WITH-SESSION
   0 TASK:RETURN ;
\ A halt served as the commit's pages go out ends the UPDATE before its
\ COMMIT: the writer's END aborts the transaction, the session serves on,
\ and the store keeps its last commit, as the next UPDATE finds.
: HALT-PAGES-CASE ( -- )
   s" a halt before COMMIT sends END; the session serves on" T-LABEL
   0 IN-BODY !  ['] PAGES-HALTER CLIENT-TASK TASK:ACTIVATE
   IN-BODY 1 CLIENT-TASK TEST-WAIT:FOR-CELL
   CLIENT-TASK TASK:HALT
   CLIENT-TASK TASK:JOIN MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH
   0<> TTRUE  OTHER DB:LOST? TFALSE
   -505 OTHER-GET TFALSE drop
   OTHER [: [: -506 6 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   -506 OTHER-GET TTRUE 6 T= ;
\ The client's task: once halted, its cleanup reads key -507 on beta and
\ records what it read. The read's PIN is made where no halt is due, so it
\ waits for the server's answer, never abandoned for the unwinding halt;
\ abandoned, the read would record nothing.
variable IN-WAIT
variable CLEANUP-VALUE
variable CLEANUP-FOUND
: CLEANUP-READER ( -- )
   [: 1 IN-WAIT !  [: false ;] TEST-WAIT:POLL ;]
   [: -507 OTHER-GET CLEANUP-FOUND ! CLEANUP-VALUE ! ;] finally ;
: HALT-CLEANUP-CASE ( -- )
   s" a halted task's cleanup reads the store; its read is answered" T-LABEL
   OTHER [: [: -507 7 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   0 IN-WAIT !  0 CLEANUP-VALUE !  0 CLEANUP-FOUND !
   ['] CLEANUP-READER CLIENT-TASK TASK:ACTIVATE
   IN-WAIT 1 CLIENT-TASK TEST-WAIT:FOR-CELL
   CLIENT-TASK TASK:HALT
   CLIENT-TASK TASK:JOIN MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH
   0<> TTRUE  CLEANUP-FOUND @ 0<> TTRUE  CLEANUP-VALUE @ 7 T=
   OTHER DB:LOST? TFALSE ;
HB-TARGET-LINUX? [if]
\ Waits until a thread is blocked in flock(2): the server's writer, or its
\ collector holding the turn the writer waits for. Either waits there
\ until the test's writer gives the lock back, a halt meanwhile too, and
\ the session's end joins both.
: SERVER-IN-FLOCK ( -- ) [: TEST-WAIT:FLOCK-BLOCKED 0<> ;] TEST-WAIT:POLL ;
: SERVER-NOT-ENDED ( -- ) FIRST-TASK TASK:DONE? TFALSE ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in: the halt may come before
\ the server's wait for the lock, and the session end at once.
: SERVER-IN-FLOCK ( -- ) ;
: SERVER-NOT-ENDED ( -- ) ;
[then]
\ The server's task halted while the client's task waits in its TURN: the
\ wait throws E-SESSION, a store fault, once the session's end shuts its
\ socket down, but the session ends only once the lock is free, its
\ writer's halt served at the grant. LOCK-TASK gives the lock back, so the
\ KILL that waits for that end returns, and every later call throws
\ E-SESSION.
: KILLED-CASE ( -- )
   s" a server halted mid-session ends once the lock is free; later calls" T-LABEL
   HOLD-LOCK -503 s" killed.log" WAIT-IN-TURN
   SERVER-IN-FLOCK  FIRST-TASK TASK:HALT
   CLIENT-TASK TASK:JOIN MATCH result
      ok OF drop -1 ENDOF
      err OF ENDOF
   ;MATCH {: code:n :}
   code DB:E-SESSION T=  code DB:FAULT? TTRUE
   SERVER-NOT-ENDED
   1 UNLOCK !  FIRST-TASK TASK:KILL  LOCK-TASK JOINED
   [: -503 OTHER-GET 2drop ;] DB:E-SESSION TTHROWSQ
   [: OTHER [: [: -504 4 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION ;] DB:E-SESSION TTHROWSQ
   OTHER DB:DETACH
   HB-TARGET-LINUX? if CACHE-FDS 0 T= then ;
\ A snapshot of OTHER opened while the second task's UPDATE holds the turn,
\ so its PIN joins the pair the server's writer holds, and kept open across
\ that task's next UPDATE, which commits; the snapshot reads the store as
\ it was before both.
variable IN-UPDATE
variable SNAP-OPEN
variable UPDATES-DONE
: UPDATER ( -- )
   OTHER [: [: -601 1 DB:PUT  1 IN-UPDATE !  [: SNAP-OPEN @ 0<> ;] TEST-WAIT:POLL ;]
      DB:UPDATE ;] DB:WITH-SESSION
   OTHER [: [: -602 2 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   1 UPDATES-DONE !  0 TASK:RETURN ;
: SNAPSHOT-UPDATES-CASE ( -- )
   s" a snapshot held across another task's UPDATEs" T-LABEL
   0 IN-UPDATE !  0 SNAP-OPEN !  0 UPDATES-DONE !
   ['] UPDATER SECOND-TASK TASK:ACTIVATE
   IN-UPDATE 1 SECOND-TASK TEST-WAIT:FOR-CELL
   OTHER [: [: 1 SNAP-OPEN !  UPDATES-DONE 1 SECOND-TASK TEST-WAIT:FOR-CELL
         -601 DB:GET TFALSE drop  -602 DB:GET TFALSE drop ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION
   SECOND-TASK JOINED
   -601 OTHER-GET TTRUE 1 T=  -602 OTHER-GET TTRUE 2 T= ;
\ DB:AWAIT-COMMIT on an attached database, in SECOND-TASK's scope: its own
\ UPDATE answers false, and another task's ends a wait with no deadline.
variable MARK-IN      \ the waiter's own write is answered, and it waits
variable MARK-OWN     \ what the waiter's call after its own write answered
variable MARK-SEEN    \ what its wait answered
: MARK-WAIT ( ^DB:session ^DB:waker -- ) {: st:^DB:session w:^DB:waker :}
   st [: -603 3 DB:PUT ;] DB:UPDATE
   w 0 >MS DB:AWAIT-COMMIT MARK-OWN !  1 MARK-IN !
   w TIME:FOREVER DB:AWAIT-COMMIT MARK-SEEN ! ;
: MARK-WAITER ( -- )
   OTHER [: dup ['] MARK-WAIT DB:WAKE-ON-COMMIT ;] DB:WITH-SESSION
   0 TASK:RETURN ;
: AWAIT-MARK-CASE ( -- )
   s" AWAIT-COMMIT on an attached database: its own write false, another task's true" T-LABEL
   0 MARK-IN !  -1 MARK-OWN !  0 MARK-SEEN !
   ['] MARK-WAITER SECOND-TASK TASK:ACTIVATE
   MARK-IN 1 SECOND-TASK TEST-WAIT:FOR-CELL
   OTHER [: [: -604 4 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
   SECOND-TASK JOINED
   MARK-OWN @ TFALSE  MARK-SEEN @ TTRUE ;
: REFUSED-ATTACH-CASES ( -- )
   s" an upgrade answered 403 is E-DENIED naming its status line" T-LABEL
   ['] SERVE-FORBIDDEN FIRST-TASK TASK:ACTIVATE
   [: ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch {: code:n :}
   code REASON:TEXT$ s" HTTP/1.1 403 Forbidden" STR:COUNT-SUB 1 T=
   code DB:E-DENIED T=  code DB:FAULT? TFALSE
   FIRST-TASK JOINED
   s" an upgrade the route closes unanswered is E-SESSION" T-LABEL
   ['] SERVE-CLOSED FIRST-TASK TASK:ACTIVATE
   [: ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch {: closed:n :}
   closed DB:E-SESSION T=
   FIRST-TASK JOINED
   s" a version mismatch is E-SESSION naming both numbers" T-LABEL
   ['] SERVE-MISMATCH FIRST-TASK TASK:ACTIVATE
   [: ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch {: refused:n :}
   refused REASON:TEXT$
   s" protocol 2 on page version 1, this client protocol 5 on page version 2"
   STR:COUNT-SUB 1 T=
   refused DB:E-SESSION T=
   FIRST-TASK JOINED ;
\ A session's task as SERVE-HTTP's, its stopping test answering STOP-ASKED.
: SERVE-HTTP-STOPPABLE ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn s" " DIR$ [: STOP-ASKED @ 0<> ;] DB:SERVE 0 TASK:RETURN ;
\ The client's line for beta's session that the server's stop ended.
: LOSS$ ( -- str )
   S\" warn served-store: session lost, store beta: the server ended the served store's session\n" ;
\ Waits until OTHER reads lost, no store call made.
: LOST-WAIT ( -- ) [: OTHER DB:LOST? ;] TEST-WAIT:POLL ;
\ LOST? of a local database, and of OTHER attached to beta while live and
\ once the server's stop has ended its session (STOPPED-SOON, as in
\ STOP-CASE), the client making no call; OTHER is then detached. The
\ client's log holds the loss's one line, which the DETACH adds nothing to.
: LOST-CASE ( -- )
   s" LOST? of a local database" T-LABEL
   LOCAL DB:LOST? TFALSE
   s" LOST? of a live session, then of one the server's stop ended" T-LABEL
   0 STOP-ASKED !  ['] SERVE-HTTP-STOPPABLE FIRST-TASK TASK:ACTIVATE
   ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH TTRUE
   OTHER DB:LOST? TFALSE
   s" lost.log" LOG$ STDERR:CAPTURE
   [: STOPPED-SOON LOST-WAIT OTHER DB:DETACH ;] [: STDERR:;CAPTURE ;] finally
   FIRST-TASK TASK:DONE? dup TTRUE
   if FIRST-TASK JOINED else FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL then
   s" lost.log" LOG$ s" info served-store: session end, store beta" LOGGED 1 T=
   s" lost.log" LOG$ s" , ended at the server's stop" LOGGED 1 T=
   s" lost.log" LOG$ LOSS$ LOGGED 1 T=
   s" lost.log" LOG$ s" session lost" LOGGED 1 T=
   HB-TARGET-LINUX? if CACHE-FDS 0 T= then ;
\ A silent server's end: SILENT-READ set once the handshake it reads is
\ in, then the client's end of stream awaited and the connection closed.
variable SILENT-READ
: SILENT-END ( TCP4:connection -- ) {: conn:TCP4:connection :}
   1 SILENT-READ !
   conn READ-OUT 1 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop s" the client sent a byte after its handshake" STOP ENDOF
      closed OF drop ENDOF
      failed OF drop s" the wait for the client's end failed" STOP ENDOF
   ;MATCH
   conn TCP4:CLOSE OK? 0 TASK:RETURN ;
\ A server that accepts and reads the upgrade's request, then answers
\ nothing.
: SERVE-SILENT ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST conn SILENT-END ;
\ A server that writes the 101 and reads HELLO for beta, then answers
\ nothing.
: SERVE-UPGRADED-SILENT ( -- )
   ACCEPTED {: conn:TCP4:connection :} conn READ-REQUEST
   conn RESPONSE$ WRITE-ALL
   conn READ-OUT 27 TCP4:TRANSFER-BYTES TCP4:READ-EXACT
   MATCH TCP4:read-result
      data OF drop ENDOF
      closed OF drop s" no HELLO came" STOP ENDOF
      failed OF drop s" HELLO could not be read" STOP ENDOF
   ;MATCH
   READ-OUT c@ HELLO-KIND T=
   conn SILENT-END ;
: SILENT-ATTACHER ( -- )
   ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop 0 TASK:RETURN ;
: SILENT-CASES ( -- )
   s" a server that answers no upgrade: E-SESSION once UPGRADE-MS has passed" T-LABEL
   0 SILENT-READ !  ['] SERVE-SILENT FIRST-TASK TASK:ACTIVATE
   mono-ns {: t0:n :}
   [: ROUTE s" beta" CACHE-DIR$ TOKEN$ OTHER DB:ATTACH drop ;] catch {: code:n :}
   mono-ns t0 - TIME:NS-PER-MS / {: took:n :}
   code DB:E-SESSION T=
   code REASON:TEXT$ s" did not answer" STR:COUNT-SUB 1 T=
   took UPGRADE-MS >= TTRUE  took UPGRADE-MS 2 * < TTRUE
   FIRST-TASK JOINED
   s" a halt while ATTACH waits for HELLO's answer ends it at once" T-LABEL
   0 SILENT-READ !  ['] SERVE-UPGRADED-SILENT FIRST-TASK TASK:ACTIVATE
   ['] SILENT-ATTACHER CLIENT-TASK TASK:ACTIVATE
   SILENT-READ 1 FIRST-TASK TEST-WAIT:FOR-CELL
   mono-ns {: t1:n :}
   CLIENT-TASK TASK:HALT
   CLIENT-TASK TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH
   mono-ns t1 - TIME:NS-PER-MS / 1000 < TTRUE
   FIRST-TASK JOINED
   OTHER DATABASE-SERVED @ NULL-PTR = TTRUE ;
TYPED-VARIABLE REATTACHED DB:database
\ REATTACHED attached to gamma through a session on task: whether it is.
: GAMMA-ON ( ^n -- bool ) {: task:^n :}
   ['] SERVE-HTTP task TASK:ACTIVATE
   ROUTE s" gamma" CACHE-DIR$ TOKEN$ REATTACHED DB:ATTACH ;
\ An ATTACH of gamma at once after a DETACH, the DETACHed session held
\ (SERVE-HTTP-HELD): DETACH returns only once the server has read its end
\ and listed the session as releasing, so the ATTACH is granted. A DETACH
\ that did not wait would return with the session held and holding the
\ store, and the ATTACH, refused busy, would end the hold and fail the
\ case.
: DETACH-ATTACH-CASE ( -- )
   s" an ATTACH at once after a DETACH is granted" T-LABEL
   ['] SERVE-HTTP FIRST-TASK TASK:ACTIVATE
   ROUTE s" gamma" TOKEN$ DB:CREATE-SERVED FIRST-TASK JOINED
   0 ANSWERED !
   s" held.log" LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!
      ['] SERVE-HTTP-HELD FIRST-TASK TASK:ACTIVATE
      ROUTE s" gamma" CACHE-DIR$ TOKEN$ REATTACHED DB:ATTACH TTRUE
      REATTACHED DB:DETACH  SECOND-TASK GAMMA-ON ;]
   [: 1 ANSWERED !  LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally {: ok:bool :}
   FIRST-TASK JOINED
   ok TTRUE  s" held.log" LOG$ END-WAIT$ LOGGED 1 T=
   ok if REATTACHED DB:DETACH then SECOND-TASK JOINED ;
\ ---- DB:DROP-SERVED against DB:SERVE ----
create GONE-AT PATH-CAP 2 * allot
\ The directory of store name in DIR, held in GONE-AT's first PATH-CAP bytes.
: STORE-DIR$ ( str -- str ) {: name:str :} DIR$ name GONE-AT FS:JOIN-PATH GONE-AT swap >str ;
\ REATTACHED attached to store name through a session on task: whether it is.
: ATTACHED-ON ( ^n str -- bool ) {: task:^n name:str :}
   ['] SERVE-HTTP task TASK:ACTIVATE
   ROUTE name CACHE-DIR$ TOKEN$ REATTACHED DB:ATTACH ;
\ CREATE-SERVED and DROP-SERVED of name through a session on task, joined.
: CREATED-ON ( ^n str -- ) {: task:^n name:str :}
   ['] SERVE-HTTP task TASK:ACTIVATE  ROUTE name TOKEN$ DB:CREATE-SERVED  task JOINED ;
: DROPPED-ON ( ^n str -- ) {: task:^n name:str :}
   ['] SERVE-HTTP task TASK:ACTIVATE  ROUTE name TOKEN$ DB:DROP-SERVED  task JOINED ;
: REATTACHED-PUT ( n n -- ) {: key:n value:n :}
   REATTACHED [: [: key value DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION ;
: REATTACHED-GET ( n -- n bool ) {: key:n :}
   REATTACHED [: [: key DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ Forty rows make three tree pages before the write's first body.
variable ROW-KEY
: NEXT-ROW ( -- n n ) 1 ROW-KEY +! ROW-KEY @ dup ;
: TREE-FIRST-CASE ( -- )
   s" a served write of tree pages, then a body, sends each page whole" T-LABEL
   FIRST-TASK s" xi" CREATED-ON  FIRST-TASK s" xi" ATTACHED-ON TTRUE
   -100 ROW-KEY !  1003 4000 BODY-FILL
   REATTACHED [: [: 40 ['] NEXT-ROW DB:BULK-BUILD
         1003 3 BODY-BYTES 4000 >str DB:PUT-BODY ;] DB:UPDATE ;] DB:WITH-SESSION
   REATTACHED [: [: -61 DB:GET 1003 CHECK-BODY ;] DB:SNAPSHOT ;] DB:WITH-SESSION
   TTRUE -61 T=
   REATTACHED DB:DETACH  FIRST-TASK JOINED ;
\ In a transaction of a served writer, the first byte of its first page changed.
create DAMAGED 1 allot
: FIRST-DAMAGED ( -- )
   DATA FD>N DAMAGED 1 COMMITTED-END @ PAGE-BYTES * OS-FILE:PREAD 1 T=
   DAMAGED c@ 1 xor >U8 DAMAGED c!
   DATA FD>N DAMAGED 1 >str COMMITTED-END @ PAGE-BYTES * OS-FILE:PWRITE 1 T= ;
: TREE-DAMAGED-CASE ( -- )
   s" a tree page before a write's first body, damaged on its way, ends the session" T-LABEL
   FIRST-TASK s" omicron" CREATED-ON  FIRST-TASK s" omicron" ATTACHED-ON TTRUE
   -100 ROW-KEY !  1003 4000 BODY-FILL
   [: REATTACHED [: [: 40 ['] NEXT-ROW DB:BULK-BUILD
         1003 3 BODY-BYTES 4000 >str DB:PUT-BODY FIRST-DAMAGED ;] DB:UPDATE ;] DB:WITH-SESSION ;]
   DB:E-SESSION TTHROWSQ
   REATTACHED DB:DETACH  FIRST-TASK JOINED
   s" and commits nothing" T-LABEL
   FIRST-TASK s" omicron" ATTACHED-ON TTRUE
   -61 REATTACHED-GET TFALSE drop
   REATTACHED DB:DETACH  FIRST-TASK JOINED ;
\ A drop of delta, written and detached, removes its directory; a
\ CREATE-SERVED of the name then makes it anew, empty. A drop while another
\ session holds delta is E-BUSY and leaves it whole; a drop of a name no
\ store has is E-STORE-NAME, naming it.
: DROP-SERVED-CASE ( -- )
   s" DROP-SERVED of a detached store removes its directory" T-LABEL
   FIRST-TASK s" delta" CREATED-ON
   FIRST-TASK s" delta" ATTACHED-ON TTRUE
   701 7 REATTACHED-PUT
   REATTACHED DB:DETACH FIRST-TASK JOINED
   s" delta" STORE-DIR$ FS:EXISTS? TTRUE
   FIRST-TASK s" delta" DROPPED-ON
   s" delta" STORE-DIR$ FS:EXISTS? TFALSE
   s" a CREATE-SERVED of the dropped name makes it anew" T-LABEL
   FIRST-TASK s" delta" CREATED-ON
   FIRST-TASK s" delta" ATTACHED-ON TTRUE
   701 REATTACHED-GET TFALSE drop
   s" a drop while another session holds the store is E-BUSY" T-LABEL
   702 2 REATTACHED-PUT
   ['] SERVE-HTTP SECOND-TASK TASK:ACTIVATE
   [: ROUTE s" delta" TOKEN$ DB:DROP-SERVED ;] DB:E-BUSY TTHROWSQ
   SECOND-TASK JOINED
   s" and leaves it whole" T-LABEL
   s" delta" STORE-DIR$ s" root" GONE-AT PATH-CAP + FS:JOIN-PATH
   GONE-AT PATH-CAP + swap >str FS:EXISTS? TTRUE
   702 REATTACHED-GET TTRUE 2 T=
   REATTACHED DB:DETACH FIRST-TASK JOINED
   FIRST-TASK s" delta" ATTACHED-ON TTRUE
   702 REATTACHED-GET TTRUE 2 T=
   REATTACHED DB:DETACH FIRST-TASK JOINED
   s" a drop of a name no store has is E-STORE-NAME" T-LABEL
   ['] SERVE-HTTP FIRST-TASK TASK:ACTIVATE
   [: ROUTE s" epsilon" TOKEN$ DB:DROP-SERVED ;] catch {: code:n :}
   FIRST-TASK JOINED
   code DB:E-STORE-NAME T=
   code REASON:TEXT$ s" no store is named epsilon" STR:COUNT-SUB 1 T= ;
\ A DROP-SERVED of nu at once after a DETACH, the DETACHed session held as
\ in DETACH-ATTACH-CASE: the drop succeeds, waiting for the session's
\ release when it finds the store's flock still held by it, and the
\ directory is gone.
: DETACH-DROP-CASE ( -- )
   s" a DROP-SERVED at once after a DETACH succeeds" T-LABEL
   FIRST-TASK s" nu" CREATED-ON
   0 ANSWERED !
   s" held.log" LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!
      ['] SERVE-HTTP-HELD FIRST-TASK TASK:ACTIVATE
      ROUTE s" nu" CACHE-DIR$ TOKEN$ REATTACHED DB:ATTACH TTRUE
      REATTACHED DB:DETACH
      ['] SERVE-HTTP SECOND-TASK TASK:ACTIVATE
      [: ROUTE s" nu" TOKEN$ DB:DROP-SERVED ;] catch ;]
   [: 1 ANSWERED !  LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally {: code:n :}
   FIRST-TASK JOINED  SECOND-TASK JOINED
   code 0 T=  s" held.log" LOG$ END-WAIT$ LOGGED 1 T=
   code 0<> if FIRST-TASK s" nu" DROPPED-ON then
   s" nu" STORE-DIR$ FS:EXISTS? TFALSE ;
\ zeta's (or mu's) pages and root, and the pages file and the root file
\ of its first collection's pair.
create ZETA-PAGES PATH-CAP allot
variable ZETA-PAGES-U
create ZETA-ROOT PATH-CAP allot
variable ZETA-ROOT-U
create ZETA-SHADOW PATH-CAP allot
variable ZETA-SHADOW-U
create ZETA-SHADOW-ROOT PATH-CAP allot
variable ZETA-SHADOW-ROOT-U
: ZETA-PAGES$ ( -- str ) ZETA-PAGES ZETA-PAGES-U @ >str ;
: ZETA-ROOT$ ( -- str ) ZETA-ROOT ZETA-ROOT-U @ >str ;
: ZETA-SHADOW$ ( -- str ) ZETA-SHADOW ZETA-SHADOW-U @ >str ;
: ZETA-SHADOW-ROOT$ ( -- str ) ZETA-SHADOW-ROOT ZETA-SHADOW-ROOT-U @ >str ;
\ The root's path with tail after it, in buf, its length in len.
: ROOT-WITH ( str ^u8 ^n -- ) {: tail:str buf:^u8 len:^n :}
   ZETA-ROOT$ STR:DATA buf ZETA-ROOT-U @ BYTE-COPY
   tail STR:DATA buf ZETA-ROOT-U @ + tail STR:LEN BYTE-COPY
   ZETA-ROOT-U @ tail STR:LEN + len ! ;
: PAIR-SETUP ( str -- ) {: name:str :}
   name STORE-DIR$ {: dir:str :}
   dir s" pages" ZETA-PAGES FS:JOIN-PATH ZETA-PAGES-U !
   dir s" root" ZETA-ROOT FS:JOIN-PATH ZETA-ROOT-U !
   s" .native-1.pages" ZETA-SHADOW ZETA-SHADOW-U ROOT-WITH
   s" .native-1.root" ZETA-SHADOW-ROOT ZETA-SHADOW-ROOT-U ROOT-WITH ;
: ZETA-SETUP ( -- ) s" zeta" PAIR-SETUP ;
\ A pass writing the bodies of keys 1 to keys through HOLDER: after three
\ passes two thirds of the store's pages are garbage and a collection
\ copies the last third. zeta's copy is long enough to be seen copying.
4000 constant ZETA-KEYS
: KEYS-PASS ( n n -- ) {: keys:n pass:n :}
   HOLDER [: [: keys 1+ 1 do
         i pass + 4000 BODY-FILL  i 3 BODY-BYTES 4000 >str DB:PUT-BODY
      loop ;] DB:UPDATE ;] DB:WITH-SESSION ;
: ZETA-PASS ( n -- ) ZETA-KEYS swap KEYS-PASS ;
variable DROP-CODE
\ Waits until zeta's collection is copying: its pair's pages file made.
: COPYING? ( -- ) [: ZETA-SHADOW$ FS:EXISTS? ;] TEST-WAIT:POLL ;
\ zeta, made and written through a local database, then attached: the
\ session's collector copies it, and while it copies the client DETACHes
\ and DROP-SERVED drops zeta at once. The drop succeeds once the session
\ has ended, its collector stopped (the halt ends the copy, COPY-HALT-CASE),
\ with no collector warning, so the drop removed the directory after the
\ collector stopped. zeta made again and attached is empty, with no pair
\ of the old collection.
: COPY-DROP-CASE ( -- )
   s" a DROP-SERVED at once after a DETACH while the collector copies" T-LABEL
   FIRST-TASK s" zeta" CREATED-ON  ZETA-SETUP
   ZETA-PAGES$ ZETA-ROOT$ HOLDER DB:CONFIGURE
   0 ZETA-PASS 1 ZETA-PASS 2 ZETA-PASS
   s" " s" " HOLDER DB:CONFIGURE
   s" copy-drop.log" LOG$ STDERR:CAPTURE
   [: FIRST-TASK s" zeta" ATTACHED-ON TTRUE
      COPYING?
      REATTACHED DB:DETACH
      ['] SERVE-HTTP SECOND-TASK TASK:ACTIVATE
      [: ROUTE s" zeta" TOKEN$ DB:DROP-SERVED ;] catch DROP-CODE !
      SECOND-TASK JOINED FIRST-TASK JOINED ;] [: STDERR:;CAPTURE ;] finally
   DROP-CODE @ 0 T=
   s" copy-drop.log" LOG$ s" warn native-gc" LOGGED 0 T=
   s" zeta" STORE-DIR$ FS:EXISTS? TFALSE
   s" an attach of zeta made again finds no old collection" T-LABEL
   FIRST-TASK s" zeta" CREATED-ON
   FIRST-TASK s" zeta" ATTACHED-ON TTRUE
   1 REATTACHED-GET TFALSE drop
   ZETA-SHADOW$ FS:EXISTS? TFALSE
   REATTACHED DB:DETACH FIRST-TASK JOINED ;
\ mu's keys: three times zeta's, so its collection's verify, copy and check
\ each last long enough that a DETACH lands inside the step.
12000 constant MU-KEYS
create ROOT-WAS 64 allot
variable ROOT-WAS-N   \ mu's root file's length, and its pages file's,
variable PAGES-WAS-N  \ before its first attach
\ At most this many rounds of each step: a round whose halt landed in
\ another step is set up again.
8 constant HALT-ROUNDS
\ Whether mu's root file holds what it held before its first attach.
: ROOT-AS-WAS? ( -- bool )
   ZETA-ROOT$ ROOT-FILE 64 FS:READ-ALL {: n:n :}
   ROOT-FILE n >str ROOT-WAS ROOT-WAS-N @ >str STR:= ;
\ mu's pages file's length, -1 once a cutover has retired it.
: PAGES-NOW ( -- n )
   ZETA-PAGES$ FS:EXISTS? if ZETA-PAGES$ FS:FILE-SIZE else -1 then ;
\ Whether a halted session left neither file of the collection's pair,
\ and mu's root file and pages file as they were.
: HALT-LEFT? ( -- bool )
   ZETA-SHADOW$ FS:EXISTS? 0= ZETA-SHADOW-ROOT$ FS:EXISTS? 0= and
   ROOT-AS-WAS? and PAGES-NOW PAGES-WAS-N @ = and ;
\ This process's pid and mu's pages file's inode as /proc/locks writes
\ them in a flock's line: " <pid> " and ":<inode> 0 EOF".
create PID-AT 32 allot
variable PID-AT-U
create INO-AT 48 allot
variable INO-AT-U
: APPENDED ( str ^u8 ^n -- ) {: s:str buf:^u8 len:^n :}
   s STR:DATA buf len @ + s STR:LEN BYTE-COPY  s STR:LEN len +! ;
: LOCKS-SETUP ( -- )
   0 PID-AT-U !  s"  " PID-AT PID-AT-U APPENDED
   getpid FMT:INT$ PID-AT PID-AT-U APPENDED  s"  " PID-AT PID-AT-U APPENDED
   ZETA-PAGES$ FS:TRY-STAT CHECK
   0 INO-AT-U !  s" :" INO-AT INO-AT-U APPENDED
   FS:STAT-INO@ FMT:INT$ INO-AT INO-AT-U APPENDED
   s"  0 EOF" INO-AT INO-AT-U APPENDED ;
variable WRITERS
: LOCK-LINE ( str -- ) {: line:str :}
   line s" FLOCK" STR:COUNT-SUB 0<>
   line PID-AT PID-AT-U @ >str STR:COUNT-SUB 0<> and
   line INO-AT INO-AT-U @ >str STR:ENDS-WITH? and
   if 1 WRITERS +! then ;
\ Whether this process holds a flock on mu's pages file, as /proc/locks
\ lists them (Linux): only a writer's handle takes one (TAKE-LOCK), and
\ while no client writes, only the collector's pass under the writer
\ lock opens one (RECLAIM-CURRENT), just before it verifies the source.
\ /proc/locks is read whole.
: WRITER-OPEN? ( -- bool )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /proc/locks" v FS:READ-FILE+ TTRUE
   0 WRITERS !  v VEC:BYTES 10 ['] LOCK-LINE STR:EACH-SPLIT
   v VEC:DELETE
   WRITERS @ 0<> ;
\ Waits until mu's pass holds its writer or has made the shadow pages file.
: VERIFYING? ( -- )
   [: WRITER-OPEN? ZETA-SHADOW$ FS:EXISTS? or ;] TEST-WAIT:POLL ;
\ Waits until mu's copy has written the shadow root.
: CHECKING? ( -- ) [: ZETA-SHADOW-ROOT$ FS:EXISTS? ;] TEST-WAIT:POLL ;
\ mu made anew, empty, written through a local database in three passes
\ and its files' first state kept.
: MU-SETUP ( -- )
   s" mu" STORE-DIR$ FS:EXISTS? if FIRST-TASK s" mu" DROPPED-ON then
   FIRST-TASK s" mu" CREATED-ON  s" mu" PAIR-SETUP
   ZETA-PAGES$ ZETA-ROOT$ HOLDER DB:CONFIGURE
   MU-KEYS 0 KEYS-PASS MU-KEYS 1 KEYS-PASS MU-KEYS 2 KEYS-PASS
   s" " s" " HOLDER DB:CONFIGURE
   ZETA-ROOT$ ROOT-WAS 64 FS:READ-ALL ROOT-WAS-N !
   ZETA-PAGES$ FS:FILE-SIZE PAGES-WAS-N !
   HB-TARGET-LINUX? if LOCKS-SETUP then ;
: MU-ATTACH ( -- ) FIRST-TASK s" mu" ATTACHED-ON TTRUE ;
\ The collector's debug line naming the step a halt ended, each step's line,
\ and the case's log.
: HALT-LINE$ ( -- str ) s" native-gc: halt ended the pass in its " ;
: VERIFY-LINE$ ( -- str ) s" native-gc: halt ended the pass in its source's verify" ;
: COPY-LINE$ ( -- str ) s" native-gc: halt ended the pass in its copy" ;
: CHECK-LINE$ ( -- str ) s" native-gc: halt ended the pass in its check of the new tree" ;
: HALT-LOG$ ( -- str ) s" copy-halt.log" LOG$ ;
\ How often text is in the case's log.
: HALT-LOGGED ( str -- n ) {: text:str :} HALT-LOG$ text LOGGED ;
\ DETACHes in the step observe awaits: whether its one halt line is line, mu
\ then asserted whole and unpublished; mu remade if not whole, then attached.
: HALT-ROUND ( [ -- ] str -- bool ) {: observe line:str :}
   observe execute
   line HALT-LOGGED  HALT-LINE$ HALT-LOGGED
   s" native-gc: reclaim published" HALT-LOGGED {: n0:n t0:n p0:n :}
   REATTACHED DB:DETACH FIRST-TASK JOINED
   line HALT-LOGGED n0 1+ =  HALT-LINE$ HALT-LOGGED t0 1+ = and {: landed:bool :}
   HALT-LEFT? {: whole:bool :}
   landed if
      whole TTRUE
      s" native-gc: reclaim published" HALT-LOGGED p0 T=
   then
   whole 0= if MU-SETUP then
   MU-ATTACH  landed ;
\ Rounds of line's step until one lands, HALT-ROUNDS at most; else fails
\ with where the halts landed.
: HALT-STAGE ( [ -- ] str -- ) {: observe line:str :}
   VERIFY-LINE$ HALT-LOGGED COPY-LINE$ HALT-LOGGED CHECK-LINE$ HALT-LOGGED
   {: v0:n c0:n k0:n :}
   HALT-ROUNDS 0 do
      observe line HALT-ROUND if unloop exit then
   loop
   T-NEXT T-FAIL  s" assert: no round logged: " type line type
   s" ; halts ended " type  VERIFY-LINE$ HALT-LOGGED v0 - FMT:.INT
   s"  verifies, " type  COPY-LINE$ HALT-LOGGED c0 - FMT:.INT
   s"  copies and " type  CHECK-LINE$ HALT-LOGGED k0 - FMT:.INT
   s"  checks" type cr ;
\ Each step of mu's collection, the source's verify on Linux only, ended by
\ a DETACH's halt within HALT-ROUNDS rounds; no collector warning.
: COPY-HALT-CASE ( -- )
   s" a DETACH while the collector verifies, copies or checks ends its pass" T-LABEL
   MU-SETUP
   HALT-LOG$ STDERR:CAPTURE
   [: LOG:DEBUG LOG:LEVEL!
      MU-ATTACH
      HB-TARGET-LINUX? if ['] VERIFYING? VERIFY-LINE$ HALT-STAGE then
      ['] COPYING? COPY-LINE$ HALT-STAGE
      ['] CHECKING? CHECK-LINE$ HALT-STAGE
      REATTACHED DB:DETACH FIRST-TASK JOINED ;]
   [: LOG:INFO LOG:LEVEL!  STDERR:;CAPTURE ;] finally
   s" warn native-gc" HALT-LOGGED 0 T= ;
\ ---- DB:COPY-SERVED against DB:SERVE ----
\ eta's bodies, of 4000 bytes each: more pages than one chunk of a copy
\ (2048 pages).
400 constant COPY-KEYS
variable WRITING      \ the writer's task holds eta's turn, its transaction
variable UNWRITE      \ open, and commits once this is set
TYPED-VARIABLE COPIED DB:database
\ In a write: the body at key, of 4000 bytes, BODY-FILL's for fill. Every
\ value these cases put is a body: in a store that holds bodies, the
\ collector reads a plain value at a positive key as a body's position.
: BODY-PUT ( n n -- ) {: key:n fill:n :}
   fill 4000 BODY-FILL  key 3 BODY-BYTES 4000 >str DB:PUT-BODY ;
: ETA-BODIES ( -- )
   REATTACHED [: [: COPY-KEYS 1+ 1 do i i BODY-PUT loop 900 900 BODY-PUT ;]
      DB:UPDATE ;] DB:WITH-SESSION ;
\ The writer's task: in one DB:WRITE on eta, 900 set to 901's body and 901
\ put, then the turn and the transaction held until UNWRITE; then
\ committed.
: ETA-WRITE ( -- )
   DB:TX-BEGIN 900 901 BODY-PUT 901 901 BODY-PUT 1 WRITING !
   begin UNWRITE @ 0= while 10 >MS TASK:SLEEP repeat DB:COMMIT ;
: ETA-WRITER ( -- )
   REATTACHED [: [: ETA-WRITE ;] DB:WRITE ;] DB:WITH-SESSION 0 TASK:RETURN ;
\ In a snapshot: whether the body at key is BODY-PUT's for fill.
: BODY-AS? ( n n -- bool ) {: key:n fill:n :}
   key DB:GET 0= if drop false exit then {: pos:n :}
   key pos READ-OUT 8192 DB:READ-BODY 2drop  fill 4000 BODY-FILL
   READ-OUT 4000 >str BODY-BYTES 4000 >str STR:= ;
\ In a snapshot: how many of the keys up to COPY-KEYS read otherwise than
\ ETA-BODIES wrote them.
: BODIES-OFF ( -- n ) 0 COPY-KEYS 1+ 1 do i i BODY-AS? 0= if 1+ then loop ;
\ db read in a snapshot: BODIES-OFF; whether 900 holds fill's body;
\ whether 901 holds any value.
: DB-READ ( ^DB:database n -- n bool bool ) {: db:^DB:database fill:n :}
   db [: [: BODIES-OFF 900 fill BODY-AS? 901 DB:GET nip ;] DB:SNAPSHOT ;]
   DB:WITH-SESSION ;
\ eta-copy attached as COPIED through a session on task reads eta as it
\ was at the copy's pin: every body as ETA-BODIES wrote it, 900's its
\ own, and 901 absent.
: AS-PINNED ( ^n -- ) {: task:^n :}
   ['] SERVE-HTTP task TASK:ACTIVATE
   ROUTE s" eta-copy" CACHE-DIR$ TOKEN$ COPIED DB:ATTACH TTRUE
   COPIED 900 DB-READ TFALSE TTRUE 0 T=
   COPIED DB:DETACH task JOINED ;
\ eta, attached as REATTACHED, as its writer left it.
: ETA-WHOLE ( -- ) REATTACHED 901 DB-READ TTRUE TTRUE 0 T= ;
\ COPY-SERVED of name to target through a session on task: its throw.
: COPIED-ON ( ^n str str -- n ) {: task:^n name:str target:str :}
   ['] SERVE-HTTP task TASK:ACTIVATE
   [: ROUTE name target TOKEN$ DB:COPY-SERVED ;] catch  task JOINED ;
\ eta written and attached as REATTACHED, then copied while the writer's
\ task holds its turn with 900 and 901 put and not committed: the copy
\ takes no turn, so it ends while the turn is held; the copy reads eta as
\ it was before that write, and eta reads the write once committed.
: COPY-WRITTEN-CASE ( -- )
   s" COPY-SERVED of a store while another session writes it" T-LABEL
   FIRST-TASK s" eta" CREATED-ON  FIRST-TASK s" eta" ATTACHED-ON TTRUE
   ETA-BODIES
   0 WRITING ! 0 UNWRITE ! ['] ETA-WRITER CLIENT-TASK TASK:ACTIVATE
   WRITING 1 CLIENT-TASK TEST-WAIT:FOR-CELL
   SECOND-TASK s" eta" s" eta-copy" COPIED-ON 0 T=
   1 UNWRITE ! CLIENT-TASK JOINED
   s" the copy reads the store as it was at the copy's pin" T-LABEL
   SECOND-TASK AS-PINNED ETA-WHOLE ;
\ A copy onto eta-copy, and onto eta, which REATTACHED holds, is
\ E-STORE-NAME naming the target, and both stores read as before.
: COPY-ONTO-CASE ( -- )
   s" a copy onto a store's name is E-STORE-NAME" T-LABEL
   SECOND-TASK s" eta" s" eta-copy" COPIED-ON {: code:n :}
   code DB:E-STORE-NAME T=
   code REASON:TEXT$ s" a store is named eta-copy already" STR:COUNT-SUB 1 T=
   s" a copy onto a store another session holds is E-STORE-NAME" T-LABEL
   SECOND-TASK s" eta-copy" s" eta" COPIED-ON DB:E-STORE-NAME T=
   s" and leaves both whole" T-LABEL
   SECOND-TASK AS-PINNED ETA-WHOLE ;
\ A copy of theta, which no store has, is E-STORE-NAME naming it and makes
\ no iota; a drop of eta-copy leaves eta whole.
: COPY-GONE-CASE ( -- )
   s" a copy of a name no store has is E-STORE-NAME" T-LABEL
   SECOND-TASK s" theta" s" iota" COPIED-ON {: code:n :}
   code DB:E-STORE-NAME T=
   code REASON:TEXT$ s" no store is named theta" STR:COUNT-SUB 1 T=
   s" iota" STORE-DIR$ FS:EXISTS? TFALSE
   s" a dropped copy leaves its source whole" T-LABEL
   SECOND-TASK s" eta-copy" DROPPED-ON
   s" eta-copy" STORE-DIR$ FS:EXISTS? TFALSE  ETA-WHOLE
   REATTACHED DB:DETACH FIRST-TASK JOINED ;
\ ---- a create or copy onto a directory a drop cut short left ----
create LEFT-ROOT PATH-CAP allot
variable LEFT-ROOT-U
: LEFT-ROOT$ ( -- str ) LEFT-ROOT LEFT-ROOT-U @ >str ;
\ The path of file in store name's directory, held in GONE-AT's second
\ PATH-CAP bytes.
: IN-STORE$ ( str str -- str ) {: name:str file:str :}
   name STORE-DIR$ file GONE-AT PATH-CAP + FS:JOIN-PATH GONE-AT PATH-CAP + swap >str ;
: EMPTY-FILE ( str -- ) 384 FS:CREATE-NEW FD>N OS-FILE:CLOSE ;
\ Store name's directory as a drop cut short after its root leaves it: a
\ pages file and a collection's pair's pages file, no root and no lock file.
: LEFTOVER ( str -- ) {: name:str :}
   name STORE-DIR$ FS:MAKE-DIR
   name s" pages" IN-STORE$ EMPTY-FILE
   name s" root.native-1.pages" IN-STORE$ EMPTY-FILE ;
\ In the attached store, every key up to COPY-KEYS given BODY-PUT's body
\ for pass in one commit.
: BODIES-PASS ( n -- ) {: pass:n :}
   REATTACHED [: [: COPY-KEYS 1+ 1 do i i pass + BODY-PUT loop ;] DB:UPDATE ;]
   DB:WITH-SESSION ;
\ Store name, made over LEFTOVER, holds no file of it; attached, it takes
\ three passes of bodies through the session, two thirds of its pages
\ garbage then, and its collector cuts over, with no collector warning: the
\ writer's lock rejects a leftover pair's file as E-PATH.
: LEFTOVER-USED ( str str -- ) {: name:str log:str :}
   name s" root.native-1.pages" IN-STORE$ FS:EXISTS? TFALSE
   name s" root" IN-STORE$ {: root:str :}
   root STR:DATA LEFT-ROOT root STR:LEN BYTE-COPY  root STR:LEN LEFT-ROOT-U !
   LEFT-ROOT$ ROOT-TOKEN {: before:n :}
   log LOG$ STDERR:CAPTURE
   [: FIRST-TASK name ATTACHED-ON TTRUE
      [: 0 BODIES-PASS 1 BODIES-PASS 2 BODIES-PASS ;] catch 0 T=
      LEFT-ROOT$ before WAIT-CUTOVER
      REATTACHED DB:DETACH FIRST-TASK JOINED ;] [: STDERR:;CAPTURE ;] finally
   log LOG$ s" warn native-gc" LOGGED 0 T= ;
: LEFTOVER-CREATE-CASE ( -- )
   s" a create onto a directory a drop cut short left" T-LABEL
   s" kappa" LEFTOVER  FIRST-TASK s" kappa" CREATED-ON
   s" kappa" s" leftover-create.log" LEFTOVER-USED ;
: LEFTOVER-COPY-CASE ( -- )
   s" a copy onto a directory a drop cut short left" T-LABEL
   s" lambda" LEFTOVER  SECOND-TASK s" eta" s" lambda" COPIED-ON 0 T=
   s" lambda" s" leftover-copy.log" LEFTOVER-USED ;
\ ---- a page damaged in the server's pages file ----
\ iota, written with 100 keys and detached, its root a branch: the first
\ child of its root, the leaf holding key 1, has byte 100 flipped in the
\ server's pages file. Attached again, a GET of key 1 fetches that leaf
\ and is E-CORRUPT naming the page and the served store, not the cache's
\ root path, which no file has.
: SERVED-CORRUPT-CASE ( -- )
   s" a damaged served page is E-CORRUPT naming the served store" T-LABEL
   FIRST-TASK s" iota" CREATED-ON
   FIRST-TASK s" iota" ATTACHED-ON TTRUE
   REATTACHED [: [: 101 1 do i i DB:PUT loop ;] DB:UPDATE ;] DB:WITH-SESSION
   REATTACHED DB:DETACH FIRST-TASK JOINED
   s" iota" s" root" IN-STORE$ ROOT-FILE 64 FS:READ-ALL ROOT-BYTES T=
   ROOT-FILE 32 + LE:U64@ {: root:n :}
   s" iota" s" pages" IN-STORE$ {: pages:str :}
   pages FILE FILE-CAP FS:READ-ALL {: len:n :}
   FILE root 1- PAGE-BYTES * + {: at:^u8 :}
   at 32 + LE:U64@ 32 rshift 0<> TTRUE
   at 48 + LE:U64@ {: leaf:n :}
   FILE leaf 1- PAGE-BYTES * 100 + + {: b:^u8 :}  b c@ 255 xor >U8 b c!
   pages FILE len >str FS:WRITE-ALL
   FIRST-TASK s" iota" ATTACHED-ON TTRUE
   [: 1 REATTACHED-GET 2drop ;] DB:E-CORRUPT TTHROWS
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   s" page " want VEC:APPEND leaf FMT:INT$ want VEC:APPEND
   s"  of served store iota (cache directory " want VEC:APPEND CACHE-DIR$ want VEC:APPEND
   s" ): its magic, version, tree, page id or checksum does not match" want VEC:APPEND
   [: DB:E-CORRUPT REASON:TEXT$ want VEC:BYTES T$= ;] [: want VEC:DELETE ;] finally
   REATTACHED DB:DETACH FIRST-TASK JOINED
   FIRST-TASK s" iota" DROPPED-ON ;
\ ---- DB:SERVE in the route of the HTTP server's unix listener ----
TYPED-VARIABLE HTTP-CFG HTTP:config
TYPED-VARIABLE HTTP-ROUTE DB:route
create HTTP-SOCK PATH-CAP allot
variable HTTP-SOCK-U
variable VIA-UNIX     \ 1 when the route's request came over the unix socket
: HTTP-SOCK$ ( -- str ) HTTP-SOCK HTTP-SOCK-U @ >str ;
\ GET /client-store as Zen's route runs it: the connection taken over and
\ served, the bytes read past the request handed on.
: CLIENT-STORE ( HTTP:request HTTP:response -- )
   drop {: asked:HTTP:request :}
   asked HTTP:UNIX? if 1 else 0 then VIA-UNIX !
   asked HTTP:TAKE-OVER {: conn:TCP4:connection early:str :}
   conn early DIR$ ['] HTTP:STOPPING? DB:SERVE ;
: HTTP-CASE ( -- )
   s" a store made, attached, written, detached and dropped over HTTP's unix listener" T-LABEL
   SOCK-DIR$ s" h" HTTP-SOCK FS:JOIN-PATH HTTP-SOCK-U !
   HTTP-SOCK$ OWN-UID s" /client-store" HTTP-ROUTE ROUTE!
   LOOPBACK HTTP-CFG HTTP-CONFIG:ADDRESS !  0 HTTP-CFG HTTP-CONFIG:PORT !
   10000 >MS HTTP-CFG HTTP-CONFIG:IDLE !  HTTP-SOCK$ HTTP-CFG HTTP-CONFIG:UNIX !
   HTTP:ROUTES-RESET  s" GET" s" /client-store" [: CLIENT-STORE ;] HTTP:ROUTE
   0 VIA-UNIX !
   HTTP-CFG HTTP:START
   [: HTTP-ROUTE s" theta" TOKEN$ DB:CREATE-SERVED
      HTTP-ROUTE s" theta" CACHE-DIR$ TOKEN$ REATTACHED DB:ATTACH TTRUE
      REATTACHED [: [: 7 70 DB:PUT ;] DB:UPDATE ;] DB:WITH-SESSION
      REATTACHED [: [: 7 DB:GET ;] DB:SNAPSHOT ;] DB:WITH-SESSION TTRUE 70 T=
      REATTACHED DB:DETACH
      HTTP-ROUTE s" theta" TOKEN$ DB:DROP-SERVED ;] [: HTTP:STOP ;] finally
   VIA-UNIX @ 1 T=  HTTP:KILLED-TASKS 0 T=
   s" theta" STORE-DIR$ FS:EXISTS? TFALSE ;
: ATTACH-CASES ( -- )
   CLIENT-SETUP SOCK$ OWN-UID 1+ s" /client-store" STRANGER ROUTE!
   CREATE-SERVED-CASE ROUTE-CASES ORACLE-CASE LONG-CASE BUSY-ATTACH-CASE
   EMPTY-PATHS-CASE SNAPSHOT-UPDATES-CASE AWAIT-MARK-CASE TURN-DETACH-CASE OPEN-DETACH-CASE HALT-TURN-CASE HALT-PAGES-CASE
   HALT-CLEANUP-CASE KILLED-CASE REFUSED-ATTACH-CASES SILENT-CASES
   LOST-CASE
   DETACH-ATTACH-CASE TREE-FIRST-CASE TREE-DAMAGED-CASE DROP-SERVED-CASE DETACH-DROP-CASE SERVED-CORRUPT-CASE COPY-HALT-CASE COPY-DROP-CASE
   COPY-WRITTEN-CASE COPY-ONTO-CASE COPY-GONE-CASE
   LEFTOVER-CREATE-CASE LEFTOVER-COPY-CASE HTTP-CASE ;

\ The file name of the store of the page form before put in store `before`.
: OLD-FILE ( str -- ) {: name:str :}
   s" test/fixtures/db-old/open" name LOG-AT FS:JOIN-PATH {: from:n :}
   LOG-AT from >str FILE FILE-CAP FS:READ-ALL {: len:n :}
   s" before" LOG$ name FD-AT FS:JOIN-PATH FD-AT swap >str FILE len >str FS:WRITE-ALL ;
: OLD-ASKED ( u8 -- ) {: kind:u8 :}
   FIRST-TASK PROTOCOL PAGE-VERSION ATTACH-OP s" before" OPEN WELCOMED
   kind 1 REQUEST  ENDED HANG-UP FIRST-TASK JOINED ;
: OLD-CASE ( -- )
   s" a PIN and a TURN of a store of the page form before end the session, saying so" T-LABEL
   s" before" LOG$ FS:MAKE-DIR  s" pages" OLD-FILE  s" root" OLD-FILE
   s" old.log" LOG$ STDERR:CAPTURE
   [: PIN-KIND OLD-ASKED TURN-KIND OLD-ASKED ;] [: STDERR:;CAPTURE ;] finally
   s" old.log" LOG$ s" by a throw: -10354 DB:E-FORMAT" LOGGED 1 T=
   s" old.log" LOG$ s" by a throw in the writer task: -10354 DB:E-FORMAT" LOGGED 1 T= ;
: CASES ( -- )
   LISTEN CREATE-CASE
   FIRST-TASK ATTACH WELCOMED
   FETCH-CASE BUSY-CASE UNPIN-CASE
   DROP-CASE PAST-END-CASE FETCH-CAP-CASE
   COMMIT-CASE ABORT-CASE JOIN-CASE WAIT-CASE CHECK-CASES HOLD-DROP-CASE PAGES-THROW-CASE
   HALT-CASE UNREAD-HALT-CASE STOP-CASE HOLD-STOP-CASE STOP-FRAME-CASE OLD-CASE
   REFUSALS RELEASE-CASE
   HB-TARGET-WINDOWS? 0= if ATTACH-CASES then
   LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER OK? ;
: RUN ( -- )
   T-RESET SETUP
   ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally
   T-REPORT ;
RUN
;package
