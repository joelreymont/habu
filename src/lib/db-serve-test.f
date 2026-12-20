\ db-serve-test.f - DB:SERVE over loopback, each session on a task of the
\ test's that accepts one connection, driven by a raw-frame client of the
\ test's own that speaks protocol 1 over page version 1: a create, its HELLO
\ partly in the early bytes, then an attach; a second attach refused busy,
\ then granted once the first connection has ended; a HELLO of another
\ protocol and one of another page version each refused with the server's
\ numbers; a bad name refused; PIN answered with the root file's record and
\ FETCH with the pages file's bytes; UNPIN, after which a FETCH of its token
\ is a violation, as is a FETCH past its pin's end, each ending the
\ session, which the client reads as the end of stream; a connection
\ dropped while pinned gives back its pair's descriptor, its maps and the
\ store's lock as its session ends. The writer: TURN granted with the root
\ file's record, PAGES then COMMIT committed at the next generation, a
\ second TURN after END granted at once with the new root, which a new
\ attach pins and fetches; END after PAGES with no COMMIT leaves the last
\ commit, the pages file cut back to its end; END while the TURN waits
\ behind the collector (which waits for the writer lock the test holds)
\ cancels it, the session serving on; a COMMIT with a bad checksum, of a
\ wrong generation or of a root below the last page, and PAGES with a page
\ failing SEALED, each end the session and leave the store's record as it
\ was; a connection dropped while holding, and a throw in the writer's
\ body during PAGES (a page failing SEALED in the second chunk), each give
\ back the store's lock, every pin's descriptor and map, and the turn: a
\ new attach is granted a TURN; so does a session's task halted and killed
\ as HTTP:STOP halts and kills it, at once, its end line naming the halt.
\ The server's stop: an idle pinned session whose stopping test answers
\ true, woken as HTTP:STOP's WAKE-LIVE wakes it, ends within a second,
\ releases everything and logs its end at info as at the server's stop; a
\ session holding the turn, so woken, serves on until halted, then logs the
\ halt. The other cases' sessions pass a stopping test that answers false.
\ Descriptors and maps are counted on Linux only.
\ Run: bin/hb --load src/lib/db-serve-test.f
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/adt/result.f
require src/lib/db.f
require src/lib/net/tcp4.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/span.f
require src/lib/string.f
require src/lib/le.f
require src/lib/test/stderr.f

package DB-SERVE-TEST

$7F000001 constant LOOPBACK
\ The wire this client speaks.
1 constant PROTOCOL
1 constant PAGE-VERSION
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
\ The most pages one PAGES of these cases sends: past one chunk of the
\ server's (64 pages).
65 constant MOST-PAGES
1 constant ATTACH-OP
2 constant CREATE-OP
1 constant MISMATCH-REASON
4 constant BUSY-REASON
5 constant NAME-REASON
512 constant PAGE-BYTES
48 constant ROOT-BYTES
\ The HELLO bytes the create's task reads before DB:SERVE, as an HTTP
\ server reads past the request: the head and part of the body.
9 constant EARLY-BYTES
1048576 constant FILE-CAP

variable LISTENER
variable PORT
variable CLIENT       \ the client's connection
variable HELD         \ the first attach's connection while another runs
variable FOUND        \ descriptors found on the pages file
variable STOP-ASKED   \ what SERVE-STOPPABLE's stopping test answers
create DIR PATH-CAP allot
variable DIR-U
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
create MAPS 262144 allot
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
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: STOP ( str -- ) EXIT-STATUS:FAILURE die ;
\ A fresh private directory of stores, and the paths of its store alpha.
: SETUP ( -- )
   s" hb-db-serve" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" alpha" STORE-AT FS:JOIN-PATH STORE-U !
   STORE-AT STORE-U @ >str s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   STORE-AT STORE-U @ >str s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;

: OK? ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" a socket call failed" STOP ENDOF
   ;MATCH ;
\ The listener each session's task accepts its connection from.
: LISTEN ( -- )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N LISTENER ! ENDOF
      failed OF drop s" bind failed" STOP ENDOF
   ;MATCH
   LISTENER @ TCP4:>LISTENER 4 TCP4:LISTEN OK?
   LISTENER @ TCP4:>LISTENER TCP4:LOCAL MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N PORT ! drop ENDOF
      failed OF drop s" the listener's port is unknown" STOP ENDOF
   ;MATCH ;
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
   LOOPBACK TCP4:ADDRESS PORT @ TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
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
\ The store's checksum, FNV-1a, of n bytes at p.
: FNV ( ^u8 n -- n ) {: p:^u8 len:n :}
   $CBF29CE484222325 len 0 ?do p i + c@ xor $100000001B3 * loop ;
\ A sealed leaf of the kept tree at p for page id, its one entry the
\ leaf's key and value.
: LEAF ( n ^u8 -- ) {: id:n p:^u8 :}
   PAGE-BYTES 0 ?do 0 p i + c! loop
   PAGE-MAGIC p LE:U64! PAGE-VERSION p 8 + LE:U64! REC-TREE @ p 16 + LE:U64!
   id p 24 + LE:U64! 1 p 32 + LE:U64!
   LEAF-KEY p 40 + LE:U64! LEAF-VALUE p 48 + LE:U64!
   p PAGE-BYTES 8 - FNV p PAGE-BYTES 8 - + LE:U64! ;
\ PAGES of count leaves from page id first; page bad, unless 0, has a byte
\ changed after it was sealed.
: PAGES ( n n n -- ) {: first:n count:n bad:n :}
   PAGES-KIND >U8 PAGES-OUT c!  count PAGE-BYTES * 8 + PAGES-OUT 1 + LE:U32!
   first PAGES-OUT 5 + LE:U64!
   count 0 ?do first i + PAGES-OUT 13 + i PAGE-BYTES * + LEAF loop
   bad 0<> if
      PAGES-OUT 13 + bad first - PAGE-BYTES * + 100 + {: q:^u8 :} q c@ 1 xor >U8 q c!
   then
   CONN PAGES-OUT 13 count PAGE-BYTES * + >str TCP4:WRITE OK? ;
\ COMMIT for id of a record of the kept tree at generation gen and root
\ page root, its checksum broken when bad.
: COMMIT-FRAME ( n n n bool -- ) {: id:n gen:n root:n bad:bool :}
   COMMIT-KIND 56 HEAD! id 0 FIELD!
   ROOT-MAGIC 8 FIELD! PAGE-VERSION 16 FIELD! REC-TREE @ 24 FIELD!
   gen 32 FIELD! root 40 FIELD!
   OUT 13 + 40 FNV bad if 1 xor then 48 FIELD!
   61 SEND ;
\ COMMITTED for id: its generation.
: COMMITTED ( n -- n ) {: id:n :}
   ANSWER 16 T= COMMITTED-KIND T= 0 BODY@ id T= 8 BODY@ ;
: END-FRAME ( -- ) END-KIND 0 HEAD! 5 SEND ;

\ Bodies across more pages than FETCHED streams at once, and plain keys.
: SEED ( -- )
   [: 14 1 do i 41 BODY-BYTES 4096 >str DB:PUT-BODY loop
      200 100 do i i 7 * DB:PUT loop ;] DB:WITH-TRANSACTION ;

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
\ This process's mappings of the pages file.
: MAPPINGS ( -- n )
   s" /proc/self/maps" MAPS 262144 FS:READ-ALL {: len:n :}
   MAPS len >str PAGES$ STR:COUNT-SUB ;

: CREATE-CASE ( -- )
   s" a create, its HELLO partly early" T-LABEL
   ['] SERVE-EARLY FIRST-TASK TASK:ACTIVATE
   CONNECT PROTOCOL PAGE-VERSION CREATE-OP s" alpha" HELLO SWITCHED
   WELCOMED ENDED HANG-UP FIRST-TASK JOINED
   ROOT$ FS:EXISTS? TTRUE
   RAW PAGES$ ROOT$ ['] SEED DB:WITH-WRITER ;
\ PIN gives the root file's record; FETCH of its pages gives the pages
\ file's bytes, past one write's chunk. Answers the pin's token.
: FETCH-CASE ( -- n )
   s" PIN and FETCH of an attached store" T-LABEL
   7 PINNED {: token:n :}
   ROOT$ ROOT-FILE 64 FS:READ-ALL ROOT-BYTES T=
   RECORD$ ROOT-FILE ROOT-BYTES >str T$=
   END@ {: end:n :}
   end 64 > TTRUE
   8 token 1 end FETCH
   ANSWER end PAGE-BYTES * 8 + T= FETCHED-KIND T= 0 BODY@ 8 T=
   PAGES$ FILE FILE-CAP FS:READ-ALL end PAGE-BYTES * T=
   IN 13 + end PAGE-BYTES * >str FILE end PAGE-BYTES * >str STR:= TTRUE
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
   3 token 1 end 1+ FETCH ENDED HANG-UP FIRST-TASK JOINED ;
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
\ The test's own writer, on the store's files: it holds the writer lock
\ until UNLOCK is set.
: LOCK-HOLD ( -- )
   1 LOCKED ! begin UNLOCK @ 0= while 10 >MS TASK:SLEEP repeat ;
: LOCK-HOLDER ( -- )
   STORE [: [: LOCK-HOLD ;] DB:WRITE ;] DB:WITH-SESSION 0 TASK:RETURN ;
\ The writer lock held, the session's collector, which takes the turn and
\ then the lock on its first pass, and the TURN wait; END cancels the TURN,
\ a PIN is answered, and once the lock is free a TURN is granted.
: WAIT-CASE ( -- )
   s" END while the TURN waits behind the collector" T-LABEL
   PAGES$ ROOT$ STORE DB:CONFIGURE
   0 LOCKED ! 0 UNLOCK ! ['] LOCK-HOLDER LOCK-TASK TASK:ACTIVATE
   begin LOCKED @ 0= while 10 >MS TASK:SLEEP repeat
   FIRST-TASK ATTACH WELCOMED
   TURN-KIND 31 REQUEST END-FRAME
   32 PINNED drop
   1 UNLOCK ! LOCK-TASK JOINED
   33 GRANTED drop END-FRAME HANG-UP FIRST-TASK JOINED ;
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
   REC-END @ 1+ MOST-PAGES REC-END @ MOST-PAGES + PAGES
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
\ STOP-WAKE, then a wait of at most a second for FIRST-TASK's end.
: STOPPED-SOON ( -- )
   STOP-WAKE mono-ns {: t0:n :}
   begin FIRST-TASK TASK:DONE? 0= mono-ns t0 - 1000000000 < and while
      1 >MS TASK:SLEEP
   repeat ;
\ An idle pinned session, woken with its stopping test true, ends by
\ itself within a second (it is halted only if it has not), its end line
\ at info, and RELEASED holds; its client then reads the end of stream.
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
\ A session holding the turn, woken with its stopping test true, serves on
\ (a PIN is answered) until halted and killed as in HALT-CASE, then logs
\ the halt, and RELEASED holds.
: HOLD-STOP-CASE ( -- )
   s" a session holding the turn serves on past the server's stop until halted" T-LABEL
   ATTACH-STOPPABLE 101 PINNED drop 102 GRANTED drop
   s" hold-stop.log" LOG$ STDERR:CAPTURE
   [: STOP-WAKE 200 >MS TASK:SLEEP FIRST-TASK TASK:DONE? TFALSE
      103 PINNED drop FIRST-TASK TASK:DONE? TFALSE
      FIRST-TASK TASK:HALT FIRST-TASK TASK:KILL ;] [: STDERR:;CAPTURE ;] finally
   s" hold-stop.log" LOG$ s" ended by a halt of its task" LOGGED 1 T=
   s" hold-stop.log" LOG$ s" server's stop" LOGGED 0 T=
   CLIENT @ HELD !  RELEASED  HELD @ CLIENT !
   ENDED HANG-UP ;
: REFUSED-CASE ( n n u8 str n -- ) {: protocol:n version:n op:u8 name:str reason:n :}
   FIRST-TASK protocol version op name OPEN
   reason REFUSED ENDED HANG-UP FIRST-TASK JOINED ;
: REFUSALS ( -- )
   s" another protocol refused" T-LABEL
   PROTOCOL 1+ PAGE-VERSION ATTACH-OP s" alpha" MISMATCH-REASON REFUSED-CASE
   s" another page version refused" T-LABEL
   PROTOCOL PAGE-VERSION 1+ ATTACH-OP s" alpha" MISMATCH-REASON REFUSED-CASE
   s" a bad name refused" T-LABEL
   PROTOCOL PAGE-VERSION ATTACH-OP s" Bad_Name" NAME-REASON REFUSED-CASE ;

: CASES ( -- )
   LISTEN CREATE-CASE
   FIRST-TASK ATTACH WELCOMED
   FETCH-CASE BUSY-CASE UNPIN-CASE
   DROP-CASE PAST-END-CASE
   COMMIT-CASE ABORT-CASE WAIT-CASE CHECK-CASES HOLD-DROP-CASE PAGES-THROW-CASE
   HALT-CASE STOP-CASE HOLD-STOP-CASE
   REFUSALS
   LISTENER @ TCP4:>LISTENER TCP4:CLOSE-LISTENER OK? ;
: RUN ( -- )
   T-RESET SETUP
   ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally
   T-REPORT ;
RUN
;package
