\ db-gc-test.f - the collector on a store in a fresh private directory: a
\ snapshot's map outlives the pages file's doubling, a later snapshot's map
\ of the collector's new pair and the removal of its own pair, and
\ CONFIGURE drops the database's map. Mappings are counted on Linux only.
\ After CONFIGURE, a first write that grows nothing does not signal the
\ collector: it sets the baseline a later write signals past. When a
\ collection that published a copy ends, the retired pair is unmapped and the
\ copy's first open reads none of its pages, which the collector's check marked.
\ That first collection starts on a lock file holding the tag alone, as an
\ unchecked store's does, and records the new pair. A start
\ walks the store only when it has grown past its check record's threshold:
\ under 1024 pages of garbage since the record keep the selection, though the
\ store is past 1024 pages and the copy worth making; the same store with
\ the record removed collects; a checked store grown past the threshold
\ with no collector running collects at its next start; one grown past it
\ with live bodies only walks, publishes nothing and records the size it walked.
\ A commit made between a pass's estimate and its copy leaves the pass to
\ publish, that commit in the copy, so a store written all the time shrinks.
\ REQUEST-GC has a store collected that has not grown enough for a write
\ or a start to. A lock file an earlier Habu left empty is read, written,
\ collected and asked for a collection, and stays empty.
\ A database configured again, as by a new process, walks nothing for what was
\ written under its record's threshold. A write after another process's
\ collection, here another database on the same paths, walks nothing either, and
\ one after another process's deletion and collection wakes the collector. A
\ store whose dead pages are close to a fifth of its live ones is walked again
\ only for a twentieth of these, and copied before it holds 1.27 times them.
require src/lib/db.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/string.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/test/wait.f

package DB-GC-TEST
private
EXPORT DB:GATE
EXPORT DB:GATE-HELD
EXPORT DB:DATABASE-FIRST
EXPORT DB:DATABASE-LAST
EXPORT DB:GC-ATTEMPT
EXPORT DB:DATABASE-GC-DUE
EXPORT DB:DATABASE-GC-ASKED
EXPORT DB:DATABASE-GC-DESTRUCTIVE
EXPORT DB:DATABASE-GC-NEXT
EXPORT DB:DATABASE-GC-NOT-BEFORE
EXPORT DB:GC-PASS
EXPORT DB:COPY-COST
EXPORT DB:COMMITTED-ROOT
EXPORT DB:WORTH-COPY?
EXPORT DB:STAT-PAGE-READS
TYPED-VARIABLE STORE DB:database
TYPED-VARIABLE FRESH DB:database
TYPED-VARIABLE KEPT DB:database
TYPED-VARIABLE OTHER DB:database
variable CALLS
variable PARKED
variable GO
variable HOLDS
variable LAST-ID
create RAW DB:HANDLE-BYTES allot
create BEFORE 4096 allot
create AFTER 4096 allot
create RETIRED-LARGE 2097152 allot
create READBACK 4096 allot
create MAPS 262144 allot
create NEW-PAIR 4096 allot
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create FRESH-PAGES-AT PATH-CAP allot
variable FRESH-PAGES-U
create FRESH-ROOT-AT PATH-CAP allot
variable FRESH-ROOT-U
create KEPT-PAGES-AT PATH-CAP allot
variable KEPT-PAGES-U
create KEPT-ROOT-AT PATH-CAP allot
variable KEPT-ROOT-U
create COPY-PAGES-AT PATH-CAP allot
variable COPY-PAGES-U
create COPY-ROOT-AT PATH-CAP allot
variable COPY-ROOT-U
create OTHER-PAGES-AT PATH-CAP allot
variable OTHER-PAGES-U
create LOCK-AT PATH-CAP allot
variable LOCK-U
create FILE-BUF 64 allot
variable STEPS
variable WALKS
: DIR$ ( -- str ) DIR DIR-U @ >str ;
\ The path DIR/name into at, its length into len.
: PLACE ( str ^u8 ^n -- ) {: name:str at:^u8 len:^n :}
   DIR$ name at FS:JOIN-PATH len ! ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: FRESH-PAGES$ ( -- str ) FRESH-PAGES-AT FRESH-PAGES-U @ >str ;
: FRESH-PATHS ( -- str str ) FRESH-PAGES$ FRESH-ROOT-AT FRESH-ROOT-U @ >str ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-gc" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U !
   DIR$ s" fresh-pages" FRESH-PAGES-AT FS:JOIN-PATH FRESH-PAGES-U !
   DIR$ s" fresh-root" FRESH-ROOT-AT FS:JOIN-PATH FRESH-ROOT-U !
   s" kept-pages" KEPT-PAGES-AT KEPT-PAGES-U PLACE
   s" kept-root" KEPT-ROOT-AT KEPT-ROOT-U PLACE
   s" kept-root.native-1.pages" COPY-PAGES-AT COPY-PAGES-U PLACE
   s" kept-root.native-1.root" COPY-ROOT-AT COPY-ROOT-U PLACE
   s" kept-root.native-2.pages" OTHER-PAGES-AT OTHER-PAGES-U PLACE
   s" kept-root.native-lock" LOCK-AT LOCK-U PLACE ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: CHECK ( bool -- ) 0= if -1 throw then ;
\ The kind and size of the body at id, copied into out.
: BODY ( n ^u8 n -- n n ) {: id:n out:^u8 cap:n :}
   id DB:GET CHECK {: head:n :} id head out cap DB:READ-BODY ;
: EXPECT ( ^u8 -- ) {: expected:^ :}
   1 READBACK 4096 BODY 4096 = CHECK 41 = CHECK
   READBACK 4096 >str expected 4096 >str STR:= CHECK ;
\ A branch-root tree interleaves scalar keys with several leaves of packed
\ records; each long record crosses one or more body-frame boundaries.
: SEED-MIXED ( -- )
   41 2 do
      i 10000 - i 3 * 17 + DB:PUT
      i 41 BEFORE 701 >str DB:PUT-BODY
   loop ;
: EXPECT-MIXED ( -- )
   41 2 do
      i 10000 - DB:GET CHECK i 3 * 17 + = CHECK
      i READBACK 4096 BODY 701 = CHECK 41 = CHECK
      READBACK 701 >str BEFORE 701 >str STR:= CHECK
   loop ;
: INIT ( -- )
   PATHS DB:CREATE-STORE
   [: 1 41 BEFORE 4096 >str DB:PUT-BODY SEED-MIXED ;]
   DB:WITH-TRANSACTION DB:CLOSE ;
: STEP ( ^DB:session n -- ) {: st:^ i:n :}
   i 1 and 0= if BEFORE AFTER else AFTER BEFORE then {: from:^ to:^ :}
   st [: from EXPECT 1 41 to 4096 >str DB:PUT-BODY ;]
   DB:UPDATE ;
: CHURN ( -- )
   STORE [: 513 0 do dup i STEP loop drop ;] DB:WITH-SESSION ;
: WAIT-SWITCH ( -- )
   [: ROOT$ FS:FILE-SIZE 32 = PAGES$ FS:EXISTS? 0= and ;] TEST-WAIT:POLL ;
: CURRENT ( -- ) STORE [: [: AFTER EXPECT ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ This process's mappings of path: /proc/self/maps names each one's file,
\ with " (deleted)" after a removed one.
: MAPPINGS ( str -- n ) {: path:str :}
   s" /proc/self/maps" MAPS 262144 FS:READ-ALL {: len:n :}
   MAPS len >str path STR:COUNT-SUB ;
: HELD ( str -- ) HB-TARGET-LINUX? if MAPPINGS 0 > CHECK else drop then ;
: GONE ( str -- ) HB-TARGET-LINUX? if MAPPINGS 0= CHECK else drop then ;
\ The collector's pairs: root.native-1.pages and root.native-2.pages.
: PAIRS ( -- str )
   ROOT$ {: root:str :} s" .native-" {: tail:str :}
   root STR:DATA NEW-PAIR root STR:LEN BYTE-COPY
   tail STR:DATA NEW-PAIR root STR:LEN + tail STR:LEN BYTE-COPY
   NEW-PAIR root STR:LEN tail STR:LEN + >str ;
: MAPPED ( n -- ) HB-TARGET-LINUX? if PAGES$ MAPPINGS = CHECK else drop then ;
: LOOK ( -- ) STORE [: [: BEFORE EXPECT ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ CONFIGURE drops the database's map; a leaked one stays mapped beside the next.
: RECONFIGURED ( -- ) LOOK PATHS STORE DB:CONFIGURE LOOK 1 MAPPED ;
\ Writes in pairs, so record 1 holds BEFORE again, until the pages file is past
\ twice size bytes.
: GROW ( n -- ) {: size:n :}
   STORE [: begin PAGES$ FS:FILE-SIZE size 2 * <= while
         dup 0 STEP dup 1 STEP
      repeat drop ;] DB:WITH-SESSION ;
\ A store past its map's cap grows the map by an extent; the map keeps both
\ mapped while it lives, and the database keeps the map.
: OUTGROWN ( -- )
   PAGES$ FS:FILE-SIZE GROW
   STORE [: [: DB:VERIFY BEFORE EXPECT EXPECT-MIXED 2 MAPPED ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION
   BEFORE EXPECT EXPECT-MIXED ;
: DOUBLED ( -- )
   STORE [: ['] OUTGROWN DB:SNAPSHOT ;] DB:WITH-SESSION 2 MAPPED ;
\ The snapshot's map outlives the file's doubling, a later snapshot's map of
\ the collector's new pair, and the removal of its own pair.
: PINNED ( -- )
   BEFORE EXPECT PAGES$ HELD CHURN WAIT-SWITCH CURRENT
   DB:VERIFY BEFORE EXPECT EXPECT-MIXED ;
: TEST ( -- )
   STORE [: ['] PINNED DB:SNAPSHOT ;] DB:WITH-SESSION
   PAGES$ GONE
   STORE [: [: DB:VERIFY AFTER EXPECT EXPECT-MIXED PAIRS HELD ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION ;
: CASES ( -- )
   4096 0 do 126 AFTER i + c! loop
   RAW ['] INIT DB:WITH-HANDLE
   PATHS STORE DB:CONFIGURE RECONFIGURED DOUBLED
   STORE DB:START-GC
   ['] TEST [: STORE DB:STOP-GC ;] finally
   PAGES$ FS:EXISTS? 0= CHECK
   s" a pinned snapshot keeps its map past doubling and the collector's switch" type cr ;
\ The collector's first pass waits here, before it collects, until GO.
: HOLD ( ^DB:database -- bool ) drop
   1 PARKED atomic!  [: GO atomic@ 0<> ;] TEST-WAIT:POLL  false ;
\ One transaction of new bodies on FRESH's store.
: FILL ( -- )
   FRESH [: [: 32 0 do
            LAST-ID @ 1+ dup LAST-ID ! 41 BEFORE 4096 >str DB:PUT-BODY
         loop ;] DB:UPDATE ;] DB:WITH-SESSION ;
: FILL-PAST ( n -- ) {: size:n :}
   begin FRESH-PAGES$ FS:FILE-SIZE size <= while FILL repeat ;
\ With the collector parked in HOLD; baselines never exceed 2.25 x end.
: SIGNALS ( -- )
   [: PARKED atomic@ 0<> ;] TEST-WAIT:POLL
   FRESH-PAGES$ FS:FILE-SIZE {: size:n :}
   FRESH [: [: ;] DB:WRITE ;] DB:WITH-SESSION
   FRESH DATABASE-GC-DUE atomic@ 0= CHECK
   size 3 * FILL-PAST
   FRESH DATABASE-GC-DUE atomic@ 1 = CHECK ;
\ On a store past RECHECK-PAGES' 512 KiB.
: BASELINE ( -- )
   RAW [: FRESH-PATHS DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE
   FRESH-PATHS FRESH DB:CONFIGURE  1000 LAST-ID !  2097152 FILL-PAST
   0 PARKED !  0 GO !
   FRESH ['] HOLD DB:START-GC-WITH
   ['] SIGNALS [: 1 GO atomic!  FRESH DB:STOP-GC ;] finally
   s" a write that grows nothing sets the collector's baseline" type cr ;
\ The collector's maintenance callback: more work on its first call, so its
\ second comes on the next pass, once the first pass's collection has ended.
: COUNTED ( ^DB:database -- bool ) drop CALLS atomic@ 1+ dup CALLS atomic! 1 = ;
\ KEPT's collector, stopped once its first pass has ended.
: COLLECT ( -- )
   0 CALLS !  KEPT ['] COUNTED DB:START-GC-WITH
   [: [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL ;] [: KEPT DB:STOP-GC ;] finally ;
: KEPT-PAGES$ ( -- str ) KEPT-PAGES-AT KEPT-PAGES-U @ >str ;
: KEPT-ROOT$ ( -- str ) KEPT-ROOT-AT KEPT-ROOT-U @ >str ;
: COPY-PAGES$ ( -- str ) COPY-PAGES-AT COPY-PAGES-U @ >str ;
: COPY-PATHS ( -- str str ) COPY-PAGES$ COPY-ROOT-AT COPY-ROOT-U @ >str ;
\ Body 1 rewritten 200 times: some 2000 pages, a few of them live.
: KEPT-STORE ( -- )
   RAW [: KEPT-PAGES$ KEPT-ROOT$ DB:CREATE-STORE
      [: 1 41 BEFORE 4096 >str DB:PUT-BODY ;] DB:WITH-TRANSACTION DB:CLOSE ;]
   DB:WITH-HANDLE
   KEPT-PAGES$ KEPT-ROOT$ KEPT DB:CONFIGURE
   KEPT [: 200 0 do dup i STEP loop drop ;] DB:WITH-SESSION ;
: KEPT-CASE ( -- )
   KEPT-STORE COLLECT  KEPT-PAGES$ GONE
   RAW [: DB:TELEMETRY-RESET true DB:TELEMETRY! ;] DB:WITH-HANDLE
   RAW COPY-PATHS [: DB:VERIFY STAT-PAGE-READS DB:TELEMETRY@ ;] DB:WITH-READ
   0= CHECK
   s" a collection's end unmaps the retired pair, and the copy's first open reads none of its pages" type cr ;
: LOCK$ ( -- str ) LOCK-AT LOCK-U @ >str ;
\ KEPT's selected token, from the selector its root path holds.
: TOKEN ( -- n ) KEPT-ROOT$ FILE-BUF 64 FS:READ-ALL 32 = CHECK FILE-BUF 8 + LE:U64@ ;
\ KEPT's check record: the tag, then the token and page count it names.
: RECORD ( -- n n )
   LOCK$ FILE-BUF 64 FS:READ-ALL 34 = CHECK
   FILE-BUF 18 >str s" zen-native-pair/v1" STR:= CHECK
   FILE-BUF 18 + LE:U64@ FILE-BUF 26 + LE:U64@ ;
\ The selected pair's size in pages.
: SIZE ( -- n )
   TOKEN 1 and 0<> if COPY-PAGES$ else OTHER-PAGES-AT OTHER-PAGES-U @ >str then
   FS:FILE-SIZE 512 / ;
\ Body 1 rewritten until the selected pair holds n pages.
: GARBAGE-TO ( n -- ) {: n:n :}
   KEPT [: begin SIZE n < while dup STEPS @ STEP 1 STEPS +! repeat drop ;] DB:WITH-SESSION ;
\ Sixty more bodies of 4096 bytes, all live: some 600 pages.
: PLAIN-STEP ( ^DB:session -- )
   {: st:^ :} SIZE {: version:n :}
   st [: 128 0 do i 100000 - version DB:PUT loop ;] DB:UPDATE ;
: PLAIN-GARBAGE-TO ( n -- ) {: n:n :}
   KEPT [: begin SIZE n < while dup PLAIN-STEP repeat drop ;] DB:WITH-SESSION ;
\ Sixty more bodies of 4096 bytes, all live: some 600 pages.
: LIVE ( -- )
   KEPT [: 2 0 do dup [: 30 0 do
         LAST-ID @ 1+ dup LAST-ID ! 41 BEFORE 4096 >str DB:PUT-BODY
      loop ;] DB:UPDATE loop drop ;] DB:WITH-SESSION ;
\ A start's collection; whether it published a new pair.
: PUBLISHED? ( -- bool ) TOKEN COLLECT TOKEN <> ;
: CHECKED-CASES ( -- )
   200 STEPS !  5000 LAST-ID !
   RECORD drop TOKEN = CHECK
   LIVE  RECORD nip 1224 + GARBAGE-TO  PUBLISHED? CHECK
   RECORD {: token:n pages:n :}  token TOKEN = CHECK  pages 224 >= CHECK
   pages 800 + PLAIN-GARBAGE-TO  SIZE 1024 >= CHECK  PUBLISHED? 0= CHECK
   RECORD pages = CHECK token = CHECK
   s" under 1024 pages of garbage since the check record keep the selection" type cr
   LOCK$ s" zen-native-pair/v1" FS:ATOMIC-WRITE-FILE  PUBLISHED? CHECK
   RECORD drop TOKEN = CHECK
   s" a lock file holding the tag alone collects as an unchecked store" type cr
   RECORD nip 800 + GARBAGE-TO  LOCK$ FS:FILE-SIZE 18 = CHECK
   PUBLISHED? CHECK
   s" committed body retirement invalidates a check below the growth threshold" type cr
   RECORD nip 1224 + GARBAGE-TO  PUBLISHED? CHECK
   s" a checked store grown past its threshold collects at its next start" type cr
   RECORD nip dup 4 / 1024 max + {: due:n :}
   begin SIZE due < while LIVE repeat
   SIZE {: walked:n :}  PUBLISHED? 0= CHECK
   RECORD walked = CHECK TOKEN = CHECK
   s" a walk that finds no copy worth making records the size it walked" type cr ;
\ KEPT passes every check and holds the last step's body.
: WHOLE ( -- )
   KEPT [: [: DB:VERIFY  STEPS @ 1 and 0= if BEFORE else AFTER then EXPECT ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION ;
\ How many tasks wait for KEPT's writer turn: none, one, or two for more.
: QUEUED ( -- n )
   KEPT DATABASE-FIRST @ {: first:^ :}
   first NULL-PTR = if 0 exit then
   first KEPT DATABASE-LAST @ = if 1 else 2 then ;
: WAITERS ( -- n ) KEPT GATE ['] QUEUED GATE-HELD ;
\ Holds the turn until the pass waits for it and LATE behind the pass.
: HOLDER ( -- )
   KEPT [: [: 1 HOLDS atomic!  [: WAITERS 2 = ;] TEST-WAIT:POLL ;] DB:WRITE ;] DB:WITH-SESSION
   0 TASK:RETURN ;
\ Has the turn between the pass's two holds of it, and commits only once the
\ pass waits for the second, its estimate made.
: LATE ( -- )
   [: WAITERS 1 = ;] TEST-WAIT:POLL
   KEPT [: [: [: WAITERS 1 = ;] TEST-WAIT:POLL
      1 41 STEPS @ 1 and 0= if AFTER else BEFORE then 4096 >str DB:PUT-BODY ;]
      DB:UPDATE ;] DB:WITH-SESSION
   1 STEPS +!  0 TASK:RETURN ;
: LATE-LIVE ( -- )
   [: WAITERS 1 = ;] TEST-WAIT:POLL
   KEPT [: [: [: WAITERS 1 = ;] TEST-WAIT:POLL
      LAST-ID @ 1+ dup LAST-ID ! 41 BEFORE 4096 >str DB:PUT-BODY ;]
      DB:UPDATE ;] DB:WITH-SESSION 0 TASK:RETURN ;
: LATE-LARGE ( -- )
   [: WAITERS 1 = ;] TEST-WAIT:POLL
   KEPT [: [: [: WAITERS 1 = ;] TEST-WAIT:POLL
      LAST-ID @ 1+ dup LAST-ID ! 41 RETIRED-LARGE 2097152 >str DB:PUT-BODY ;]
      DB:UPDATE ;] DB:WITH-SESSION 0 TASK:RETURN ;
: STARTED ( [ -- ] -- ^n ) {: body :} 1048576 TASK:NEW {: t:^n :} body t TASK:ACTIVATE t ;
: JOINED ( ^n -- ) {: t:^n :}
   t TASK:JOIN MATCH result ok OF drop ENDOF err OF throw ENDOF ;MATCH t TASK:FREE ;
\ A pass of the collector on this task, which LATE's commit overtakes.
: OVERTAKEN ( [ -- ] -- bool ) {: body :}
   0 HOLDS !  ['] HOLDER STARTED {: holder:^n :}
   [: HOLDS atomic@ 1 = ;] TEST-WAIT:POLL
   body STARTED {: late:^n :}
   KEPT GC-ATTEMPT  holder JOINED late JOINED ;
: MARKER-CASE ( -- )
   TOKEN {: held:n :}
   LOCK$ s" zen-native-pair/v1" FS:ATOMIC-WRITE-FILE
   SIZE {: pages:n :} ['] LATE-LIVE OVERTAKEN 0= CHECK TOKEN held = CHECK
   RECORD pages = CHECK held = CHECK
   LOCK$ s" zen-native-pair/v1" FS:ATOMIC-WRITE-FILE
   ['] LATE OVERTAKEN 0= CHECK TOKEN held = CHECK LOCK$ FS:FILE-SIZE 18 = CHECK
   KEPT GC-ATTEMPT 0= CHECK RECORD drop TOKEN = CHECK WHOLE
   s" append during an estimate consumes its old marker; new body retirement survives" type cr ;
: OVERTAKEN-CASE ( -- )
   RECORD nip 1224 + GARBAGE-TO  TOKEN {: held:n :}
   ['] LATE OVERTAKEN TOKEN held = or if
      s" a commit during a collector's estimate ended its pass with no copy" type cr -1 throw
   then
   RECORD drop TOKEN = CHECK  WHOLE
   s" a commit during a collector's estimate does not end its pass" type cr ;
\ Rewrites that make a copy worth making and stay under the 1024 pages past
\ the check record that a write and a start ask after.
: REWRITTEN ( -- ) RECORD nip 800 + PLAIN-GARBAGE-TO ;
\ The first pass finds the store too little grown to walk; only the request has
\ it collected.
: REQUESTED ( -- )
   TOKEN {: held:n :}
   [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
   KEPT DATABASE-GC-DUE atomic@ 0= TOKEN held = and CHECK
   KEPT DB:REQUEST-GC
   [: TOKEN held <> ;] TEST-WAIT:POLL ;
: REQUEST-CASE ( -- )
   REWRITTEN  KEPT DB:REQUEST-GC  KEPT DATABASE-GC-DUE atomic@ 0= CHECK
   0 CALLS !  KEPT ['] COUNTED DB:START-GC-WITH
   ['] REQUESTED [: KEPT DB:STOP-GC ;] finally
   WHOLE
   s" a request collects what no growth would, and does nothing with no collector" type cr ;
\ A start's collection of a store no record speaks for, then one asked for.
: UNTAGGED-PASSES ( -- )
   [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
   TOKEN {: held:n :} SIZE 800 + PLAIN-GARBAGE-TO
   KEPT DB:REQUEST-GC
   [: TOKEN held <> ;] TEST-WAIT:POLL ;
: UNTAGGED-CASE ( -- )
   LOCK$ s" " FS:WRITE-ALL
   SIZE 1224 + GARBAGE-TO  TOKEN {: held:n :}
   0 CALLS !  KEPT ['] COUNTED DB:START-GC-WITH
   ['] UNTAGGED-PASSES [: KEPT DB:STOP-GC ;] finally
   TOKEN held 2 + = CHECK  LOCK$ FS:FILE-SIZE 0= CHECK
   WHOLE
   s" a lock file an earlier Habu left empty is a store's, and stays empty" type cr ;
\ KEPT's database as a process that starts on its store has it.
: RESTARTED ( -- ) KEPT-PAGES$ KEPT-ROOT$ KEPT DB:CONFIGURE ;
: RESTART-CASE ( -- )
   REWRITTEN  RESTARTED  PUBLISHED? if
      s" a start walked a store written little since its last check" type cr -1 throw
   then
   WHOLE
   s" a start walks nothing for what was written under its store's threshold" type cr ;
\ Runs body with KEPT's collector parked in HOLD, so the passes its writes ask
\ for are PASS's, on this task.
: PARKED-PASSES ( [ -- ] -- ) {: body :}
   0 PARKED !  0 GO !  0 WALKS !
   KEPT ['] HOLD DB:START-GC-WITH
   [: [: PARKED atomic@ 0<> ;] TEST-WAIT:POLL  body execute ;]
   [: 1 GO atomic!  KEPT DB:STOP-GC ;] finally ;
\ The pass the last write asked for, if it did, counted when it walked: a walk
\ records the size it covered or the copy it led to.
: PASS ( -- )
   KEPT DATABASE-GC-DUE atomic@ 0= if exit then
   0 KEPT DATABASE-GC-DUE atomic!
   LOCK$ FS:FILE-SIZE 34 = if RECORD else TOKEN -1 then {: token:n pages:n :}
   KEPT true GC-PASS drop
   RECORD pages <> swap token <> or if 1 WALKS +! then ;
\ One small write, and its pass.
: STEPPED ( -- ) SIZE 1+ PLAIN-GARBAGE-TO PASS ;
\ A pass of db's collector on this task that walks whatever was written.
: WALKED ( ^DB:database -- ) {: db:^ :}
   1 db DATABASE-GC-ASKED atomic!  db true GC-PASS drop ;
\ KEPT's store collected through OTHER, as by another process.
: COLLECT-OTHER ( -- )
   KEPT-PAGES$ KEPT-ROOT$ OTHER DB:CONFIGURE
   TOKEN {: held:n :}  OTHER WALKED  TOKEN held <> CHECK ;
\ KEPT's last walk leaves the store as it is, larger than the other's copy.
: OTHER-PASSES ( -- )
   KEPT WALKED  SIZE 400 + PLAIN-GARBAGE-TO  KEPT WALKED
   SIZE 400 + PLAIN-GARBAGE-TO  COLLECT-OTHER
   STEPPED STEPPED  WALKS @ 0<> if
      s" a store another process had just collected was walked" type cr -1 throw
   then ;
: OTHER-CASE ( -- )
   ['] OTHER-PASSES PARKED-PASSES  WHOLE
   s" a write after another process's collection walks nothing" type cr ;
\ A start finds little written; then another process deletes most of the store
\ and collects it. This one's next write has to see that.
: SHRUNK-PASSES ( -- )
   KEPT GC-ATTEMPT drop
   KEPT-PAGES$ KEPT-ROOT$ OTHER DB:CONFIGURE
   OTHER [: [: LAST-ID @ 1+ 5001 do i DB:DELETE drop loop ;] DB:UPDATE ;] DB:WITH-SESSION
   OTHER WALKED  SIZE 1+ PLAIN-GARBAGE-TO
   KEPT DATABASE-GC-DUE atomic@ 0= if
      s" a store another process had shrunk kept the threshold of its old size" type cr -1 throw
   then ;
: SHRUNK-CASE ( -- )
   RESTARTED  ['] SHRUNK-PASSES PARKED-PASSES  WHOLE
   s" a start's threshold follows a store another process shrinks" type cr ;
\ Thirty of LIVE's bodies rewritten in one commit: some 300 pages, all dead
\ with the next.
: STALE ( -- )
   KEPT [: [: 30 0 do 5001 i + 41 AFTER 4096 >str DB:PUT-BODY loop ;] DB:UPDATE ;] DB:WITH-SESSION ;
\ The store, nearly all live, brought near its limit at 1.17 times its size:
\ then new bodies, which use up none of what is left, then rewritten ones until
\ the copy.
: DENSE ( -- n )
   KEPT [: [: COMMITTED-ROOT @ 0 COPY-COST ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
: LIMIT-PASSES ( -- )
   DENSE {: live:n :}
   begin SIZE live 117 * 100 / < while STALE PASS repeat
   SIZE live 20 / 3 * + {: until:n :}  0 WALKS !
   begin SIZE until < while LIVE PASS repeat
   WALKS @ 4 > if
      s" a store near its limit was walked again for less than a twentieth of it" type cr -1 throw
   then
   TOKEN {: held:n :}
   begin STALE SIZE PASS TOKEN held = while drop repeat
   100 * SIZE 127 * < CHECK ;
\ On a store of some 60000 pages just walked, a twentieth of which is three
\ times RECHECK-PAGES.
: LIMIT-CASE ( -- )
   LOCK$ s" zen-native-pair/v1" FS:ATOMIC-WRITE-FILE
   begin SIZE 60000 < while LIVE repeat
   KEPT GC-ATTEMPT drop
   ['] LIMIT-PASSES PARKED-PASSES  WHOLE
   s" a store near its limit is walked for each twentieth of it written, and copied in time" type cr ;
: DECLINE-CASE ( -- )
   DENSE {: dense:n :} dense dense 5 / 512 max + 16 + PLAIN-GARBAGE-TO
   KEPT [: [: COMMITTED-ROOT @ 0 COPY-COST WORTH-COPY? CHECK ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION
   DENSE SIZE - {: delta:n :}
   TOKEN {: held:n :} ['] LATE-LARGE OVERTAKEN 0= CHECK TOKEN held = CHECK
   KEPT DATABASE-GC-NEXT atomic@ SIZE dup delta + 20 / 1024 max + = CHECK WHOLE
   s" live growth that declines a worthwhile copy schedules its minimum-growth recheck" type cr ;
: FAILED-PASS ( -- )
   [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
   FRESH DATABASE-GC-ASKED atomic@ 1 = CHECK
   1 FRESH DATABASE-GC-DESTRUCTIVE atomic!
   FRESH false GC-PASS 0= CHECK
   FRESH DATABASE-GC-DESTRUCTIVE atomic@ 0= CHECK
   FRESH DATABASE-GC-NOT-BEFORE atomic@ 0= CHECK
   FRESH DATABASE-GC-ASKED atomic@ 1 = CHECK
   FRESH false GC-PASS 0= CHECK ;
: FAILED-CASE ( -- )
   \ No directory: a real first-lock failure, not a fake collector result.
   s" missing/pages" FRESH-PAGES-AT FRESH-PAGES-U PLACE
   s" missing/root" FRESH-ROOT-AT FRESH-ROOT-U PLACE
   FRESH-PATHS FRESH DB:CONFIGURE
   0 CALLS ! FRESH ['] COUNTED DB:START-GC-WITH
   ['] FAILED-PASS [: FRESH DB:STOP-GC ;] finally
   s" a failed collector attempt retains its request but never signals itself" type cr ;
\ A single large retirement changes almost no physical pages; growth alone
\ cannot observe it. A throw after COMMIT still publishes the dirty input.
: RETIRE-SEED ( -- )
   FRESH-PATHS DB:CREATE-STORE DB:TX-BEGIN DB:DENSE-BOOTSTRAP
   1 41 RETIRED-LARGE 2097152 >str DB:PUT-BODY
   2 41 BEFORE 4096 >str DB:PUT-BODY DB:COMMIT DB:CLOSE ;
: COMMITTED-THROW ( -- )
   FRESH [: [: DB:TX-BEGIN 1 DB:DELETE CHECK DB:COMMIT -123 throw ;]
      DB:WRITE ;] DB:WITH-SESSION ;
: RETIRE-PASS ( -- )
   [: CALLS atomic@ 2 >= ;] TEST-WAIT:POLL
   FRESH [: [: 3 41 BEFORE 4096 >str DB:PUT-BODY ;] DB:UPDATE ;] DB:WITH-SESSION
   FRESH DATABASE-GC-DESTRUCTIVE atomic@ 0= CHECK
   FRESH [: [: DB:TX-BEGIN 1 DB:DELETE CHECK DB:TX-ABORT ;] DB:WRITE ;] DB:WITH-SESSION
   FRESH DATABASE-GC-DESTRUCTIVE atomic@ 0= CHECK
   ['] COMMITTED-THROW catch -123 = CHECK
   [: FRESH-ROOT-AT FRESH-ROOT-U @ >str FS:FILE-SIZE 32 = ;] TEST-WAIT:POLL
   FRESH [: [: DB:VERIFY 1 DB:GET nip 0= CHECK 2 DB:GET nip CHECK 3 DB:GET nip CHECK ;]
      DB:SNAPSHOT ;] DB:WITH-SESSION ;
: RETIRE-CASE ( -- )
   s" retirement-pages" FRESH-PAGES-AT FRESH-PAGES-U PLACE
   s" retirement-root" FRESH-ROOT-AT FRESH-ROOT-U PLACE
   RAW ['] RETIRE-SEED DB:WITH-HANDLE FRESH-PATHS FRESH DB:CONFIGURE
   0 CALLS ! FRESH ['] COUNTED DB:START-GC-WITH
   ['] RETIRE-PASS [: FRESH DB:STOP-GC ;] finally
   s" only committed retirement triggers collection without growth or explicit request" type cr ;
: RUN ( -- )
   SETUP [: CASES BASELINE KEPT-CASE CHECKED-CASES MARKER-CASE OVERTAKEN-CASE REQUEST-CASE
      RESTART-CASE OTHER-CASE UNTAGGED-CASE DECLINE-CASE LIMIT-CASE SHRUNK-CASE FAILED-CASE RETIRE-CASE ;] [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
