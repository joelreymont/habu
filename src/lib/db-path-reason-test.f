\ db-path-reason-test.f - each E-PATH DB throws states its issue through
\ REASON, naming the paths it is about, on stores in a fresh private
\ directory: CREATE-STORE's unset, too long, equal and apart paths (PATHS)
\ and its root record that exists already; a writer's (DB:WRITE) unset
\ paths, a pages file named as the store's lock file or as a shadow pair's
\ file, a root path too long for its siblings' names (SUFFIX), a lock file
\ of another size than its tag or of other bytes (CHECK-TAG), and a shadow
\ pair file found without the lock file (ENSURE-LOCK), which makes no lock
\ file; a snapshot's unset paths; and COMPACT-TO's unset, equal, existing
\ and apart paths. Also a session's E-STATE once its database is configured
\ with a longer root path (SUFFIX). Not reached: INITIAL-ROOT's root record
\ made by another process between CREATE-STORE's check and its create, and a
\ collector's shadow root found made already (CREATE-DURABLE), each a race
\ with another process.
\ Run: bin/hb --load src/lib/db-path-reason-test.f

require src/lib/test/assert.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/db.f

package DB-PATH-REASON-TEST
private
TYPED-VARIABLE TDB DB:database
create RAW DB:HANDLE-BYTES allot
create DIR PATH-CAP allot
variable DIR-U
create CASE-AT PATH-CAP allot
variable CASE-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
create OTHER-AT PATH-CAP allot
variable OTHER-U
create LONG PATH-CAP 16 + allot
create LIMIT-AT 64 allot
create LOCK-AT PATH-CAP allot
create PAIR-AT PATH-CAP allot
create TEXT-AT PATH-CAP allot
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: CASE$ ( -- str ) CASE-AT CASE-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
: OTHER$ ( -- str ) OTHER-AT OTHER-U @ >str ;
\ The case's own directory, made, with pages and root in it.
: IN-CASE ( str -- ) {: name:str :}
   DIR$ name CASE-AT FS:JOIN-PATH CASE-U !  CASE$ FS:MAKE-DIR
   CASE$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   CASE$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
\ OTHER names name in the case's directory.
: OTHER! ( str -- ) CASE$ swap OTHER-AT FS:JOIN-PATH OTHER-U ! ;
\ a then b, in buf.
: JOINED ( str str ^u8 -- str ) {: a:str b:str buf:^u8 :}
   a STR:DATA buf a STR:LEN BYTE-COPY
   b STR:DATA buf a STR:LEN + b STR:LEN BYTE-COPY
   buf a STR:LEN b STR:LEN + >str ;
\ n bytes of `r`, a relative path no call opens.
: LONG$ ( n -- str ) {: n:n :}
   n 0 ?do 114 LONG i + c! loop LONG n >str ;

\ PATHS's reason for a root path past the target's PATH-CAP, after the path.
: ROOT-LIMIT$ ( -- str )
   s"  is longer than the " PATH-CAP FMT:INT$ LIMIT-AT JOINED
   s"  bytes a store's root path may be" LIMIT-AT JOINED ;

\ Whether part occurs in s.
: HOLDS? ( str str -- bool ) {: s:str part:str :}
   s part STR:COUNT-SUB 0<> part STR:LEN 0= or ;
\ The body throws E-PATH stating a text that holds each part.
: STATES ( [ -- ] str str str -- ) {: body one:str two:str three:str :}
   body catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   code DB:E-PATH = why one HOLDS? and why two HOLDS? and why three HOLDS? and
   dup 0= if s" stated: " type why type cr then T-ASSERT ;

\ ---- CREATE-STORE ----
: CREATED ( str str -- ) {: pages:str root:str :}
   RAW [: pages root DB:CREATE-STORE DB:CLOSE ;] DB:WITH-HANDLE ;
: CREATE-CASES ( -- )
   s" create" IN-CASE
   s" CREATE-STORE with an unset root path states both paths are set" T-LABEL
   [: PAGES$ s" " CREATED ;]
   s" a store's pages and root paths are both set" s" give each a path" s" " STATES
   s" CREATE-STORE with a root path past PATH-CAP bytes states its limit" T-LABEL
   [: PAGES$ PATH-CAP 1+ LONG$ CREATED ;]
   s" the root path rrr" ROOT-LIMIT$ s" give a shorter one" STATES
   s" CREATE-STORE with equal paths names the path" T-LABEL
   [: PAGES$ PAGES$ CREATED ;]
   s" the pages file and the root record are both " PAGES$
   s" give the store's two files different names" STATES
   s" CREATE-STORE with paths in two directories names both" T-LABEL
   [: s" x/pages" s" y/root" CREATED ;]
   s" the pages file x/pages and the root record y/root" s" are in different directories"
   s" give both one directory" STATES
   s" CREATE-STORE over a root record names it" T-LABEL
   PAGES$ ROOT$ CREATED
   s" other" OTHER!
   [: OTHER$ ROOT$ CREATED ;]
   s" the root record " ROOT$
   s"  exists already: CREATE-STORE makes a store only where none is" STATES ;

\ ---- the writer and the snapshot ----
\ TDB configured with the paths, then the operation in a session.
: WROTE ( str str -- ) {: pages:str root:str :}
   pages root TDB DB:CONFIGURE  TDB [: [: ;] DB:WRITE ;] DB:WITH-SESSION ;
: READ ( str str -- ) {: pages:str root:str :}
   pages root TDB DB:CONFIGURE  TDB [: [: ;] DB:SNAPSHOT ;] DB:WITH-SESSION ;
: LOCK$ ( -- str ) ROOT$ s" .native-lock" LOCK-AT JOINED ;
: UNSET-CASES ( -- )
   s" a writer with unset paths states both are set" T-LABEL
   [: s" " s" " WROTE ;]
   s" the database's pages and root paths are both set" s" configure it with a path for each"
   s" " STATES
   s" a snapshot with unset paths states both are set" T-LABEL
   [: s" " s" " READ ;]
   s" the database's pages and root paths are both set" s" configure it with a path for each"
   s" " STATES ;
: NAME-CASES ( -- )
   s" names" IN-CASE
   s" a writer whose pages file is named as the lock file names it" T-LABEL
   LOCK$ {: lock:str :}
   [: lock ROOT$ WROTE ;]
   s" the pages file " lock s"  has the name of the store's lock file" STATES
   s" a writer whose pages file is named as a shadow pair's names it" T-LABEL
   ROOT$ s" .native-1.pages" PAIR-AT JOINED {: shadow:str :}
   [: shadow ROOT$ WROTE ;]
   s" the pages file " shadow s"  has a name the store keeps for its shadow pairs" STATES
   s" a writer whose root path leaves no room for a sibling's suffix names it" T-LABEL
   [: s" p" PATH-CAP 6 - LONG$ WROTE ;]
   s" the root path rrr" s"  leaves no room for its sibling's suffix .native-1.pages"
   s" give a shorter root path" STATES ;
: LONGER-CASE ( -- )
   s" longer" IN-CASE  PAGES$ ROOT$ CREATED  PAGES$ ROOT$ TDB DB:CONFIGURE
   s" a session writes no path past the room of the root path it began with" T-LABEL
   ROOT$ s" -longer" PAIR-AT JOINED {: longer:str :}
   [: TDB [: PAGES$ longer TDB DB:CONFIGURE [: ;] DB:WRITE ;] DB:WITH-SESSION ;]
   DB:E-STATE TTHROWSQ ;
: TAG-CASES ( -- )
   s" tag" IN-CASE  PAGES$ ROOT$ CREATED
   s" a lock file of another size than its tag states both sizes" T-LABEL
   LOCK$ s" xx" FS:WRITE-ALL
   [: PAGES$ ROOT$ WROTE ;]
   s" the store's lock file holds 2 bytes, not the 18 of its tag zen-native-pair/v1"
   s" it is not a store's lock file" s" put back the store's own" STATES
   s" a lock file of other bytes than its tag states its tag" T-LABEL
   LOCK$ s" zen-native-pair/v2" FS:WRITE-ALL
   [: PAGES$ ROOT$ WROTE ;]
   s" the store's lock file holds other bytes than its tag zen-native-pair/v1"
   s" it is not a store's lock file" s" put back the store's own" STATES
   s" and so does one of the tag's length in zeros" T-LABEL
   LOCK$ S\" \z\z\z\z\z\z\z\z\z\z\z\z\z\z\z\z\z\z" FS:WRITE-ALL
   [: PAGES$ ROOT$ WROTE ;]
   s" the store's lock file holds other bytes than its tag zen-native-pair/v1"
   s" it is not a store's lock file" s" put back the store's own" STATES
   s" and one of a tag's and a record's length without the tag" T-LABEL
   LOCK$ s" zen-native-pair/v2 0123456789abcde" FS:WRITE-ALL
   [: PAGES$ ROOT$ WROTE ;]
   s" the store's lock file holds other bytes than its tag zen-native-pair/v1"
   s" it is not a store's lock file" s" put back the store's own" STATES
   s" a lock file longer than its tag and a record states its size" T-LABEL
   LOCK$ s" zen-native-pair/v1 0123456789abcdef" FS:WRITE-ALL
   [: PAGES$ ROOT$ WROTE ;]
   s" the store's lock file holds 35 bytes, not the 18 of its tag zen-native-pair/v1"
   s" it is not a store's lock file" s" put back the store's own" STATES ;
\ carl's store: a shadow pair's file with no lock file beside it.
: LOCKLESS-CASE ( -- )
   s" lockless" IN-CASE  PAGES$ ROOT$ CREATED
   s" a shadow pair's file without the lock file names both and the fix" T-LABEL
   ROOT$ s" .native-1.root" PAIR-AT JOINED {: pair:str :}
   pair s" " FS:WRITE-ALL
   s" the store's shadow pair file " pair TEXT-AT JOINED {: found:str :}
   [: PAGES$ ROOT$ WROTE ;]
   found s"  exists but its lock file " LOCK$ STATES
   [: PAGES$ ROOT$ WROTE ;]
   s"  does not: a store makes that file before its first shadow pair"
   s" so this store was copied without it, or the pair is another program's"
   s" copy the lock file from the store this one was copied from" STATES
   s" the lockless store's write makes no lock file" T-LABEL
   LOCK$ FS:EXISTS? TFALSE ;

\ ---- COMPACT-TO ----
: COMPACTED ( str str -- ) {: pages:str root:str :}
   RAW PAGES$ ROOT$ [: pages root [: drop ;] DB:COMPACT-TO ;] DB:WITH-WRITER ;
: COMPACT-CASES ( -- )
   s" compact" IN-CASE  PAGES$ ROOT$ CREATED
   s" COMPACT-TO with unset paths states both are set" T-LABEL
   [: s" " s" " COMPACTED ;]
   s" a compaction's pages and root paths are both set" s" give each a path" s" " STATES
   s" COMPACT-TO with equal paths names the path" T-LABEL
   s" copy" OTHER!
   [: OTHER$ OTHER$ COMPACTED ;]
   s" a compaction's pages file and root record are both " OTHER$
   s" give them different names" STATES
   s" COMPACT-TO onto an existing root record names it" T-LABEL
   [: OTHER$ ROOT$ COMPACTED ;]
   s" the compaction's root record " ROOT$ s"  exists already" STATES
   s" COMPACT-TO with paths in two directories names both" T-LABEL
   [: OTHER$ s" elsewhere/root" COMPACTED ;]
   s" the pages file " OTHER$ s"  and the root record elsewhere/root are in different directories"
   STATES ;

: CASES ( -- )
   CREATE-CASES UNSET-CASES NAME-CASES LONGER-CASE TAG-CASES LOCKLESS-CASE COMPACT-CASES ;
: SETUP ( -- )
   s" hb-db-path-reason" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U ! ;
: RUN ( -- )
   T-RESET SETUP
   ['] CASES catch {: code:n :}
   DIR$ FS:REMOVE-TREE
   code 0<> if s" a case ended the run" T-FAIL-AS then
   T-REPORT ;
RUN
;package
