\ db-generated-commit-test.f - the ordinary commit lean-habu generates, on
\ the stable writer path, on a store in a fresh private directory: a
\ canceled update leaves the old map, a change the new one, a no-op and a
\ writer's reopen (which trims trailing pages) keep it. Each operation
\ configures the database afresh, so it opens the store from its files as
\ a new process would.
require src/lib/db.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package DB-GENERATED-COMMIT-TEST
private
create HANDLE DB:HANDLE-BYTES allot
TYPED-VARIABLE DB DB:database
create DIR PATH-CAP allot
variable DIR-U
create PAGES-AT PATH-CAP allot
variable PAGES-U
create ROOT-AT PATH-CAP allot
variable ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PAGES$ ( -- str ) PAGES-AT PAGES-U @ >str ;
: ROOT$ ( -- str ) ROOT-AT ROOT-U @ >str ;
\ A fresh private directory, holding none of the files the paths name.
: SETUP ( -- )
   s" hb-db-generated-commit" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES-AT FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT-AT FS:JOIN-PATH ROOT-U ! ;
: PATHS ( -- str str ) PAGES$ ROOT$ ;
: CHECK ( bool -- ) 0= if -1 throw then ;
: INIT ( -- )
   PATHS DB:CREATE-STORE
   [: 77 100 DB:PUT ;] DB:WITH-TRANSACTION
   DB:CLOSE ;
: EDIT ( -- )
   77 200 DB:PUT
   88 0 DB:PUT ;
: CANCELED ( -- ) EDIT -17 throw ;
: OLD ( -- )
   DB:VERIFY 77 DB:GET CHECK 100 = CHECK
   88 DB:GET 0= CHECK drop ;
: NEW ( -- )
   DB:VERIFY 77 DB:GET CHECK 200 = CHECK
   88 DB:GET CHECK 0= CHECK ;
: DO-EDIT ( ^DB:session -- )
   ['] EDIT DB:UPDATE s" CHANGED-ACK" type cr ;
: DO-NOOP ( ^DB:session -- )
   [: ;] DB:UPDATE s" NOOP-ACK" type cr ;
: DO-CANCEL ( ^DB:session -- ) {: st:^ :}
   [: st ['] CANCELED DB:UPDATE ;] catch -17 = CHECK
   st ['] OLD DB:SNAPSHOT s" CANCELED" type cr ;
: DO-OLD ( ^DB:session -- ) ['] OLD DB:SNAPSHOT ;
: DO-NEW ( ^DB:session -- ) ['] NEW DB:SNAPSHOT ;
\ The database configured afresh, then the operation in a session of it.
: OP ( [ ^DB:session -- ] -- ) PATHS DB DB:CONFIGURE DB swap DB:WITH-SESSION ;
: CASES ( -- )
   HANDLE ['] INIT DB:WITH-HANDLE ['] DO-NOOP OP
   ['] DO-OLD OP ['] DO-CANCEL OP ['] DO-OLD OP
   ['] DO-EDIT OP ['] DO-NEW OP ['] DO-NOOP OP
   ['] DO-NOOP OP ['] DO-NEW OP ;
: RUN ( -- ) SETUP ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN
;package
