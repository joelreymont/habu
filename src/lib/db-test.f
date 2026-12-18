\ db-test.f - DB's COMMIT-PUBLICATION table is spec/DbCommitTable.tla whole,
\ the lines spec/Db.tla's DataSync and RootSync take.
\ Run: bin/hb --load src/lib/db-test.f

require src/core/exit-status.f
require src/lib/test-fsm.f
require src/lib/test/assert.f

package DB-TEST

: RUN ( -- )
   T-RESET
   s" src/lib/db.f" s" COMMIT-PUBLICATION" s" DbCommit" TEST-FSM:TABLE-IS-MODEL
   T-REPORT ;

RUN
;package
