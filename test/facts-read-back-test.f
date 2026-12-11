\ facts-read-back-test.f - after a broad library load, no facts text reads back
\ as another effect (CHECK:FACTS-MISREADS).
require src/lib/test/assert.f
require src/lib/adt/result.f
require src/lib/arena.f
require src/lib/fmt.f
require src/lib/engine-id.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/pg.f
require src/lib/pg-parameter.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/sparql.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f

package FACTS-READ-BACK-TEST

s" every facts text reads back as its effect" T-LABEL
CHECK:FACTS-MISREADS 0 T=

T-REPORT
;package
