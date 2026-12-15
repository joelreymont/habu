\ engine-sources-root.f - test/run.f's adapter on a one-suite registry, which
\ test/engine-sources-test.f runs in a copy of the checkout.

require src/lib/error.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/runner.f
require test/gate-pool.f
require src/lib/content-key.f
require test/gate-stdlib-lib.f
require src/lib/test/suite.f

STDLIB-GATE:MAIN

using TEST

SUITE engine-sources-row
   test/engine-sources-row.f
;SUITE

RUN

;using
