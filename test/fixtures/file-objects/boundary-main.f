\ One built image retains the independent runtime boundaries. Each case runs
\ it in a fresh process with its mode, not a fresh compiler build.
require src/os/script-argv.f
require src/lib/string.f
require src/lib/spawn.f
require src/lib/aio.f
require test/fixtures/file-objects/seal-second.f
require test/fixtures/file-objects/ctor-sum.f
require test/fixtures/file-objects/parses-word.f
require test/fixtures/file-objects/buffer-decl.f
require test/fixtures/file-objects/log-main.f
require test/fixtures/file-objects/record-main.f
require test/fixtures/file-objects/scratch-main.f
require test/fixtures/file-objects/kept-main.f
require test/fixtures/file-objects/path-main.f
require test/fixtures/file-objects/kept-genio.f
require test/fixtures/file-objects/zero-main.f
require test/fixtures/file-objects/export-main.f
require test/fixtures/file-objects/buffer-released.f
require test/fixtures/file-objects/rollback-none.f
require test/fixtures/file-objects/route.f

: MAIN ( -- )
   SCRIPT-ARGC 0= if exit then
   0 SCRIPT-ARGV$ {: mode:str :}
   mode s" log" STR:= if FILE-OBJECTS-LOG-MAIN:RAN exit then
   mode s" record" STR:= if FILE-OBJECTS-RECORD-MAIN:RAN exit then
   mode s" scratch" STR:= if FILE-OBJECTS-SCRATCH-MAIN:SHOW exit then
   mode s" kept" STR:= if FILE-OBJECTS-KEPT-MAIN:CHECK exit then
   mode s" path" STR:= if FILE-OBJECTS-PATH-MAIN:SHOW exit then
   mode s" genio" STR:= if FILE-OBJECTS-KEPT-GENIO:CHECK exit then
   mode s" route" STR:= if FILE-OBJECTS-ROUTE:RUN exit then
   mode s" buffer" STR:= if FILE-OBJECTS-BUFFER-RELEASED:RUN exit then
   mode s" caught" STR:= if FILE-OBJECTS-ROLLBACK-NONE:RUN exit then
   mode s" zero" STR:= if FILE-OBJECTS-ZERO:RAISE then ;
