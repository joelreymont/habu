\ link-place.f - LINKER:WRITE's placement of a build's code, checked on the
\ stripped programs one build writes after loading
\ test/compiler/link-place-fixture.f, each run in its own process. run prints
\ 11: PL-RUN's call, tail call and code address reach PL-LEAF, and its data
\ address reaches PL-V, which the entry set to 1. tick prints 8: PL-TICK reaches
\ PL-TOCK only through a code address. five prints 6: PL-FIVE's does> slot
\ reaches PL-MAKE's clause, and the program keeps nothing only PL-MAKE's own
\ body calls, PL-INIT, `create` and `does-patch` among it. Each prints through
\ the kernel primitive `.`, and run's map holds the kernel's `.` and not
\ `execute`, which T0 lowers at its call.
\ Each program's map names the fixture words its entry reaches and no other but
\ five's PL-MAKE, whose emission holds the clause. A link rooted at PL-MAKE
\ itself exits 70: test/compiler/link-place-unsafe-bad.f runs it in a child
\ process.
\ A stripped build of test/compiler/link-place-define-bad.f, whose MAIN calls
\ `define-word`, exits 70 and writes no program. A stripped build of
\ test/compiler/link-place-probe.f, whose MAIN reaches all five notes through
\ GETENV, FS:EXISTS?, FS:TRY-LSTAT, COMPILE-READS:MISS and SOURCE-ROOT:NAMED,
\ runs and its map holds no word of src/core/compile-reads.f. A stripped
\ build of test/compiler/link-place-paths.f, whose path words' records call
\ SRCLOC:SPELLED, a note that looks names up, builds and runs, and its map holds
\ words of src/core/compile-reads.f: the path words answer good paths, an empty
\ path throws E-PATH-RANGE, and a canon's relative answer stops CWD$ with its
\ E-SOURCE-ROOT record and status 70. A program whose build failed is not run:
\ its cases fail.
\ Fixture words are PL- and defined once per process: the host checker keeps a
\ symbol for each name a build defines.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/habu/link-data.f
require tools/hb-build-core.f
require src/lib/process.f
require src/lib/time.f

package LINK-PLACE

CAST: ENTRY-XT ( n -- [ -- ] )

create ROOT-BUF PATH-CAP allot variable ROOT-U
create PROG-BUF PATH-CAP allot

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;

: PROG$ ( str -- str )
   {: name:str :}
   ROOT$ name PROG-BUF FS:JOIN-PATH {: u:n :}
   PROG-BUF u >str ;

\ The bytes of the file at the path, in storage its size makes.
: FILE-BYTES ( str -- str ) {: p:str :}
   p FS:FILE-SIZE MEM-ALLOC-BYTES {: b:^ bu:n :}
   p b bu FS:READ-ALL {: got:n :}
   b got >str ;


: FIXTURE ( -- )
   s" test/compiler/link-place-fixture.f" included
   s" : PL-GO-RUN ( -- ) 1 PL-V !  1 PL-RUN . ;" evaluate-closed
   s" : PL-GO-TICK ( -- ) 1 PL-TICK . ;" evaluate-closed
   s" : PL-GO-FIVE ( -- ) PL-FIVE . ;" evaluate-closed ;


: STORE-ENTRY ( str -- )
   XREF-FIND MATCH nullable
      none OF s" link-place: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ENTRY-XT
   APP-ENTRY:XT-CELL! ;


: WRITE-PROG ( str str -- )
   {: word:str file:str :}
   word STORE-ENTRY
   file PROG$ LINKER:WRITE ;


: BODY ( -- )
   FIXTURE
   s" PL-GO-RUN" s" run" WRITE-PROG
   s" PL-GO-TICK" s" tick" WRITE-PROG
   s" PL-GO-FIVE" s" five" WRITE-PROG ;


\ The exit code of program file, run with the arguments set, or -1 without a
\ run when no build wrote it, so its cases fail where the spawn would throw.
: PROG-RC ( CMD:command str -- CMD:command n ) {: file:str :}
   file PROG$ FS:EXISTS? 0= if -1 exit then
   file PROG$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N ;

: RUN-PROG ( CMD:command str str -- CMD:command )
   {: file:str out:str :}
   file PROG-RC {: rc:n :}
   CMD:OUT$ out STR:=  rc 0=  and 0= if
      s" link-place: " type file type s"  exited " type rc .
      s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr
   then
   file T-LABEL  CMD:OUT$ out T$=
   file T-LABEL  rc 0 T= ;

: RUN-RUN ( CMD:command -- CMD:command ) s" run" s\" 11\n" RUN-PROG ;
: RUN-TICK ( CMD:command -- CMD:command ) s" tick" s\" 8\n" RUN-PROG ;
: RUN-FIVE ( CMD:command -- CMD:command ) s" five" s\" 6\n" RUN-PROG ;


\ Whether the map has a row for the word: a row's name stands between spaces.
: ROW? ( str str -- bool )
   {: map:str name:str :}
   map PROG$ FILE-BYTES name STR:CONTAINS? ;


: RUN-MAP ( -- )
   s" run: the map holds PL-GO-RUN, PL-RUN and PL-LEAF" T-LABEL
   s" run.map" s"  PL-GO-RUN " ROW? TTRUE
   s" run.map" s"  PL-RUN " ROW? TTRUE
   s" run.map" s"  PL-LEAF " ROW? TTRUE
   s" run: the map holds the kernel primitive ." T-LABEL
   s" run.map" s"  . word baked " ROW? TTRUE
   s" run: no execute, which PL-RUN runs at its call" T-LABEL
   s" run.map" s"  execute word baked " ROW? TFALSE
   s" run: no PL-V, which a data address names, PL-MAKE or PL-FIVE" T-LABEL
   s" run.map" s"  PL-V " ROW? TFALSE
   s" run.map" s"  PL-MAKE " ROW? TFALSE
   s" run.map" s"  PL-FIVE " ROW? TFALSE ;


: TICK-MAP ( -- )
   s" tick: the map holds PL-TICK and PL-TOCK" T-LABEL
   s" tick.map" s"  PL-TICK " ROW? TTRUE
   s" tick.map" s"  PL-TOCK " ROW? TTRUE
   s" tick: no PL-RUN, PL-LEAF, PL-MAKE or PL-INIT" T-LABEL
   s" tick.map" s"  PL-RUN " ROW? TFALSE
   s" tick.map" s"  PL-LEAF " ROW? TFALSE
   s" tick.map" s"  PL-MAKE " ROW? TFALSE
   s" tick.map" s"  PL-INIT " ROW? TFALSE ;


\ PL-MAKE's emission holds its clause.
: FIVE-MAP ( -- )
   s" five: the map holds PL-FIVE and PL-MAKE" T-LABEL
   s" five.map" s"  PL-FIVE " ROW? TTRUE
   s" five.map" s"  PL-MAKE " ROW? TTRUE
   s" five: no PL-INIT, create or does-patch, which PL-MAKE's body calls" T-LABEL
   s" five.map" s"  PL-INIT " ROW? TFALSE
   s" five.map" s"  create word baked " ROW? TFALSE
   s" five.map" s"  does-patch word baked " ROW? TFALSE
   s" five: no PL-RUN, PL-LEAF, PL-V, PL-TICK or PL-TOCK" T-LABEL
   s" five.map" s"  PL-RUN " ROW? TFALSE
   s" five.map" s"  PL-LEAF " ROW? TFALSE
   s" five.map" s"  PL-V " ROW? TFALSE
   s" five.map" s"  PL-TICK " ROW? TFALSE
   s" five.map" s"  PL-TOCK " ROW? TFALSE ;


\ The child links the kernel this process built, from a file of its bytes.
: UNSAFE-RUN ( CMD:command -- CMD:command )
   s" kernel" PROG$ HB-BUILD-CORE:KERNEL$ FS:WRITE-ALL
   s" --load" CMD:ARG+  s" test/compiler/link-place-unsafe-bad.f" CMD:ARG+
   s" --" CMD:ARG+  s" kernel" PROG$ CMD:ARG+  s" make" PROG$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   s" rejection: the child arms before the link" T-LABEL
   CMD:OUT$ s\" LINK-PLACE-UNSAFE-ARMED\n" T$=
   s" rejection: the child names the caller and the word" T-LABEL
   CMD:ERR$ s" error[E-CANNOT-RUN-STRIPPED]: `PL-MAKE` calls `create`" STR:CONTAINS? TTRUE
   s" rejection: the child exits 70 and writes no program" T-LABEL
   rc 70 T=  s" make" PROG$ FS:EXISTS? TFALSE ;

: DEFINE-WORD-RUN ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+  s" test/compiler/link-place-define-bad.f" CMD:ARG+
   s" -o" CMD:ARG+  s" define" PROG$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   s" define-word: the build names the caller and the run word" T-LABEL
   CMD:ERR$ s" error[E-CANNOT-RUN-STRIPPED]: `define-word` calls `DEFINE-RUN`" STR:CONTAINS? TTRUE
   s" define-word: the build exits 70 and writes no program" T-LABEL
   rc 70 T=  s" define" PROG$ FS:EXISTS? TFALSE ;

: PROBE-RUN ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+  s" test/compiler/link-place-probe.f" CMD:ARG+
   s" -o" CMD:ARG+  s" probe" PROG$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   s" probe: the build exits 0" T-LABEL  rc 0 T=
   CMD:RESET  s" probe" s" " RUN-PROG
   rc 0<> if exit then                 \ a failed build wrote no map
   \ A map keeps the namespace row of every package the build loaded.
   \ The map lists every name of kept code; an alias row names no code of its
   \ file.
   s" probe: the map holds no word of src/core/compile-reads.f" T-LABEL
   s" probe.map" s"  word loaded src/core/compile-reads.f" ROW? TFALSE ;

\ Its own build: CWD$ calls COMPILE-READS:ROOT+, which takes its inputs and is
\ no note, so this map holds compile-reads.f words that probe's must not.
\ SRCLOC:SPELLED reaches scope-find, which a stripped program cannot run, so
\ the build exits 0 only with every call of it left out.
: PATHS-RUN ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+
   s" --" CMD:ARG+  s" test/compiler/link-place-paths.f" CMD:ARG+
   s" -o" CMD:ARG+  s" paths" PROG$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   s" paths: the build exits 0" T-LABEL  rc 0 T=
   CMD:RESET  s" paths" s\" yes\nyes\nyes\nyes\n" RUN-PROG
   rc 0= if                            \ a failed build wrote no map
      s" paths: the map holds words of src/core/compile-reads.f" T-LABEL
      s" paths.map" s"  word loaded src/core/compile-reads.f" ROW? TTRUE
   then
   CMD:RESET  s" relative" CMD:ARG+  s" paths" PROG-RC {: bad:n :}
   s" paths relative: the canon's answer stops CWD$ with its record" T-LABEL
   CMD:ERR$ s" error[E-SOURCE-ROOT]: `SOURCE-INPUT:CANON` got `.`, which it answered with a relative path"
   STR:CONTAINS? TTRUE
   s" paths relative: the program exits 70" T-LABEL  bad 70 T= ;


public

: RUN ( -- )
   T-RESET
   s" habu-place" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT-BUF d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   false RTARGET:HOST-TARGET HB-BUILD-CORE:KERNEL-BUILD
   s" app" RTARGET:HOST-TARGET [: BODY ;] LINKER:WITH
   [: RUN-RUN ;] CMD:WITH-COMMAND
   [: RUN-TICK ;] CMD:WITH-COMMAND
   [: RUN-FIVE ;] CMD:WITH-COMMAND
   RUN-MAP  TICK-MAP  FIVE-MAP
   \ The rejections end their process, so each runs in a child.
   [: UNSAFE-RUN ;] CMD:WITH-COMMAND
   [: DEFINE-WORD-RUN ;] CMD:WITH-COMMAND
   [: PROBE-RUN ;] CMD:WITH-COMMAND
   [: PATHS-RUN ;] CMD:WITH-COMMAND
   ROOT$ FS:REMOVE-TREE
   T-REPORT ;

;package

LINK-PLACE:RUN
