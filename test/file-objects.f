\ file-objects.f - builds of the files in test/fixtures/file-objects/, each in a fresh hb: an object must be
\ a function of the files, not of the process.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-identity.f
require src/lib/fs-list.f
require src/lib/fs-lock.f
require src/lib/os-file.f
require src/lib/ffi-abi.f
require src/lib/codesign.f
require src/lib/json.f
require src/lib/process-command.f
require src/lib/pty.f
require src/lib/engine-candidate.f
require test/gate-common.f
require src/compiler/target/model.f
require tools/hb-build-core.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/task.f
require src/lib/le.f
require src/lib/json/read.f
require src/lib/time.f

package FILE-OBJECTS-TEST

9 constant FILES                         \ build A's objects, and D's
10 constant FILES-B                      \ build B's: A's and pad.f's
10 constant LOG-FIRST                    \ TAIL$'s numbers for log-first.f's, path-main.f's,
11 constant PATH-MAIN                    \ stale-spell.f's, sealed-spell.f's, stored-run.f's,
12 constant STALE-SPELL                  \ retired-spell.f's, order-x2.f's, hidden-spell.f's and
13 constant SEALED-SPELL                 \ seal-second.f's objects, mid-four.f's last part's,
14 constant STORED-RUN                   \ unclean.f's last part's, flip.f's second part's and
15 constant RETIRED-SPELL                \ redo.f's
16 constant ORDER-X2
17 constant HIDDEN-SPELL
18 constant SEAL-SECOND
19 constant MID-FOUR-LAST
20 constant UNCLEAN-LAST
21 constant FLIP-SECOND
22 constant REDO
23 constant UNCLEAN-FIRST                \ unclean.f's first part's, which an unclean cut ends,
24 constant UNCLEAN-SECOND               \ and its second's, which follows that cut
25 constant ROOT-SET-LAST                \ root-set.f's last part's, after its request from the root its first part sets
26 constant SPELLED-STRIDE               \ the spelled sequence's stride.f's
27 constant SPELLED-EFFECT               \ and effect.f's
28 constant PACKAGED-BARE                \ the packaged sequence's bare.f's
29 constant PACKAGED-BOXED               \ and boxed.f's
30 constant CAST-A                       \ the cast sequence's a.f's
31 constant EVALUATED-LAST               \ the evaluated sequence's main.f's last part's
32 constant OPENED-LAST                  \ and the opened sequence's
33 constant CTOR-SUM                     \ ctor-sum.f's
34 constant EXPORT-MAIN                  \ export-main.f's
35 constant PT-DEF                       \ pt-def.f's
36 constant PT-USE                       \ and pt-use.f's
37 constant PFIELD-PF                    \ the +FIELD sequence's pf.f's
38 constant PFIELD-MAIN                  \ and pf-main.f's
39 constant SPELLED-BLOB                 \ the spelled sequence's blob.f's
40 constant MUTUAL-TYPES                 \ the MUTUAL sequence's mt.f's
41 constant MUTUAL-MAIN                  \ and mt-main.f's
42 constant FOLDED-LAST                  \ the folded sequence's main.f's last part's
43 constant SCOPE-OPEN                   \ scope-open.f's, which leaves its package open,
44 constant SCOPE-USE                    \ scope-use.f's, which names its SEVEN,
45 constant INSIDE-I                     \ and inside-i.f's, which loads inside a package or alone
46 constant AIO-OBJ                      \ src/lib/aio.f's, which kept-aio.f requires
47 constant MOVED-CALL                   \ the moved sequence's four.f's +3 part's, which calls W,
48 constant MOVED-LAST                   \ and its last part's
49 constant ZERO-EXTENT                  \ zero-extent.f's, a 1 MiB buffer nothing writes,
50 constant ZERO-EXTENT-MAIN             \ and zero-extent-main.f's
51 constant ADDR-A                       \ the address sequence's a.f's
52 constant VREC-DECL                    \ the value-record sequence's vr.f's
53 constant VREC-MID                     \ and vr-mid.f's
54 constant BUFFER-DECL                  \ buffer-decl.f's, which buffer-filled.f requires
55 constant PARSES-WORD                  \ parses-word.f's, which parses-main.f requires
56 constant READS-READ                   \ the reads sequence's read.f's,
57 constant READS-LIST                   \ list.f's,
58 constant READS-LINK                   \ link.f's,
59 constant READS-HELD                   \ held.f's,
60 constant READS-SAME                   \ same.f's,
61 constant READS-ZIP                    \ zip.f's part after its request of src/lib/zip.f,
62 constant READS-TEMP                   \ temp.f's,
63 constant READS-TASK                   \ task.f's,
64 constant READS-ANCHORED               \ anchored.f's
65 constant READS-DEVICE                 \ and device.f's
66 constant CALL-A                       \ the call sequence's a.f's
67 constant LAID-M                       \ the inserted-text sequence's m.f's
68 constant SCOPED-STR                   \ the scoped sequence's str.f's,
69 constant SCOPED-USED                  \ used.f's,
70 constant SCOPED-INNER                 \ inner.f's,
71 constant SCOPED-QUAL                  \ qual.f's
72 constant SCOPED-INQ                   \ and inq.f's
73 constant TAILS                        \ TAIL$'s tails
61 constant FILES-C                     \ build C's objects
256 constant HEADER-BYTES                \ an object's header, INPUT right after it (linker.f)
240 constant PIECES-FIELD               \ the header's PIECES offset (linker.f WRITE-OBJECT)
16384 constant STATE-CAP                 \ a build's output before its last line

PATH-CAP BUFFER: OUT-A   variable OUT-A-U
PATH-CAP BUFFER: OUT-B   variable OUT-B-U
PATH-CAP BUFFER: OUT-C   variable OUT-C-U
PATH-CAP BUFFER: OUT-D   variable OUT-D-U
PATH-CAP BUFFER: OUT-E   variable OUT-E-U
PATH-CAP BUFFER: OUT-L   variable OUT-L-U
variable TMP-N                           \ TOOL-RUN's runs; run n's TMPDIR is tmp-<n> in L's directory
PATH-CAP BUFFER: OUT-F   variable OUT-F-U    \ the fixture builds' out root, in L's directory
\ The reference builds' out root, in L's directory, whose first build compiles hb's files too: they
\ share hb's objects, and each builds a fixture whose objects no earlier build wrote there.
PATH-CAP BUFFER: OUT-R   variable OUT-R-U
PATH-CAP BUFFER: NEST-DIR  variable NEST-DIR-U  \ U's or I's sources: L's directory's nested or same-name
PATH-CAP BUFFER: NEST-PATH                      \ one of them
PATH-CAP 2 * BUFFER: NEST-SRC  variable NEST-SRC-U  \ the text NEST-WRITE writes
PATH-CAP BUFFER: JOINED
PATH-CAP BUFFER: JOINED-2
PATH-CAP BUFFER: ROOT    variable ROOT-U     \ the obj directory a walk starts at
PATH-CAP BUFFER: FOUND   variable FOUND-U    \ the walk's last path that ends with its tail, or REWRITTEN's
64 BUFFER: WITHIN        variable WITHIN-U   \ the text each object REWRITTEN-IN counts holds in its path
DYNAMIC-BUFFER FIXTURE-BYTES u8
PTY:SLAVE-PATH-CAP BUFFER: SLAVE
32 BUFFER: TIMES                        \ utimes' access and write times, each seconds then microseconds
STATE-CAP BUFFER: STATE-A  variable STATE-A-U
STATE-CAP BUFFER: STATE-B  variable STATE-B-U
STATE-CAP BUFFER: STATE-W  variable STATE-W-U  \ a warm build's, C's or D's
STATE-CAP BUFFER: STATE-E  variable STATE-E-U
STATE-CAP BUFFER: ERR-E    variable ERR-E-U    \ E's stderr
8 BUFFER: WHICH          variable WHICH-U  \ the build the labels name
96 BUFFER: TEXT-BUF
128 BUFFER: LABEL-BUF
PATH-CAP 128 + BUFFER: REJECTION  variable REJECTION-U  \ the loader rejection REJECTED-BUILD expects
variable OBJ-N                          \ the walk's objects
variable TAIL-I                          \ the tail the walk looks for (TAIL$)
variable TAIL-N                          \ and the paths that end with it
variable MARK-S                          \ the newest object change time MARK saw, seconds
variable MARK-NS                         \ and nanoseconds
variable NEWER-N                         \ the objects REWRITTEN saw changed after it
variable END-N                           \ of them, a program's end files' objects
variable PID-N                           \ of them, src/lib/program-id.f's
variable LEFT-N                          \ the entries TOOL-RUN found in its TMPDIR
TAILS TYPED-BUFFER KEPT-SIZE n          \ by tail, the object's size and its change time's
TAILS TYPED-BUFFER KEPT-S n             \ seconds and nanoseconds, as KEEP read them; size -1
TAILS TYPED-BUFFER KEPT-NS n            \ if KEEP found none or never ran
TYPED-VARIABLE REPORT-CURSOR JSON:cursor
variable REPORT-TOTAL                   \ N's report's size.total,
variable REPORT-CODE                    \ its size.code,
variable REPORT-SUM                     \ the sum of its six size classes
variable REPORT-FILES                   \ and files_reused plus files_compiled
variable CLASS-N                        \ the class CLASS+ read

PROCESS-SYMBOLS
FUNCTION: UTIMES-CALL utimes ( ^u8 ^u8 -- i32 ) ;FUNCTION


: A$ ( -- str ) OUT-A OUT-A-U @ >str ;
: B$ ( -- str ) OUT-B OUT-B-U @ >str ;
: C$ ( -- str ) OUT-C OUT-C-U @ >str ;
: D$ ( -- str ) OUT-D OUT-D-U @ >str ;
: E$ ( -- str ) OUT-E OUT-E-U @ >str ;
: L$ ( -- str ) OUT-L OUT-L-U @ >str ;
: F$ ( -- str ) OUT-F OUT-F-U @ >str ;
: R$ ( -- str ) OUT-R OUT-R-U @ >str ;

: IN$ ( str str -- str ) {: out:str name:str :}
   out name JOINED FS:JOIN-PATH {: u:n :}
   JOINED u >str ;

: WHICH! ( str -- ) {: s:str :}
   s STR:DATA WHICH s STR:LEN BYTE-COPY  s STR:LEN WHICH-U ! ;

\ The build's name, ": " and the text, as the next label.
: LABEL-AS ( str str -- )
   {: w:str s:str :}
   w STR:LEN {: wu:n :}  s STR:LEN {: u:n :}
   w STR:DATA LABEL-BUF wu BYTE-COPY
   s" : " {: c:str :}  c STR:LEN {: cu:n :}
   c STR:DATA LABEL-BUF wu + cu BYTE-COPY
   s STR:DATA LABEL-BUF wu + cu + u BYTE-COPY
   LABEL-BUF wu cu + u + >str T-LABEL ;

: LABEL ( str -- ) {: s:str :}  WHICH WHICH-U @ >str s LABEL-AS ;

\ The text, another build's name and more text, as the next label.
: LABEL-NAMING ( str str str -- )
   {: a:str b:str c:str :}
   a STR:LEN {: au:n :}  b STR:LEN {: bu:n :}  c STR:LEN {: cu:n :}
   a STR:DATA TEXT-BUF au BYTE-COPY
   b STR:DATA TEXT-BUF au + bu BYTE-COPY
   c STR:DATA TEXT-BUF au + bu + cu BYTE-COPY
   TEXT-BUF au bu + cu + >str LABEL ;


\ A failed run shows its status and what it printed on both streams.
: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" file-objects: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

\ The length of the text before its last line.
: BEFORE-LAST ( str -- n ) {: s:str :}
   s STR:LEN 2 < if 0 exit then
   0 s STR:LEN 2 - ?do
      s STR:DATA i + c@ $0A = if i 1 + unloop exit then
   -1 +loop
   0 ;

\ build.f with the file of the kernel object's bytes (WITH-L) and the mode, if
\ any, as its arguments, in the out root; answers its exit code.
: BUILD-RUN ( CMD:command str str -- CMD:command n )
   {: out:str mode:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" test/fixtures/file-objects/build.f" CMD:ARG+
   s" --" CMD:ARG+  L$ s" kernel" IN$ CMD:ARG+
   mode STR:LEN 0<> if mode CMD:ARG+ then
   s" HABU_OUT" out CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ BUILD-RUN; dst gets the output before the given last line. Answers its
\ length, -1 if it did not exit 0 or overflowed dst.
: BUILD ( CMD:command str str str ^u8 -- CMD:command n )
   {: out:str mode:str last:str dst:^ :}
   out mode BUILD-RUN {: rc:n :}
   CMD:OUT$ last STR:ENDS-WITH? {: done:bool :}
   done  rc 0 =  and 0= if rc SHOW then
   s" the build's last line is the one expected" LABEL  done TTRUE
   s" the build exits 0" LABEL  rc 0 T=
   rc 0<> if -1 exit then
   CMD:OUT$ {: o:str :}
   o BEFORE-LAST {: u:n :}
   s" the build's output fits its buffer" LABEL  u STATE-CAP <= TTRUE
   u STATE-CAP > if -1 exit then
   o STR:DATA dst u BYTE-COPY  u ;

\ The named program in A's out root, run in its own process: the boundary under test is the written file.
: RUN-PROG ( CMD:command str str -- CMD:command ) {: name:str want:str :}
   CMD:RESET
   A$ name IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ want STR:=  rc 0 =  and 0= if rc SHOW then
   s" the program " name s"  prints its lines" LABEL-NAMING  CMD:OUT$ want T$=
   s" the program " name s"  exits 0" LABEL-NAMING  rc 0 T= ;


\ The tail of object i's path: 0 to 6 A's fixture files in load order, 7 pointer-storage.f's and
\ 8 defer-unset.f's, which A loads before them, 9 pad.f's, then the named tails'.
: TAIL$ ( n -- str )
   {: i:n :}
   i 0 = if s" /test/fixtures/file-objects/count..f.hfo" exit then
   i 1 = if s" /test/fixtures/file-objects/shape..f.hfo" exit then
   i 2 = if s" /test/fixtures/file-objects/main..f.hfo" exit then
   i 3 = if s" /test/fixtures/file-objects/reopen..f.hfo" exit then
   i 4 = if s" /test/fixtures/file-objects/mark..f.hfo" exit then
   i 5 = if s" /test/fixtures/file-objects/again..f.hfo" exit then
   i 6 = if s" /test/fixtures/file-objects/again..f.2.hfo" exit then
   i 7 = if s" /src/core/pointer-storage..f.hfo" exit then
   i 8 = if s" /test/fixtures/defer-unset..f.hfo" exit then
   i 9 = if s" /test/fixtures/file-objects/pad..f.hfo" exit then
   i LOG-FIRST = if s" /test/fixtures/file-objects/log-first..f.hfo" exit then
   i PATH-MAIN = if s" /test/fixtures/file-objects/path-main..f.hfo" exit then
   i STALE-SPELL = if s" /test/fixtures/file-objects/stale-spell..f.hfo" exit then
   i SEALED-SPELL = if s" /test/fixtures/file-objects/sealed-spell..f.hfo" exit then
   i STORED-RUN = if s" /test/fixtures/file-objects/stored-run..f.hfo" exit then
   i RETIRED-SPELL = if s" /test/fixtures/file-objects/retired-spell..f.hfo" exit then
   i ORDER-X2 = if s" /test/fixtures/file-objects/order-x2..f.hfo" exit then
   i HIDDEN-SPELL = if s" /test/fixtures/file-objects/hidden-spell..f.hfo" exit then
   i MID-FOUR-LAST = if s" /test/fixtures/file-objects/mid-four..f+3.hfo" exit then
   i UNCLEAN-LAST = if s" /test/fixtures/file-objects/unclean..f+2.hfo" exit then
   i FLIP-SECOND = if s" /test/fixtures/file-objects/flip..f+1.hfo" exit then
   i REDO = if s" /test/fixtures/file-objects/redo..f.hfo" exit then
   i UNCLEAN-FIRST = if s" /test/fixtures/file-objects/unclean..f.hfo" exit then
   i UNCLEAN-SECOND = if s" /test/fixtures/file-objects/unclean..f+1.hfo" exit then
   i ROOT-SET-LAST = if s" /test/fixtures/file-objects/root-set..f+2.hfo" exit then
   i SPELLED-STRIDE = if s" /spelled/stride..f.hfo" exit then
   i SPELLED-EFFECT = if s" /spelled/effect..f.hfo" exit then
   i SPELLED-BLOB = if s" /spelled/blob..f.hfo" exit then
   i PACKAGED-BARE = if s" /packaged/bare..f.hfo" exit then
   i PACKAGED-BOXED = if s" /packaged/boxed..f.hfo" exit then
   i CAST-A = if s" /cast/a..f.hfo" exit then
   i EVALUATED-LAST = if s" /evaluated/main..f+3.hfo" exit then
   i OPENED-LAST = if s" /opened/main..f+3.hfo" exit then
   i CTOR-SUM = if s" /test/fixtures/file-objects/ctor-sum..f.hfo" exit then
   i EXPORT-MAIN = if s" /test/fixtures/file-objects/export-main..f.hfo" exit then
   i PT-DEF = if s" /test/fixtures/file-objects/pt-def..f.hfo" exit then
   i PT-USE = if s" /test/fixtures/file-objects/pt-use..f.hfo" exit then
   i PFIELD-PF = if s" /pfield/pf..f.hfo" exit then
   i PFIELD-MAIN = if s" /pfield/pf-main..f.hfo" exit then
   i MUTUAL-TYPES = if s" /mutual/mt..f.hfo" exit then
   i MUTUAL-MAIN = if s" /mutual/mt-main..f.hfo" exit then
   i FOLDED-LAST = if s" /folded/main..f+2.hfo" exit then
   i SCOPE-OPEN = if s" /test/fixtures/file-objects/scope-open..f.hfo" exit then
   i SCOPE-USE = if s" /test/fixtures/file-objects/scope-use..f.hfo" exit then
   i INSIDE-I = if s" /test/fixtures/file-objects/inside-i..f.hfo" exit then
   i AIO-OBJ = if s" /src/lib/aio..f.hfo" exit then
   i MOVED-CALL = if s" /moved/four..f+3.hfo" exit then
   i MOVED-LAST = if s" /moved/four..f+5.hfo" exit then
   i ZERO-EXTENT = if s" /test/fixtures/file-objects/zero-extent..f.hfo" exit then
   i ZERO-EXTENT-MAIN = if s" /test/fixtures/file-objects/zero-extent-main..f.hfo" exit then
   i ADDR-A = if s" /addr/a..f.hfo" exit then
   i CALL-A = if s" /call/a..f.hfo" exit then
   i LAID-M = if s" /laid-in/m..f.hfo" exit then
   i VREC-DECL = if s" /vrec/vr..f.hfo" exit then
   i VREC-MID = if s" /vrec/vr-mid..f.hfo" exit then
   i BUFFER-DECL = if s" /test/fixtures/file-objects/buffer-decl..f.hfo" exit then
   i PARSES-WORD = if s" /test/fixtures/file-objects/parses-word..f.hfo" exit then
   i READS-READ = if s" /reads/read..f.hfo" exit then
   i READS-LIST = if s" /reads/list..f.hfo" exit then
   i READS-LINK = if s" /reads/link..f.hfo" exit then
   i READS-HELD = if s" /reads/held..f.hfo" exit then
   i READS-SAME = if s" /reads/same..f.hfo" exit then
   i READS-ZIP = if s" /reads/zip..f+1.hfo" exit then
   i READS-TEMP = if s" /reads/temp..f.hfo" exit then
   i READS-TASK = if s" /reads/task..f.hfo" exit then
   i READS-ANCHORED = if s" /reads/anchored..f.hfo" exit then
   i READS-DEVICE = if s" /reads/device..f.hfo" exit then
   i SCOPED-STR = if s" /scoped/str..f.hfo" exit then
   i SCOPED-USED = if s" /scoped/used..f.hfo" exit then
   i SCOPED-INNER = if s" /scoped/inner..f.hfo" exit then
   i SCOPED-QUAL = if s" /scoped/qual..f.hfo" exit then
   i SCOPED-INQ = if s" /scoped/inq..f.hfo" exit then
   s" /test/fixtures/file-objects/seal-second..f.hfo" ;

: ROOT! ( str -- ) {: out:str :}
   out s" obj" ROOT FS:JOIN-PATH ROOT-U ! ;

\ The path below the walked out root's obj/, which alone names the object's source.
: BELOW$ ( str -- str ) {: p:str :}  p ROOT-U @ p STR:LEN ROOT-U @ - STR:SLICE ;

: OBJ-SEEN ( str -- ) s" .hfo" STR:ENDS-WITH? if 1 OBJ-N +! then ;

: TAIL-SEEN ( str -- )
   {: p:str :}
   p TAIL-I @ TAIL$ STR:ENDS-WITH? 0= if exit then
   1 TAIL-N +!  p STR:DATA FOUND p STR:LEN BYTE-COPY  p STR:LEN FOUND-U ! ;

: COUNT-WALK ( -- ) ROOT ROOT-U @ >str ['] OBJ-SEEN FS:WALK-FILES ;
: TAIL-WALK ( -- ) ROOT ROOT-U @ >str ['] TAIL-SEEN FS:WALK-FILES ;

\ A walk of a build that made no obj directory visits nothing: the missing root is E-FS-STAT.
: WALKED ( [ -- ] -- ) catch {: rc:n :}
   rc 0 =  rc E-FS-STAT =  or 0= if rc throw then ;

\ The objects under the out root's obj directory.
: OBJECTS ( str -- n )
   ROOT!  0 OBJ-N !  ['] COUNT-WALK WALKED  OBJ-N @ ;

\ Whether exactly one path under the out root's obj directory ends with tail i, as a test under
\ the build's name; FOUND$ is that path.
: FOUND? ( str str n -- bool )
   {: out:str name:str i:n :}
   out ROOT!  i TAIL-I !  0 TAIL-N !  0 FOUND-U !
   ['] TAIL-WALK WALKED
   TAIL-N @ 1 = {: one:bool :}
   name s" the build wrote that object" LABEL-AS  one TTRUE
   one ;

: FOUND$ ( -- str ) FOUND FOUND-U @ >str ;

\ The file at the path, whole, in room its size takes from the arena.
: WHOLE-FILE ( ^ARENA:arena str -- str )
   {: a:^ s:str :}
   a s FS:FILE-SIZE ARENA:ALLOC {: buf:^ cap:n :}
   buf  s buf cap FS:READ-ALL >str ;

\ Whether two objects have one length, one PIECES offset and the same bytes from it on.
: FROM-PIECES? ( str str -- bool )
   {: a:str b:str :}
   a STR:LEN {: u:n :}
   b STR:LEN u <> if false exit then
   u HEADER-BYTES < if false exit then
   a STR:DATA PIECES-FIELD + LE:U64@ {: at:n :}
   b STR:DATA PIECES-FIELD + LE:U64@ at <> if false exit then
   at u > if false exit then
   a at u at - STR:SLICE  b at u at - STR:SLICE  STR:= ;

\ A's object of tail i equals the peer's from PIECES on. The head before PIECES is not compared:
\ it holds the pieces' times, which differ between out roots.
: SAME-OBJECT ( str str n -- )
   {: out:str peer:str i:n :}
   A$ s" A" i FOUND? 0= if exit then
   [: dup FOUND$ WHOLE-FILE swap
      out peer i FOUND? 0= if drop drop exit then
      s" each of A's objects has " peer s" 's bytes from PIECES on" LABEL-NAMING
      FOUND$ WHOLE-FILE FROM-PIECES? TTRUE ;] ARENA:WITH ;

\ D's shifted build moves records, emissions, wordlist ids and data, so an absolute index or address in an
\ object would show as bytes different from A's; objects carry texts by value.
: SAME-AS-D ( -- ) FILES 0 ?do D$ s" D" i SAME-OBJECT loop ;
: SAME-AS-B ( -- ) FILES-B 0 ?do B$ s" B" i SAME-OBJECT loop ;

\ Whether the first out root's file holds the bytes of the second's.
: SAME-FILE? ( str str str str -- bool )
   {: a:str an:str b:str bn:str :}
   [: dup a an IN$ WHOLE-FILE
      swap b bn IN$ WHOLE-FILE STR:= ;] ARENA:WITH ;

\ Build C's objects: each sequence's, the twins', and count.f's and shape.f's, which A also
\ writes; a rejected file writes none.
: CHECK-STOP ( -- )
   s" C" WHICH!
   s" the build wrote sixty-one objects" LABEL  C$ OBJECTS FILES-C T=
   C$ s" C" 0 SAME-OBJECT  C$ s" C" 1 SAME-OBJECT ;

\ A file compiles when it, or what it depends on by architecture.md "A part depends on the earlier words and data it
\ uses", changes, or when its records do not fit the dictionary; any other file links, a compile after it included.
: CHECK-EDIT ( -- )
   s" C" WHICH!
   s" the mixed builds compile 0, 1 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" mixed: compiled 0 1 0\n" STR:CONTAINS? TTRUE
   s" the edit builds compile 2, 2 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" edit: compiled 2 2 0\n" STR:CONTAINS? TTRUE
   s" the tail builds compile 2, 1, 0 and 1 files" LABEL
   STATE-W STATE-W-U @ >str s\" tail: compiled 2 1 0 1\n" STR:CONTAINS? TTRUE
   s" the hat builds compile 2, 1, 0 and 1 files" LABEL
   STATE-W STATE-W-U @ >str s\" \nhat: compiled 2 1 0 1\n" STR:CONTAINS? TTRUE
   s" the lent builds compile 2, 1, 0 and 1 files" LABEL
   STATE-W STATE-W-U @ >str s\" lent: compiled 2 1 0 1\n" STR:CONTAINS? TTRUE
   s" the global-hat builds compile 2, 1, 0 and 1 files" LABEL
   STATE-W STATE-W-U @ >str s\" global-hat: compiled 2 1 0 1\n" STR:CONTAINS? TTRUE
   s" the share builds compile 2, 2 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" share: compiled 2 2 0\n" STR:CONTAINS? TTRUE
   s" the laid builds compile 2, 2 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" laid: compiled 2 2 0\n" STR:CONTAINS? TTRUE
   s" the private builds compile 2, 1 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" private: compiled 2 1 0\n" STR:CONTAINS? TTRUE
   s" the parts builds compile 3, 2 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" parts: compiled 3 2 0\n" STR:CONTAINS? TTRUE
   s" the twin builds compile 1, 1, 0 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" twins: compiled 1 1 0 0\n" STR:CONTAINS? TTRUE
   s" the order builds compile 4, 3, 0 and 3 files" LABEL
   STATE-W STATE-W-U @ >str s\" order: compiled 4 3 0 3\n" STR:CONTAINS? TTRUE
   s" the build after the body's caught text that left a record is rejected E-FAILED" LABEL
   STATE-W STATE-W-U @ >str s\" none: compiled -9690\n" STR:CONTAINS? TTRUE
   s" the words builds compile 5, 4, 0 and 1 files, then stop 70 at c.f's A2" LABEL
   STATE-W STATE-W-U @ >str s\" words: compiled 5 4 0 1 70\n" STR:CONTAINS? TTRUE
   s" the ran builds compile 4, 1, 3, 0, 3 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" ran: compiled 4 1 3 0 3 0\n" STR:CONTAINS? TTRUE
   s" the stores builds compile 4, 1, 2, 2, 2, 0 and 2 files" LABEL
   STATE-W STATE-W-U @ >str s\" stores: compiled 4 1 2 2 2 0 2\n" STR:CONTAINS? TTRUE
   s" the gain builds compile 3, 2, 2 and 0 files" LABEL
   STATE-W STATE-W-U @ >str s\" gain: compiled 3 2 2 0\n" STR:CONTAINS? TTRUE
   s" the own builds compile 2, 0, 2 and 0 files, the edited quotation's Q as a cold build's" LABEL
   STATE-W STATE-W-U @ >str s\" own: compiled 2 0 2 0 q 42 42 43 43 cold 2 q 43\n" STR:CONTAINS? TTRUE
   s" the through builds compile 4, 0, 3 and 0 files, the edited quotation's Q as a cold build's" LABEL
   STATE-W STATE-W-U @ >str s\" through: compiled 4 0 3 0 q 42 42 43 43 cold 4 q 43\n" STR:CONTAINS? TTRUE
   s" the full builds compile 3 and 0 files, then are rejected twice with 90 and the record a cold build prints" LABEL
   STATE-W STATE-W-U @ >str s\" full: compiled 3 0 90 90 cold 90 same record -1\n" STR:CONTAINS? TTRUE ;

\ A's map lists RUN as a word main.f loaded; a map lists only the code its
\ program holds.
: CHECK-MAP ( -- )
   s" A" WHICH!
   [: A$ s" prog.map" IN$ WHOLE-FILE
      s" the map lists RUN as main.f's" LABEL
      s\"  RUN word loaded test/fixtures/file-objects/main.f\n" STR:CONTAINS? TTRUE ;]
   ARENA:WITH ;

\ E's build, a fresh process as every build is: E2's process then holds E's
\ objects alone, never the checker memory of the process that compiled them.
: COLD-E ( CMD:command -- CMD:command )
   s" E" WHICH!  E$ s" facts" s\" facts: compiled 3\n" STATE-E BUILD 0 max STATE-E-U !
   CMD:ERR$ {: e:str :}
   s" the build's stderr fits its buffer" LABEL  e STR:LEN STATE-CAP <= TTRUE
   e STR:LEN STATE-CAP min {: u:n :}
   e STR:DATA ERR-E u BYTE-COPY  u ERR-E-U ! ;

\ Whether E's output before its last line holds the line, newline-ended, as a test.
: E-LINE ( str -- )
   {: s:str :}
   s" the build prints " s STR:DATA s STR:LEN 1 - >str s" " LABEL-NAMING
   STATE-E STATE-E-U @ >str s STR:CONTAINS? TTRUE ;

\ The callers compile and run; the misuse, the dead code and the byte store through an imported ptr-cell! are rejected.
: CHECK-E ( -- )
   s" E" WHICH!
   s\" after: 0\n" E-LINE  s\" wrap: 0\n" E-LINE  s\" Hi\n" E-LINE  s\" after ran\n" E-LINE
   s\" misuse: 70\n" E-LINE  s\" dead: 70\n" E-LINE  s\" import: 0\n" E-LINE  s\" bare: 70\n" E-LINE  s\" qualified: 70\n" E-LINE
   s" the misuse rejection names TAKE" LABEL
   ERR-E ERR-E-U @ >str s" error[E-MISMATCH]" STR:CONTAINS? TTRUE
   ERR-E ERR-E-U @ >str s" `FILE-OBJECTS-FACTS:TAKE`" STR:CONTAINS? TTRUE
   s" the dead-code rejection names FAIL" LABEL
   ERR-E ERR-E-U @ >str s" error[E-DEAD-CODE]: `2` never runs: `FILE-OBJECTS-FACTS:FAIL`" STR:CONTAINS? TTRUE
   s" the import's rejection names the byte pointer" LABEL
   ERR-E ERR-E-U @ >str s" error[E-MISMATCH]: `ptr-cell!` takes ^a; the stack holds ^u8" STR:CONTAINS? TTRUE ;

: COLD ( CMD:command -- CMD:command )
   s" A" WHICH!  A$ s" " s\" compiled 9\n" STATE-A BUILD 0 max STATE-A-U !
   s" prog" s\" Hi\nok\n" RUN-PROG
   s" marked" s\" marked\n" RUN-PROG
   s" B" WHICH!  B$ s" second" s\" compiled 10\n" STATE-B BUILD 0 max STATE-B-U !
   s" D" WHICH!  D$ s" shifted" s\" compiled 9\n" STATE-W BUILD drop
   s" C" WHICH!  C$ s" stop" s\" stopped\n" STATE-W BUILD 0 max STATE-W-U !
   COLD-E ;

: CHECK-COLD ( -- )
   s" A" WHICH!
   s" the build wrote nine objects" LABEL  A$ OBJECTS FILES T=
   s" the build declares the cells of count.f that mark.f and reopen.f mark" LABEL
   STATE-A STATE-A-U @ >str s\" SPARE holds xt, MARKED data\n" STR:CONTAINS? TTRUE
   s" B" WHICH!
   s" the build wrote ten objects" LABEL  B$ OBJECTS FILES-B T=
   s" D" WHICH!
   s" the build wrote nine objects" LABEL  D$ OBJECTS FILES T=
   s" A" WHICH!  SAME-AS-D
   CHECK-MAP CHECK-STOP CHECK-EDIT CHECK-E ;

\ Moves A's programs and map to prog-cold, marked-cold and prog-cold.map, so A2 writes its own.
: COLD-ASIDE ( -- )
   A$ s" marked-cold" JOINED-2 FS:JOIN-PATH {: m:n :}
   A$ s" marked" IN$ JOINED-2 m >str FS:RENAME-FILE
   A$ s" prog-cold" JOINED-2 FS:JOIN-PATH {: u:n :}
   A$ s" prog" IN$ JOINED-2 u >str FS:RENAME-FILE
   A$ s" prog-cold.map" JOINED-2 FS:JOIN-PATH {: v:n :}
   A$ s" prog.map" IN$ JOINED-2 v >str FS:RENAME-FILE ;

\ Moves E's program to prog-cold, so E2 writes its own.
: COLD-ASIDE-E ( -- )
   E$ s" prog-cold" JOINED-2 FS:JOIN-PATH {: u:n :}
   E$ s" prog" IN$ JOINED-2 u >str FS:RENAME-FILE ;

\ E2, a build in E's out root after E's. A failed E2 fails BUILD's checks; its
\ output and stderr are still compared, and it wrote no program to compare.
: WARM-E ( CMD:command -- CMD:command )
   STATE-E-U @ 0= if exit then
   s" E2" WHICH!  COLD-ASIDE-E
   E$ s" facts" s\" facts: compiled 0\n" STATE-W BUILD {: u:n :}
   CMD:OUT$ {: o:str :}
   u 0< if o STR:LEN else u then {: shown:n :}
   s" the build prints E's lines" LABEL  o STR:DATA shown >str STATE-E STATE-E-U @ >str T$=
   s" the build's stderr is E's" LABEL  CMD:ERR$ ERR-E ERR-E-U @ >str T$=
   u 0< if exit then
   s" the program has E's bytes" LABEL  E$ s" prog" E$ s" prog-cold" SAME-FILE? TTRUE ;

\ A build of A's files in A's out root, whose last line is the given one:
\ it prints A's state, writes A's programs and map and leaves A's objects
\ with D's bytes from PIECES on.
: WARM ( CMD:command str -- CMD:command )
   {: last:str :}
   A$ s" " last STATE-W BUILD {: u:n :}
   u 0 < if exit then
   s" the build prints A's state" LABEL  STATE-W u >str STATE-A STATE-A-U @ >str T$=
   s" the program has A's bytes" LABEL  A$ s" prog" A$ s" prog-cold" SAME-FILE? TTRUE
   s" the map has A's bytes" LABEL  A$ s" prog.map" A$ s" prog-cold.map" SAME-FILE? TTRUE
   s" the program of the cells marked out of order has A's bytes" LABEL
   A$ s" marked" A$ s" marked-cold" SAME-FILE? TTRUE
   s" A's root still holds nine objects" LABEL  A$ OBJECTS FILES T=
   SAME-AS-D ;

\ A2: every object linked.
: WARM-A ( CMD:command -- CMD:command )
   s" A2" WHICH!  COLD-ASIDE  s\" compiled 0\n" WARM ;

\ The edited bytes into FOUND$ and into A's `edited`, which the build's new object must not equal.
: EDIT! ( str -- ) {: s:str :}
   FOUND$ s FS:WRITE-ALL  A$ s" edited" IN$ s FS:WRITE-ALL ;

\ A4's edit: count.f's object cut to half its length; false when A wrote no such object.
: CUT ( -- bool )
   A$ s" A" 0 FOUND? 0= if false exit then
   [: FOUND$ WHOLE-FILE  0 over STR:LEN 2 / STR:SLICE  EDIT! ;] ARENA:WITH  true ;

\ A6's edit: one byte of count.f's object flipped, the first of INPUT's stamp, so every length
\ and offset in it still holds.
: FLIP ( -- bool )
   A$ s" A" 0 FOUND? 0= if false exit then
   [: FOUND$ WHOLE-FILE
      dup STR:DATA HEADER-BYTES + dup c@ $FF xor >U8 swap c!
      EDIT! ;] ARENA:WITH  true ;

\ After FOUND$'s edit the build reads the object as missing: count.f compiles and its new time compiles
\ shape.f, main.f, reopen.f and mark.f; again.f's loads link; count.f's new object replaces the edited one.
: DAMAGED ( CMD:command bool -- CMD:command )
   {: edited:bool :}
   edited 0= if exit then
   s\" compiled 5\n" WARM
   A$ s" A" 0 FOUND? 0= if exit then
   s" the build replaces the damaged object" LABEL
   [: dup FOUND$ WHOLE-FILE  swap A$ s" edited" IN$ WHOLE-FILE  STR:= ;] ARENA:WITH TFALSE ;

: WARM-CUT ( CMD:command -- CMD:command )
   s" A4" WHICH!  CUT DAMAGED ;

: WARM-FLIP ( CMD:command -- CMD:command )
   s" A6" WHICH!  FLIP DAMAGED ;

\ Guards a new first file: pad.f compiles, and main.f and mark.f, which spell its SCRATCH and FIRST.
\ HI-TEXT's text is now pad.f's, so reopen.f, which runs on data main.f stores, compiles; six link.
: WARM-B ( CMD:command -- CMD:command )
   s" B2" WHICH!
   A$ s" second" s\" compiled 4\n" STATE-W BUILD {: u:n :}
   u 0 < if exit then
   s" the build prints B's state" LABEL  STATE-W u >str STATE-B STATE-B-U @ >str T$=
   s" the program has B's bytes" LABEL  A$ s" prog" B$ s" prog" SAME-FILE? TTRUE
   s" A's root holds ten objects" LABEL  A$ OBJECTS FILES-B T=
   SAME-AS-B ;

: TOOL-ARGS ( CMD:command -- CMD:command )
   CMD:RESET  s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+ ;

\ The TMPDIR of run TMP-N, in JOINED.
: TMP$ ( -- str )
   SB-RESET  s" tmp-" SB-APPEND  TMP-N @ FMT:SB-U
   L$ SB$ IN$ ;

\ An entry TOOL-RUN found in its TMPDIR.
: LEFT+ ( str -- ) drop 1 LEFT-N +! ;

\ After TOOL-ARGS and its options, builds the fixture to L's prog in the shared fixture out root.
\ Its TMPDIR is a fresh directory per run, where the build leaves nothing.
: TOOL-RUN ( CMD:command str -- CMD:command n )
   CMD:ARG+
   s" -o" CMD:ARG+  L$ s" prog" IN$ CMD:ARG+
   1 TMP-N +!  TMP$ FS:MAKE-DIR
   s" HABU_OUT" F$ CMD:ENV+  s" TMPDIR" TMP$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N
   0 LEFT-N !
   TMP$ [: LEFT+ ;] FS-LIST:EACH
   s" the build leaves nothing in TMPDIR" LABEL  LEFT-N @ 0 T= ;

\ Builds a fixture by tools/hb-build.f (TOOL-RUN), since log.f requires and creates through does>
\ (build.f's files may not); --repl and --report-json when the flag is true.
: BUILD-RC ( CMD:command str bool -- CMD:command n )
   {: src:str repl:bool :}
   TOOL-ARGS
   repl if
      s" --repl" CMD:ARG+
      s" --report-json" CMD:ARG+
   then
   src TOOL-RUN ;

: BUILT? ( CMD:command n -- CMD:command bool ) {: rc:n :}
   rc 0<> if rc SHOW then
   s" the build exits 0" LABEL  rc 0 T=
   rc 0 = ;

: TOOL-BUILD ( CMD:command str bool -- CMD:command bool ) BUILD-RC BUILT? ;

: FIXTURE-BUILD ( CMD:command str -- CMD:command bool ) false TOOL-BUILD ;
: REPL-BUILD ( CMD:command str -- CMD:command bool ) true TOOL-BUILD ;

: SIZE-BUILD ( CMD:command str -- CMD:command bool )
   {: src:str :}
   TOOL-ARGS
   s" --size-report" CMD:ARG+
   src TOOL-RUN BUILT? ;

\ Builds a fixture the build rejects and answers its exit code.
: FAILING-BUILD ( CMD:command str -- CMD:command n ) false BUILD-RC ;

\ The loader's rejection TEXT, then word-load-inc.f's canonical path, as the
\ next build of a fixture whose word reaches that file should say it.
: REJECTION! ( str -- ) {: s:str :}
   s STR:DATA REJECTION s STR:LEN BYTE-COPY
   s" test/fixtures/file-objects/word-load-inc.f" SOURCE-ROOT:CANONICAL drop {: p:str :}
   p STR:DATA REJECTION s STR:LEN + p STR:LEN BYTE-COPY
   s STR:LEN p STR:LEN + REJECTION-U ! ;

\ The loader rejects word-load-inc.f, which the fixture's word reaches at its
\ top level.
: REJECTED-BUILD ( CMD:command str -- CMD:command ) {: src:str :}
   src FAILING-BUILD {: rc:n :}
   CMD:ERR$ REJECTION REJECTION-U @ >str STR:CONTAINS? {: said:bool :}
   rc 0 =  said 0=  or if rc SHOW then
   s" the build exits nonzero" LABEL  rc 0<> TTRUE
   s" the build rejects the word's file by its path" LABEL  said TTRUE ;

\ Checks a failing build's stderr opens with rec and holds no second record and no line of its own, and
\ that the build exited want.
: ONE-RECORD ( CMD:command n n str -- CMD:command ) {: rc:n want:n rec:str :}
   CMD:ERR$ {: e:str :}
   e rec STR:STARTS-WITH? {: said:bool :}
   said if  e STR:DATA 1 + e STR:LEN 1 - >str s" error[" STR:CONTAINS?
   else false then {: more:bool :}
   e s" hb-build" STR:CONTAINS?  e s" linker:" STR:CONTAINS?  or {: told:bool :}
   rc want =  said and  more 0= and  told 0= and  0= if rc SHOW then
   s" the build prints its rejection first" LABEL  said TTRUE
   s" the build prints no second record" LABEL  more TFALSE
   s" the build prints no line of its own" LABEL  told TFALSE
   s" the build exits its status" LABEL  rc want T= ;

\ Builds the fixture at path p, which the linker rejects at its end with one record: its first line m,
\ the file note and the help h.
: FILE-REJECTED ( CMD:command str str str -- CMD:command )
   {: p:str m:str h:str :}
   p FAILING-BUILD {: rc:n :}
   SB-RESET  m SB-APPEND  s\" \n  = file: " SB-APPEND
   p SOURCE-ROOT:CANONICAL drop SB-APPEND
   s\" \n  = help: " SB-APPEND  h SB-APPEND  s\" \n" SB-APPEND
   rc EXIT-STATUS:REJECTED SB$ ONE-RECORD ;

\ task-left-main.f's task still runs at the file's end.
: TASK-LEFT-BUILD ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/task-left-main.f"
   s" error[E-LIVE-TASK]: a task is still running at the file's end, so the file's object would hold data the task can still change"
   s" end or join every task the file starts before the file ends" FILE-REJECTED ;

\ dp-back-main.f's top level gives data space back.
: DP-BACK-BUILD ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/dp-back-main.f"
   s" error[E-FAILED]: the file gave back data space"
   s" keep allot non-negative, and let no failure a text catches leave data behind" FILE-REJECTED ;

\ word-required-main.f's word catches the loader's rejection of its `required`:
\ the build exits 85 and prints that record alone.
: CAUGHT-REQUIRE-BUILD ( CMD:command -- CMD:command )
   s" error[E-SOURCE-ROOT]: `required` got `" REJECTION!
   s" X3" WHICH!
   s" test/fixtures/file-objects/word-required-main.f" FAILING-BUILD
   EXIT-STATUS:UNCAUGHT REJECTION REJECTION-U @ >str ONE-RECORD ;

\ A rejection ends its build, so each way a rejection reaches stderr is a build of its own.
: SENT-BUILDS ( CMD:command -- CMD:command )
   \ A task's rejection counts in main's SENT.
   s" X5" WHICH!  s" test/fixtures/file-objects/sent-task-main.f" FAILING-BUILD
   EXIT-STATUS:UNCAUGHT s\" error[E-SENT-TASK]: a task sent it\n" ONE-RECORD
   \ ERROR:UNCAUGHT's saved record counts when SEND-SAVED writes it.
   s" X6" WHICH!  s" test/fixtures/file-objects/sent-uncaught-main.f" FAILING-BUILD
   EXIT-STATUS:UNCAUGHT s\" error[E-THROW]: nothing caught a throw of code 12345\n" ONE-RECORD
   \ A captured record counts when RELEASE writes it.
   s" X7" WHICH!  s" test/fixtures/file-objects/sent-release-main.f" FAILING-BUILD
   EXIT-STATUS:UNCAUGHT s\" error[E-SENT-RELEASE]: released\n" ONE-RECORD
   \ A throw that carries its record prints it after a caught rejection was sent.
   s" error[E-SOURCE-ROOT]: `required` got `" REJECTION!
   s" X8" WHICH!  s" test/fixtures/file-objects/sent-throw-main.f" FAILING-BUILD {: rc:n :}
   CMD:ERR$ REJECTION REJECTION-U @ >str STR:STARTS-WITH? {: said:bool :}
   CMD:ERR$ s\" \nerror[E-THROW]: nothing caught a throw of code 12345\n" STR:CONTAINS? {: threw:bool :}
   said threw and 0= if rc SHOW then
   s" the build prints the caught rejection first" LABEL  said TTRUE
   s" the build prints the throw's record" LABEL  threw TTRUE
   \ A rejection the program's own copy of REJECTION kept prints through hb's.
   s" X9" WHICH!  s" test/fixtures/file-objects/carried-main.f" FAILING-BUILD
   EXIT-STATUS:UNCAUGHT s\" error[E-PATH-RANGE]: a path is empty\n" ONE-RECORD
   \ A kept rejection does not end the process: build-time code's `die` after it still fails the build.
   s" X10" WHICH!  s" test/fixtures/file-objects/sent-die-main.f" FAILING-BUILD {: die-rc:n :}
   CMD:ERR$ s" error[E-SENT-DIE]: kept" STR:CONTAINS? {: kept:bool :}
   CMD:ERR$ s" ended the process during the build" STR:CONTAINS? {: named:bool :}
   die-rc EXIT-STATUS:REJECTED =  kept and  named and  0= if die-rc SHOW then
   s" the build prints the kept rejection" LABEL  kept TTRUE
   s" the build says the process ended during the build" LABEL  named TTRUE
   s" the build exits 70" LABEL  die-rc EXIT-STATUS:REJECTED T= ;

\ A rejection ends its build, so each way a word reaches word-load-inc.f is a build of its own: included,
\ provided, a caught required and SOURCE-ROOT:READ-OS, which SOURCE-INPUT:READ's default reader also reaches.
: WORD-LOAD-BUILD ( CMD:command -- CMD:command )
   s" error[E-SOURCE-ROOT]: `included` got `" REJECTION!
   s" X" WHICH!  s" test/fixtures/file-objects/word-load-main.f" REJECTED-BUILD
   s" error[E-SOURCE-ROOT]: `provided` got `" REJECTION!
   s" X4" WHICH!  s" test/fixtures/file-objects/word-provided-main.f" REJECTED-BUILD
   CAUGHT-REQUIRE-BUILD
   s" error[E-SOURCE-ROOT]: `SOURCE-ROOT:READ-OS` got `" REJECTION!
   s" X2" WHICH!  s" test/fixtures/file-objects/word-read-main.f" REJECTED-BUILD ;

\ Darwin's first lock of a mutex sets its signature, $4D55545A (the bytes ZTUM), and unlocking leaves it.
: LOG-UNLOCKED ( -- )
   HB-TARGET-MACOS? 0= if exit then
   [: L$ s" prog" IN$ WHOLE-FILE
      s" the program holds no mutex the build locked" LABEL  s" ZTUM" STR:CONTAINS? TFALSE ;]
   ARENA:WITH ;

\ L's program, run in its own process: the boundary under test is the written file.
: LOG-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:ERR$ s\"  warn main: ran\n" STR:ENDS-WITH? {: ran:bool :}
   ran  rc 0 =  and 0= if rc SHOW then
   s" the program logs MAIN's line" LABEL  ran TTRUE
   s" the program exits 0" LABEL  rc 0 T= ;

\ KEEP holds the size and change time of the build's object of tail i.
: KEEP ( n -- ) {: i:n :}
   -1 i KEPT-SIZE !
   F$ WHICH WHICH-U @ >str i FOUND? 0= if exit then
   FOUND$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   size i KEPT-SIZE !  cs i KEPT-S !  cns i KEPT-NS ! ;

\ Whether KEEP and FOUND? each found the build's object of tail i; a miss fails the label, else the
\ label names the caller's next assertion.
: KEPT-FOUND? ( str n -- bool ) {: s:str i:n :}
   i KEPT-SIZE @ 0 < if s LABEL false TTRUE false exit then
   F$ WHICH WHICH-U @ >str i FOUND? {: one:bool :}
   s LABEL
   one 0= if false TTRUE then  one ;

\ Whether FOUND$ keeps the size and change time KEEP held for tail i: a compile replaces a file's
\ object (linker.f WRITE-OBJECT) and a link leaves it.
: KEPT? ( n -- bool ) {: i:n :}
   FOUND$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   size i KEPT-SIZE @ =  cs i KEPT-S @ =  and  cns i KEPT-NS @ =  and ;

\ Whether a change time, seconds and nanoseconds, is later than the one MARK holds.
: LATER? ( n n -- bool ) {: sec:n nsec:n :}
   sec MARK-S @ >  sec MARK-S @ =  nsec MARK-NS @ >  and  or ;

: MARK-SEEN ( str -- )
   {: p:str :}
   p s" .hfo" STR:ENDS-WITH? 0= if exit then
   p FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   cs cns LATER? 0= if exit then
   cs MARK-S !  cns MARK-NS ! ;

\ FOUND$ leaves out a program's end file's object, new on each source edit, and src/lib/program-id.f's,
\ which loads after the program's own files.
: NEWER-SEEN ( str -- )
   {: p:str :}
   p s" .hfo" STR:ENDS-WITH? 0= if exit then
   p FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   cs cns LATER? 0= if exit then
   p s" /end/" STR:CONTAINS?  p FS:BASENAME s" program-" STR:STARTS-WITH? and if
      1 END-N +! exit
   then
   p s" /src/lib/program-id..f.hfo" STR:ENDS-WITH? if 1 PID-N +! exit then
   WITHIN-U @ 0<> if  p BELOW$ WITHIN WITHIN-U @ >str STR:CONTAINS? 0= if exit then  then
   1 NEWER-N +!
   p STR:DATA FOUND p STR:LEN BYTE-COPY  p STR:LEN FOUND-U ! ;

: MARK-WALK ( -- ) ROOT ROOT-U @ >str ['] MARK-SEEN FS:WALK-FILES ;
: NEWER-WALK ( -- ) ROOT ROOT-U @ >str ['] NEWER-SEEN FS:WALK-FILES ;

\ MARK holds the newest change time among the out root's objects.
: MARK ( str -- ) ROOT!  0 MARK-S !  0 MARK-NS !  ['] MARK-WALK WALKED ;

\ The out root's objects changed after MARK's time but end files' and program-id.f's, which END-N and
\ PID-N count, among those whose paths below obj/ hold the text; FOUND$ is the last of them.
: REWRITTEN-IN ( str str -- n )
   {: out:str s:str :}
   s STR:DATA WITHIN s STR:LEN BYTE-COPY  s STR:LEN WITHIN-U !
   out ROOT!  0 NEWER-N !  0 END-N !  0 PID-N !  0 FOUND-U !  ['] NEWER-WALK WALKED  NEWER-N @ ;

\ REWRITTEN-IN of every object.
: REWRITTEN ( str -- n ) s" " REWRITTEN-IN ;

\ The label holds when the build's object of tail i is the one KEEP held.
: LINKED ( str n -- ) {: s:str i:n :}
   s i KEPT-FOUND? 0= if exit then  i KEPT? TTRUE ;

\ The label holds when the build's object of tail i replaces the one KEEP held.
: COMPILED ( str n -- ) {: s:str i:n :}
   s i KEPT-FOUND? 0= if exit then  i KEPT? TFALSE ;

\ path-main.f's program, run in its own process: the path it reports is the written
\ file's, and the park it wakes is its own.
: PATH-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ s\" /prog\n" STR:ENDS-WITH? {: own:bool :}
   own  rc 0 =  and 0= if rc SHOW then
   s" the program reports its own path" LABEL  own TTRUE
   s" the program exits 0" LABEL  rc 0 T= ;

\ M's program, run in its own process: only a built program lacks the engine's
\ own compiler files, so the build and the written file are the boundary under test.
: BARE-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ s\" valued\n" STR:= {: same:bool :}
   same  rc 0 =  and 0= if rc SHOW then
   s" the program prints the enum its MAIN fetched" LABEL  same TTRUE
   s" the program exits 0" LABEL  rc 0 T= ;

\ scratch-main.f's program, run in its own process: the boundary under test is the written file.
: SCRATCH-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if rc SHOW then
   s" a file's scratch store ends with the file" LABEL  CMD:OUT$ s\" 0\n0\n0\n0\n0\n0\n0\n0\n0\n0\n" T$= ;

\ kept-main.f's program, run in its own process: the boundary under test is the written file.
: KEPT-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if rc SHOW then
   s" a kept handle is rejected and word docs read at build and run time count 2 and 1" LABEL
   CMD:OUT$ s\" zip rejected\ndocs 2 1\n" T$= ;

\ Stores the member's integer in the cell; false when the object has no such member.
: MEMBER! ( JSON:reader str ^n -- JSON:reader bool )
   {: key:str dst:^ :}
   key JSON:READ-FIND-KEY 0= if false exit then
   JSON:READ-TOKEN JSON:T-INT <> if false exit then
   JSON:READ-INT dst ! true ;

: CLASS+ ( JSON:reader str -- JSON:reader bool )
   CLASS-N MEMBER! dup if CLASS-N @ REPORT-SUM +! then ;

\ The members are read in the order the report writes them: READ-FIND-KEY reads forward.
: COUNTS ( JSON:reader -- JSON:reader bool )
   s" files_reused" REPORT-FILES MEMBER! 0= if false exit then
   REPORT-FILES @ {: reused:n :}
   s" files_compiled" REPORT-FILES MEMBER! 0= if false exit then
   REPORT-FILES @ reused + REPORT-FILES ! true ;

: CLASSES ( JSON:reader -- JSON:reader bool )
   s" code" REPORT-CODE MEMBER! 0= if false exit then
   REPORT-CODE @ REPORT-SUM !
   s" names" CLASS+ 0= if false exit then
   s" data_written" CLASS+ 0= if false exit then
   s" data_zero_filled" CLASS+ 0= if false exit then
   s" padding" CLASS+ 0= if false exit then
   s" other" CLASS+ ;

: SIZES ( JSON:reader -- JSON:reader bool )
   s" size" JSON:READ-FIND-KEY 0= if false exit then
   JSON:READ-TOKEN JSON:T-OBJ <> if false exit then
   s" total" REPORT-TOTAL MEMBER! 0= if false exit then
   CLASSES ;

\ After `other`: the size object's close, the report's and the document's end.
: CLOSES? ( JSON:reader -- JSON:reader bool )
   JSON:READ-NEXT JSON:T-OBJ-END <> if false exit then
   JSON:READ-NEXT JSON:T-OBJ-END <> if false exit then
   JSON:READ-NEXT JSON:T-END = ;

\ Fills the REPORT- cells from the report; true when it reads whole.
: REPORT-READ ( str -- bool )
   {: s:str :}
   REPORT-CURSOR s JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ = if COUNTS else false then
   if SIZES else false then
   if CLOSES? else false then
   swap JSON:READ-CLOSE ;

\ N's report, stdout's last line: it parses, its total is the program's length, its six classes
\ sum to the total, it charges code and it counts the build's files.
: REPORT-RUN ( CMD:command -- CMD:command )
   CMD:OUT$ {: o:str :}
   o BEFORE-LAST {: at:n :}
   o STR:DATA at + o STR:LEN at - >str REPORT-READ {: read:bool :}
   read 0= if 0 SHOW then
   s" the build's report parses" LABEL  read TTRUE
   read 0= if exit then
   s" the report's total is the program's length" LABEL
   REPORT-TOTAL @  L$ s" prog" IN$ FS:FILE-SIZE T=
   s" the report's classes sum to its total" LABEL  REPORT-SUM @ REPORT-TOTAL @ T=
   s" the report charges code" LABEL  REPORT-CODE @ 0 > TTRUE
   s" the report counts the build's files" LABEL  REPORT-FILES @ 0 > TTRUE ;

\ kept-genio.f's program, run in its own process with empty stdin, which ends its REPL.
: GENIO-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if rc SHOW then
   s" a kept terminal closes and kept devices are rejected in the program" LABEL
   CMD:OUT$ s\" terminal kept\ngenio rejected\ngenio rejected\n" T$= ;

\ L's program, run in its own process: the boundary under test is the written file. The label
\ holds when its stdout is the wanted text.
: PRINTS-RUN ( CMD:command str str -- CMD:command )
   {: want:str label:str :}
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if rc SHOW then
   label LABEL  CMD:OUT$ want T$= ;

: SIZE-RUN ( CMD:command -- CMD:command )
   s" the size report groups the code by package" LABEL
   CMD:OUT$ s\" \nby package\n" STR:CONTAINS? TTRUE
   s" the size report groups the code by source" LABEL
   CMD:OUT$ s\" \nby source\n" STR:CONTAINS? TTRUE ;

\ Guards a lock across a build: L's program holds no mutex the build locked and takes HELD, which log-first.f left
\ held; and linker.f OWNED-RECORDS: L2, after M rewrites app-end.f's object, rewrites only it.
\ M's size report groups its code by package and by source.
: LOG-CASE ( CMD:command -- CMD:command )
   s" L" WHICH!  s" test/fixtures/file-objects/log-main.f" FIXTURE-BUILD 0= if exit then
   LOG-UNLOCKED  LOG-RUN  LOG-FIRST KEEP
   s" M" WHICH!  s" test/fixtures/file-objects/bare-main.f" SIZE-BUILD 0= if exit then
   SIZE-RUN  BARE-RUN  F$ MARK
   s" L2" WHICH!  s" test/fixtures/file-objects/log-main.f" FIXTURE-BUILD 0= if exit then
   s" the build links log-first.f" LOG-FIRST LINKED
   F$ REWRITTEN {: n:n :}
   s" the build rewrites only app-end.f's object" LABEL  n 1 T=
   s" and not program-id.f's" LABEL  PID-N @ 0 T=
   s" and no end file's" LABEL  END-N @ 0 T=
   s" the object it rewrites is app-end.f's" LABEL  FOUND$ s" /app-end..f.hfo" STR:ENDS-WITH? TTRUE
   LOG-RUN ;

\ R's program, run in its own process: its stderr is MAIN's record alone.
: RECORD-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:ERR$ s\" error[E-MAIN]: ran\n\n" STR:= {: ran:bool :}
   ran  rc 0 =  and 0= if rc SHOW then
   s" the program prints MAIN's record" LABEL  ran TTRUE
   s" the program exits 0" LABEL  rc 0 T= ;

\ Guards the text a record is built in: record-first.f's top level prints a record, and the
\ build saves no address of the build process's mapping; its dropped capture leaves the build linking.
: RECORD-CASE ( CMD:command -- CMD:command )
   s" R" WHICH!  s" test/fixtures/file-objects/record-main.f" FIXTURE-BUILD 0= if exit then
   RECORD-RUN ;

\ L's program, run in its own process: a computed 0 thrown out of MAIN prints
\ E-THROW-ZERO's record and exits 85.
: ZERO-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:ERR$ s" error[E-THROW-ZERO]" STR:STARTS-WITH? {: opened:bool :}
   CMD:ERR$ s" throw a computed code only when it is nonzero: `rc 0<> if rc throw then`" STR:CONTAINS?
   opened and {: said:bool :}
   said  rc EXIT-STATUS:UNCAUGHT =  and 0= if rc SHOW then
   s" the program prints E-THROW-ZERO's record" LABEL  said TTRUE
   s" the program exits 85" LABEL  rc EXIT-STATUS:UNCAUGHT T= ;

\ Z is a stripped program; ZR, built with --repl, is hb running MAIN before its REPL.
: ZERO-CASE ( CMD:command -- CMD:command )
   s" Z" WHICH!  s" test/fixtures/file-objects/zero-main.f" FIXTURE-BUILD 0= if exit then
   ZERO-RUN
   s" ZR" WHICH!  s" test/fixtures/file-objects/zero-main.f" REPL-BUILD 0= if exit then
   ZERO-RUN ;

\ Guards a linked file's top-level cache: P2 links path-main.f after M2, and its program reports its own path.
: PATH-CASE ( CMD:command -- CMD:command )
   s" P" WHICH!  s" test/fixtures/file-objects/path-main.f" FIXTURE-BUILD 0= if exit then
   PATH-MAIN KEEP
   s" M2" WHICH!  s" test/fixtures/file-objects/bare-main.f" FIXTURE-BUILD 0= if exit then
   s" P2" WHICH!  s" test/fixtures/file-objects/path-main.f" FIXTURE-BUILD 0= if exit then
   s" the build links path-main.f" PATH-MAIN LINKED  PATH-RUN ;

\ FIXTURE-BYTES gets the fixture out root's object of tail i; answers its length, -1 if there is not
\ one or it is shorter than a header. FOUND? asserts under its own label, then the caller's is back.
: FIXTURE-OBJECT ( n -- n )
   {: i:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: held:^ :}
   T-LABEL$ held VEC:APPEND
   [: F$ WHICH WHICH-U @ >str i FOUND? ;]
   [: held VEC:BYTES T-LABEL  held VEC:DELETE ;] finally {: one:bool :}
   one 0= if -1 exit then
   FOUND$ FS:FILE-SIZE {: size:n :}
   size HEADER-BYTES < if -1 exit then
   size FIXTURE-BYTES-RESERVE
   FOUND$ 0 FIXTURE-BYTES size FS:READ-ALL {: u:n :}
   u HEADER-BYTES < if -1 exit then
   u ;

\ The offset of the text in the fixture out root's object of tail i, -1 if it holds none or there
\ is not one.
: OBJECT-TEXT-AT ( n str -- n )
   {: i:n s:str :}
   i FIXTURE-OBJECT {: ou:n :}
   ou 0 < if -1 exit then
   0 FIXTURE-BYTES ou >str s STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ Whether the fixture out root's object of tail i holds the text, as it holds each path it names.
: OBJECT-HOLDS? ( n str -- bool ) OBJECT-TEXT-AT 0 >= ;

\ Guards a kept parses-through: declaration: SEQ2 compiles pt-use.f's BLK use, whose object SEQ wrote and
\ PT-COLD removes, against pt-def.f's kept object into SEQ's bytes, which pt-use-t holds; without the
\ declaration pt-use.f's object differs. The program prints PT.
: PT-COLD ( -- )
   s" T" WHICH!  PT-DEF KEEP
   F$ s" T" PT-USE FOUND? 0= if exit then
   [: FOUND$ WHOLE-FILE  L$ s" pt-use-t" IN$ swap FS:WRITE-ALL ;] ARENA:WITH
   FOUND$ FS:REMOVE-FILE ;

: PT-WARM ( -- )
   s" T2" WHICH!  s" the build links pt-def.f" PT-DEF LINKED
   F$ s" /test/fixtures/file-objects/pt-" REWRITTEN-IN {: n:n :}
   s" the build rewrites only pt-use.f's object of PT's files" LABEL  n 1 T=
   n 1 <> if exit then
   s" the object it rewrites is pt-use.f's" LABEL  FOUND$ PT-USE TAIL$ STR:ENDS-WITH? TTRUE
   s" it has T's bytes from PIECES on" LABEL
   [: dup L$ s" pt-use-t" IN$ WHOLE-FILE swap FOUND$ WHOLE-FILE FROM-PIECES? ;] ARENA:WITH TTRUE ;

\ Guards an extent that stores no bytes: zero-extent.f's object holds none of its buffer's, and SEQ2
\ links both files, the 7 in zero-extent-main.f's buffer copied from its object; the program prints the
\ stored 7 and the untouched 0.
: EXTENT-COLD ( -- )
   s" X" WHICH!  ZERO-EXTENT KEEP  ZERO-EXTENT-MAIN KEEP
   ZERO-EXTENT KEPT-SIZE @ {: zu:n :}
   s" zero-extent.f's object is under 64 KiB" LABEL  zu 0 >  zu 65536 <  and TTRUE ;

: EXTENT-WARM ( -- )
   s" X2" WHICH!
   s" the build links zero-extent.f" ZERO-EXTENT LINKED
   s" the build links zero-extent-main.f" ZERO-EXTENT-MAIN LINKED ;

\ STALE, HIDDEN, SEALED, STORED and RETIRED each build a root, then the root without one piece (the alone
\ root), then the root again: SEQ builds the roots, SEQ2 the alone roots and SEQ3 the roots.
\ STALE: three builds are the boundary: SEQ gives stale-def.f an object, SEQ2 gives stale-spell.f one naming
\ no file, and only SEQ3 checks both in one walk, before either links; a reused object would name no file.
\ HIDDEN guards a private name of a checked-but-unlinked piece: SEQ3 checks hidden-def.f's W unlinked.
\ SEALED guards a name a checked-but-unlinked piece changes: SEQ3 checks sealed-seal.f's seal unlinked.
\ STORED guards a store a checked-but-unlinked piece makes: SEQ3 checks stored-store.f's store unlinked.
\ stored-run.f's object also names the kernel's files its run reaches, so a path is pinned, not a count.
\ RETIRED guards a name a checked-but-unlinked piece retires: SEQ3 checks retired-undefine.f's undefine unlinked.
: CHECKED-ALONE ( -- )
   s" S2" WHICH!  STALE-SPELL KEEP
   s" K2" WHICH!  HIDDEN-SPELL KEEP
   s" G2" WHICH!  SEALED-SPELL KEEP
   s" T2" WHICH!  s" stored-run.f's object names no stored-store.f" LABEL
   STORED-RUN s" /test/fixtures/file-objects/stored-store.f" OBJECT-HOLDS? TFALSE
   s" V2" WHICH!  RETIRED-SPELL KEEP ;

: CHECKED-AGAIN ( -- )
   s" S3" WHICH!  s" the build compiles stale-spell.f" STALE-SPELL COMPILED
   s" K3" WHICH!  s" the build compiles hidden-spell.f" HIDDEN-SPELL COMPILED
   s" G3" WHICH!  s" the build compiles sealed-spell.f" SEALED-SPELL COMPILED
   s" T3" WHICH!  s" stored-run.f compiles: its object names stored-store.f" LABEL
   STORED-RUN s" /test/fixtures/file-objects/stored-store.f" OBJECT-HOLDS? TTRUE
   s" V3" WHICH!  s" the build compiles retired-spell.f" RETIRED-SPELL COMPILED ;

\ Guards a file's check against built and pending pieces' entries in ascending order: SEQ builds
\ order-root-a.f, SEQ2 order-root-b.f, SEQ3 order-root-a.f again and checks order-x2.f, and SEQ4, with
\ nothing of ORDER changed, links order-x2.f.
: ORDER-B ( -- ) s" O2" WHICH!  ORDER-X2 KEEP ;

: ORDER-A ( -- )
   s" O3" WHICH!  s" the build compiles order-x2.f" ORDER-X2 COMPILED  ORDER-X2 KEEP ;

: ORDER-AGAIN ( -- ) s" O4" WHICH!  s" the build links order-x2.f" ORDER-X2 LINKED ;

\ Guards parts linking after a compiled part, each from its own start, retiring their own records and requesting from the
\ root a linked part set (LINK-ROOT); compiling a part that moves unedited (linked: Q twice) or shifts after an unclean cut.
\ SEQ builds parts-root-1.f, SEQ2 and SEQ3 parts-root-2.f and SEQ4 parts-root-1.f again; each program prints
\ FO-PARTS-MAIN's numbers: mid-four.f's, redo.f's X with its second Y, and flip.f's part at [then] linked.
: PARTS-1 ( -- )
   s" Y" WHICH!
   MID-FOUR-LAST KEEP  UNCLEAN-LAST KEEP  UNCLEAN-FIRST KEEP  UNCLEAN-SECOND KEEP  REDO KEEP
   ROOT-SET-LAST KEEP  SCOPE-OPEN KEEP  SCOPE-USE KEEP  INSIDE-I KEEP ;

: PARTS-2 ( -- )
   s" Y2" WHICH!
   s" the build links mid-four.f's last part" MID-FOUR-LAST LINKED
   s" the build links unclean.f's last part after an unclean request and a clean one"
   UNCLEAN-LAST LINKED
   s" unclean.f's part an unclean request ends never links" UNCLEAN-FIRST COMPILED
   s" unclean.f's part after an unclean request never links" UNCLEAN-SECOND COMPILED
   s" the build links redo.f's part" REDO LINKED
   s" the build links root-set.f's last part, after its first part sets the root" ROOT-SET-LAST LINKED
   s" scope-open.f, which leaves its package open, never links" SCOPE-OPEN COMPILED
   s" the build links scope-use.f, which names scope-open.f's SEVEN" SCOPE-USE LINKED
   s" inside-i.f's object from a load inside a package never links" INSIDE-I COMPILED
   FLIP-SECOND KEEP  INSIDE-I KEEP ;

: PARTS-3 ( -- )
   s" Y3" WHICH!
   s" the build links the part that starts at [then]" FLIP-SECOND LINKED
   s" the build links inside-i.f's object from a load alone" INSIDE-I LINKED
   INSIDE-I KEEP ;

: PARTS-4 ( -- )
   s" Y4" WHICH!
   s" a load inside a package never links inside-i.f's object from a load alone" INSIDE-I COMPILED ;

\ kept-aio.f's build: it exits 70 with LINKER:E-ADDRESS naming OLD at kept-aio.f's line 8.
: KEPT-AIO-REJECTED ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/kept-aio.f" false BUILD-RC {: rc:n :}
   CMD:ERR$ s" error[LINKER:E-ADDRESS]" STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" in OLD +0" STR:CONTAINS? classed and {: named:bool :}
   CMD:ERR$ s" test/fixtures/file-objects/kept-aio.f:8" STR:CONTAINS? {: placed:bool :}
   named placed and  rc 70 =  and 0= if rc SHOW then
   s" the build rejects OLD" LABEL  named TTRUE
   s" the rejection names kept-aio.f's line 8" LABEL  placed TTRUE
   s" the build exits 70" LABEL  rc 70 T= ;

\ The fixture's build: it exits 70 with LINKER:E-BUFFER-RESERVED, the text, the place and the help.
: BUFFER-REJECTED ( CMD:command str str str str -- CMD:command )
   {: src:str text:str place:str help:str :}
   src FAILING-BUILD {: rc:n :}
   CMD:ERR$ text STR:CONTAINS? {: named:bool :}
   CMD:ERR$ place STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ help STR:CONTAINS? {: helped:bool :}
   named placed and helped and  rc 70 =  and 0= if rc SHOW then
   s" the build rejects the buffer left reserved" LABEL  named TTRUE
   s" the rejection names where the buffer is left reserved" LABEL  placed TTRUE
   s" the rejection says how to keep the buffer empty while files load" LABEL  helped TTRUE
   s" the build exits 70" LABEL  rc 70 T= ;

: ENDS-TEXT ( -- str )
   s" error[LINKER:E-BUFFER-RESERVED]: the file ends with DYNAMIC-BUFFER `ENDS` reserved; a build keeps it empty while values stored beside it are kept" ;
: ENDS-HELP ( -- str ) s" release it with `ENDS-RELEASE` before the file ends, or fill it in MAIN" ;

\ buffer-filled.f's build, rejected at the end of the file that fills buffer-decl.f's ENDS.
: FILLED-REJECTED ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/buffer-filled.f" ENDS-TEXT
   s" run the words that fill `ENDS` from MAIN, not while files load" FILE-REJECTED ;

\ Guards a file's top level in a build, a build per guard; N, the one engine build, reports its sizes.
: PIECE-CASE ( CMD:command -- CMD:command )
   s" R" WHICH!  s" test/fixtures/file-objects/scratch-main.f" FIXTURE-BUILD 0= if exit then
   SCRATCH-RUN
   s" Q" WHICH!  s" test/fixtures/file-objects/kept-main.f" FIXTURE-BUILD 0= if exit then  KEPT-RUN
   s" QA" WHICH!  KEPT-AIO-REJECTED  AIO-OBJ KEEP
   \ QA2's warm build links aio.f's object and is rejected the same.
   s" QA2" WHICH!  KEPT-AIO-REJECTED  s" the warm build links aio.f" AIO-OBJ LINKED
   s" QB" WHICH!  s" test/fixtures/file-objects/buffer-reserved.f" ENDS-TEXT
   s" test/fixtures/file-objects/buffer-reserved.f:6:16" ENDS-HELP BUFFER-REJECTED
   s" QB2" WHICH!  s" test/fixtures/file-objects/buffer-released.f" FIXTURE-BUILD 0= if exit then
   s\" seam 7\ncount 0\nadded, last 9\n"
   s" a buffer released at the file's end builds, and MAIN fills it" PRINTS-RUN
   \ QC2's warm build links buffer-decl.f's object and is rejected the same.
   s" QC" WHICH!  FILLED-REJECTED  BUFFER-DECL KEEP
   s" QC2" WHICH!  FILLED-REJECTED  s" the warm build links buffer-decl.f" BUFFER-DECL LINKED
   s" QD" WHICH!  s" test/fixtures/file-objects/buffer-after.f" ENDS-TEXT ENDS-HELP FILE-REJECTED
   s" QE" WHICH!  s" test/fixtures/file-objects/buffer-around.f"
   s" error[LINKER:E-BUFFER-RESERVED]: the file loads another file with DYNAMIC-BUFFER `ENDS` reserved"
   s" test/fixtures/file-objects/buffer-around.f:6:16"
   s" help: release it with `ENDS-RELEASE` before that load, or fill it in MAIN" BUFFER-REJECTED
   \ QF's help names no -RELEASE: the file cannot reach http-router.f's private one.
   s" QF" WHICH!  s" test/fixtures/file-objects/buffer-route.f"
   s" error[LINKER:E-BUFFER-RESERVED]: the file ends with DYNAMIC-BUFFER `ROUTE-METHOD-A` reserved; a build keeps it empty while values stored beside it are kept"
   s" run the words that fill `ROUTE-METHOD-A` from MAIN, not while files load" FILE-REJECTED
   s" N" WHICH!  s" test/fixtures/file-objects/kept-genio.f" REPL-BUILD 0= if exit then
   REPORT-RUN  GENIO-RUN
   s" NG" WHICH!  s" test/fixtures/file-objects/kept-genio.f" FIXTURE-BUILD 0= if exit then  GENIO-RUN
   s" W" WHICH!  TASK-LEFT-BUILD
   s" W2" WHICH!  TASK-LEFT-BUILD
   s" DB" WHICH!  DP-BACK-BUILD
   WORD-LOAD-BUILD  SENT-BUILDS ;

\ seal-main.f's build, in a fresh hb since SEALED-FAIL ends the process it rejects in: it exits 70
\ with E-SEALED-PACKAGE naming the definition and seal-main.f's line, and hb-build adds no line.
: SEAL-REJECTED ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/seal-main.f" false BUILD-RC {: rc:n :}
   CMD:ERR$ s" error[E-SEALED-PACKAGE]" STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" `FILE-OBJECTS-SEAL:D` would change a sealed package" STR:CONTAINS? classed and {: named:bool :}
   CMD:ERR$ s" test/fixtures/file-objects/seal-main.f:6" STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ s" E-FAILED" STR:CONTAINS? {: failed:bool :}
   CMD:ERR$ s" ended the process during the build" STR:CONTAINS? {: ended:bool :}
   named placed and  rc 70 =  and  failed 0= and  ended 0= and 0= if rc SHOW then
   s" the build exits 70" LABEL  rc 70 T=
   s" the build rejects FILE-OBJECTS-SEAL:D" LABEL  named TTRUE
   s" the rejection names seal-main.f's line 6" LABEL  placed TTRUE
   s" the uncaught failure's rollbacks print no E-FAILED" LABEL  failed TFALSE
   s" hb-build prints no line after the rejection" LABEL  ended TFALSE ;

\ Guards a seal a link carries: F2 links seal-second.f's object and is rejected as F is.
: SEAL-CASE ( CMD:command -- CMD:command )
   s" F" WHICH!  SEAL-REJECTED  SEAL-SECOND KEEP
   s" F2" WHICH!  SEAL-REJECTED
   s" the build links seal-second.f" SEAL-SECOND LINKED ;

\ squat-main.f's build, in a fresh hb as SEAL-REJECTED's, as a --repl image when the flag is true:
\ it exits 70 with E-SEALED-PACKAGE naming CHECKER-RESOLVE and squat-main.f's line 4.
: SQUAT-REJECTED ( CMD:command bool -- CMD:command ) {: repl:bool :}
   s" test/fixtures/file-objects/squat-main.f" repl BUILD-RC {: rc:n :}
   CMD:ERR$ s" error[E-SEALED-PACKAGE]" STR:CONTAINS? {: classed:bool :}
   CMD:ERR$ s" `CHECKER-RESOLVE` would change a sealed package" STR:CONTAINS? classed and {: named:bool :}
   CMD:ERR$ s" test/fixtures/file-objects/squat-main.f:4" STR:CONTAINS? {: placed:bool :}
   named placed and  rc 70 =  and 0= if rc SHOW then
   s" the build exits 70" LABEL  rc 70 T=
   s" the build rejects CHECKER-RESOLVE" LABEL  named TTRUE
   s" the rejection names squat-main.f's line 4" LABEL  placed TTRUE ;

\ Guards the engine's seal in a program build (SQ, stripped) and a --repl build (SQ2).
: SQUAT-CASE ( CMD:command -- CMD:command )
   s" SQ" WHICH!  false SQUAT-REJECTED
   s" SQ2" WHICH!  true SQUAT-REJECTED ;

\ Guards a --repl build (SR) of spawn-main.f: its spawn.f opens PROCESS,
\ a package that build's engine files do not make.
: SPAWN-REPL-CASE ( CMD:command -- CMD:command )
   s" SR" WHICH!  s" test/fixtures/file-objects/spawn-main.f" REPL-BUILD drop ;

\ Whether the build's output holds an E-FAILED rejection, its place p with
\ the line that ran the failed text, and the caught code's note c.
: FAILED-AT? ( CMD:command str str -- CMD:command bool )
   {: p:str c:str :}
   CMD:ERR$ s" error[E-FAILED]: a text failed and its failure was caught" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ p STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ c STR:CONTAINS? {: caught:bool :}
   coded placed and  caught and ;

\ Whether the build's output holds a record or line of the failed throw beside
\ its E-FAILED rejection, which that throw carries.
: THREW? ( CMD:command -- CMD:command bool )
   CMD:ERR$ s" this threw" STR:CONTAINS? {: placed:bool :}
   CMD:ERR$ s" threw -" STR:CONTAINS?  placed or ;

\ rollback.f's build, which catches texts that leave words and data: it exits 85,
\ rejected E-FAILED at line 9, which ran the newest of them, and its code 70.
: CAUGHT-CASE ( CMD:command -- CMD:command )
   s" CF" WHICH!
   s" test/fixtures/file-objects/rollback.f" FAILING-BUILD {: rc:n :}
   s\" rollback.f:9:1\n  |\n9 | FOB-TRY\n  | ^^^^^^^ this ran the text\n"
   s" = code: 70" FAILED-AT? {: placed:bool :}
   THREW? {: threw:bool :}
   rc EXIT-STATUS:UNCAUGHT =  placed and  threw 0= and 0= if rc SHOW then
   s" the build exits 85" LABEL  rc EXIT-STATUS:UNCAUGHT T=
   s" the build is rejected E-FAILED at rollback.f's line 9 with code 70" LABEL  placed TTRUE
   s" the build prints no record of the throw beside it" LABEL  threw TFALSE ;

\ rollback-passed.f's build: its caught E-PATH-RANGE never displaces FOB-TRY's E-FAILED at line 4.
: CAUGHT-PASSED-CASE ( CMD:command -- CMD:command )
   s" CP" WHICH!
   s" test/fixtures/file-objects/rollback-passed.f" FAILING-BUILD {: rc:n :}
   s\" rollback-passed.f:4:1\n  |\n4 | FOB-TRY\n  | ^^^^^^^ this ran the text\n"
   s" = code: 70" FAILED-AT? {: placed:bool :}
   CMD:ERR$ s" E-PATH-RANGE" STR:CONTAINS? {: passed:bool :}
   rc EXIT-STATUS:UNCAUGHT =  placed and  passed 0= and 0= if rc SHOW then
   s" the build exits 85" LABEL  rc EXIT-STATUS:UNCAUGHT T=
   s" the build is rejected E-FAILED at rollback-passed.f's line 4 with code 70" LABEL  placed TTRUE
   s" the build prints no E-PATH-RANGE" LABEL  passed TFALSE ;

\ rollback-load.f's build, whose text catches rollback-fail.f's failed load: it exits 85,
\ rejected E-FAILED at the line that ran the text, which requested the load, with a note for
\ rollback-dep.f, which rollback-fail.f required.
: CAUGHT-LOAD-CASE ( CMD:command -- CMD:command )
   s" LF" WHICH!
   s" test/fixtures/file-objects/rollback-load.f" FAILING-BUILD {: rc:n :}
   s\" rollback-load.f:6:1\n  |\n6 | FOB-LOAD\n  | ^^^^^^^^ this ran the text\n"
   s" = code: 12345" FAILED-AT? {: placed:bool :}
   \ The note prints the path absolute.
   CMD:ERR$ s\" /test/fixtures/file-objects/rollback-dep.f\n" STR:CONTAINS? {: noted:bool :}
   THREW? {: threw:bool :}
   rc EXIT-STATUS:UNCAUGHT =  placed and  noted and  threw 0= and 0= if rc SHOW then
   s" the build exits 85" LABEL  rc EXIT-STATUS:UNCAUGHT T=
   s" the build is rejected E-FAILED at rollback-load.f's line 6 with code 12345" LABEL  placed TTRUE
   s" the rejection names rollback-dep.f as required" LABEL  noted TTRUE
   s" the build prints no record of the throw beside it" LABEL  threw TFALSE ;

\ rollback-none.f's build, which catches a failing evaluate of a text that allots
\ nothing at its top level: it links, and its program prints what MAIN prints.
: CAUGHT-NONE-CASE ( CMD:command -- CMD:command )
   s" CN" WHICH!  s" test/fixtures/file-objects/rollback-none.f" FIXTURE-BUILD 0= if exit then
   s\" 1\n\n" s" the program prints MAIN's 1" PRINTS-RUN ;

\ DF's rejection, copied into the arena before DF2's build replaces it, then DF2's.
: DEFINE-AGAIN ( CMD:command ^ARENA:arena -- CMD:command )
   {: m:^ :}
   CMD:ERR$ {: e:str :}  e STR:LEN {: eu:n :}
   m eu ARENA:ALLOC {: buf:^ cap:n :}
   e STR:DATA buf eu BYTE-COPY
   s" DF2" WHICH!
   s" test/fixtures/file-objects/rollback-define.f" FAILING-BUILD {: rc2:n :}
   s" the warm rebuild exits 85" LABEL  rc2 EXIT-STATUS:UNCAUGHT T=
   s" the warm rebuild prints DF's text" LABEL  CMD:ERR$ buf eu >str STR:= TTRUE ;

\ rollback-define.f's build (DF) and its warm rebuild (DF2), whose top level catches
\ texts that define a word: DF is rejected E-FAILED at line 8, the newest such text
\ before the require on line 9, with its code 12345, and DF2 with DF's text.
: DEFINE-CASE ( CMD:command -- CMD:command )
   s" DF" WHICH!
   s" test/fixtures/file-objects/rollback-define.f" FAILING-BUILD {: rc:n :}
   s\" rollback-define.f:8:1\n  |\n8 | FOB-PROBE drop\n  | ^^^^^^^^^ this ran the text\n"
   s" = code: 12345" FAILED-AT? {: placed:bool :}
   THREW? {: threw:bool :}
   rc EXIT-STATUS:UNCAUGHT =  placed and  threw 0= and 0= if rc SHOW then
   s" the build exits 85" LABEL  rc EXIT-STATUS:UNCAUGHT T=
   s" the build is rejected E-FAILED at rollback-define.f's line 8 with code 12345" LABEL  placed TTRUE
   s" the build prints no record of the throw beside it" LABEL  threw TFALSE
   [: DEFINE-AGAIN ;] ARENA:WITH ;

\ rollback-again.f's build, whose top level catches the rejection of a require after a caught failed text
\ that left a word, then requires again: the build prints that text's record alone, at line 4.
: CAUGHT-AGAIN-CASE ( CMD:command -- CMD:command )
   s" AG" WHICH!
   s" test/fixtures/file-objects/rollback-again.f" {: p:str :}
   p FAILING-BUILD
   SB-RESET  s" error[E-FAILED]: a text failed and its failure was caught, so the build writes nothing" SB-APPEND
   s\" \n --> " SB-APPEND
   p SOURCE-ROOT:CANONICAL drop SB-APPEND  s\" :4:1\n" SB-APPEND
   s\"   |\n4 | FOB-PROBE drop\n  | ^^^^^^^^^ this ran the text\n  = code: 12345\n" SB-APPEND
   s"   = help: let the failure end the build, or keep a text that can fail" SB-APPEND
   s\"  from defining, allotting or undefining\n" SB-APPEND
   EXIT-STATUS:UNCAUGHT SB$ ONE-RECORD ;

\ ctor-main.f's build, in a fresh hb since the rejection ends the build: it fails with
\ E-CTOR-PROTECTED at ctor-main.f's line 6. Answers its exit code.
: CTOR-REJECTED ( CMD:command -- CMD:command n )
   s" test/fixtures/file-objects/ctor-main.f" false BUILD-RC {: rc:n :}
   CMD:ERR$ s" error[E-CTOR-PROTECTED]" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ s" test/fixtures/file-objects/ctor-main.f:6:" STR:CONTAINS? coded and {: named:bool :}
   named  rc 0<>  and 0= if rc SHOW then
   s" the build fails" LABEL  rc 0<> TTRUE
   s" the build rejects with E-CTOR-PROTECTED" LABEL  named TTRUE
   rc ;

\ Guards a constructor package a link carries: CT2 links ctor-sum.f's object and is rejected as
\ CT, which compiles it, is.
: CTOR-CASE ( CMD:command -- CMD:command )
   s" CT" WHICH!  CTOR-REJECTED {: cold:n :}  CTOR-SUM KEEP
   s" CT2" WHICH!  CTOR-REJECTED {: warm:n :}
   s" the build exits as CT does" LABEL  warm cold T=
   s" the build links ctor-sum.f" CTOR-SUM LINKED ;

\ parses-main.f's build: it rejects the `parses:` declaration at its target on parses-main.f's
\ line 6.
: PARSES-REJECTED ( CMD:command -- CMD:command )
   s" test/fixtures/file-objects/parses-main.f" FAILING-BUILD {: rc:n :}
   CMD:ERR$ s" error[E-PARSES-DECL]" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ s" test/fixtures/file-objects/parses-main.f:6:9" STR:CONTAINS? coded and {: named:bool :}
   named  rc 70 =  and 0= if rc SHOW then
   s" the build rejects the declaration with E-PARSES-DECL" LABEL  named TTRUE
   s" the build exits 70" LABEL  rc 70 T= ;

\ Guards a body's read count through a link: PR2 links parses-word.f's object, whose facts text
\ carries the count, and is rejected as PR, which compiles it, is.
: PARSES-CASE ( CMD:command -- CMD:command )
   s" PR" WHICH!  PARSES-REJECTED  PARSES-WORD KEEP
   s" PR2" WHICH!  PARSES-REJECTED
   s" the build links parses-word.f" PARSES-WORD LINKED ;

\ export-main.f's image, run in its own process, since the boundary under test is the written
\ file: its input calls each export in a definition, then at top level, defines a word with
\ the exported does> definer and ends at the undefined export, as a load of the file does.
: EXPORT-RUN ( CMD:command -- CMD:command )
   CMD:RESET
   SB-RESET
   S\" : FILE-OBJECTS-EXP-SHOW ( -- ) FILE-OBJECTS-EXP:HIDDEN . FILE-OBJECTS-EXP:PUB . " SB-APPEND
   S\" FILE-OBJECTS-EXP:THREE . FILE-OBJECTS-EXP:KEPT . ;\n" SB-APPEND
   S\" FILE-OBJECTS-EXP-SHOW\nFILE-OBJECTS-EXP:HIDDEN . FILE-OBJECTS-EXP:PUB . " SB-APPEND
   S\" FILE-OBJECTS-EXP:THREE . FILE-OBJECTS-EXP:KEPT .\n" SB-APPEND
   S\" 11 FILE-OBJECTS-EXP:CELLED FILE-OBJECTS-EXP-ELEVEN  FILE-OBJECTS-EXP-ELEVEN .\n" SB-APPEND
   S\" FILE-OBJECTS-EXP:GONE .\n" SB-APPEND
   SB$ CMD:IN!
   L$ s" prog" IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 70 <> if rc SHOW then
   s" the image's definition and top level call the exports" LABEL
   CMD:OUT$ s\" 42\n5\n3\n9\n42\n5\n3\n9\n11\n" T$=
   s" the image rejects the undefined export" LABEL
   CMD:ERR$ s\" error[E-UNDEFINED]: cannot find word `FILE-OBJECTS-EXP:GONE`\n --> <input>:5:1\n"
   STR:CONTAINS? TTRUE
   s" the image exits 70" LABEL  rc 70 T= ;

\ Guards an image's exports: EX compiles export-main.f into a --repl image, EX2 links its object
\ into another, and each resolves an exported private word, another package's public word, a
\ constant, a does> definer and an export whose source the file undefines, and rejects an
\ export the file undefines.
: EXPORT-CASE ( CMD:command -- CMD:command )
   s" EX" WHICH!  s" test/fixtures/file-objects/export-main.f" REPL-BUILD 0= if exit then
   EXPORT-RUN  EXPORT-MAIN KEEP
   s" EX2" WHICH!  s" test/fixtures/file-objects/export-main.f" REPL-BUILD 0= if exit then
   s" the build links export-main.f" EXPORT-MAIN LINKED  EXPORT-RUN ;


\ The path of U's source of that name.
: NEST-PATH$ ( str -- str ) {: s:str :}
   NEST-DIR NEST-DIR-U @ >str s NEST-PATH FS:JOIN-PATH {: v:n :}
   NEST-PATH v >str ;

\ NEST-DIR is L's directory of that name, which a sequence's files are in.
: AT-SEQ ( str -- ) {: s:str :}  L$ s NEST-DIR FS:JOIN-PATH NEST-DIR-U ! ;

: SRC+ ( str -- ) {: s:str :}
   s STR:DATA NEST-SRC NEST-SRC-U @ + s STR:LEN BYTE-COPY  s STR:LEN NEST-SRC-U +! ;

\ A line that requires U's source of that name by its absolute path.
: REQUIRE+ ( str -- ) s" require " SRC+  NEST-PATH$ SRC+  s\" \n" SRC+ ;

\ Writes the text to U's source of that name and starts the next text.
: NEST-WRITE ( str -- ) NEST-PATH$ NEST-SRC NEST-SRC-U @ >str FS:WRITE-ALL  0 NEST-SRC-U ! ;

\ x.f: FILE-OBJECTS-NESTED:K, whose value is the text, then a require of y.f, then a second package.
: WRITE-X ( str -- ) {: k:str :}
   s" package FILE-OBJECTS-NESTED public " SRC+  k SRC+  s\"  constant K ;package\n" SRC+
   s" y.f" REQUIRE+
   s\" package FILE-OBJECTS-NESTED-X public : X ( -- ) ; ;package\n" SRC+
   s" x.f" NEST-WRITE ;

: WRITE-NESTED ( -- )
   L$ s" nested" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-NESTED-Y public : Y ( -- ) ; ;package\n" SRC+  s" y.f" NEST-WRITE
   s" 1" WRITE-X
   s" x.f" REQUIRE+  s\" : MAIN ( -- ) FILE-OBJECTS-NESTED:K . ;\n" SRC+  s" r.f" NEST-WRITE
   s" x.f" REQUIRE+  s\" : MAIN ( -- ) ;\n" SRC+  s" m.f" NEST-WRITE ;

\ tools/hb-build.f's build of a NEST-DIR source to L's program of that name, in a fresh hb with the out root
\ given, an image that keeps hb's REPL when the flag is true: the boundary under test is the object another
\ build wrote. Answers its exit code.
: OUT-RC ( CMD:command str str str bool -- CMD:command n )
   {: src:str prog:str out:str repl:bool :}
   CMD:RESET
   \ CMD:ENV+ copies the root before NEST-PATH$ and IN$ reuse the buffers it may lie in.
   s" HABU_OUT" out CMD:ENV+
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   repl if s" --repl" CMD:ARG+ then
   src NEST-PATH$ CMD:ARG+
   s" -o" CMD:ARG+  L$ prog IN$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ OUT-RC's build with L's directory as its out root.
: NEST-RC ( CMD:command str str -- CMD:command n ) L$ false OUT-RC ;

\ NEST-RC's build, true when it exits 0.
: NEST-BUILD ( CMD:command str str -- CMD:command bool )
   NEST-RC {: rc:n :}
   rc 0<> if rc SHOW then
   s" the build exits 0" LABEL  rc 0 T=
   rc 0 = ;

\ L's program of that name, run in its own process: the boundary under test is the written file.
\ The label holds when its stdout is the wanted text.
: NEST-RUN ( CMD:command str str str -- CMD:command )
   {: prog:str want:str label:str :}
   CMD:RESET
   L$ prog IN$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ want STR:=  rc 0 =  and 0= if rc SHOW then
   label LABEL  CMD:OUT$ want T$= ;

\ r.f, m.f after x.f's K changes, which rewrites x.f's object and leaves r.f's, then r.f again: U3's
\ program prints the new K, since r.f's last part lists K, whose time x.f's compile in U2 changed.
: NEST-CASE ( CMD:command -- CMD:command )
   WRITE-NESTED
   s" U" WHICH!  s" r.f" s" prog-n" NEST-BUILD 0= if exit then
   s" prog-n" s\" 1\n" s" the program prints K" NEST-RUN
   s" 2" WRITE-X
   s" U2" WHICH!  s" m.f" s" prog-m" NEST-BUILD 0= if exit then
   s" U3" WHICH!  s" r.f" s" prog-n" NEST-BUILD 0= if exit then
   s" prog-n" s\" 2\n" s" the program prints K" NEST-RUN ;

\ The moved sequence's a.f and b.f: one defines FILE-OBJECTS-MOVED-W:W, answering the text, and
\ the other FILE-OBJECTS-MOVED-V:V; W's is b.f when the flag is true, else a.f.
: WRITE-MOVED-W ( str bool -- ) {: w:str moved:bool :}
   s" package FILE-OBJECTS-MOVED-W public : W ( -- n ) " SRC+  w SRC+  s\"  ; ;package\n" SRC+
   moved if s" b.f" else s" a.f" then NEST-WRITE
   s\" package FILE-OBJECTS-MOVED-V public : V ( -- n ) 0 ; ;package\n" SRC+
   moved if s" a.f" else s" b.f" then NEST-WRITE ;

\ four.f: requests of a.f, b.f, then A to D, each part but the last cut by a clean request, as
\ mid-four.f; six parts, only B's, +3, calls W. main.f's MAIN prints A to D.
: WRITE-MOVED ( -- )
   L$ s" moved" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-MOVED-E1 public : E1 ( -- ) ; ;package\n" SRC+  s" e1.f" NEST-WRITE
   s\" package FILE-OBJECTS-MOVED-E2 public : E2 ( -- ) ; ;package\n" SRC+  s" e2.f" NEST-WRITE
   s\" package FILE-OBJECTS-MOVED-E3 public : E3 ( -- ) ; ;package\n" SRC+  s" e3.f" NEST-WRITE
   s" 1" false WRITE-MOVED-W
   s" a.f" REQUIRE+  s" b.f" REQUIRE+
   s\" package FILE-OBJECTS-MOVED-FOUR public : A ( -- n ) 10 ; ;package\n" SRC+  s" e1.f" REQUIRE+
   s\" package FILE-OBJECTS-MOVED-FOUR public : B ( -- n ) FILE-OBJECTS-MOVED-W:W ; ;package\n" SRC+
   s" e2.f" REQUIRE+
   s\" package FILE-OBJECTS-MOVED-FOUR public : C ( -- n ) 30 ; ;package\n" SRC+  s" e3.f" REQUIRE+
   s\" package FILE-OBJECTS-MOVED-FOUR public : D ( -- n ) 40 ; ;package\n" SRC+  s" four.f" NEST-WRITE
   s" four.f" REQUIRE+
   s\" : FO-MOVED-MAIN ( -- ) FILE-OBJECTS-MOVED-FOUR:A . FILE-OBJECTS-MOVED-FOUR:B .\n" SRC+
   s\"    FILE-OBJECTS-MOVED-FOUR:C . FILE-OBJECTS-MOVED-FOUR:D . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a part calling a word that moves between the files its file requires: after W moves from
\ a.f to b.f, SEQ2 compiles four.f's part that calls W and links its last, and the program prints
\ four.f's numbers with b.f's W.
: MOVED-COLD ( -- )
   s" MV" WHICH!  MOVED-CALL KEEP  MOVED-LAST KEEP  s" moved" AT-SEQ  s" 2" true WRITE-MOVED-W ;

: MOVED-WARM ( -- )
   s" MV2" WHICH!
   s" the build compiles four.f's part that calls W" MOVED-CALL COMPILED
   s" the build links four.f's last part" MOVED-LAST LINKED ;

\ The copy sequence's l.f, whose copy word W answers the text.
: WRITE-COPY-W ( str -- ) {: w:str :}
   s" package FILE-OBJECTS-COPY public : W ( -- n ) " SRC+  w SRC+  s\"  ; ;package\n" SRC+
   s" l.f" NEST-WRITE ;

\ x.f's X mentions W, so X's steps hold W's; main.f's MAIN prints X.
: WRITE-COPY ( -- )
   L$ s" copy" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s" 3 5 +" WRITE-COPY-W
   s" l.f" REQUIRE+
   s\" package FILE-OBJECTS-COPY-X public : X ( -- n ) FILE-OBJECTS-COPY:W 1+ ; ;package\n" SRC+
   s" x.f" NEST-WRITE
   s" x.f" REQUIRE+  s\" : FO-COPY-MAIN ( -- ) FILE-OBJECTS-COPY-X:X . ;\n" SRC+  s" main.f" NEST-WRITE ;


\ The address sequence's p.f, whose data is the text's cells.
: WRITE-ADDR-P ( str -- ) {: v:str :}
   s" package FILE-OBJECTS-ADDR-P public " SRC+  v SRC+  s\"  ;package\n" SRC+
   s" p.f" NEST-WRITE ;

\ main.f requires p.f, then a.f, whose copy word N@ reads its variable N, then b.f's B, which
\ mentions N@; MAIN stores 7 in N and prints B.
: WRITE-ADDR ( -- )
   L$ s" addr" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s" variable P" WRITE-ADDR-P
   s\" package FILE-OBJECTS-ADDR public variable N : N@ ( -- n ) N @ ; ;package\n" SRC+
   s" a.f" NEST-WRITE
   s" a.f" REQUIRE+
   s\" package FILE-OBJECTS-ADDR-B public : B ( -- n ) FILE-OBJECTS-ADDR:N@ ; ;package\n" SRC+
   s" b.f" NEST-WRITE
   s" p.f" REQUIRE+  s" a.f" REQUIRE+  s" b.f" REQUIRE+
   s\" : FO-ADDR-MAIN ( -- ) 7 FILE-OBJECTS-ADDR:N ! FILE-OBJECTS-ADDR-B:B . ;\n" SRC+
   s" main.f" NEST-WRITE ;


\ The call sequence's p.f: K, marked `keep-call` so it stays a call, after L when the flag is
\ true, which moves K.
: WRITE-CALL-P ( bool -- ) {: moved:bool :}
   s" package FILE-OBJECTS-CALL-P public " SRC+
   moved if s" : L ( n -- n ) dup 0= if 1+ then ; " SRC+ then
   s\" : K ( n -- n ) dup 0< if negate then ; keep-call ;package\n" SRC+
   s" p.f" NEST-WRITE ;

\ main.f requires p.f, then a.f, whose copy word C calls p.f's K, then b.f's B, which mentions C;
\ MAIN prints B of -3.
: WRITE-CALL ( -- )
   L$ s" call" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   false WRITE-CALL-P
   s" p.f" REQUIRE+
   s\" package FILE-OBJECTS-CALL public : C ( n -- n ) FILE-OBJECTS-CALL-P:K 1+ ; ;package\n" SRC+
   s" a.f" NEST-WRITE
   s" a.f" REQUIRE+
   s\" package FILE-OBJECTS-CALL-B public : B ( n -- n ) FILE-OBJECTS-CALL:C 2 * ; ;package\n" SRC+
   s" b.f" NEST-WRITE
   s" p.f" REQUIRE+  s" a.f" REQUIRE+  s" b.f" REQUIRE+
   s\" : FO-CALL-MAIN ( -- ) -3 FILE-OBJECTS-CALL-B:B . ;\n" SRC+
   s" main.f" NEST-WRITE ;


\ prog-n's inode and change time, seconds and nanoseconds.
: PROG-N-STAMP ( -- n n n )
   L$ s" prog-n" IN$ FS:PATH-IDENTITY nip
   L$ s" prog-n" IN$ FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   cs cns ;

: STAMP= ( n n n n n n -- bool ) {: i1:n s1:n n1:n i2:n s2:n n2:n :}
   i1 i2 = s1 s2 = and n1 n2 = and ;

\ Guards the install of an unchanged program: U4, with nothing changed since U3, leaves prog-n as it
\ was; U5, after x.f's K changes, replaces it with a team-signed one.
: KEPT-CASE ( CMD:command -- CMD:command )
   L$ s" prog-n" IN$ FS:FILE? 0= if exit then
   PROG-N-STAMP {: ino:n cs:n cns:n :}
   s" U4" WHICH!  s" r.f" s" prog-n" NEST-BUILD 0= if exit then
   s" the build leaves the program's inode and change time" LABEL
   ino cs cns PROG-N-STAMP STAMP= TTRUE
   s" the program's signature is valid" LABEL  L$ s" prog-n" IN$ CODESIGN:VERIFY-RC 0 T=
   s" 3" WRITE-X
   s" U5" WHICH!  s" r.f" s" prog-n" NEST-BUILD 0= if exit then
   s" the build replaces the program" LABEL  ino cs cns PROG-N-STAMP STAMP= TFALSE
   s" the program is signed for the team" LABEL
   L$ s" prog-n" IN$ CODESIGN:TEAM-SIGNED? TTRUE
   s" prog-n" s\" 3\n" s" the program prints K" NEST-RUN ;

\ The same-name sequence's g.f: DEF makes a word of the name it reads, or reads it and makes nothing;
\ FLAG is true when DEF makes one.
: WRITE-G ( bool -- ) {: make:bool :}
   s" package FILE-OBJECTS-SAME-G public : DEF ( -- ) " SRC+
   make if s" create 0 , " else s" parse-name drop " then SRC+
   s" ; " SRC+  make if s" true" else s" false" then SRC+
   s\"  constant FLAG ;package\n" SRC+  s" g.f" NEST-WRITE ;

\ f.f's second part makes private Y and X when g.f's DEF makes them and a private definer MK when g.f's
\ FLAG is true; its third part has two Y, X and MK, whose X answer 10 and 20 and MK add 0 and 100.
: WRITE-SAME ( -- )
   L$ s" same-name" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   true WRITE-G
   s\" : SAME-H1 ( -- n ) 1 ;\n" SRC+  s" h1.f" NEST-WRITE
   s\" : SAME-H2 ( -- n ) 2 ;\n" SRC+  s" h2.f" NEST-WRITE
   s\" : SAME-H3 ( -- n ) 3 ;\n" SRC+  s" h3.f" NEST-WRITE
   s" g.f" REQUIRE+
   s\" package FILE-OBJECTS-SAME FILE-OBJECTS-SAME-G:DEF Y FILE-OBJECTS-SAME-G:DEF X\n" SRC+
   s\" FILE-OBJECTS-SAME-G:FLAG [if]\n" SRC+
   s\" : MK ( n -- ) create , does> ( -- n ) @ 1000 + ;\n" SRC+
   s\" [then]\n;package\n" SRC+
   s" h1.f" REQUIRE+
   s\" : Y ( -- n ) 1 ; : X ( -- n ) Y 10 * ; : W1 ( -- n ) X ; undefine X undefine Y\n" SRC+
   s\" : Y ( -- n ) 2 ; : X ( -- n ) Y 10 * ; : W ( -- n ) X ;\n" SRC+
   s\" : MK ( n -- ) create , does> ( -- n ) @ ;\n: MK1 ( n -- ) MK ;\nundefine MK\n" SRC+
   s\" : MK ( n -- ) create , does> ( -- n ) @ 100 + ;\n: MK2 ( n -- ) MK ;\n" SRC+
   s" h2.f" REQUIRE+  s\" : SHOW3 ( -- ) X . Y . ;\n" SRC+
   s" h3.f" REQUIRE+  s\" : SHOW4 ( -- ) W . W1 . ;\n" SRC+  s" f.f" NEST-WRITE
   s" f.f" REQUIRE+  s\" : SHOW ( -- ) X . Y . ;\n" SRC+  s" u.f" NEST-WRITE
   s" f.f" REQUIRE+  s\" W constant SAME-K 5 MK2 FIVE : SHOWV ( -- ) W1 . SAME-K . FIVE . ;\n" SRC+
   s" v.f" NEST-WRITE
   s" f.f" REQUIRE+  s" u.f" REQUIRE+  s" v.f" REQUIRE+
   s\" : FO-SAME-MAIN ( -- ) SHOW SHOWV SHOW3 SHOW4 cr ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a user's binding when f.f's second part gains or drops same-name records: u.f spells X and Y,
\ v.f and f.f's last part reach them only by W1 and W, and v.f's FIVE the second MK only by MK2. SEQ2's
\ g.f's DEF makes nothing and SEQ3's makes the words again; each program prints each X and Y it reached,
\ what a cold build prints under either g.f.
: SAME-COLD ( -- ) s" same-name" AT-SEQ  false WRITE-G ;

: SAME-WARM ( -- ) s" same-name" AT-SEQ  true WRITE-G ;

\ The retire sequence's s.f: a package with no store, and an undefine of h.f's W when the flag is true.
: WRITE-RETIRE-S ( bool -- ) {: retire:bool :}
   s\" package FILE-OBJECTS-RETIRE-S public variable Z ;package\n" SRC+
   retire if s\" undefine FILE-OBJECTS-RETIRE-W\n" SRC+ then
   s" s.f" NEST-WRITE ;

\ r.f's K is 1 when h.f's W is in the current wordlist as r.f loads, else 0; r.f names neither W nor s.f.
: WRITE-RETIRE ( -- )
   L$ s" retire" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" : FILE-OBJECTS-RETIRE-W ( -- n ) 1 ;\npackage FILE-OBJECTS-RETIRE public\n" SRC+
   s\" : FOUND ( -- n ) s\" FILE-OBJECTS-RETIRE-W\" get-current search-wl 0= if 0 else 1 then ;\n" SRC+
   s\" ;package\n" SRC+  s" h.f" NEST-WRITE
   true WRITE-RETIRE-S
   s" h.f" REQUIRE+
   s\" FILE-OBJECTS-RETIRE:FOUND constant FILE-OBJECTS-RETIRE-K\n" SRC+  s" r.f" NEST-WRITE
   s" h.f" REQUIRE+  s" s.f" REQUIRE+  s" r.f" REQUIRE+
   s\" : FO-RETIRE-MAIN ( -- ) FILE-OBJECTS-RETIRE-K . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a piece that stops changing an earlier record and has no stores: SEQ prints K 0, and SEQ2 must compile
\ r.f, whose K read W's record while s.f retired it, and print a cold build's 1; SEQ3, with nothing of retire/
\ changed, links each of its files.
: RETIRE-COLD ( -- ) s" retire" AT-SEQ  false WRITE-RETIRE-S ;

: RETIRE-AGAIN ( -- )
   s" Z3" WHICH!  F$ s" /retire/" REWRITTEN-IN {: n:n :}
   s" the build rewrites no object of retire/'s" LABEL  n 0 T= ;

\ A line that loads U's source of that name again by its absolute path.
: INCLUDE+ ( str -- ) s" include " SRC+  NEST-PATH$ SRC+  s\" \n" SRC+ ;

\ The clash sequence: main.f loads a.f twice, each load adding 1 to r.f's N in a.f's part after its require of r.f,
\ then sources a.f.2 and a.f+1, whose names spell a.f's second load and a.f's second part.
: WRITE-CLASH ( -- )
   L$ s" clash" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" variable FILE-OBJECTS-CLASH-N\n" SRC+  s" r.f" NEST-WRITE
   s" r.f" REQUIRE+  s\" 1 FILE-OBJECTS-CLASH-N +!\n" SRC+  s" a.f" NEST-WRITE
   s\" : FILE-OBJECTS-CLASH-TWO ( -- n ) 2 ;\n" SRC+  s" a.f.2" NEST-WRITE
   s\" : FILE-OBJECTS-CLASH-ONE ( -- n ) 1 ;\n" SRC+  s" a.f+1" NEST-WRITE
   s" a.f" INCLUDE+  s" a.f" INCLUDE+  s" a.f.2" REQUIRE+  s" a.f+1" REQUIRE+
   s\" : FO-CLASH-MAIN ( -- ) FILE-OBJECTS-CLASH-N @ . FILE-OBJECTS-CLASH-TWO . FILE-OBJECTS-CLASH-ONE . ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ Guards an object per source, load and part: SEQ2, with nothing of clash/ changed, links each of its files, where
\ a.f's second load and a.f.2, or a.f's second part and a.f+1, sharing an object would compile both; the program
\ prints N and each source's word.
: CLASH-WARM ( -- )
   s" NC2" WHICH!  F$ s" /clash/" REWRITTEN-IN {: n:n :}
   s" the build rewrites no object of clash/'s" LABEL  n 0 T= ;

\ The primitive sequence's main.f, which spells u.f's dup; the flag adds a comment line.
: WRITE-PRIMITIVE-MAIN ( bool -- ) {: edited:bool :}
   s" u.f" REQUIRE+
   edited if s\" \\ edited\n" SRC+ then
   s\" : FO-PRIMITIVE-MAIN ( -- ) 5 dup . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ u.f retires hb's dup and defines its own, which main.f calls.
: WRITE-PRIMITIVE ( -- )
   L$ s" primitive" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" undefine dup\n: dup ( n -- n ) 100 + ;\n" SRC+  s" u.f" NEST-WRITE
   false WRITE-PRIMITIVE-MAIN ;

\ Guards a retirement of hb's own record: SEQ compiles u.f, whose object names hb's dup; SEQ2, after main.f's
\ edit, links u.f's object, retiring hb's dup again, and compiles main.f's two parts alone of primitive/'s files,
\ and the program's end file; each program prints u.f's dup of 5.
: PRIMITIVE-COLD ( -- ) s" primitive" AT-SEQ  true WRITE-PRIMITIVE-MAIN ;

: PRIMITIVE-WARM ( -- )
   s" P2" WHICH!  F$ s" /primitive/" REWRITTEN-IN {: n:n :}
   s" the build rewrites main.f's two objects alone of primitive/'s" LABEL  n 2 T=
   s" and writes a new end file's object" LABEL  END-N @ 1 T= ;

\ The hb-retire sequence's s.f: empty, or an undefine of hb's own dup when the flag is true.
: WRITE-HB-S ( bool -- ) {: retire:bool :}
   retire if s\" undefine dup\n" SRC+ then
   s" s.f" NEST-WRITE ;

\ main.f: a require of s.f, then the text.
: WRITE-HB-MAIN ( str -- ) {: m:str :}
   s" s.f" REQUIRE+  m SRC+  s" main.f" NEST-WRITE ;

: WRITE-HB-RETIRE ( -- )
   L$ s" hb-retire" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   false WRITE-HB-S
   s\" : MAIN ( -- ) 1 dup + . cr ;\n" WRITE-HB-MAIN ;

\ main.f's build with the out root given, rejected at its dup, which s.f retired. Answers its exit code.
: HB-UNDEFINED ( CMD:command str -- CMD:command n )
   {: out:str :}
   s" main.f" s" prog-h" out false OUT-RC {: rc:n :}
   CMD:ERR$ s" error[E-UNDEFINED]: cannot find word `dup`" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ s\" /main.f:2:17\n" STR:CONTAINS? coded and {: named:bool :}
   named  rc 0<>  and 0= if rc SHOW then
   s" the build rejects main.f's dup" LABEL  named TTRUE
   rc ;

\ Guards a file's retirement of one of hb's own words: H2 and H3, warm and cold, reject main.f's dup;
\ H4 links s.f and prints 1; H5, with nothing changed, links every file; H6 links s.f's retirement and rejects dup.
: HB-RETIRE-CASE ( CMD:command -- CMD:command )
   WRITE-HB-RETIRE
   s" H" WHICH!  s" main.f" s" prog-h" NEST-BUILD 0= if exit then
   s" prog-h" s\" 2\n\n" s" the program prints 2" NEST-RUN
   true WRITE-HB-S
   s" H2" WHICH!  L$ HB-UNDEFINED {: warm:n :}
   s" H3" WHICH!  R$ HB-UNDEFINED {: cold:n :}
   s" the build exits as H2 does" LABEL  cold warm T=
   s\" : MAIN ( -- ) 1 . cr ;\n" WRITE-HB-MAIN
   s" H4" WHICH!  s" main.f" s" prog-h" NEST-BUILD 0= if exit then
   s" prog-h" s\" 1\n\n" s" the program prints 1" NEST-RUN  L$ MARK
   s" H5" WHICH!  s" main.f" s" prog-h" NEST-BUILD 0= if exit then
   L$ REWRITTEN {: n:n :}
   s" build five rewrites no object" LABEL  n 0 T=
   s" prog-h" s\" 1\n\n" s" the program prints 1" NEST-RUN  L$ MARK
   s\" : MAIN ( -- ) 1 dup + . cr ;\n" WRITE-HB-MAIN
   s" H6" WHICH!  L$ HB-UNDEFINED drop
   L$ REWRITTEN {: n6:n :}
   s" build six rewrites only main.f's first object" LABEL  n6 1 T=
   s" the object it rewrites is main.f's" LABEL  FOUND$ s" /main..f.hfo" STR:ENDS-WITH? TTRUE ;

\ The probe sequence of directory d's s.f: package FO-<d>-S with no store, then the text.
: WRITE-PROBE-S ( str str -- ) {: d:str t:str :}
   d AT-SEQ
   s" package FO-" SRC+  d SRC+  s\" -S public variable Z ;package\n" SRC+  t SRC+
   s" s.f" NEST-WRITE ;

\ The probe sequence in directory d, whose names start FO-<d>: r.f's K is 1 when h.f's lookup q, the code
\ after the name w's string, finds w as r.f loads, else 0; no source spells w but s.f's text t.
: WRITE-PROBE ( str str str str -- ) {: d:str w:str q:str t:str :}
   L$ d NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s" package FO-" SRC+  d SRC+  s\"  public\n: FOUND ( -- n ) s\" " SRC+  w SRC+  s\" \" " SRC+
   q SRC+  s\"  ;\n;package\n" SRC+
   s" h.f" NEST-WRITE
   d t WRITE-PROBE-S
   s" h.f" REQUIRE+
   s" FO-" SRC+  d SRC+  s" :FOUND constant FO-" SRC+  d SRC+  s\" -K\n" SRC+  s" r.f" NEST-WRITE
   s" h.f" REQUIRE+  s" s.f" REQUIRE+  s" r.f" REQUIRE+
   s" : FO-" SRC+  d SRC+  s" -MAIN ( -- ) FO-" SRC+  d SRC+  s\" -K . cr ;\n" SRC+  s" main.f" NEST-WRITE ;

: WL-PROBE$ ( -- str ) s" get-current CHECKER-RESOLVE:WL-PROBE MATCH nullable none OF 0 ENDOF some OF drop 1 ENDOF ;MATCH" ;

\ The four probe sequences, each through its own lookup: probe/ through WL-PROBE, probe-swl/ through
\ search-wl and probe-find/ through scope-find, each of an engine word its s.f retires (>U8, >U16 and >U32),
\ and probe-zz/ through WL-PROBE of the word its s.f defines.
: WRITE-PROBES ( -- )
   s" probe" s" >U8" WL-PROBE$ s\" undefine >U8\n" WRITE-PROBE
   s" probe-zz" s" FILE-OBJECTS-PROBE-ZZ" WL-PROBE$ s\" : FILE-OBJECTS-PROBE-ZZ ( -- ) ;\n" WRITE-PROBE
   s" probe-swl" s" >U16" s" get-current search-wl 0= if 0 else 1 then" s\" undefine >U16\n" WRITE-PROBE
   s" probe-find" s" >U32" s" scope-find drop drop drop MATCH nullable none OF 0 ENDOF some OF drop 1 ENDOF ;MATCH"
   s\" undefine >U32\n" WRITE-PROBE ;

\ Guards a lookup of a name no source spells: SEQ2, after each s.f stops retiring its engine word or drops
\ the word h.f probes, must compile r.f again and print what a cold build prints.
: PROBE-COLD ( -- )
   s" probe" s" " WRITE-PROBE-S  s" probe-zz" s" " WRITE-PROBE-S
   s" probe-swl" s" " WRITE-PROBE-S  s" probe-find" s" " WRITE-PROBE-S ;

\ The public-lookup sequence's s.f: package FILE-OBJECTS-QS with a private HELPER of value n.
: WRITE-PUBLIC-S ( str -- ) {: n:str :}
   s" package FILE-OBJECTS-QS : HELPER ( -- n ) " SRC+  n SRC+
   s\"  ; public : PUB ( -- n ) 3 ; ;package\n" SRC+  s" s.f" NEST-WRITE ;

\ r.f has a private HELPER of its own and calls only FILE-OBJECTS-QS:PUB.
: WRITE-PUBLIC ( -- )
   L$ s" public" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s" 1" WRITE-PUBLIC-S
   s" s.f" REQUIRE+  s\" package FILE-OBJECTS-QR : HELPER ( -- n ) 5 ;\n" SRC+
   s\" public : K ( -- n ) HELPER FILE-OBJECTS-QS:PUB + ; ;package\n" SRC+  s" r.f" NEST-WRITE
   s" r.f" REQUIRE+  s\" : FO-PUBLIC-MAIN ( -- ) FILE-OBJECTS-QR:K . cr ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a lookup in a package's public wordlist, which reaches none of its private names: after QS's
\ private HELPER changes, SEQ2 compiles only s.f of public/'s files, and the program's end file, and r.f,
\ which spells a HELPER of its own, links; each program prints K's 8.
: PUBLIC-COLD ( -- ) s" public" AT-SEQ  s" 2" WRITE-PUBLIC-S ;

: PUBLIC-WARM ( -- )
   s" PL2" WHICH!  F$ s" /public/" REWRITTEN-IN {: n:n :}
   s" the build rewrites only s.f's object of public/'s" LABEL  n 1 T=
   s" and writes a new end file's object" LABEL  END-N @ 1 T=
   s" the object it rewrites is s.f's" LABEL  FOUND$ s" /s..f.hfo" STR:ENDS-WITH? TTRUE ;

\ The clause sequence: h.f's definer FILE-OBJECTS-CL has a does> clause, w.f defines a word of the
\ clause's name, one.f requires h.f, and two.f w.f then h.f.
: WRITE-CLAUSE ( -- )
   L$ s" clause" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" : FILE-OBJECTS-CL ( -- ) create does> ( -- ) drop ;\n" SRC+  s" h.f" NEST-WRITE
   s\" : FILE-OBJECTS-CL;does ( -- ) ;\n" SRC+  s" w.f" NEST-WRITE
   s" h.f" REQUIRE+  s\" : MAIN ( -- ) ;\n" SRC+  s" one.f" NEST-WRITE
   s" w.f" REQUIRE+  s" h.f" REQUIRE+  s\" : MAIN ( -- ) ;\n" SRC+  s" two.f" NEST-WRITE ;

\ two.f's build, rejected at h.f's FILE-OBJECTS-CL since w.f's word holds the name of its
\ clause. Answers its exit code.
: CLAUSE-REJECTED ( CMD:command -- CMD:command n )
   s" two.f" s" prog-c" NEST-RC {: rc:n :}
   CMD:ERR$ s" error[E-DUPLICATE-DEFINITION]: `FILE-OBJECTS-CL;does`" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ S\" /h.f:1:3\n" STR:CONTAINS? coded and {: named:bool :}
   named  rc 0<>  and 0= if rc SHOW then
   s" the build rejects the clause's name" LABEL  named TTRUE
   rc ;

\ Guards a does> clause a link places: CL2 compiles h.f with no word of its clause's name live. h.f's
\ object records that name, so in CL3 w.f's word makes it not hold: h.f compiles and is rejected as in CL.
: CLAUSE-CASE ( CMD:command -- CMD:command )
   WRITE-CLAUSE
   s" CL" WHICH!  CLAUSE-REJECTED {: cold:n :}
   s" CL2" WHICH!  s" one.f" s" prog-c" NEST-BUILD 0= if exit then
   s" CL3" WHICH!  CLAUSE-REJECTED {: warm:n :}
   s" the build exits as CL does" LABEL  warm cold T= ;

\ The derived sequence: h.f's definer FILE-OBJECTS-DV defines its argument's name plus "-W", spelled
\ nowhere, w.f defines a word of that name, one.f requires h.f, and two.f w.f then h.f.
: WRITE-DERIVED ( -- )
   L$ s" derived" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" : FILE-OBJECTS-DV ( str -- )\n   SB-RESET SB-APPEND s\" -W\" SB-APPEND\n" SRC+
   s\"    SB$ EFFECT:EMPTY define-word  postpone ; ;\ns\" FILE-OBJECTS-DX\" FILE-OBJECTS-DV\n" SRC+
   s" h.f" NEST-WRITE
   s\" : FILE-OBJECTS-DX-W ( -- ) ;\n" SRC+  s" w.f" NEST-WRITE
   s" h.f" REQUIRE+  s\" : MAIN ( -- ) ;\n" SRC+  s" one.f" NEST-WRITE
   s" w.f" REQUIRE+  s" h.f" REQUIRE+  s\" : MAIN ( -- ) ;\n" SRC+  s" two.f" NEST-WRITE ;

\ two.f's build, rejected at h.f's use of FILE-OBJECTS-DV since w.f's word holds the name it
\ derives. Answers its exit code.
: DERIVED-REJECTED ( CMD:command -- CMD:command n )
   s" two.f" s" prog-dr" NEST-RC {: rc:n :}
   CMD:ERR$ s" error[E-DUPLICATE-DEFINITION]: `FILE-OBJECTS-DX-W`" STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ S\" /h.f:4:21\n" STR:CONTAINS? coded and {: named:bool :}
   named  rc 0<>  and 0= if rc SHOW then
   s" the build rejects the derived name" LABEL  named TTRUE
   rc ;

\ Guards a record a definer names by deriving: DR2 compiles h.f with no word of that name live.
\ h.f's object records the name, so in DR3 w.f's word makes it not hold: h.f is rejected as in DR.
: DERIVED-CASE ( CMD:command -- CMD:command )
   WRITE-DERIVED
   s" DR" WHICH!  DERIVED-REJECTED {: cold:n :}
   s" DR2" WHICH!  s" one.f" s" prog-dr" NEST-BUILD 0= if exit then
   s" DR3" WHICH!  DERIVED-REJECTED {: warm:n :}
   s" the build exits as DR does" LABEL  warm cold T= ;

\ A sequence's d.txt.
: WRITE-DATA ( str -- ) SRC+  s" d.txt" NEST-WRITE ;

\ read.f: K-READ is read.txt's first byte, which it reads through FS:READ-ALL.
: WRITE-READ ( -- )
   s" 1" SRC+  s" read.txt" NEST-WRITE
   s\" require src/lib/fs.f\npackage FILE-OBJECTS-READ\n1 BUFFER: B\ns\" " SRC+
   s" read.txt" NEST-PATH$ SRC+
   s\" \" B 1 FS:READ-ALL drop\npublic B c@ constant K-READ ;package\n" SRC+  s" read.f" NEST-WRITE ;

\ list.f: K-LIST counts list/'s entries, which it lists through FS-LIST:EACH.
: WRITE-LIST ( -- )
   s" list" NEST-PATH$ FS:MAKE-DIR
   s" 1" SRC+  s" list/a.txt" NEST-WRITE
   s\" require src/lib/fs-list.f\npackage FILE-OBJECTS-LIST\nvariable N\n: COUNTED ( -- ) s\" " SRC+
   s" list" NEST-PATH$ SRC+
   s\" \" [: str> 2drop 1 N +! ;] FS-LIST:EACH ;\nCOUNTED public N @ constant K-LIST ;package\n" SRC+
   s" list.f" NEST-WRITE ;

\ The file: K-<name>, in package FILE-OBJECTS-<name>, is the ask's answer for the path, FS:SYMLINK?'s or FS:DIR?'s.
: WRITE-ASK ( str str str str -- ) {: path:str name:str ask:str file:str :}
   s\" require src/lib/fs.f\npackage FILE-OBJECTS-" SRC+  name SRC+  s\" \npublic s\" " SRC+
   path NEST-PATH$ SRC+  s\" \" " SRC+  ask SRC+  s\"  bool>n constant K-" SRC+  name SRC+
   s\"  ;package\n" SRC+  file NEST-WRITE ;

\ same.f: K-SAME is whether same-a.txt and s, a symlink to it, name one file, which it asks through FS:SAMEFILE.
: WRITE-SAMEFILE ( -- )
   s" 1" SRC+  s" same-a.txt" NEST-WRITE
   s" 22" SRC+  s" same-b.txt" NEST-WRITE
   s" same-a.txt" s" s" NEST-PATH$ FS:MAKE-SYMLINK
   s\" require src/lib/fs-identity.f\npackage FILE-OBJECTS-SAMEFILE\npublic s\" " SRC+
   s" same-a.txt" NEST-PATH$ SRC+  s\" \" s\" " SRC+  s" s" NEST-PATH$ SRC+
   s\" \" FS:SAMEFILE bool>n constant K-SAME ;package\n" SRC+  s" same.f" NEST-WRITE ;

\ zip.f: K-ZIP is the entry count of z.zip, an empty archive, which it opens through ZIP:OPEN and closes.
: WRITE-ZIP ( -- )
   s\" PK\x05\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" SRC+
   s" z.zip" NEST-WRITE
   s\" require src/lib/zip.f\nrequire src/lib/zip-types.f\n" SRC+
   s\" package FILE-OBJECTS-ZIP\n: COUNTED ( -- n ) s\" " SRC+
   s" z.zip" NEST-PATH$ SRC+
   s\" \" ZIP:OPEN {: z:ZIP:archive :} z ZIP:COUNT z ZIP:CLOSE ;\n" SRC+
   s\" public COUNTED constant K-ZIP ;package\n" SRC+  s" zip.f" NEST-WRITE ;

\ temp.f: K-TEMP is the byte count it reads back from a file FS:TEMP-FILE makes as it loads.
: WRITE-TEMP ( -- )
   s\" require src/lib/fs-anchored.f\nrequire src/lib/os-file.f\n" SRC+
   s\" package FILE-OBJECTS-TEMP\n4 BUFFER: B\n" SRC+
   s\" : MADE ( -- n ) s\" habu-file-objects\" FS:TEMP-FILE FD>N {: t:n :}\n" SRC+
   s\"    t s\" temp\" OS-FILE:WRITE drop  t B 4 0 OS-FILE:PREAD  t OS-FILE:CLOSE ;\n" SRC+
   s\" public MADE constant K-TEMP ;package\n" SRC+  s" temp.f" NEST-WRITE ;

\ spawn.f: K-SPAWN is spawn.txt's first byte, which /bin/cat, run as spawn.f loads, reads and prints.
: WRITE-SPAWN ( -- )
   s" 1" SRC+  s" spawn.txt" NEST-WRITE
   s\" require src/lib/process-command.f\nrequire src/lib/process.f\nrequire src/lib/time.f\npackage FILE-OBJECTS-SPAWN\nvariable N\n" SRC+
   s\" : CAT ( CMD:command -- CMD:command ) s\" " SRC+  s" spawn.txt" NEST-PATH$ SRC+
   s\" \" CMD:ARG+ s\" /bin/cat\" TIME:FOREVER 1 CMD:RUN CMD:OUT$ str> drop c@ N ! ;\n" SRC+
   s\" : RUN-CAT ( -- ) [: CAT ;] CMD:WITH-COMMAND ;\nRUN-CAT public N @ constant K-SPAWN ;package\n" SRC+
   s" spawn.f" NEST-WRITE ;

\ task.f: K-TASK is task.txt's first byte, which a task task.f runs and joins as it loads reads through FS:READ-ALL.
: WRITE-TASK ( -- )
   s" 1" SRC+  s" task.txt" NEST-WRITE
   s\" require src/lib/fs.f\nrequire src/lib/task.f\nrequire src/lib/adt/result.f\n" SRC+
   s\" package FILE-OBJECTS-TASK\n1 BUFFER: B\n" SRC+
   s\" TASK:MIN-STACK TASK:TASK READER\n: READ-D ( -- ) s\" " SRC+
   s" task.txt" NEST-PATH$ SRC+
   s\" \" B 1 FS:READ-ALL drop 0 TASK:RETURN ;\n" SRC+
   s\" : RUN-READER ( -- ) ['] READ-D READER TASK:ACTIVATE\n" SRC+
   s\"    READER TASK:JOIN MATCH result ok OF drop ENDOF err OF throw ENDOF ;MATCH ;\n" SRC+
   s\" RUN-READER public B c@ constant K-TASK ;package\n" SRC+  s" task.f" NEST-WRITE ;

\ anchored.f: K-ANCHORED is the byte count of anchored.txt, which it reads through FS:READ-FILE-AT from the
\ directory, opened by its real path (FS:OPEN-DIR follows no symlink) as it loads.
: WRITE-ANCHORED ( -- )
   s" 1" SRC+  s" anchored.txt" NEST-WRITE
   s\" require src/lib/fs-anchored.f\nrequire src/lib/heap.f\nrequire src/lib/vector.f\n" SRC+
   s\" package FILE-OBJECTS-ANCHORED\n" SRC+
   s\" : READ-D ( -- n ) s\" " SRC+
   NEST-DIR NEST-DIR-U @ >str FS:>PATHZ NEST-PATH PATH-CAP SPAN:MAKE realpath {: real:n :}
   NEST-PATH real >str SRC+
   s\" \" FS:OPEN-DIR {: d:fd :} HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}\n" SRC+
   s\"   d s\" anchored.txt\" v FS:READ-FILE-AT d FS:CLOSE-DIR v VEC:COUNT v VEC:DELETE ;\n" SRC+
   s\" public READ-D constant K-ANCHORED ;package\n" SRC+  s" anchored.f" NEST-WRITE ;

\ device.f: K-DEVICE is the byte count a read of /dev/null answers, a file whose change time does not track its bytes.
: WRITE-DEVICE ( -- )
   s\" require src/lib/fs.f\npackage FILE-OBJECTS-DEVICE\n1 BUFFER: B\n" SRC+
   s\" public s\" /dev/null\" B 1 FS:READ-ALL constant K-DEVICE ;package\n" SRC+  s" device.f" NEST-WRITE ;

\ The reads sequence's files, in its directory: each file's K-<name> is what its load learns by an absolute
\ path, and main.f's MAIN prints each in the order it requires them. link.f and held.f ask whether l and h,
\ symlinks to a missing file, are symlinks; kind.f and retyped.f whether k, missing, and j, a directory,
\ are directories. Each answer has a name of its own, since a part depends on the name of each record it
\ makes in any package (docs/architecture.md "Builds"): a shared K would compile every file after one that
\ compiles. The files a build compiles every time come last, after those READS-AGAIN says it links.
: WRITE-READS ( -- )
   L$ s" reads" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   WRITE-READ  WRITE-LIST
   s" missing" s" l" NEST-PATH$ FS:MAKE-SYMLINK
   s" l" s" LINK" s" FS:SYMLINK?" s" link.f" WRITE-ASK
   s" missing" s" h" NEST-PATH$ FS:MAKE-SYMLINK
   s" h" s" HELD" s" FS:SYMLINK?" s" held.f" WRITE-ASK
   WRITE-SAMEFILE  WRITE-ZIP  WRITE-TEMP
   s" k" s" KIND" s" FS:DIR?" s" kind.f" WRITE-ASK
   s" j" NEST-PATH$ FS:MAKE-DIR
   s" j" s" RETYPED" s" FS:DIR?" s" retyped.f" WRITE-ASK
   WRITE-SPAWN  WRITE-TASK  WRITE-ANCHORED  WRITE-DEVICE
   s" read.f" REQUIRE+  s" list.f" REQUIRE+  s" link.f" REQUIRE+  s" held.f" REQUIRE+
   s" same.f" REQUIRE+  s" zip.f" REQUIRE+  s" temp.f" REQUIRE+  s" kind.f" REQUIRE+
   s" retyped.f" REQUIRE+  s" spawn.f" REQUIRE+  s" task.f" REQUIRE+  s" anchored.f" REQUIRE+
   s" device.f" REQUIRE+
   s\" : FO-READS-MAIN ( -- ) FILE-OBJECTS-READ:K-READ . FILE-OBJECTS-LIST:K-LIST . FILE-OBJECTS-LINK:K-LINK .\n" SRC+
   s\"    FILE-OBJECTS-HELD:K-HELD . FILE-OBJECTS-SAMEFILE:K-SAME . FILE-OBJECTS-ZIP:K-ZIP .\n" SRC+
   s\"    FILE-OBJECTS-TEMP:K-TEMP .\n" SRC+
   s\"    FILE-OBJECTS-KIND:K-KIND . FILE-OBJECTS-RETYPED:K-RETYPED . FILE-OBJECTS-SPAWN:K-SPAWN .\n" SRC+
   s\"    FILE-OBJECTS-TASK:K-TASK . FILE-OBJECTS-ANCHORED:K-ANCHORED . FILE-OBJECTS-DEVICE:K-DEVICE . ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ The edits RS2 follows: read.txt's and spawn.txt's bytes change and their sizes do not, list/ gains an entry,
\ l is removed, s is re-pointed to same-b.txt, k becomes a directory and j a regular file.
: EDIT-READS ( -- )
   s" 2" SRC+  s" read.txt" NEST-WRITE
   s" 2" SRC+  s" list/b.txt" NEST-WRITE
   s" l" NEST-PATH$ FS:REMOVE-FILE
   s" s" NEST-PATH$ FS:REMOVE-FILE  s" same-b.txt" s" s" NEST-PATH$ FS:MAKE-SYMLINK
   s" k" NEST-PATH$ FS:MAKE-DIR
   s" j" NEST-PATH$ FS:REMOVE-DIR  s" 1" SRC+  s" j" NEST-WRITE
   s" 2" SRC+  s" spawn.txt" NEST-WRITE ;

\ After the edits SEQ2 prints a cold build's answers, and links held.f, whose dangling h is unchanged.
\ With nothing of it changed, SEQ3 links each file whose answer a recording holds: read.f, list.f, link.f, whose
\ l is now missing, held.f, same.f, zip.f, whose ZIP:OPEN snapshots into a temp root no compile reads, and
\ temp.f, whose FS:TEMP-FILE makes a file with no name there.
\ It compiles again each file whose read no recording holds: task.f's task's, anchored.f's through an
\ anchor and device.f's of a file no stamp covers; SEQ3's program prints SEQ2's answers.
: READS-COLD ( -- ) s" RS" WHICH!  READS-HELD KEEP  s" reads" AT-SEQ  EDIT-READS ;

: READS-WARM ( -- )
   s" RS2" WHICH!  s" the build links held.f" READS-HELD LINKED
   READS-DEVICE 1 + READS-READ ?do i KEEP loop ;

: READS-AGAIN ( -- )
   s" RS3" WHICH!
   s" the build links read.f" READS-READ LINKED
   s" the build links list.f" READS-LIST LINKED
   s" the build links link.f" READS-LINK LINKED
   s" the build links held.f" READS-HELD LINKED
   s" the build links same.f" READS-SAME LINKED
   s" the build links zip.f" READS-ZIP LINKED
   s" the build links temp.f" READS-TEMP LINKED
   s" the build compiles task.f" READS-TASK COMPILED
   s" the build compiles anchored.f" READS-ANCHORED COMPILED
   s" the build compiles device.f" READS-DEVICE COMPILED ;

\ The arena sequence: kt.f keeps an arena in A, kb.f a block of one, ht.f a heap record in Q, and
\ da.f drops an arena; each x-main.f requires x.f.
: WRITE-ARENA ( -- )
   L$ s" arena" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" require src/lib/arena.f\npackage FILE-OBJECTS-ARENA\npublic\n" SRC+
   s\" TYPED-VARIABLE A ^ARENA:arena\nARENA:NEW A !\n;package\n" SRC+  s" kt.f" NEST-WRITE
   s" kt.f" REQUIRE+
   s\" : MAIN ( -- ) FILE-OBJECTS-ARENA:A @ NULL-PTR = bool>n . ;\n" SRC+
   s" kt-main.f" NEST-WRITE
   s\" require src/lib/arena.f\npackage FILE-OBJECTS-ARENA\npublic\n" SRC+
   s\" PTR-VARIABLE A\nARENA:NEW 8 ARENA:ALLOC drop A !\n;package\n" SRC+  s" kb.f" NEST-WRITE
   s" kb.f" REQUIRE+  s\" : KEPT ( -- ^u8 ) FILE-OBJECTS-ARENA:A @ ;\n" SRC+
   s\" : MAIN ( -- ) KEPT NULL-PTR = bool>n . ;\n" SRC+  s" kb-main.f" NEST-WRITE
   s\" require src/lib/arena.f\npackage FILE-OBJECTS-DROPPED\nARENA:NEW drop\n;package\n" SRC+
   s" da.f" NEST-WRITE
   s" da.f" REQUIRE+  s\" : MAIN ( -- ) 0 . ;\n" SRC+  s" da-main.f" NEST-WRITE
   s\" package FILE-OBJECTS-HEAP\nHEAP H n\npublic\nTYPED-VARIABLE Q ^n\nH-NEW Q !\n;package\n"
   SRC+  s" ht.f" NEST-WRITE
   s" ht.f" REQUIRE+
   s\" : MAIN ( -- ) FILE-OBJECTS-HEAP:Q @ NULL-PTR = bool>n . ;\n" SRC+
   s" ht-main.f" NEST-WRITE ;

\ The main's build, rejected at link by one record placed at the fixture's file:line:col over its source line,
\ with the cell that holds the address, what it found and the fix. Answers its exit code.
: ARENA-REJECTED ( CMD:command str str str str -- CMD:command n )
   {: main:str f:str line:str cell:str :}
   main s" prog-ar" NEST-RC {: rc:n :}
   CMD:ERR$ f NEST-PATH$ STR:CONTAINS? {: named:bool :}
   CMD:ERR$ line STR:CONTAINS? {: shown:bool :}
   CMD:ERR$ cell STR:CONTAINS? {: celled:bool :}
   CMD:ERR$ s" outside hb's data and the build's space" STR:CONTAINS? {: found:bool :}
   CMD:ERR$ s" or clear the cell before the file ends" STR:CONTAINS? {: fixed:bool :}
   CMD:ERR$ s" error[" STR:COUNT-SUB 1 = {: one:bool :}
   named shown and celled and found and fixed and one and  rc 0<> and 0= if rc SHOW then
   s" the build fails" LABEL  rc 0<> TTRUE
   s" the rejection is placed at the declaration" LABEL  named TTRUE
   s" the rejection shows the declaration's line" LABEL  shown TTRUE
   s" the rejection names the cell" LABEL  celled TTRUE
   s" the rejection says what it found" LABEL  found TTRUE
   s" the rejection gives the fix" LABEL  fixed TTRUE
   s" the build prints one record" LABEL  one TTRUE
   rc ;

: ARENA-KT ( CMD:command -- CMD:command )
   s" AR" WHICH!  s" kt-main.f" s" kt.f:4:16" s" | TYPED-VARIABLE A ^ARENA:arena"
   S\" in A +0\n" ARENA-REJECTED {: cold:n :}
   s" AR2" WHICH!  s" kt-main.f" s" kt.f:4:16" s" | TYPED-VARIABLE A ^ARENA:arena"
   S\" in A +0\n" ARENA-REJECTED {: warm:n :}
   s" the build exits as AR does" LABEL  warm cold T= ;

: ARENA-KB ( CMD:command -- CMD:command )
   s" AR3" WHICH!  s" kb-main.f" s" prog-ar" NEST-BUILD drop
   s" prog-ar" s\" -1\n" s" the program reads A null" NEST-RUN
   s" AR4" WHICH!  s" kb-main.f" s" prog-ar" NEST-BUILD drop
   s" prog-ar" s\" -1\n" s" the program reads A null" NEST-RUN ;

: ARENA-DA ( CMD:command -- CMD:command )
   s" AR5" WHICH!  s" da-main.f" s" prog-ar" NEST-BUILD drop
   s" prog-ar" s\" 0\n" s" the program prints 0" NEST-RUN
   s" AR6" WHICH!  s" da-main.f" s" prog-ar" NEST-BUILD drop
   s" prog-ar" s\" 0\n" s" the program prints 0" NEST-RUN ;

: ARENA-HT ( CMD:command -- CMD:command )
   s" AR7" WHICH!  s" ht-main.f" s" ht.f:4:16" s" | TYPED-VARIABLE Q ^n"
   S\" in Q +0\n" ARENA-REJECTED {: cold:n :}
   s" AR8" WHICH!  s" ht-main.f" s" ht.f:4:16" s" | TYPED-VARIABLE Q ^n"
   S\" in Q +0\n" ARENA-REJECTED {: warm:n :}
   s" the build exits as AR7 does" LABEL  warm cold T= ;

\ Guards that a build gives a program no address of memory a top level mapped: each main's second build is a
\ warm one, in L's out root after its first.
: ARENA-CASE ( CMD:command -- CMD:command )
   WRITE-ARENA  ARENA-KT ARENA-KB ARENA-DA ARENA-HT ;

\ The +FIELD sequence: pf.f's package publishes PF.X and PF.Y; pf-main.f's
\ MAIN stores x and its successor through them and prints both.
: WRITE-PF-MAIN ( str -- ) {: x:str :}
   s" pf.f" REQUIRE+  s\" create PF-BUF FILE-OBJECTS-PFIELD:PF-SIZE allot\n" SRC+
   s" : FO-PFIELD-MAIN ( -- ) " SRC+  x SRC+
   s\"  dup PF-BUF FILE-OBJECTS-PFIELD:PF.X ! 1 + PF-BUF FILE-OBJECTS-PFIELD:PF.Y !\n" SRC+
   s\"    PF-BUF FILE-OBJECTS-PFIELD:PF.X @ . PF-BUF FILE-OBJECTS-PFIELD:PF.Y @ . ;\n" SRC+
   s" pf-main.f" NEST-WRITE ;

: WRITE-PFIELD ( -- )
   L$ s" pfield" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-PFIELD\npublic\nBEGIN-STRUCTURE PF-SIZE\n" SRC+
   s\" CELL +FIELD PF.X\nCELL +FIELD PF.Y\nEND-STRUCTURE\n;package\n" SRC+  s" pf.f" NEST-WRITE
   s" 3" WRITE-PF-MAIN ;

\ Guards a compiled file naming a linked file's +FIELD children: SEQ's program prints both fields, and SEQ2
\ links pf.f, compiles pf-main.f and prints both new fields.
: PFIELD-COLD ( -- )
   s" FD" WHICH!  PFIELD-PF KEEP  PFIELD-MAIN KEEP  s" pfield" AT-SEQ  s" 5" WRITE-PF-MAIN ;

: PFIELD-WARM ( -- )
   s" FD2" WHICH!
   s" the build links pf.f" PFIELD-PF LINKED
   s" the build compiles pf-main.f" PFIELD-MAIN COMPILED ;

\ The MUTUAL sequence: mt.f's package declares mtnode and mtlink, which point at
\ each other, mtlink holding the closed mtnode by value; mt-main.f's mtuser holds
\ an mtlink by value, its MAIN prints 7, and the text given follows.
: WRITE-MT-MAIN ( str -- ) {: c:str :}
   s" mt.f" REQUIRE+  s\" using FILE-OBJECTS-MUTUAL\n" SRC+
   s\" STRUCTURE mtuser DERIVE addr\n   FIELD l mtlink\n;STRUCTURE\n" SRC+
   s\" : FO-MUTUAL-MAIN ( -- ) 7 . ;\n" SRC+  c SRC+  s" mt-main.f" NEST-WRITE ;

: WRITE-MUTUAL ( -- )
   L$ s" mutual" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-MUTUAL\npublic\nMUTUAL mtnode mtlink\n" SRC+
   s\" STRUCTURE mtnode DERIVE addr\n   FIELD id n\n   FIELD first ^mtlink\n;STRUCTURE\n" SRC+
   s\" STRUCTURE mtlink DERIVE addr\n   FIELD owner ^mtnode\n   FIELD head mtnode\n" SRC+
   s\"    FIELD next ^mtlink\n;STRUCTURE\n;MUTUAL\n;package\n" SRC+  s" mt.f" NEST-WRITE
   s" " WRITE-MT-MAIN ;

\ Guards a warm build's read of type entries that name each other: SEQ2 links
\ mt.f, whose mtlink entry holds mtnode by value, and compiles mt-main.f after a
\ comment is added.
: MUTUAL-COLD ( -- )
   s" MT" WHICH!  MUTUAL-TYPES KEEP  MUTUAL-MAIN KEEP  s" mutual" AT-SEQ  s\" \\ edited\n" WRITE-MT-MAIN ;

: MUTUAL-WARM ( -- )
   s" MT2" WHICH!
   s" the build links mt.f" MUTUAL-TYPES LINKED
   s" the build compiles mt-main.f" MUTUAL-MAIN COMPILED ;

\ The inserted-text sequence's r.f: it requires a.f and m.f, after p.f when the flag is true.
: WRITE-LAID-ROOT ( bool -- )
   {: first:bool :}
   first if s" p.f" REQUIRE+ then
   s" a.f" REQUIRE+  s" m.f" REQUIRE+  s" r.f" NEST-WRITE ;

\ a.f and p.f each define a word whose facts text is m.f's literal; m.f spells no name of either.
: WRITE-LAID-IN ( -- )
   L$ s" laid-in" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-LAID-A public\n" SRC+
   s\" : AX ( n n n n n n n n n n n -- ) 2drop 2drop 2drop 2drop 2drop drop ;\n;package\n" SRC+
   s" a.f" NEST-WRITE
   s\" package FILE-OBJECTS-LAID-P public\n" SRC+
   s\" : PX ( n n n n n n n n n n n -- ) 2drop 2drop 2drop 2drop 2drop drop ;\n;package\n" SRC+
   s" p.f" NEST-WRITE
   s\" : SAY ( -- str ) s\" ( n n n n n n n n n n n -- ) \" ;\n" SRC+
   s\" : FO-LAID-MAIN ( -- ) SAY type cr ;\n" SRC+  s" m.f" NEST-WRITE
   false WRITE-LAID-ROOT ;

\ The label holds when the fixture build's object of tail i, which the named build wrote, has the
\ reference build's bytes from PIECES on.
: COLD-SAME ( str str n -- )
   {: name:str label:str i:n :}
   F$ name i FOUND? 0= if exit then
   [: dup FOUND$ WHOLE-FILE swap
      R$ WHICH WHICH-U @ >str i FOUND? 0= if drop drop exit then
      label LABEL  FOUND$ WHOLE-FILE FROM-PIECES? TTRUE ;] ARENA:WITH ;

\ Guards a text a newly inserted earlier file lays first: m.f's literal names a.f's facts text, and
\ once p.f, which lays that text, loads before a.f, SEQ2 compiles m.f, whose literal now names p.f's,
\ into REF2's m.f object, a cold build's.
: LAID-COLD ( -- ) s" LI" WHICH!  LAID-M KEEP  s" laid-in" AT-SEQ  true WRITE-LAID-ROOT ;

: LAID-WARM ( -- )
   s" LI2" WHICH!  s" the build compiles m.f" LAID-M COMPILED
   s" REF2" WHICH!  s" LI2" s" m.f's object has SEQ2's bytes from PIECES on" LAID-M COLD-SAME ;

\ The value-record sequence: vr.f declares types named alike but for case;
\ vr-mid.f names file-objects-vrec in an effect, then c; vr-main.f prints 7.
: WRITE-VR-MID ( str -- ) {: c:str :}
   s" vr.f" REQUIRE+  s\" : VREC-ID ( file-objects-vrec -- file-objects-vrec ) ;\n" SRC+
   c SRC+  s" vr-mid.f" NEST-WRITE ;

: WRITE-VREC ( -- )
   L$ s" vrec" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" VALUE-RECORD file-objects-vrec x n END-VALUE-RECORD\n" SRC+
   s\" VALUE-RECORD FILE-OBJECTS-VREC y n z n END-VALUE-RECORD\n" SRC+
   s\" DEFLINEAR file-objects-lin\nDEFLINEAR FILE-OBJECTS-LIN\n" SRC+  s" vr.f" NEST-WRITE
   s" " WRITE-VR-MID
   s" vr-mid.f" REQUIRE+  s\" : FO-VREC-MAIN ( -- ) 7 . ;\n" SRC+  s" vr-main.f" NEST-WRITE ;

\ A warm build reads vr.f's value record from its type entry: SEQ2 links vr.f and
\ compiles the edited vr-mid.f.
: VREC-COLD ( -- )
   s" VR" WHICH!  VREC-DECL KEEP  VREC-MID KEEP  s" vrec" AT-SEQ  s\" : VREC-TWO ( -- n ) 2 ;\n" WRITE-VR-MID ;

: VREC-WARM ( -- )
   s" VR2" WHICH!
   s" the build links vr.f" VREC-DECL LINKED
   s" the build compiles vr-mid.f" VREC-MID COMPILED ;

\ The divisor sequence's dz-callee.f: package FILE-OBJECTS-DIVISOR's public
\ HALVE, which divides by its top input when the flag is true, else drops it.
: WRITE-HALVE ( bool -- )
   {: div:bool :}
   s\" package FILE-OBJECTS-DIVISOR\npublic\n: HALVE ( n n -- n ) " SRC+
   div if s" /" SRC+ else s" drop" SRC+ then
   s\"  ;\n;package\n" SRC+  s" dz-callee.f" NEST-WRITE ;

\ dz-main.f's MAIN prints 7 D H2, D the text given.
: WRITE-DZ-MAIN ( str -- ) {: d:str :}
   s" dz-mid.f" REQUIRE+
   s" : MAIN ( -- ) 7 " SRC+  d SRC+  s\"  H2 . ;\n" SRC+
   s" dz-main.f" NEST-WRITE ;

\ dz-mid.f's H2 calls HALVE, and dz-main.f's MAIN prints 7 0 H2.
: WRITE-DIVISOR ( -- )
   L$ s" divisor" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   true WRITE-HALVE
   s" dz-callee.f" REQUIRE+
   s\" : H2 ( n n -- n ) FILE-OBJECTS-DIVISOR:HALVE ;\n" SRC+
   s" dz-mid.f" NEST-WRITE
   s" 0" WRITE-DZ-MAIN ;

\ dz-main.f's build, rejected where MAIN compiles: a part the build linked
\ would not be checked again. Answers its exit code.
: DIVISOR-REJECTED ( CMD:command -- CMD:command n )
   s" dz-main.f" s" prog-dz" NEST-RC {: rc:n :}
   CMD:ERR$ s" error[E-DIV-ZERO]: zero divisor: a literal 0 divisor has no quotient"
      STR:CONTAINS? {: said:bool :}
   CMD:ERR$ s" 2 | : MAIN ( -- ) 7 0 H2 . ;"
      STR:CONTAINS? {: compiled:bool :}
   CMD:ERR$ s" dz-main.f" NEST-PATH$ STR:CONTAINS? {: named:bool :}
   said compiled and named and  rc 0<> and 0= if rc SHOW then
   s" the build fails" LABEL  rc 0<> TTRUE
   s" the rejection gives the zero divisor's reason" LABEL  said TTRUE
   s" the build compiles dz-main.f's MAIN" LABEL  compiled TTRUE
   s" the rejection names dz-main.f" LABEL  named TTRUE
   rc ;

\ Guards that a definition's facts text carries the inputs its body divides
\ by: H2's source never changes, so in DZ3, where HALVE divides again, only
\ H2's facts text has MAIN, linked in DZ2 against a HALVE that drops, compiled
\ again; DZ5 edits only MAIN, whose call H2's facts text rejects.
: DIVISOR-CASE ( CMD:command -- CMD:command )
   WRITE-DIVISOR
   s" DZ" WHICH!  DIVISOR-REJECTED {: cold:n :}
   false WRITE-HALVE
   s" DZ2" WHICH!  s" dz-main.f" s" prog-dz" NEST-BUILD 0= if exit then
   true WRITE-HALVE
   s" DZ3" WHICH!  DIVISOR-REJECTED {: warm:n :}
   s" the build exits as DZ does" LABEL  warm cold T=
   s" 1" WRITE-DZ-MAIN
   s" DZ4" WHICH!  s" dz-main.f" s" prog-dz" NEST-BUILD 0= if exit then
   s" 0" WRITE-DZ-MAIN
   s" DZ5" WHICH!  DIVISOR-REJECTED {: edit:n :}
   s" the build exits as DZ does" LABEL  edit cold T= ;

\ The route sequence's f.f: its top level makes D, a device whose emit and write add their byte
\ counts to N, the output, types to it and leaves it there, and stores 7 into the user variable U.
\ main.f's MAIN prints U, N, how making D the output ends, and N.
: WRITE-ROUTE ( -- )
   L$ s" route" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" require src/lib/genio-core.f\nrequire src/lib/task.f\npackage FILE-OBJECTS-ROUTE\n" SRC+
   s\" public variable N  TASK:+USER U n  TYPED-VARIABLE D GENIO:device\nprivate\n" SRC+
   s\" : NOTHING ( -- ) ;\n: ADD-CHAR ( n -- ) drop 1 N +! ;\n: NO-KEY ( -- n ) 0 ;\n" SRC+
   s\" : NOT-READY ( -- bool ) false ;\n: NO-READ ( ^u8 n -- n ) {: a:^ u:n :} 0 ;\n" SRC+
   s\" : NO-ACCEPT ( ^u8 n -- n ) {: a:^ u:n :} -1 ;\n" SRC+
   s\" : ADD-BYTES ( str -- ) str> nip N +! ;\n: BUILD ( -- GENIO:device )\n" SRC+
   s\"    [: ADD-CHAR ;] [: NO-KEY ;] [: NOT-READY ;] [: NO-READ ;]\n" SRC+
   s\"    [: ADD-BYTES ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;] [: NOTHING ;]\n" SRC+
   s\"    0 GENIO:DEVICE ;\n" SRC+
   s\" BUILD D !  D @ GENIO:OUTPUT!  s\" xyz\" type  7 U !\n;package\n" SRC+  s" f.f" NEST-WRITE
   s" f.f" REQUIRE+  s\" require src/lib/genio-core.f\n" SRC+
   s\" : TO-D ( -- ) FILE-OBJECTS-ROUTE:D @ GENIO:OUTPUT!  s\" abc\" type ;\n" SRC+
   s\" : MAIN ( -- )\n   .\" seen\" cr  FILE-OBJECTS-ROUTE:U @ .  FILE-OBJECTS-ROUTE:N @ .\n" SRC+
   s\"    [: TO-D ;] catch {: code:n :}  GENIO:TERMINAL GENIO:OUTPUT!\n" SRC+
   s\"    code E-GENIO-STATE = if .\" rejected\" cr else code . then\n" SRC+
   s\"    FILE-OBJECTS-ROUTE:N @ . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a program's start: it starts on the terminal with fresh user variables whatever a file's top level left.
: ROUTE-CASE ( CMD:command -- CMD:command )
   WRITE-ROUTE
   s" RT" WHICH!  s" main.f" NEST-PATH$ REPL-BUILD 0= if exit then
   s" prog" s\" seen\n0\n3\nrejected\n3\n" s" D got the build's bytes; the program starts on the terminal, U 0"
      NEST-RUN
   s" RM" WHICH!  s" test/fixtures/file-objects/bare-main.f" FIXTURE-BUILD 0= if exit then
   s" RT2" WHICH!  s" main.f" NEST-PATH$ REPL-BUILD 0= if exit then
   s" prog" s\" seen\n0\n3\nrejected\n3\n" s" D got the build's bytes; the program starts on the terminal, U 0"
      NEST-RUN ;

\ main.f's WEB: an HTTP server on port 0, started and stopped around n requests of its route, whose answers'
\ bodies it prints. Their connections are open at once, each on a task of its own, which registers cleanups on itself.
: WRITE-WEB ( -- )
   s\" TYPED-VARIABLE CFG HTTP:config\n" SRC+
   s\" : UP ( -- ) s\" GET\" s\" /hi\" [: nip s\" hello\" HTTP:BODY! ;] HTTP:ROUTE\n" SRC+
   s\"    $7F000001 CFG HTTP-CONFIG:ADDRESS !  0 CFG HTTP-CONFIG:PORT !\n" SRC+
   s\"    500 >MS CFG HTTP-CONFIG:IDLE !  CFG HTTP:START ;\n" SRC+
   s\" : DOWN ( -- ) HTTP:STOP ;\n" SRC+
   s\" : DIAL ( -- TCP4:connection ) $7F000001 TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT\n" SRC+
   s\"    MATCH TCP4:connect-result connected OF ENDOF failed OF drop 1 throw ENDOF ;MATCH ;\n" SRC+
   s\" : DONE ( TCP4:status -- ) MATCH TCP4:status ok OF ENDOF failed OF drop 1 throw ENDOF ;MATCH ;\n" SRC+
   s\" : GET ( TCP4:connection -- )\n" SRC+
   s\"    s\\\" GET /hi HTTP/1.1\\r\\nHost: h\\r\\nConnection: close\\r\\n\\r\\n\" TCP4:WRITE DONE ;\n" SRC+
   s\" 256 SCRATCH-BUFFER: ANSWER  CAST: BLEN>N ( NUMBER:byte-len -- n )\n" SRC+
   s\" : HEAR ( TCP4:connection -- ) ANSWER 256 TCP4:TRANSFER-BYTES TCP4:READ-EXACT\n" SRC+
   s\"    MATCH TCP4:read-result data OF drop 2 throw ENDOF failed OF drop 1 throw ENDOF\n" SRC+
   s\"       closed OF BLEN>N ANSWER + 5 - 5 >str type cr ENDOF ;MATCH ;\n" SRC+
   s\" : GETS ( n -- ) {: n:n :} n 0= if exit then  DIAL {: c:TCP4:connection :}\n" SRC+
   s\"    n 1 - RECURSE  c GET  c HEAR  c TCP4:CLOSE DONE ;\n" SRC+
   s\" : WEB ( n -- ) UP GETS DOWN ;\n" SRC+ ;

\ The calls sequence's main.f: its load runs only the library calls that leave no buffer reserved, which a build
\ would reject, and leaves a pseudo-terminal and as many files as its TMPDIR's last digit says open; its program,
\ which keeps what it reaches, calls them again.
: WRITE-CALLS ( -- )
   L$ s" calls" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s" abc" WRITE-DATA
   s\" require src/lib/fs.f\nrequire src/lib/process-tree.f\n" SRC+
   s\" require src/lib/net/http.f\nrequire src/lib/net/http-response.f\nrequire src/lib/net/http-router.f\n" SRC+
   s\" require src/lib/net/http-static.f\nrequire src/lib/net/tcp4.f\nrequire src/lib/pty.f\n" SRC+
   s\" require src/lib/adt/result.f\n" SRC+
   s\" require src/arch/wasm/link.f\nrequire src/lib/pty-harness.f\n" SRC+
   s\" require src/lib/line-editor.f\nrequire src/lib/task.f\nrequire src/lib/aio.f\n" SRC+
   s\" : ASK ( -- ) s\" " SRC+  s" d.txt" NEST-PATH$ SRC+
   s\" \" FS:FILE-SIZE drop  s\" x\" TMP-PATH drop  getpid >PID PROC-TREE:CPU-NS drop ;\n" SRC+
   s\" PTY:SLAVE-PATH-CAP SCRATCH-BUFFER: SLAVE\n" SRC+
   s\" : TYPED ( PTY:master n -- ) {: m f:n :}\n   f 0 dup2 drop  f close\n" SRC+
   s\"    m s\" TMPDIR\" GETENV drop PTY:WRITE  m s\\\" \\n\" PTY:WRITE\n" SRC+
   s\"    LINE-EDITOR:READ-LINE 2drop  m PTY:CLOSE ;\n" SRC+
   s\" : TYPE-LINE ( -- ) SLAVE PTY:SLAVE-PATH-CAP PTY:OPEN drop\n" SRC+
   s\"    SLAVE PTY:PTY-OPEN-FLAGS 0 open TYPED ;\n" SRC+
   s\" : FN ( -- n ) s\" TMPDIR\" GETENV drop 0 0 1 WLINK-ORIGIN:KERNEL WLINK:FUNCTION+ ;\n" SRC+
   s\" : CHILD ( -- ) s\" /usr/bin/true\" PTY-HARNESS:SPAWN-ON-PTY PTY-HARNESS:REAP drop ;\n" SRC+
   s\" : HOLD ( -- ) s\" TMPDIR\" GETENV drop {: t:str :} t STR:DATA t STR:LEN 1- + c@ [char] 0 -\n" SRC+
   s\"    0 ?do s\" /dev/null\" FS:>PATHZ 0 0 open drop loop ;\n" SRC+
   s\" TASK:MIN-STACK TASK:TASK WAITER\n: REST ( -- ) 1 >MS AIO:TIMEOUT AIO:AWAIT drop  0 TASK:RETURN ;\n" SRC+
   s\" : WAIT ( -- ) ['] REST WAITER TASK:ACTIVATE  WAITER TASK:JOIN\n" SRC+
   s\"    MATCH result ok OF drop ENDOF err OF throw ENDOF ;MATCH ;\n" SRC+
   WRITE-WEB
   s\" ASK  TYPE-LINE  CHILD HOLD WAIT\n" SRC+
   s\" : MAIN ( -- ) ASK  HTTP:STATIC-COUNT . HTTP:STATIC-CLOSE\n   s\" " SRC+
   NEST-DIR NEST-DIR-U @ >str SRC+
   s\" \" HTTP:STATIC-ROOT HTTP:STATIC-COUNT .  LINE-EDITOR:READ-LINE 2drop\n" SRC+
   s\"    FN dup . WLINK:LINK drop  CHILD WAIT\n" SRC+
   s\"    1 WEB ;\n" SRC+  s" main.f" NEST-WRITE ;

\ d.txt was last read n seconds and last written 1 second past the epoch.
: ACCESSED ( n -- )
   TIMES LE:U64!  0 TIMES 8 + LE:U64!
   1 TIMES 16 + LE:U64!  0 TIMES 24 + LE:U64!
   s" d.txt" NEST-PATH$ FS:>PATHZ TIMES UTIMES-CALL 0 T= ;

\ CB2, after d.txt's access time changes, under another TMPDIR and with another pty open, compiles main.f again.
: CALLS-AGAIN ( CMD:command ^ARENA:arena -- CMD:command )
   {: m:^ :}
   m L$ s" prog" IN$ WHOLE-FILE {: p1:str :}
   2 ACCESSED  F$ MARK
   s" CB2" WHICH!  s" main.f" NEST-PATH$ FIXTURE-BUILD 0= if exit then
   s" the build rewrites an object" LABEL  F$ REWRITTEN 0 > TTRUE
   m L$ s" prog" IN$ WHOLE-FILE {: p2:str :}
   s" the program is the first build's" LABEL  p1 p2 STR:= TTRUE
   s" prog" s\" 0\n2\n0\nhello\n"
   s" the program serves nothing, then d.txt and main.f, links 0, runs a child, waits and serves /hi"
   NEST-RUN ;

\ Guards a program against what the library words a load ran left in their cells.
: CALLS-CASE ( CMD:command -- CMD:command )
   WRITE-CALLS
   1 ACCESSED
   s" CB" WHICH!  s" main.f" NEST-PATH$ FIXTURE-BUILD 0= if exit then
   SLAVE PTY:SLAVE-PATH-CAP PTY:OPEN drop {: held:PTY:master :}
   [: CALLS-AGAIN ;] ARENA:WITH
   held PTY:CLOSE ;

\ The spelled sequence's turn.f: the record sturn, with a third field when the
\ flag is true, and box<a>.
: WRITE-TURN ( bool -- )
   {: wide:bool :}
   s\" STRUCTURE sturn DERIVE addr\n   FIELD x n\n   FIELD y n\n" SRC+
   wide if s\"    FIELD z n\n" SRC+ then
   s\" ;STRUCTURE\nSTRUCTURE box<a> DERIVE addr\n" SRC+
   s\"    FIELD item a\n   FIELD rest n\n;STRUCTURE\n" SRC+
   s" : MAKE-BOX ( -- box<sturn> ) 1 2 " SRC+  wide if s" 9 " SRC+ then
   s\" STURN:MAKE 3 BOX:MAKE ;\n" SRC+  s" turn.f" NEST-WRITE ;

\ stride.f and effect.f spell sturn only inside box<sturn>: a stride, rest's offset
\ and an effect. blob.f, unchanged by sturn, holds a BUFFER record effect.f reads.
: WRITE-SPELLED ( -- )
   L$ s" spelled" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" STRUCTURE blob DERIVE addr\n   FIELD k n\n   BUFFER b 13\n;STRUCTURE\n" SRC+
   s\" 1 TYPED-BUFFER BB blob\n" SRC+  s" blob.f" NEST-WRITE
   false WRITE-TURN
   s" turn.f" REQUIRE+
   s\" 4 TYPED-BUFFER BT box<sturn>\n" SRC+
   s\" : B-STEP ( -- n ) 1 BT NULL-PTR -  0 BT NULL-PTR -  - ;\n" SRC+
   s\" : R-AT ( -- n ) 0 BT BOX:REST NULL-PTR -  0 BT NULL-PTR -  - ;\n" SRC+
   s" stride.f" NEST-WRITE
   s" blob.f" REQUIRE+  s" turn.f" REQUIRE+
   s\" : SP-W ( box<sturn> -- n ) drop 7 ;\n" SRC+
   s\" : B-LEN ( -- n ) 0 BB BLOB:B SPAN:LEN ;\n" SRC+
   s\" : B-AT ( -- n ) 0 BB BLOB:B SPAN:$ str> drop NULL-PTR -  0 BB NULL-PTR -  - ;\n" SRC+
   s" effect.f" NEST-WRITE
   s" blob.f" REQUIRE+  s" turn.f" REQUIRE+  s" stride.f" REQUIRE+  s" effect.f" REQUIRE+
   s\" : FO-SPELLED-MAIN ( -- ) B-STEP . 11 MAKE-BOX SP-W . .  B-LEN . B-AT . R-AT . ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ After sturn gains a field SEQ2 compiles stride.f and effect.f, which spell it only
\ in <...>, links blob.f, and prints a cold build's numbers (rest at 24, SEQ's 16).
: SPELLED-COLD ( -- )
   s" J" WHICH!  SPELLED-STRIDE KEEP  SPELLED-EFFECT KEEP  SPELLED-BLOB KEEP
   s" spelled" AT-SEQ  true WRITE-TURN ;

: SPELLED-WARM ( -- )
   s" J2" WHICH!
   s" the build compiles stride.f" SPELLED-STRIDE COMPILED
   s" the build compiles effect.f" SPELLED-EFFECT COMPILED
   s" the build links blob.f" SPELLED-BLOB LINKED ;

\ The folded sequence's thing.f: the record thing, with a second field when the
\ flag is true, held<a> and a held<thing> buffer.
: WRITE-THING ( bool -- )
   {: wide:bool :}
   s\" STRUCTURE thing DERIVE addr\n   FIELD x n\n" SRC+
   wide if s\"    FIELD y n\n" SRC+ then
   s\" ;STRUCTURE\nSTRUCTURE held<a> DERIVE addr\n" SRC+
   s\"    FIELD value a\n   FIELD set bool\n;STRUCTURE\n" SRC+
   s\" 1 TYPED-BUFFER HB held<thing>\n: HV ( -- ^held<thing> ) 0 HB ;\n" SRC+
   s" thing.f" NEST-WRITE ;

\ main.f calls set on the held<thing> lib.f's GETH answers, never spelling thing:
\ the offset its call adds is the one the fold reads off thing's width.
: WRITE-FOLDED ( -- )
   L$ s" folded" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   false WRITE-THING
   s" thing.f" REQUIRE+
   s\" : GETH ( -- ^held<thing> ) HV ;\n" SRC+  s" lib.f" NEST-WRITE
   s" thing.f" REQUIRE+  s" lib.f" REQUIRE+
   s\" : FO-FOLDED-MAIN ( -- ) GETH HELD:SET NULL-PTR -  GETH NULL-PTR -  - . ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ After thing gains a field SEQ2 compiles main.f's last part, which never spells
\ thing, and prints a cold build's offset of set: 16, where SEQ's is 8.
: FOLDED-COLD ( -- ) s" HF" WHICH!  FOLDED-LAST KEEP  s" folded" AT-SEQ  true WRITE-THING ;

: FOLDED-WARM ( -- ) s" HF2" WHICH!  s" the build compiles main.f's last part" FOLDED-LAST COMPILED ;

\ top.f's top level calls set on a held<thing> it never spells: once thing gains
\ a field, HT2's warm build rejects it as a cold build does.
: FOLDED-TOP-CASE ( CMD:command -- CMD:command )
   L$ s" folded-top" NEST-DIR FS:JOIN-PATH NEST-DIR-U !  NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   false WRITE-THING
   s" thing.f" REQUIRE+  s\" TYPED-VARIABLE PV ^held<thing>\n" SRC+  s" p.f" NEST-WRITE
   s" thing.f" REQUIRE+  s" p.f" REQUIRE+
   s\" PV @ HELD:SET NULL-PTR -  PV @ NULL-PTR -  - constant OFF\n" SRC+
   s\" : MAIN ( -- ) OFF . ;\n" SRC+  s" top.f" NEST-WRITE
   s" HT" WHICH!  s" top.f" s" prog-top" NEST-BUILD 0= if exit then
   s" prog-top" s\" 8\n" s" the program prints set's offset" NEST-RUN
   true WRITE-THING
   s" HT2" WHICH!  s" top.f" s" prog-top" NEST-RC {: rc:n :}
   CMD:ERR$ s" error[E-LAYOUT-VALUE]" STR:CONTAINS? {: said:bool :}
   CMD:ERR$ s" top.f" NEST-PATH$ STR:CONTAINS? {: named:bool :}
   said named and  rc 70 =  and 0= if rc SHOW then
   s" the build exits 70" LABEL  rc 70 T=
   s" the rejection gives the moved member's reason" LABEL  said TTRUE
   s" the rejection names top.f" LABEL  named TTRUE ;

\ The packaged sequence's t.f: package TURNS's record turn, with a third field
\ when the flag is true, and box<a>.
: WRITE-TURNS ( bool -- )
   {: wide:bool :}
   s\" package TURNS public\n" SRC+
   s\" STRUCTURE turn DERIVE addr\n   FIELD x n\n   FIELD y n\n" SRC+
   wide if s\"    FIELD z n\n" SRC+ then
   s\" ;STRUCTURE\nSTRUCTURE box<a> DERIVE addr\n" SRC+
   s\"    FIELD item a\n   FIELD rest n\n;STRUCTURE\n" SRC+
   s" : MAKE-TURN ( -- turn ) 1 2 " SRC+  wide if s" 9 " SRC+ then
   s\" TURNS-TURN:MAKE ;\n" SRC+
   s" : MAKE-BOX ( -- box<turn> ) 1 2 " SRC+  wide if s" 9 " SRC+ then
   s\" TURNS-TURN:MAKE 3 TURNS-BOX:MAKE ;\n;package\n" SRC+
   s" t.f" NEST-WRITE ;

\ bare.f spells turn bare under `using TURNS`, boxed.f only inside
\ TURNS:box<TURNS:turn>: each a typed buffer's stride and an effect.
: WRITE-PACKAGED ( -- )
   L$ s" packaged" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   false WRITE-TURNS
   s" t.f" REQUIRE+  s\" using TURNS\n4 TYPED-BUFFER PK-BT turn\n" SRC+
   s\" : PK-B-STEP ( -- n ) 1 PK-BT NULL-PTR -  0 PK-BT NULL-PTR -  - ;\n" SRC+
   s\" : PK-W ( turn -- n ) drop 7 ;\n;using\n" SRC+  s" bare.f" NEST-WRITE
   s" t.f" REQUIRE+  s\" 4 TYPED-BUFFER PK-UT TURNS:box<TURNS:turn>\n" SRC+
   s\" : PK-U-STEP ( -- n ) 1 PK-UT NULL-PTR -  0 PK-UT NULL-PTR -  - ;\n" SRC+
   s\" : PK-V ( TURNS:box<TURNS:turn> -- n ) drop 8 ;\n" SRC+
   s" boxed.f" NEST-WRITE
   s" t.f" REQUIRE+  s" bare.f" REQUIRE+  s" boxed.f" REQUIRE+
   s" : FO-PACKAGED-MAIN ( -- ) PK-B-STEP . PK-U-STEP . 11 TURNS:MAKE-TURN PK-W . . " SRC+
   s\" 12 TURNS:MAKE-BOX PK-V . . ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ Guards a packaged type its user names by its tail: after turn gains a field,
\ SEQ2 compiles bare.f and boxed.f, and the program prints a cold build's
\ strides, PK-W's 7, PK-V's 8 and the numbers under them.
: PACKAGED-COLD ( -- )
   s" PK" WHICH!  PACKAGED-BARE KEEP  PACKAGED-BOXED KEEP  s" packaged" AT-SEQ  true WRITE-TURNS ;

: PACKAGED-WARM ( -- )
   s" PK2" WHICH!
   s" the build compiles bare.f" PACKAGED-BARE COMPILED
   s" the build compiles boxed.f" PACKAGED-BOXED COMPILED ;

\ The scoped sequence's q.f: package FILE-OBJECTS-NQ's public K, and a public
\ NSW and type nst when the flag is true.
: WRITE-NQ ( bool -- )
   {: own:bool :}
   s\" package FILE-OBJECTS-NQ public\n: K ( -- n ) 1 ;\n" SRC+
   own if s\" : NSW ( -- n ) 2 ;\nNEWTYPE nst\n" SRC+ then
   s\" ;package\n" SRC+  s" q.f" NEST-WRITE ;

\ Each file's constant is 1 when scope-find finds NSW as it loads: str.f spells NSW and nst only in strings and
\ a comment, used.f under its own using, inner.f under loader.f's, qual.f qualified, inq.f inside FILE-OBJECTS-NQ.
: WRITE-SCOPED ( -- )
   L$ s" scoped" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-NP public\n: FOUND ( str -- n )\n" SRC+
   s\"    scope-find drop drop drop MATCH nullable none OF 0 ENDOF some OF drop 1 ENDOF ;MATCH ;\n" SRC+
   s\" ;package\n" SRC+  s" np.f" NEST-WRITE
   false WRITE-NQ
   s" np.f" REQUIRE+  s" q.f" REQUIRE+
   s\" s\" NSW\" FILE-OBJECTS-NP:FOUND constant FILE-OBJECTS-NSV ( not NSW )\n" SRC+
   s\" : FILE-OBJECTS-NST$ ( -- str ) s\" nst\" ;\n" SRC+  s" str.f" NEST-WRITE
   s" np.f" REQUIRE+  s" q.f" REQUIRE+
   s\" using FILE-OBJECTS-NQ\ns\" NSW\" FILE-OBJECTS-NP:FOUND constant FILE-OBJECTS-NUV\n;using\n" SRC+
   s" used.f" NEST-WRITE
   s" np.f" REQUIRE+  s\" s\" NSW\" FILE-OBJECTS-NP:FOUND constant FILE-OBJECTS-NIV\n" SRC+
   s" inner.f" NEST-WRITE
   s" np.f" REQUIRE+  s" q.f" REQUIRE+  s\" using FILE-OBJECTS-NQ\n" SRC+
   s" inner.f" REQUIRE+  s\" ;using\n" SRC+  s" loader.f" NEST-WRITE
   s" np.f" REQUIRE+  s" q.f" REQUIRE+
   s\" s\" FILE-OBJECTS-NQ:NSW\" FILE-OBJECTS-NP:FOUND constant FILE-OBJECTS-NQV\n" SRC+
   s" qual.f" NEST-WRITE
   s" np.f" REQUIRE+  s" q.f" REQUIRE+
   s\" package FILE-OBJECTS-NQ global\n" SRC+
   s\" s\" NSW\" FILE-OBJECTS-NP:FOUND constant FILE-OBJECTS-NPV\n;package\n" SRC+
   s" inq.f" NEST-WRITE
   s" np.f" REQUIRE+  s" q.f" REQUIRE+     \ first, so each file below is one part
   s" str.f" REQUIRE+  s" used.f" REQUIRE+  s" loader.f" REQUIRE+  s" inner.f" REQUIRE+
   s" qual.f" REQUIRE+  s" inq.f" REQUIRE+
   s" : FO-SCOPED-MAIN ( -- ) FILE-OBJECTS-NSV . FILE-OBJECTS-NUV . FILE-OBJECTS-NIV . " SRC+
   s\" FILE-OBJECTS-NQV . FILE-OBJECTS-NPV . cr ;\n" SRC+
   s" main.f" NEST-WRITE ;

\ Guards a public name's dependency where lookup finds it: SEQ's program finds no NSW; once q.f gains public NSW
\ and type nst, SEQ2 links str.f, compiles the files whose lookups find NSW, and the program prints what a cold build
\ prints.
: SCOPED-COLD ( -- )
   s" SC" WHICH!
   SCOPED-STR KEEP  SCOPED-USED KEEP  SCOPED-INNER KEEP  SCOPED-QUAL KEEP  SCOPED-INQ KEEP
   s" scoped" AT-SEQ  true WRITE-NQ ;

: SCOPED-WARM ( -- )
   s" SC2" WHICH!
   s" the build links str.f" SCOPED-STR LINKED
   s" the build compiles used.f" SCOPED-USED COMPILED
   s" the build compiles inner.f" SCOPED-INNER COMPILED
   s" the build compiles qual.f" SCOPED-QUAL COMPILED
   s" the build compiles inq.f" SCOPED-INQ COMPILED ;

\ The evaluated and opened sequences' a.f: package p's private Z, and a private k when the
\ flag is true.
: WRITE-P ( str str bool -- )
   {: p:str k:str own:bool :}
   s" package " SRC+  p SRC+  s\" \nprivate\n: Z ( -- n ) 0 ;\n" SRC+
   own if  s" : " SRC+  k SRC+  s\"  ( -- n ) 2 ;\n" SRC+  then
   s\" ;package\n" SRC+  s" a.f" NEST-WRITE ;

\ main.f spells K only inside the text DEF-G evaluates as G's body.
: WRITE-EVALUATED ( -- )
   L$ s" evaluated" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" : K ( -- n ) 1 ;\n" SRC+  s" k.f" NEST-WRITE
   s\" : DEF-G ( -- ) s\" : G ( -- n ) K ;\" evaluate-closed ;\n" SRC+
   s" gen.f" NEST-WRITE
   s" P" s" K" false WRITE-P
   s" k.f" REQUIRE+  s" gen.f" REQUIRE+  s" a.f" REQUIRE+
   s\" package P\npublic\nDEF-G\n;package\n" SRC+
   s\" : FO-EVALUATED-MAIN ( -- ) P:G . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a name only an evaluated text spells: after a.f gains P's private K,
\ SEQ2 compiles main.f's last part, whose G now binds it, and the program
\ prints a cold build's 2.
: EVALUATED-COLD ( -- )
   s" EV" WHICH!  EVALUATED-LAST KEEP  s" evaluated" AT-SEQ  s" P" s" K" true WRITE-P ;

: EVALUATED-WARM ( -- )
   s" EV2" WHICH!  s" the build compiles main.f's last part" EVALUATED-LAST COMPILED ;

\ main.f's last part spells OPK in package OPP, which only the text OPEN-P
\ evaluates opens.
: WRITE-OPENED ( -- )
   L$ s" opened" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" : OPK ( -- n ) 1 ;\n" SRC+  s" k.f" NEST-WRITE
   s\" : OPEN-P ( -- ) s\" package OPP\" evaluate-closed ;\n" SRC+
   s" gen.f" NEST-WRITE
   s" OPP" s" OPK" false WRITE-P
   s" k.f" REQUIRE+  s" gen.f" REQUIRE+  s" a.f" REQUIRE+
   s\" OPEN-P\npublic\n: G ( -- n ) OPK ;\n;package\n" SRC+
   s\" : FO-OPENED-MAIN ( -- ) OPP:G . ;\n" SRC+  s" main.f" NEST-WRITE ;

\ Guards a source name bound in a package only an evaluated text opens: after
\ a.f gains OPP's private OPK, SEQ2 compiles main.f's last part, whose G now binds
\ it, and the program prints a cold build's 2.
: OPENED-COLD ( -- )
   s" OP" WHICH!  OPENED-LAST KEEP  s" opened" AT-SEQ  s" OPP" s" OPK" true WRITE-P ;

: OPENED-WARM ( -- )
   s" OP2" WHICH!  s" the build compiles main.f's last part" OPENED-LAST COMPILED ;

\ The built sequence's main.f: it runs lib.f's MAKE-EAT, declares a record whose
\ field names PL:plbox, and prints 42 when the flag is true, else 41.
: WRITE-EAT ( bool -- )
   {: warm:bool :}
   s" lib.f" REQUIRE+  s\" s\" BOX-EAT\" PL:MAKE-EAT\n" SRC+
   s\" STRUCTURE eatbox FIELD b ^PL:plbox ;STRUCTURE\n" SRC+
   s" : FO-BUILT-MAIN ( -- ) " SRC+  warm if s" 42" SRC+ else s" 41" SRC+ then
   s\"  . cr ;\n" SRC+  s" main.f" NEST-WRITE ;

\ lib.f declares package pl, whose plbox its definer MAKE-EAT names pl:plbox. It
\ is written once: a rewritten file is compiled again, which reads its entry.
: WRITE-BUILT ( -- )
   L$ s" built" NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package pl\npublic\nSTRUCTURE plbox FIELD v n ;STRUCTURE\n" SRC+
   s\" : MAKE-EAT ( str -- )\n" SRC+
   s\"    s\" pl:plbox\" EFFECT:NAMED EFFECT:PTR {: p :}\n" SRC+
   s\"    EFFECT:EMPTY p EFFECT:IN define-word\n" SRC+
   s\"    postpone drop\n   postpone ; ;\n;package\n" SRC+  s" lib.f" NEST-WRITE
   false WRITE-EAT ;

\ A directory of L's of that name, holding the cast sequence's a.f: package
\ FILE-OBJECTS-CAST's private generic cast >ELEM and its public generic AT.
: WRITE-CAST ( str -- )
   {: s:str :}
   L$ s NEST-DIR FS:JOIN-PATH NEST-DIR-U !
   NEST-DIR NEST-DIR-U @ >str FS:MAKE-DIR
   s\" package FILE-OBJECTS-CAST\nCAST: >ELEM ( ^u8 -- ^t )\n" SRC+
   s\" public\n: AT ( ^u8 -- ^a ) >ELEM ;\n;package\n" SRC+
   s" a.f" NEST-WRITE ;

\ b.f calls AT at elem: a record, or a linear type when the flag is true.
: WRITE-CAST-B ( bool -- )
   {: lin:bool :}
   s" a.f" REQUIRE+
   lin if s\" DEFLINEAR elem\n" SRC+ else
      s\" STRUCTURE elem DERIVE addr FIELD x n FIELD y n ;STRUCTURE\n" SRC+
   then
   s\" 32 BUFFER: CAST-BUF\n" SRC+
   s\" : SLOT ( -- ^elem ) CAST-BUF FILE-OBJECTS-CAST:AT ;\n" SRC+
   lin if s\" : MAIN ( -- ) ;\n" SRC+ else
      s\" : MAIN ( -- ) 5 SLOT ELEM:Y !  SLOT ELEM:Y @ . ;\n" SRC+
   then
   s" b.f" NEST-WRITE ;

\ A build of b.f the cast's restriction rejects; answers its exit code. The
\ build rejects with E-CAST-LINEAR at the call of AT, b.f's line 4.
: CAST-REJECTED ( CMD:command -- CMD:command n )
   s" b.f" NEST-PATH$ FAILING-BUILD {: rc:n :}
   CMD:ERR$ s" error[E-CAST-LINEAR]: a stored type would hold a linear value"
   STR:CONTAINS? {: coded:bool :}
   CMD:ERR$ s" /b.f:4:30" STR:CONTAINS? coded and {: said:bool :}
   rc 0 =  said 0=  or if rc SHOW then
   s" the build exits nonzero" LABEL  rc 0<> TTRUE
   s" the build rejects AT at a linear type" LABEL  said TTRUE
   rc ;

\ Guards the restriction a linked object's AT carries: CA2 links a.f and
\ rejects b.f's SLOT as CA3, a cold build of the same files, does.
: CAST-CASE ( CMD:command -- CMD:command )
   s" cast" WRITE-CAST  false WRITE-CAST-B
   s" CA" WHICH!  s" b.f" NEST-PATH$ FIXTURE-BUILD 0= if exit then
   s\" 5\n" s" the program prints the field it stored" PRINTS-RUN
   CAST-A KEEP
   true WRITE-CAST-B
   s" CA2" WHICH!  CAST-REJECTED {: warm:n :}
   s" the build links a.f" CAST-A LINKED
   s" cast-cold" WRITE-CAST  true WRITE-CAST-B
   s" CA3" WHICH!  CAST-REJECTED {: cold:n :}
   s" CA2 exits as the build does" LABEL  warm cold T= ;

\ A Wasm build of bare-main.f in a fresh hb, since the process fixes the build's target; its module never runs.
: WASM-BUILD ( CMD:command -- CMD:command )
   TOOL-ARGS  s" --target" CMD:ARG+  s" wasm" CMD:ARG+
   s" test/fixtures/file-objects/bare-main.f" TOOL-RUN {: rc:n :}
   rc 0<> if rc SHOW then
   s" the build exits 0" LABEL  rc 0 T= ;

\ WASM's module, read into the arena before WASM2's build replaces it, then WASM2's.
: CROSS-AGAIN ( CMD:command ^ARENA:arena -- CMD:command )
   {: m:^ :}
   m L$ s" prog" IN$ WHOLE-FILE {: p1:str :}
   F$ MARK
   s" WASM2" WHICH!  WASM-BUILD
   s" the build rewrites no object" LABEL  F$ REWRITTEN 0 T=
   m L$ s" prog" IN$ WHOLE-FILE {: p2:str :}
   s" the module is the first build's" LABEL  p1 p2 STR:= TTRUE ;

\ Guards a cross build's objects, which hold each definition's target and host copies: a second Wasm build
\ links every file and writes the first's module.
: CROSS-CASE ( CMD:command -- CMD:command )
   s" WASM" WHICH!  WASM-BUILD
   [: CROSS-AGAIN ;] ARENA:WITH ;

\ tools/hb-build.f's build of seq/'s file to L's program of that name, in a fresh hb with the out root given,
\ an image that keeps hb's REPL when the flag is true; true when it exits 0. The boundary under test is the
\ objects an earlier build wrote. Every such build's TMPDIR is L's tmp-seq, under which reads/temp.f makes its
\ file, and the build leaves nothing there.
: SEQ-BUILD ( CMD:command str str str bool -- CMD:command bool )
   {: src:str prog:str out:str repl:bool :}
   s" seq" AT-SEQ
   CMD:RESET
   \ CMD:ENV+ copies each value before IN$ and NEST-PATH$ reuse the buffers it may lie in.
   s" HABU_OUT" out CMD:ENV+  s" TMPDIR" L$ s" tmp-seq" IN$ CMD:ENV+
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   repl if s" --repl" CMD:ARG+ then
   src NEST-PATH$ CMD:ARG+
   s" -o" CMD:ARG+  L$ prog IN$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N {: rc:n :}
   0 LEFT-N !
   L$ s" tmp-seq" IN$ [: LEFT+ ;] FS-LIST:EACH
   s" the build leaves nothing in TMPDIR" LABEL  LEFT-N @ 0 T=
   rc BUILT? ;

: UNBUILT-SEEN ( str -- )
   {: p:str :}
   p s" .hfo" STR:ENDS-WITH? 0= if exit then
   p BELOW$ s" habu-file-objects-l" STR:CONTAINS?  p BELOW$ s" /test/fixtures/file-objects/" STR:CONTAINS?  or
   0= if exit then
   p FS:REMOVE-FILE ;

: UNBUILT-WALK ( -- ) ROOT ROOT-U @ >str ['] UNBUILT-SEEN FS:WALK-FILES ;

\ R's objects of L's files and test/fixtures/file-objects/'s go, so the next reference build compiles each
\ sequence's files and links only hb's.
: UNBUILD-R ( -- ) R$ ROOT!  ['] UNBUILT-WALK WALKED ;

\ The build rewrote no object but of L's files and test/fixtures/file-objects/'s, and src/habu/app-end.f's:
\ its top-level tick of ENTRY counts as a run, so its inputs are every record MAIN reaches.
: OUTSIDE ( -- )
   F$ REWRITTEN  F$ s" habu-file-objects-l" REWRITTEN-IN -  F$ s" /test/fixtures/file-objects/" REWRITTEN-IN -
   F$ s" /src/habu/app-end..f.hfo" REWRITTEN-IN -  {: n:n :}
   s" the build rewrites no object outside the sequences' files" LABEL  n 0 T= ;

\ A line that requires test/fixtures/file-objects/'s file of that name, onto SB.
: FIXTURE-REQ ( str -- ) {: f:str :}
   s" require test/fixtures/file-objects/" SB-APPEND  f SB-APPEND  s\" \n" SB-APPEND ;

\ A line that requires the file f of L's directory d by its absolute path, onto SB.
: SEQ-REQ ( str str -- ) {: d:str f:str :}
   d AT-SEQ  s" require " SB-APPEND  f NEST-PATH$ SB-APPEND  s\" \n" SB-APPEND ;

\ seq/stage.f, which holds the stage n in FO-STAGE: of the same length at each stage, so main.f's choice of roots
\ follows the stage only through the record.
: WRITE-STAGE ( n -- ) {: n:n :}
   SB-RESET  s" 1234" n 1- 1 STR:SLICE SB-APPEND  s\"  constant FO-STAGE\n" SB-APPEND
   s" seq" AT-SEQ  s" stage.f" NEST-PATH$ SB$ FS:WRITE-ALL ;

\ seq/main.f, the same at each stage: each sequence's files, with FO-STAGE's roots for PART-LINK's, STALE's,
\ HIDDEN's, SEALED's, STORED's, RETIRED's and ORDER's, then a MAIN that runs each sequence's entry in turn.
\ Each sequence's names are its own, so no file of one depends on another's records. The STALE family loads
\ after the other sequences, since stale-def.f's global V, present only in some stages, would change a later
\ V's lookup, as root-set.f's; the probes' files and PRIMITIVE's, which retire engine words, load last.
: WRITE-SEQ-MAIN ( -- )
   SB-RESET
   s" seq" s" stage.f" SEQ-REQ
   s" pt-main.f" FIXTURE-REQ  s" zero-extent-main.f" FIXTURE-REQ  s" four-stores-main.f" FIXTURE-REQ
   s\" FO-STAGE 1 =  FO-STAGE 4 =  or [if]\n" SB-APPEND  s" parts-root-1.f" FIXTURE-REQ
   s\" [then]\nFO-STAGE 2 =  FO-STAGE 3 =  or [if]\n" SB-APPEND  s" parts-root-2.f" FIXTURE-REQ
   s\" [then]\n" SB-APPEND
   s" moved" s" main.f" SEQ-REQ  s" pfield" s" pf-main.f" SEQ-REQ  s" mutual" s" mt-main.f" SEQ-REQ
   s" laid-in" s" r.f" SEQ-REQ  s" laid-in" s" m.f" SEQ-REQ  s" vrec" s" vr-main.f" SEQ-REQ
   s" spelled" s" main.f" SEQ-REQ  s" folded" s" main.f" SEQ-REQ  s" packaged" s" main.f" SEQ-REQ
   s" scoped" s" main.f" SEQ-REQ  s" evaluated" s" main.f" SEQ-REQ  s" opened" s" main.f" SEQ-REQ
   s" public" s" main.f" SEQ-REQ  s" clash" s" main.f" SEQ-REQ  s" retire" s" main.f" SEQ-REQ
   s" same-name" s" main.f" SEQ-REQ  s" reads" s" main.f" SEQ-REQ
   s\" FO-STAGE 2 = [if]\n" SB-APPEND
   s" stale-alone.f" FIXTURE-REQ  s" hidden-alone.f" FIXTURE-REQ  s" sealed-alone.f" FIXTURE-REQ
   s" stored-alone.f" FIXTURE-REQ  s" retired-alone.f" FIXTURE-REQ  s" order-root-b.f" FIXTURE-REQ
   s\" [then]\nFO-STAGE 2 <> [if]\n" SB-APPEND
   s" stale-root.f" FIXTURE-REQ  s" hidden-root.f" FIXTURE-REQ  s" sealed-root.f" FIXTURE-REQ
   s" stored-root.f" FIXTURE-REQ  s" retired-root.f" FIXTURE-REQ  s" order-root-a.f" FIXTURE-REQ
   s\" [then]\n" SB-APPEND
   s" probe" s" main.f" SEQ-REQ  s" probe-zz" s" main.f" SEQ-REQ  s" probe-swl" s" main.f" SEQ-REQ
   s" probe-find" s" main.f" SEQ-REQ  s" primitive" s" main.f" SEQ-REQ
   s\" : MAIN ( -- ) FO-PT-MAIN FO-EXTENT-MAIN FO-FOUR-MAIN FO-PARTS-MAIN\n" SB-APPEND
   s\"    FO-MOVED-MAIN FO-PFIELD-MAIN FO-MUTUAL-MAIN FO-LAID-MAIN FO-VREC-MAIN FO-SPELLED-MAIN\n" SB-APPEND
   s\"    FO-FOLDED-MAIN FO-PACKAGED-MAIN FO-SCOPED-MAIN FO-EVALUATED-MAIN FO-OPENED-MAIN FO-PUBLIC-MAIN\n" SB-APPEND
   s\"    FO-CLASH-MAIN FO-RETIRE-MAIN FO-SAME-MAIN FO-READS-MAIN FO-PROBE-MAIN FO-PROBE-ZZ-MAIN\n" SB-APPEND
   s\"    FO-PROBE-SWL-MAIN FO-PROBE-FIND-MAIN FO-PRIMITIVE-MAIN ;\n" SB-APPEND
   s" seq" AT-SEQ  s" main.f" NEST-PATH$ SB$ FS:WRITE-ALL ;

\ What stage n's program prints, each sequence's lines in MAIN's order: a cold build's of that stage's files.
: SEQ-PRINTS ( n -- str ) {: n:n :}
   n 1 = {: first:bool :}
   SB-RESET
   s\" PT\n7\n0\n0\n92\n9\n5\n" SB-APPEND                                          \ PT, EXTENT, FOUR
   s\" 10\n20\n30\n40\n5\n1\n2\n3\n7\n9\n2\n6\n11\n13\n" SB-APPEND                  \ PART-LINK
   first if s\" 10\n1\n30\n40\n3\n4\n" else s\" 10\n2\n30\n40\n5\n6\n" then SB-APPEND    \ MOVED, PFIELD
   s\" 7\n( n n n n n n n n n n n -- ) \n7\n" SB-APPEND                             \ MUTUAL, LAID-IN, VREC
   first if s\" 24\n7\n11\n13\n8\n16\n8\n" else s\" 32\n7\n11\n13\n8\n24\n16\n" then SB-APPEND  \ SPELLED, FOLDED
   first if s\" 16\n24\n7\n11\n8\n12\n" else s\" 24\n32\n7\n11\n8\n12\n" then SB-APPEND        \ PACKAGED
   first if s\" 0\n0\n0\n0\n0\n\n1\n1\n" else s\" 0\n1\n1\n1\n1\n\n2\n2\n" then SB-APPEND    \ SCOPED, EVALUATED, OPENED
   s\" 8\n\n2\n2\n1\n" SB-APPEND                                                   \ PUBLIC, CLASH
   first if s\" 0\n" else s\" 1\n" then SB-APPEND                                  \ RETIRE
   s\" 20\n2\n10\n20\n105\n20\n2\n20\n10\n\n" SB-APPEND                            \ SAME
   first if s\" 49\n1\n-1\n-1\n-1\n0\n4\n0\n-1\n49\n49\n1\n0\n"                    \ READS
   else s\" 50\n2\n0\n-1\n0\n0\n4\n-1\n0\n50\n49\n1\n0\n" then SB-APPEND
   first if s\" 0\n\n1\n\n0\n\n0\n\n" else s\" 1\n\n0\n\n1\n\n1\n\n" then SB-APPEND    \ the four probes
   s\" 105\n" SB-APPEND                                                            \ PRIMITIVE
   SB$ ;

\ Stage n's warm build w of seq/main.f, after MARK: it prints what a cold build prints, rewrites only the
\ sequences' objects, and ref, a cold build of the same files, writes its program and map. False when w fails.
: SEQ-WARM ( CMD:command str str n -- CMD:command bool ) {: w:str ref:str n:n :}
   n WRITE-STAGE  F$ MARK
   w WHICH!  s" main.f" s" prog-seq" F$ false SEQ-BUILD 0= if false exit then
   s" prog-seq" n SEQ-PRINTS s" the program prints each sequence's lines" NEST-RUN
   OUTSIDE
   ref WHICH!  UNBUILD-R
   s" main.f" s" prog-seq-cold" R$ false SEQ-BUILD if
      s" the program has a cold build's bytes" LABEL  L$ s" prog-seq" L$ s" prog-seq-cold" SAME-FILE? TTRUE
      s" the map has a cold build's bytes" LABEL  L$ s" prog-seq.map" L$ s" prog-seq-cold.map" SAME-FILE? TTRUE
   then
   true ;

\ The sequences whose programs are stripped and whose warm builds end in success, built as one program, SEQ:
\ each sequence's files lie in its own directory of L's, or are test/fixtures/file-objects/'s, so one program
\ requires them all. SEQ builds it cold; stage n's edits are each sequence's next, and SEQn builds it warm in
\ the same out root, where REFn, a cold build of the same files, writes the program and map SEQn writes. A
\ sequence with fewer stages links unchanged in the later ones. FOUR guards a top level's stores into an
\ earlier file's data, among them the kernel's read, one deep in a zero buffer and one putting back the value a
\ file between them replaced: SEQ2 prints the four stores and writes REF2's program.
: SEQ-CASE ( CMD:command -- CMD:command )
   WRITE-MOVED WRITE-PFIELD WRITE-MUTUAL WRITE-LAID-IN WRITE-VREC WRITE-SPELLED WRITE-FOLDED WRITE-PACKAGED
   WRITE-SCOPED WRITE-EVALUATED WRITE-OPENED WRITE-PUBLIC WRITE-CLASH WRITE-RETIRE WRITE-SAME WRITE-READS
   WRITE-PROBES WRITE-PRIMITIVE  1 WRITE-STAGE WRITE-SEQ-MAIN
   s" SEQ" WHICH!  s" main.f" s" prog-seq" F$ false SEQ-BUILD 0= if exit then
   s" prog-seq" 1 SEQ-PRINTS s" the program prints each sequence's lines" NEST-RUN
   PT-COLD EXTENT-COLD PARTS-1 MOVED-COLD PFIELD-COLD MUTUAL-COLD LAID-COLD VREC-COLD SPELLED-COLD
   FOLDED-COLD PACKAGED-COLD SCOPED-COLD EVALUATED-COLD OPENED-COLD PUBLIC-COLD RETIRE-COLD SAME-COLD
   READS-COLD PROBE-COLD PRIMITIVE-COLD
   s" SEQ2" s" REF2" 2 SEQ-WARM 0= if exit then
   PT-WARM EXTENT-WARM CHECKED-ALONE ORDER-B PARTS-2 MOVED-WARM PFIELD-WARM MUTUAL-WARM LAID-WARM
   VREC-WARM SPELLED-WARM FOLDED-WARM PACKAGED-WARM SCOPED-WARM EVALUATED-WARM OPENED-WARM PUBLIC-WARM
   CLASH-WARM PRIMITIVE-WARM READS-WARM SAME-WARM
   s" SEQ3" s" REF3" 3 SEQ-WARM 0= if exit then
   CHECKED-AGAIN ORDER-A PARTS-3 RETIRE-AGAIN READS-AGAIN
   s" SEQ4" s" REF4" 4 SEQ-WARM 0= if exit then
   ORDER-AGAIN PARTS-4 ;

\ COPY, ADDR, CALL and BUILT, the sequences whose programs are images that keep hb's REPL, built as one image
\ as SEQ-CASE builds the others: SEQR cold, SEQR2 warm after each sequence's edit, and REFR cold of SEQR2's files.
\ COPY guards the copy words' steps an image keeps after their code: after W's steps change and its code does
\ not, SEQR2's image, which links hb's files, has REFR's bytes and prints X's 9.
\ ADDR guards a copy word's address steps: N@ is a copy word whose steps hold N's address; after p.f grows by a
\ cell, which moves N, SEQR2 links a.f and the image prints N's 7.
\ CALL guards a copy word's call steps: C is a copy word whose steps call K; after p.f moves K, SEQR2 links a.f
\ and the image prints B's 8.
\ BUILT guards a family a definer finds by spelling in a linked object's entry, which only a warm build leaves
\ unread: SEQR2 builds main.f's edit and prints 42, and its image, whose REPL keeps eatbox's entry, has REFR's bytes.
: SEQR-CASE ( CMD:command -- CMD:command )
   WRITE-COPY WRITE-ADDR WRITE-CALL WRITE-BUILT
   SB-RESET
   s" copy" s" main.f" SEQ-REQ  s" addr" s" main.f" SEQ-REQ  s" call" s" main.f" SEQ-REQ
   s" built" s" main.f" SEQ-REQ
   s\" : MAIN ( -- ) FO-COPY-MAIN FO-ADDR-MAIN FO-CALL-MAIN FO-BUILT-MAIN ;\n" SB-APPEND
   s" seq" AT-SEQ  s" repl.f" NEST-PATH$ SB$ FS:WRITE-ALL
   s" SEQR" WHICH!  s" repl.f" s" prog-seqr" F$ true SEQ-BUILD 0= if exit then
   s" prog-seqr" s\" 9\n7\n8\n41\n\n" s" the image prints each sequence's lines" NEST-RUN
   s" AD" WHICH!  ADDR-A KEEP  s" CL" WHICH!  CALL-A KEEP
   s" copy" AT-SEQ  s" 8" WRITE-COPY-W
   s" addr" AT-SEQ  s" variable P variable Q" WRITE-ADDR-P
   s" call" AT-SEQ  true WRITE-CALL-P
   s" built" AT-SEQ  true WRITE-EAT
   s" SEQR2" WHICH!  s" repl.f" s" prog-seqr" F$ true SEQ-BUILD 0= if exit then
   s" prog-seqr" s\" 9\n7\n8\n42\n\n" s" the image prints each sequence's lines" NEST-RUN
   s" AD2" WHICH!  s" the build links a.f" ADDR-A LINKED
   s" CL2" WHICH!  s" the build links a.f" CALL-A LINKED
   s" REFR" WHICH!  UNBUILD-R
   s" repl.f" s" prog-seqr-cold" R$ true SEQ-BUILD 0= if exit then
   s" the image has a cold build's bytes" LABEL  L$ s" prog-seqr" L$ s" prog-seqr-cold" SAME-FILE? TTRUE ;

\ Off elsewhere: only Linux lists the processes that wait for a lock.
HB-TARGET-LINUX? [if]
TYPED-VARIABLE LINE-SEEN bool           \ a line of /proc/locks holds the waiter WAITER? looks for

\ Whether the path is below hb's own target's directory, not that of CROSS-CASE's Wasm builds.
: HOST-BUILT? ( str -- bool )
   SB-RESET  s" /" SB-APPEND  RTARGET:HOST-TARGET RTARGET:PROFILE$ SB-APPEND  s" /end/" SB-APPEND
   SB$ STR:CONTAINS? ;

: END-SEEN ( str -- )
   {: p:str :}
   p s" /bare-main.f/" STR:CONTAINS?  p s" .f" STR:ENDS-WITH? and  p HOST-BUILT? and 0= if exit then
   1 TAIL-N +!  p STR:DATA FOUND p STR:LEN BYTE-COPY  p STR:LEN FOUND-U ! ;

: END-WALK ( -- ) ROOT ROOT-U @ >str ['] END-SEEN FS:WALK-FILES ;

\ Whether F's builds of bare-main.f for hb's target wrote one end file; FOUND$ is its path.
: END-FOUND? ( -- bool )
   F$ ROOT!  0 TAIL-N !  0 FOUND-U !  ['] END-WALK WALKED
   s" the build wrote one end file" LABEL  TAIL-N @ 1 T=
   TAIL-N @ 1 = ;

: END-DIR$ ( -- str )
   FOUND$ STR:DATA  FOUND-U @ FOUND$ FS:BASENAME STR:LEN - 1- >str ;

: INODE ( str -- n ) FS:PATH-IDENTITY nip ;

\ A line of /proc/locks: `1: -> FLOCK  ADVISORY  WRITE <pid> <major>:<minor>:<inode> 0 EOF`, the
\ arrow a waiter's.
: LOCK-LINE ( str n -- )
   {: line:str inode:n :}
   SB-RESET  s" :" SB-APPEND  inode FMT:SB-U  s"  0 EOF" SB-APPEND
   line s" -> FLOCK " STR:CONTAINS?  line SB$ STR:CONTAINS? and if true LINE-SEEN ! then ;

\ Whether a process waits for the lock on the file or directory of that inode.
: WAITER? ( n -- bool )
   {: inode:n :}
   false LINE-SEEN !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: s" /proc/locks" v FS:READ-FILE+ drop
      v VEC:BYTES STR:LF [: inode LOCK-LINE ;] STR:EACH-SPLIT ;]
   [: v VEC:DELETE ;] finally
   LINE-SEEN @ ;

\ True once a process waits for the inode's lock, false once the build has ended, reaped here.
: WAITS? ( pid n -- bool )
   {: build:pid inode:n :}
   begin
      inode WAITER? if true exit then
      build PROCESS:WAIT-PROBE if false exit then
      1 >MS TASK:SLEEP
   again ;

\ bare-main.f's build in F, started and not waited for: the case holds it between two of its steps.
: START-BARE ( -- pid )
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG  s" tools/hb-build.f" PROCESS:ARG  s" --" PROCESS:ARG
   s" test/fixtures/file-objects/bare-main.f" PROCESS:ARG
   s" -o" PROCESS:ARG  L$ s" prog-second" IN$ PROCESS:ARG
   s" HABU_OUT" F$ PROCESS:ENV
   PROCESS:SPAWN ;

\ The case is the first build: it holds the lock and writes the file once the second waits.
: SECOND-BUILD ( fd -- )
   {: dir:fd :}
   dir FS-LOCK:WAIT
   FOUND$ L$ s" end-held" IN$ FS:RENAME-FILE
   START-BARE {: build:pid :}
   build END-DIR$ INODE WAITS? {: waits:bool :}
   s" a second build waits for the first" LABEL  waits TTRUE
   waits 0= if exit then
   L$ s" end-held" IN$ FOUND$ FS:RENAME-FILE
   FOUND$ INODE {: first:n :}
   dir FS-LOCK:RELEASE
   s" the second build exits 0" LABEL
   build PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   s" the second build leaves the first's end file" LABEL  FOUND$ INODE first T= ;

\ Guards two builds of one program started together: the second replacing the end file the first
\ wrote and is reading ends the first, rejected as changed while it was read.
: END-CASE ( CMD:command -- CMD:command )
   s" END" WHICH!  s" test/fixtures/file-objects/bare-main.f" FIXTURE-BUILD 0= if exit then
   END-FOUND? 0= if exit then
   END-DIR$ FS-LOCK:OPEN-DIR {: dir:fd :}
   [: dir SECOND-BUILD ;] [: dir FD>N OS-FILE:CLOSE ;] finally ;
[then]
HB-TARGET-LINUX? 0= [if]
: END-CASE ( CMD:command -- CMD:command ) ;
[then]

: CHECKS ( -- )
   [: COLD ;] CMD:WITH-COMMAND
   CHECK-COLD
   [: WARM-A WARM-CUT WARM-FLIP WARM-B SEQ-CASE SEQR-CASE WARM-E LOG-CASE RECORD-CASE ZERO-CASE PATH-CASE
      PIECE-CASE SEAL-CASE SQUAT-CASE SPAWN-REPL-CASE CAUGHT-CASE
      CAUGHT-PASSED-CASE CAUGHT-LOAD-CASE CAUGHT-NONE-CASE DEFINE-CASE CAUGHT-AGAIN-CASE CTOR-CASE PARSES-CASE EXPORT-CASE
      NEST-CASE KEPT-CASE HB-RETIRE-CASE CLAUSE-CASE DERIVED-CASE ARENA-CASE
      DIVISOR-CASE ROUTE-CASE CALLS-CASE FOLDED-TOP-CASE CAST-CASE CROSS-CASE END-CASE ;]
   CMD:WITH-COMMAND ;


: REMOVE-A ( -- ) A$ FS:REMOVE-TREE ;
: REMOVE-B ( -- ) B$ FS:REMOVE-TREE ;
: REMOVE-C ( -- ) C$ FS:REMOVE-TREE ;
: REMOVE-D ( -- ) D$ FS:REMOVE-TREE ;
: REMOVE-E ( -- ) E$ FS:REMOVE-TREE ;
: REMOVE-L ( -- ) L$ FS:REMOVE-TREE ;

: WITH-L ( -- )
   s" habu-file-objects-l" FS:MKTEMP-DIR {: l:str :}
   l STR:DATA OUT-L l STR:LEN BYTE-COPY  l STR:LEN OUT-L-U !
   L$ s" out" OUT-F FS:JOIN-PATH OUT-F-U !
   L$ s" ref" OUT-R FS:JOIN-PATH OUT-R-U !
   L$ GE-WARM-ROOT  F$ GE-WARM-ROOT
   L$ s" seq" IN$ FS:MAKE-DIR  L$ s" tmp-seq" IN$ FS:MAKE-DIR
   L$ s" kernel" IN$ HB-BUILD-CORE:KERNEL$ FS:WRITE-ALL
   ['] CHECKS ['] REMOVE-L finally ;

: WITH-E ( -- )
   s" habu-file-objects-e" FS:MKTEMP-DIR {: e:str :}
   e STR:DATA OUT-E e STR:LEN BYTE-COPY  e STR:LEN OUT-E-U !
   ['] WITH-L ['] REMOVE-E finally ;

: WITH-D ( -- )
   s" habu-file-objects-d" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA OUT-D d STR:LEN BYTE-COPY  d STR:LEN OUT-D-U !
   ['] WITH-E ['] REMOVE-D finally ;

: WITH-C ( -- )
   s" habu-file-objects-c" FS:MKTEMP-DIR {: c:str :}
   c STR:DATA OUT-C c STR:LEN BYTE-COPY  c STR:LEN OUT-C-U !
   ['] WITH-D ['] REMOVE-C finally ;

: WITH-B ( -- )
   s" habu-file-objects-b" FS:MKTEMP-DIR {: b:str :}
   b STR:DATA OUT-B b STR:LEN BYTE-COPY  b STR:LEN OUT-B-U !
   ['] WITH-C ['] REMOVE-B finally ;

\ Every tail starts unkept, so a label on a tail no KEEP ran fails.
: UNKEPT ( -- ) TAILS 0 ?do -1 i KEPT-SIZE ! loop ;

public

\ Builds A to E link the stripped kernel object this process builds once and BUILD passes in a file, so
\ their out roots hold only the files' objects.
: RUN ( -- )
   T-RESET  UNKEPT
   false RTARGET:HOST-TARGET HB-BUILD-CORE:KERNEL-BUILD
   s" habu-file-objects-a" FS:MKTEMP-DIR {: a:str :}
   a STR:DATA OUT-A a STR:LEN BYTE-COPY  a STR:LEN OUT-A-U !
   ['] WITH-B ['] REMOVE-A finally
   T-REPORT ;

;package

FILE-OBJECTS-TEST:RUN
