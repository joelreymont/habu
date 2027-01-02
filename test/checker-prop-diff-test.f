\ checker-prop-diff-test.f - the differential harness
\ test/checker-prop-diff.f, package CHECKER-PROP-DIFF-TEST.
\ The harness is spawned: it reads argv. Fake engines are `#!`
\ commands that write a sidecar line to stderr, so a non-JSON
\ line, a textual difference, a path spelling and an exit status
\ can be set without a second Habu build.
\
\ SAME: two engines that write the same non-JSON line leave the
\ harness at 0 mismatches. DIFF: a real textual difference is a
\ mismatch. PATH: two trees' absolute paths in a non-JSON line
\ are not a difference. RC: exit statuses still compare.
\ PROP draws the non-JSON lines.
\
\ Run: bin/hb --load test/checker-prop-diff-test.f

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/test/assert.f
require src/lib/property.f

package CHECKER-PROP-DIFF-TEST

private

16 constant CASES

PATH-CAP BUFFER: ROOT
variable ROOT-U
PATH-CAP BUFFER: JOIN
PATH-CAP BUFFER: HB
variable HB-U
PATH-CAP BUFFER: HARNESS
variable HARNESS-U
PATH-CAP BUFFER: SIDE-A
PATH-CAP BUFFER: SIDE-B
PATH-CAP BUFFER: SIDE-C

TYPED-VARIABLE SAME-CFG PROP:config
TYPED-VARIABLE DIFF-CFG PROP:config
TYPED-VARIABLE TEXT-VEC ^VEC:vector<u8>

variable HOLD-RC
variable HOLD-OK

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: HB$ ( -- str ) HB HB-U @ >str ;
: HARNESS$ ( -- str ) HARNESS HARNESS-U @ >str ;

: KEEP ( str ^u8 ^n -- ) {: s:str dst:^ u:^ :}
   s STR:LEN PATH-CAP > if E-STR-CAPACITY throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN u ! ;

: TEXT ( -- ^VEC:vector<u8> )
   TEXT-VEC @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TEXT-VEC !
   then
   TEXT-VEC @ ;

: TEXT$ ( -- str ) TEXT VEC:BYTES ;

: AT$ ( str -- str ) {: name:str :}
   ROOT$ name JOIN FS:JOIN-PATH {: u:n :}
   JOIN u >str ;

: TEXT-NL ( -- )
   10 >U8 TEXT VEC:PUSH c! ;

: WRITE-AT ( str -- ) {: name:str :}
   name AT$ TEXT$ FS:WRITE-ALL ;

: Q+ ( -- )
   34 >U8 TEXT VEC:PUSH c! ;

: WRITE-SIDE ( str str -- ) {: name:str body:str :}
   name AT$ body FS:WRITE-ALL ;

\ A `#!` engine: write ERR to stderr, then exit 1 unless RC is 0.
: ENGINE-TEXT ( str str -- ) {: err:str rc:str :}
   TEXT 0 VEC:RESIZE
   s" #!" TEXT VEC:APPEND  HB$ TEXT VEC:APPEND  TEXT-NL
   s" require src/lib/fs.f" TEXT VEC:APPEND  TEXT-NL
   s" require src/lib/fd.f" TEXT VEC:APPEND  TEXT-NL
   s" require src/lib/heap.f" TEXT VEC:APPEND  TEXT-NL
   s" require src/lib/vector.f" TEXT VEC:APPEND  TEXT-NL
   s" package FAKE-ENG" TEXT VEC:APPEND  TEXT-NL
   s" TYPED-VARIABLE BUF ^VEC:vector<u8>" TEXT VEC:APPEND  TEXT-NL
   s" : BUF^ ( -- ^VEC:vector<u8> )" TEXT VEC:APPEND  TEXT-NL
   s"    BUF @ NULL-PTR = if" TEXT VEC:APPEND  TEXT-NL
   s"       HEAP:ALLOCATOR 0 [type] u8 VEC:NEW BUF !" TEXT VEC:APPEND
   TEXT-NL
   s"    then BUF @ ;" TEXT VEC:APPEND  TEXT-NL
   s" : MAIN ( -- )" TEXT VEC:APPEND  TEXT-NL
   s"    BUF^ 0 VEC:RESIZE" TEXT VEC:APPEND  TEXT-NL
   s"    s" TEXT VEC:APPEND  Q+
   s"  " TEXT VEC:APPEND  err TEXT VEC:APPEND  Q+
   s"  BUF^ FS:READ-FILE+ drop" TEXT VEC:APPEND  TEXT-NL
   s"    FD:STDERR BUF^ VEC:BYTES FD:WRITE-FULL" TEXT VEC:APPEND
   TEXT-NL
   s"    BUF^ 0 VEC:RESIZE" TEXT VEC:APPEND  TEXT-NL
   s"    s" TEXT VEC:APPEND  Q+
   s"  " TEXT VEC:APPEND  rc TEXT VEC:APPEND  Q+
   s"  BUF^ FS:READ-FILE+ drop" TEXT VEC:APPEND  TEXT-NL
   s"    BUF^ VEC:BYTES s" TEXT VEC:APPEND  Q+
   s"  0" TEXT VEC:APPEND  Q+
   s"  STR:= 0= if" TEXT VEC:APPEND  TEXT-NL
   s"       s" TEXT VEC:APPEND  Q+
   s"  fake-engine" TEXT VEC:APPEND  Q+
   s"  1 die" TEXT VEC:APPEND  TEXT-NL
   s"    then ;" TEXT VEC:APPEND  TEXT-NL
   s" MAIN" TEXT VEC:APPEND  TEXT-NL
   s" ;package" TEXT VEC:APPEND  TEXT-NL ;

: SIDE$ ( str ^u8 -- str ) {: name:str dst:^ :}
   ROOT$ name dst FS:JOIN-PATH {: u:n :}
   dst u >str ;

: PLACE-ENGINE ( str str str -- ) {: name:str err:str rc:str :}
   err SIDE-A SIDE$ {: errp:str :}
   rc SIDE-B SIDE$ {: rcp:str :}
   errp rcp ENGINE-TEXT
   name WRITE-AT
   name AT$ FS:CHMOD-X ;

: NL+ ( str -- ) {: s:str :}
   TEXT 0 VEC:RESIZE
   s TEXT VEC:APPEND
   TEXT-NL ;

: PREP-SAME ( str -- ) {: line:str :}
   line NL+  s" a.err" WRITE-AT
   line NL+  s" b.err" WRITE-AT
   s" a.rc" s" 0" WRITE-SIDE
   s" b.rc" s" 0" WRITE-SIDE ;

: PREP-DIFF ( str str -- ) {: a:str b:str :}
   a NL+  s" a.err" WRITE-AT
   b NL+  s" b.err" WRITE-AT
   s" a.rc" s" 0" WRITE-SIDE
   s" b.rc" s" 0" WRITE-SIDE ;

: RUN ( CMD:command -- CMD:command n )
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: DIFF ( CMD:command bool -- CMD:command n ) {: trees:bool :}
   CMD:RESET
   s" --load" CMD:ARG+
   HARNESS$ CMD:ARG+
   s" --" CMD:ARG+
   s" eng-a" AT$ CMD:ARG+
   s" eng-b" AT$ CMD:ARG+
   s" corpus" AT$ CMD:ARG+
   trees if
      s" base" AT$ CMD:ARG+
      s" cand" AT$ CMD:ARG+
   then
   RUN ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" checker-prop-diff-test: harness rc " type rc FMT:.INT cr
   s" stdout:" type cr CMD:OUT$ type
   s" stderr:" type cr CMD:ERR$ type ;

: CRASHED? ( CMD:command -- CMD:command bool )
   CMD:ERR$ {: err:str :}
   err s" E-JSON-READ-MALFORMED" STR:CONTAINS? {: e:bool :}
   CMD:OUT$ {: out:str :}
   out s" E-JSON-READ-MALFORMED" STR:CONTAINS? e or ;

: SAME-RUN ( CMD:command -- CMD:command )
   false DIFF {: rc:n :}
   rc HOLD-RC !
   rc 0<> if rc SHOW then
   CRASHED? 0= TTRUE
   rc 0 T=
   CMD:OUT$ s" 0 mismatches" STR:CONTAINS? TTRUE ;

: DIFF-RUN ( CMD:command -- CMD:command )
   false DIFF {: rc:n :}
   rc HOLD-RC !
   rc 1 <> if rc SHOW then
   CRASHED? 0= TTRUE
   rc EXIT-STATUS:FAILURE T=
   CMD:OUT$ {: out:str :}
   out s" mismatches" STR:CONTAINS? TTRUE
   out s" normalised output differs" STR:CONTAINS?
   out s" exit status differs" STR:CONTAINS? or TTRUE ;

: TREE-FILE ( str str -- ) {: tree:str rel:str :}
   tree SIDE-A SIDE$ rel SIDE-C FS:JOIN-PATH {: u:n :}
   SIDE-C u >str s" : NOTE ( -- ) ;" FS:WRITE-ALL ;

: MAKE-SUB ( str str -- ) {: name:str sub:str :}
   name SIDE-A SIDE$ sub SIDE-C FS:JOIN-PATH {: u:n :}
   SIDE-C u >str FS:MAKE-DIRS ;

: MAKE-TREE ( str -- ) {: name:str :}
   name AT$ FS:MAKE-DIRS
   name s" src" MAKE-SUB
   name s" test" MAKE-SUB
   name s" tools" MAKE-SUB ;

: PATH-LINES ( -- )
   TEXT 0 VEC:RESIZE
   s" missing " TEXT VEC:APPEND
   s" base" AT$ TEXT VEC:APPEND
   s" /src/note.f" TEXT VEC:APPEND
   TEXT-NL
   s" a.err" WRITE-AT
   TEXT 0 VEC:RESIZE
   s" missing " TEXT VEC:APPEND
   s" cand" AT$ TEXT VEC:APPEND
   s" /src/note.f" TEXT VEC:APPEND
   TEXT-NL
   s" b.err" WRITE-AT
   s" a.rc" s" 0" WRITE-SIDE
   s" b.rc" s" 0" WRITE-SIDE ;

: PATH-RUN ( CMD:command -- CMD:command )
   s" corpus/src__note.f" AT$ s" : NOTE ( -- ) ;" FS:WRITE-ALL
   s" corpus/src__new.f" AT$ s" : NEW ( -- ) ;" FS:WRITE-ALL
   PATH-LINES
   true DIFF {: rc:n :}
   rc 0<> if rc SHOW then
   CRASHED? 0= TTRUE
   rc 0 T=
   CMD:OUT$ s" 0 mismatches" STR:CONTAINS? TTRUE ;

: NEW-RUN ( CMD:command -- CMD:command )
   s" note: same" PREP-SAME
   true DIFF {: rc:n :}
   rc 0<> if rc SHOW then
   CRASHED? 0= TTRUE
   rc 0 T=
   CMD:OUT$ s" new, not compared" STR:CONTAINS? TTRUE ;

: GEN-LINE ( -- )
   PROP:BUF-RESET
   s" note: " PROP:BUF+
   12 PROP:RND% 1+ {: n:n :}
   n 0 ?do
      32 126 PROP:BETWEEN PROP:BUF-C+
   loop ;

: LINE$ ( -- str ) PROP:BUF$ ;

PATH-CAP BUFFER: HELD-A
variable HELD-A-U
PATH-CAP BUFFER: HELD-B
variable HELD-B-U

: HELD-A$ ( -- str ) HELD-A HELD-A-U @ >str ;
: HELD-B$ ( -- str ) HELD-B HELD-B-U @ >str ;

: HOLD-LINE ( str ^u8 ^n -- ) KEEP ;

: SAME-PROP-RUN ( CMD:command -- CMD:command )
   false DIFF HOLD-RC !
   CRASHED? if
      0 HOLD-OK !
   else
      CMD:OUT$ {: out:str :}
      HOLD-RC @ 0= out s" 0 mismatches" STR:CONTAINS? and
      HOLD-OK !
   then ;

: DIFF-PROP-RUN ( CMD:command -- CMD:command )
   false DIFF HOLD-RC !
   CRASHED? if
      0 HOLD-OK !
   else
      CMD:OUT$ {: out:str :}
      HOLD-RC @ EXIT-STATUS:FAILURE =
      out s" normalised output differs" STR:CONTAINS? and
      HOLD-OK !
   then ;

: SAME-PROP? ( -- bool )
   GEN-LINE  LINE$ PROP:NOTE
   LINE$ PREP-SAME
   0 HOLD-OK !
   [: SAME-PROP-RUN ;] CMD:WITH-COMMAND
   HOLD-OK @ if true exit then
   s" same non-JSON line crashed or mismatched" PROP:FAIL ;

: DIFF-PROP? ( -- bool )
   GEN-LINE  LINE$ HELD-A HELD-A-U HOLD-LINE
   HELD-A$ PROP:NOTE
   GEN-LINE
   HELD-A$ LINE$ STR:= if
      HELD-A$ s" note: other" PREP-DIFF
   else
      HELD-A$ LINE$ PREP-DIFF
   then
   0 HOLD-OK !
   [: DIFF-PROP-RUN ;] CMD:WITH-COMMAND
   HOLD-OK @ if true exit then
   s" textual difference was not reported" PROP:FAIL ;

: FIXED ( CMD:command -- CMD:command )
   s" a non-JSON line does not crash the harness" T-LABEL
   s" test: failures" PREP-SAME
   SAME-RUN
   s" usage: checker-prop-diff ENGINE-A ENGINE-B DIR" PREP-SAME
   SAME-RUN
   s" error[E-STACK-UNDERFLOW]: need a value" PREP-SAME
   SAME-RUN
   s" a real textual difference is a mismatch" T-LABEL
   s" test: failures" s" test: other" PREP-DIFF
   DIFF-RUN
   s" exit statuses still compare" T-LABEL
   s" note: same" PREP-SAME
   s" b.rc" s" 1" WRITE-SIDE
   DIFF-RUN
   s" tree paths in a non-JSON line are not a difference" T-LABEL
   PATH-RUN
   s" a path only the candidate holds is not compared" T-LABEL
   NEW-RUN ;

: SETUP ( -- )
   ENGINE-CANDIDATE:PATH$ HB HB-U KEEP
   SOURCE-ROOT:CWD$ s" test/checker-prop-diff.f" HARNESS FS:JOIN-PATH
   HARNESS-U !
   s" corpus" AT$ FS:MAKE-DIRS
   s" corpus/case.f" AT$ s" : MAIN ( -- ) ; MAIN" FS:WRITE-ALL
   s" base" MAKE-TREE
   s" cand" MAKE-TREE
   s" base" s" src/note.f" TREE-FILE
   s" cand" s" src/note.f" TREE-FILE
   s" cand" s" src/new.f" TREE-FILE
   s" eng-a" s" a.err" s" a.rc" PLACE-ENGINE
   s" eng-b" s" b.err" s" b.rc" PLACE-ENGINE ;

: GO ( -- )
   SETUP
   CASES SAME-CFG PROP-CONFIG:COUNT !
   1 SAME-CFG PROP-CONFIG:SEED !
   CASES DIFF-CFG PROP-CONFIG:COUNT !
   2 DIFF-CFG PROP-CONFIG:SEED !
   [: FIXED ;] CMD:WITH-COMMAND
   s" corpus/src__note.f" AT$ FS:REMOVE-FILE
   s" corpus/src__new.f" AT$ FS:REMOVE-FILE
   s" PROP: same non-JSON lines agree" T-LABEL
   SAME-CFG [: SAME-PROP? ;] PROP:CHECK TTRUE
   s" PROP: different non-JSON lines mismatch" T-LABEL
   DIFF-CFG [: DIFF-PROP? ;] PROP:CHECK TTRUE ;

: CLEAN ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: MAIN ( -- )
   T-RESET
   s" habu-checker-prop-diff" FS:MKTEMP-DIR {: d:str :}
   d ROOT ROOT-U KEEP
   ['] GO ['] CLEAN finally
   T-REPORT ;

;package

CHECKER-PROP-DIFF-TEST:MAIN
