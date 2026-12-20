\ program-id-test.f - hb-build stamps a program's PROGRAM-ID
\ (src/lib/program-id.f). A program under the temp root, outside the checkout,
\ in app/ and its sibling lib/, prints its FINGERPRINT and VERSION; it is built
\ without --program-version, with versions (two images of one out root, a warm
\ rebuild, escaped bytes, the longest), from its tree moved, and with a source
\ byte changed. hb-build is a CLI, so each build is a process of its own.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/program-id.f
require src/lib/time.f

package PROGRAM-ID-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: TMP      variable TMP-U
PATH-CAP BUFFER: DIR      variable DIR-U    \ the program's app/ directory
PATH-CAP BUFFER: SRC      variable SRC-U
PATH-CAP BUFFER: OUT      variable OUT-U
PATH-CAP BUFFER: OTHER    variable OTHER-U
PATH-CAP BUFFER: OUTR     variable OUTR-U   \ VERSIONS' out root; 0 bytes for the suite's
PATH-CAP BUFFER: LAST     variable LAST-U   \ the last end file ENDS found
PATH-CAP BUFFER: ABC      variable ABC-U    \ the abc build's end file
variable ENDS-N                             \ the end files ENDS counted
create FIRST 64 allot                       \ the first build's fingerprint
PROGRAM-ID:VERSION-CAP 1+ constant LONG-U
create LONG LONG-U allot

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SRC$ ( -- str ) SRC SRC-U @ >str ;
: OUT$ ( -- str ) OUT OUT-U @ >str ;
: OTHER$ ( -- str ) OTHER OTHER-U @ >str ;
: FIRST$ ( -- str ) FIRST 64 >str ;

\ DIR names <tree>/app under the root, SRC its prog.f and OUT its prog.
: PATHS ( str -- ) {: tree:str :}
   ROOT$ tree OTHER FS:JOIN-PATH OTHER-U !
   OTHER$ s" app" DIR FS:JOIN-PATH DIR-U !
   DIR$ s" prog.f" SRC FS:JOIN-PATH SRC-U !
   DIR$ s" prog" OUT FS:JOIN-PATH OUT-U ! ;

\ OUT names the image of that name in DIR.
: OUT! ( str -- ) {: name:str :}
   DIR$ name OUT FS:JOIN-PATH OUT-U ! ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" program-id: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

: RUN ( CMD:command str -- CMD:command n ) {: path:str :}
   s" TMPDIR" TMP TMP-U @ >str CMD:ENV+
   OUTR-U @ 0<> if s" HABU_OUT" OUTR OUTR-U @ >str CMD:ENV+ then
   path TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: HB-BUILD ( CMD:command -- CMD:command )
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+ ;

\ hb-build of SRC to OUT, with --program-version when the text is not empty.
: BUILD ( CMD:command str -- CMD:command n ) {: ver:str :}
   HB-BUILD
   ver STR:LEN 0 > if s" --program-version" CMD:ARG+  ver CMD:ARG+ then
   SRC$ CMD:ARG+  s" -o" CMD:ARG+  OUT$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ RUN ;

\ OUT run: its FINGERPRINT and VERSION lines, empty when it printed fewer
\ bytes than the fingerprint's line.
: PRINTED ( CMD:command -- CMD:command str str )
   CMD:RESET  OUT$ RUN {: ran:n :}
   ran 0<> if ran SHOW then
   CMD:OUT$ {: out:str :}
   out STR:LEN 66 < if out STR:DATA 0 >str out STR:DATA 0 >str exit then
   out STR:DATA 64 >str
   out STR:DATA 65 + out STR:LEN 66 - >str ;

\ OUT built with the version and run.
: BUILT ( CMD:command str -- CMD:command str str ) {: ver:str :}
   ver BUILD {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=
   PRINTED ;

: HEX-DIGIT? ( n -- bool ) {: c:n :}
   c [char] 0 >= c [char] 9 <= and  c [char] a >= c [char] f <= and or ;

: HEX? ( str -- bool ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ HEX-DIGIT? 0= if unloop false exit then
   loop true ;

\ <tree>/lib/part.f, whose comment's last byte is the mark.
: PART! ( str -- ) {: mark:str :}
   DIR$ s" ../lib/part.f" OTHER FS:JOIN-PATH OTHER-U !
   OTHER$ s\" \\ part " FS:ATOMIC-WRITE-FILE
   OTHER$ mark FS:APPEND-FILE
   OTHER$ s\" \nrequire src/lib/program-id.f\npackage PART\npublic\n" FS:APPEND-FILE
   OTHER$ s\" : SHOW ( -- )\n   PROGRAM-ID:FINGERPRINT type cr\n" FS:APPEND-FILE
   OTHER$ s\"    PROGRAM-ID:VERSION type cr ;\n;package\n" FS:APPEND-FILE ;

: WRITE-PROGRAM ( -- )
   s" p" PATHS
   DIR$ FS:MAKE-DIRS
   OTHER$ s" lib" OTHER FS:JOIN-PATH OTHER-U !  OTHER$ FS:MAKE-DIRS
   SRC$ s\" require ../lib/part.f\n: MAIN ( -- ) PART:SHOW ;\n" FS:ATOMIC-WRITE-FILE
   s" x" PART! ;

: UNSTAMPED ( CMD:command -- CMD:command )
   s" without --program-version: a 64-hex FINGERPRINT, an empty VERSION" T-LABEL
   s" p" PATHS  s" " BUILT {: fp:str ver:str :}
   fp STR:LEN 64 T=  fp HEX? TTRUE  ver s" " T$=
   fp STR:DATA FIRST fp STR:LEN BYTE-COPY ;

\ A program end file the walk finds counts; LAST keeps the last one's path.
: END-SEEN ( str -- ) {: p:str :}
   p FS:BASENAME s" program-" STR:STARTS-WITH? 0= if exit then
   p s" .f" STR:ENDS-WITH? 0= if exit then
   1 ENDS-N +!
   p STR:DATA LAST p STR:LEN BYTE-COPY  p STR:LEN LAST-U ! ;

\ The program end files under VERSIONS' out root.
: ENDS ( -- n )
   0 ENDS-N !  OUTR OUTR-U @ >str [: END-SEEN ;] FS:WALK-FILES  ENDS-N @ ;

\ The change time of the file at the path.
: CHANGED ( str -- n n ) FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :} cs cns ;

\ Two versions built from one source into one out root keep separate end files, and each image prints its own version.
: VERSIONS ( CMD:command -- CMD:command )
   ROOT$ s" out" OUTR FS:JOIN-PATH OUTR-U !
   s" --program-version is VERSION and leaves FINGERPRINT" T-LABEL
   s" p" PATHS  s" prog-abc" OUT!
   s" 0.3.0+abc" BUILT {: fp:str ver:str :}
   ver s" 0.3.0+abc" T$=  fp FIRST$ T$=
   s" the out root holds one end file" T-LABEL  ENDS 1 T=
   LAST ABC LAST-U @ BYTE-COPY  LAST-U @ ABC-U !
   ABC ABC-U @ >str {: abc:str :}  abc CHANGED {: s1:n ns1:n :}
   s" a build with another version reads the new one" T-LABEL
   s" prog-def" OUT!  s" 0.3.0+def" BUILT {: fp2:str ver2:str :}
   ver2 s" 0.3.0+def" T$=
   s" the out root holds two end files" T-LABEL  ENDS 2 T=
   s" a warm build with the same version reads it again" T-LABEL
   s" 0.3.0+def" BUILT {: fp3:str ver3:str :}
   ver3 s" 0.3.0+def" T$=
   s" the warm build adds no end file" T-LABEL  ENDS 2 T=
   s" and leaves the abc build's unchanged" T-LABEL
   abc FS:FILE? TTRUE  abc CHANGED {: s2:n ns2:n :}  s2 s1 T=  ns2 ns1 T=
   s" the first image keeps its own version" T-LABEL
   s" prog-abc" OUT!  PRINTED {: fp4:str ver4:str :}
   ver4 s" 0.3.0+abc" T$=
   0 OUTR-U ! ;

: ESCAPED ( CMD:command -- CMD:command )
   s\" a version with \", \\ and a byte past 0x7f reads back whole" T-LABEL
   s" prog" OUT!  s\" 0.3.0+\x22q\x5c\xc3\xa9" BUILT {: fp:str ver:str :}
   ver s\" 0.3.0+\x22q\x5c\xc3\xa9" T$=
   LONG-U 0 ?do [char] v LONG i + c! loop
   s" a version of PROGRAM-ID:VERSION-CAP bytes reads back whole" T-LABEL
   LONG LONG-U 1- >str BUILT {: fp2:str ver2:str :}
   ver2 LONG LONG-U 1- >str T$= ;

\ PROGRAM-PATH names lib/part.f from app/ through their shared parent.
: MOVED ( CMD:command -- CMD:command )
   ROOT$ s" p" OTHER FS:JOIN-PATH OTHER-U !
   ROOT$ s" q" DIR FS:JOIN-PATH DIR-U !
   OTHER$ DIR$ FS:RENAME-FILE
   s" the program's tree moved whole keeps FINGERPRINT" T-LABEL
   s" q" PATHS  s" " BUILT {: fp:str ver:str :}
   fp FIRST$ T$=
   s" y" PART!
   s" a changed source byte changes FINGERPRINT" T-LABEL
   s" " BUILT {: fp2:str ver2:str :}
   fp2 STR:LEN 64 T=  fp2 FIRST$ STR:= TFALSE ;

: TOO-LONG ( CMD:command -- CMD:command )
   s" a version longer than PROGRAM-ID:VERSION-CAP is rejected" T-LABEL
   LONG LONG-U >str BUILD {: rc:n :}
   rc EXIT-STATUS:USAGE <> if rc SHOW then
   rc EXIT-STATUS:USAGE T=
   CMD:ERR$ s" E-BUILD-USAGE" STR:CONTAINS? TTRUE
   CMD:ERR$ s" `--program-version` is " STR:CONTAINS? TTRUE ;

: ENGINE-VERSION ( CMD:command -- CMD:command )
   s" --engine with --program-version is rejected" T-LABEL
   HB-BUILD  s" --engine" CMD:ARG+  s" --program-version" CMD:ARG+  s" 1" CMD:ARG+
   s" -o" CMD:ARG+  OUT$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ RUN {: rc:n :}
   rc EXIT-STATUS:USAGE <> if rc SHOW then
   rc EXIT-STATUS:USAGE T=
   CMD:ERR$ s" E-BUILD-USAGE" STR:CONTAINS? TTRUE
   CMD:ERR$ s" `--engine` builds hb, so it takes no `--program-version`" STR:CONTAINS? TTRUE ;

: ENGINE-REPL ( CMD:command -- CMD:command )
   s" --engine with --repl is rejected" T-LABEL
   HB-BUILD  s" --engine" CMD:ARG+  s" --repl" CMD:ARG+
   s" -o" CMD:ARG+  OUT$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ RUN {: rc:n :}
   rc EXIT-STATUS:USAGE <> if rc SHOW then
   rc EXIT-STATUS:USAGE T=
   CMD:ERR$ s" `--engine` builds hb, so it takes no `--repl`" STR:CONTAINS? TTRUE ;

: CASES ( CMD:command -- CMD:command )
   UNSTAMPED VERSIONS ESCAPED MOVED TOO-LONG ENGINE-VERSION ENGINE-REPL ;

: CHECKS ( -- )
   ROOT$ s" tmp" TMP FS:JOIN-PATH TMP-U !
   TMP TMP-U @ >str FS:MAKE-DIRS
   WRITE-PROGRAM
   [: CASES ;] CMD:WITH-COMMAND ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN-ALL ( -- )
   T-RESET
   s" habu-program-id" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

PROGRAM-ID-TEST:RUN-ALL
