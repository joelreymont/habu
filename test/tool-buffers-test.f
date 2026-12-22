\ tool-buffers-test.f - the tools' buffers hold what they are given. zed-run,
\ spawned on test/fixtures/zed-run-long.f, keeps a scratch path and destination
\ past a kilobyte and runs a command past four; hb-build of a program whose
\ bundle holds 20 texts of 240-byte names places every text. zed-run and
\ hb-build read their environment and argv, so each is a process.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/compiler/target/model.f

package TOOL-BUFFERS-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: TMP      variable TMP-U
PATH-CAP BUFFER: JOINED
PATH-CAP BUFFER: JOINED-2
PATH-CAP BUFFER: TDIR                       \ the bundle's directory for the host
PATH-CAP BUFFER: LDIR                       \ its LICENSES/
1100 constant HOST-U
create HOST HOST-U allot                    \ a ZED_HOST past a kilobyte
240 constant NAME-U
create NAME NAME-U allot                    \ a bundle text's name
variable PLACED                             \ the texts the build placed

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: TMP$ ( -- str ) TMP TMP-U @ >str ;

\ The path of name under the test's directory, in JOINED.
: AT$ ( str -- str ) {: s:str :}
   ROOT$ s JOINED FS:JOIN-PATH {: u:n :}
   JOINED u >str ;

\ dir/name, in JOINED-2.
: IN$ ( str str -- str ) JOINED-2 FS:JOIN-PATH {: u:n :} JOINED-2 u >str ;

: FILL ( ^u8 n u8 -- ) {: at:^ u:n c:u8 :}
   u 0 ?do c at i + c! loop ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" tool-buffers: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

: RUN ( CMD:command -- CMD:command n )
   s" TMPDIR" TMP$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: ZED ( CMD:command -- CMD:command )
   s" zed-run keeps a scratch path and destination past a kilobyte, a command past four" T-LABEL
   HOST HOST-U [char] h FILL
   CMD:RESET
   s" --load" CMD:ARG+  s" test/fixtures/zed-run-long.f" CMD:ARG+
   s" ZED_HOST" HOST HOST-U >str CMD:ENV+
   s" ZED_SSH" s" /bin/echo" CMD:ENV+
   s" ZED_SCP" s" /usr/bin/true" CMD:ENV+
   RUN {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=
   CMD:OUT$ s" -o BatchMode=yes -o ConnectTimeout=10 " STR:STARTS-WITH? TTRUE
   CMD:OUT$ HOST HOST-U >str STR:CONTAINS? TTRUE
   CMD:OUT$ s\" \nrun 0\n" STR:CONTAINS? TTRUE ;

: TARGET$ ( -- str ) RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME ;

\ NAME holds the text name `tool-buffers-<n>` padded with x to NAME-U bytes.
: NAME! ( n -- ) {: k:n :}
   NAME NAME-U [char] x FILL
   s" tool-buffers-" {: p:str :}
   p STR:DATA NAME p STR:LEN BYTE-COPY
   k 10 / [char] 0 + >U8 NAME p STR:LEN + c!
   k 10 mod [char] 0 + >U8 NAME p STR:LEN 1+ + c! ;

: NAME$ ( -- str ) NAME NAME-U >str ;

: PLACED+ ( str -- ) s" tool-buffers-" STR:STARTS-WITH? if 1 PLACED +! then ;

: BUNDLE ( CMD:command -- CMD:command )
   s" hb-build places a bundle's 20 texts of 240-byte names" T-LABEL
   s" bundle" AT$ TARGET$ TDIR FS:JOIN-PATH {: tu:n :}  TDIR tu >str {: tdir:str :}
   tdir s" LICENSES" LDIR FS:JOIN-PATH {: lu:n :}  LDIR lu >str {: ldir:str :}
   ldir FS:MAKE-DIRS
   20 0 ?do  i NAME!  ldir NAME$ IN$ s" a licence text" FS:WRITE-ALL  loop
   tdir s" tool-buffers-lib" IN$ s" a library" FS:WRITE-ALL
   s" app" AT$ FS:MAKE-DIRS
   s" app" AT$ s" prog.f" IN$
   s\" require src/lib/ffi-abi.f\nLIBRARY $ORIGIN/tool-buffers-lib\n: MAIN ( -- ) ;\n" FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --bundle" CMD:ARG+  s" bundle" AT$ CMD:ARG+
   s" app" AT$ s" prog.f" IN$ CMD:ARG+
   s" -o" CMD:ARG+  s" app" AT$ s" prog" IN$ CMD:ARG+
   RUN {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=
   rc 0<> if exit then
   0 PLACED !
   s" app" AT$ s" LICENSES" IN$ [: PLACED+ ;] FS-LIST:EACH
   PLACED @ 20 T= ;

: CASES ( CMD:command -- CMD:command ) ZED BUNDLE ;

: CHECKS ( -- )
   ROOT$ s" tmp" TMP FS:JOIN-PATH TMP-U !
   TMP$ FS:MAKE-DIRS
   [: CASES ;] CMD:WITH-COMMAND ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN-ALL ( -- )
   T-RESET
   s" habu-tool-buffers" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

TOOL-BUFFERS-TEST:RUN-ALL
