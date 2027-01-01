\ acts-test.f - which words act outside the process, as `hb --check FILE` reads
\ them. Each program defines P, a flag made by the word under test, and takes it
\ in `[if]`: a P that acts is skipped, and the check stops at `[if]`, which
\ takes its flag, naming the word P names that acts. A definer under test runs
\ at top level, where a skipped one stops the check because it may define a
\ name. A `%` in a program's text is the root's path; no program may leave x
\ under it.

require src/lib/string.f
require src/lib/fs.f
require src/lib/test/assert.f
require src/lib/test/runner.f
require test/gate-common.f

package ACTS-TEST

private

create PROG-BUF PATH-CAP allot
variable PROG-U
create SPOT-BUF PATH-CAP allot

: PROG$ ( -- str ) PROG-BUF PROG-U @ >str ;

: SPOT$ ( str -- str ) SPOT-BUF GT-PATH SPOT-BUF swap >str ;

\ Writes text to the file name under the root, each `%` the root's path.
: WRITE ( str str -- ) {: name:str text:str :}
   GE-SRC-RESET
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: ch:n :}
      ch 37 = if GT-ROOT GE-SRC+ else ch GE-SRC-C then
   loop
   name SPOT$ GE-SRC-BUF GE-SRC-U @ >str FS:WRITE-ALL ;

: CHECK ( str str -- ) {: name:str text:str :}
   name PROG-BUF GT-PATH PROG-U !
   name text WRITE
   GE-HB-RESET  s" --check" GE-ARG+  PROG$ GE-ARG+  GE-HB$ GE-RUN-ENV
   s" x" SPOT$ FS:EXISTS? if s" a check acted outside the process" GE-FAIL then ;

\ P's flag is unknown because the word spelled as cause acts.
: ACTS ( str str str -- ) {: name:str text:str cause:str :}
   name text CHECK
   1 PROG$ GE-EXPECT-RC
   s" error[E-CHECK-STOPPED]: the check ends at `[if]`" PROG$ GE-EXPECT-ERR-HAS
   SB-RESET  s" because: it takes a value that is not known: `" SB-APPEND  cause SB-APPEND
   s" ` acts outside the process" SB-APPEND
   SB$ PROG$ GE-EXPECT-ERR-HAS ;

: QUIET ( str str -- )
   CHECK  PROG$ GE-EXPECT-OK  s" " PROG$ GE-EXPECT-ERR ;

\ A primitive, library words, a FUNCTION: word over libc, a word that only ticks
\ an image word that acts, and a word a definer makes whose clause writes a file.
: HAS-IT ( -- )
   s" open.f" S\" : P ( -- bool ) s\" %/x\" STR:DATA 65 438 open drop true ;\nP [if] [then]\n"
   s" open" ACTS
   s" write-all.f" S\" require src/lib/fs.f\n: P ( -- bool ) s\" %/x\" s\" a\" FS:WRITE-ALL true ;\nP [if] [then]\n"
   s" FS:WRITE-ALL" ACTS
   s" remove.f" S\" require src/lib/fs-mutate.f\n: P ( -- bool ) s\" %/read.txt\" FS:REMOVE-FILE true ;\nP [if] [then]\n"
   s" FS:REMOVE-FILE" ACTS
   s" spawn.f" S\" require src/lib/process.f\nrequire src/lib/spawn.f\n: P ( -- bool ) s\" /usr/bin/touch\" PROCESS:NEW s\" %/x\" PROCESS:ARG PROCESS:SPAWN drop true ;\nP [if] [then]\n"
   s" PROCESS:SPAWN" ACTS
   s" function.f" S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: MKD mkdir ( ^u8 n -- i32 ) ;FUNCTION\n: P ( -- bool ) S\\\" %/x\\z\" STR:DATA 448 MKD drop true ;\nP [if] [then]\n"
   s" MKD" ACTS
   s" tick.f" S\" require src/lib/fs.f\n: P ( -- bool ) ['] FS:WRITE-ALL drop true ;\nP [if] [then]\n"
   s" FS:WRITE-ALL" ACTS
   \ DEFINER runs, or the check would stop at it; MADE acts.
   s" definer.f" S\" require src/lib/fs.f\n: DEFINER ( n -- ) create , does> ( -- ) drop s\" %/x\" s\" a\" FS:WRITE-ALL ;\n1 DEFINER MADE\n: P ( -- bool ) MADE true ;\nP [if] [then]\n"
   s" MADE" ACTS ;

\ Output, reads, evaluated text, a word that runs the quotation it is given, one
\ that only names a quotation that acts, and the definers.
: HAS-IT-NOT ( -- )
   s" output.f" S\" : P ( -- bool ) s\" a\" type 5 . cr 1 s\" \" write drop true ;\nP [if] [then]\n" QUIET
   s" read-all.f" S\" require src/lib/fs.f\ncreate RB 8 allot\n: P ( -- bool ) s\" %/read.txt\" RB 8 FS:READ-ALL 3 = ;\nP [if] [then]\n" QUIET
   s" evaluate.f" S\" s\" : EV ( -- n ) 4 ;\" evaluate\nEV 4 = [if] [then]\n" QUIET
   s" runq.f" S\" : RUNQ ( [ -- ] -- ) execute ;\n: P ( -- bool ) [: ;] RUNQ true ;\nP [if] [then]\n" QUIET
   s" literal.f" S\" require src/lib/fs.f\n: P ( -- bool ) [: s\" %/x\" s\" a\" FS:WRITE-ALL ;] drop true ;\nP [if] [then]\n" QUIET
   s" require.f" S\" require req.f\n: P ( -- bool ) RQ 3 = ;\nP [if] [then]\n" QUIET
   s" include.f" S\" include %/inc.f\n: P ( -- bool ) IQ 4 = ;\nP [if] [then]\n" QUIET
   s" create.f" S\" create C 1 ,\n: P ( -- bool ) C @ 1 = ;\nP [if] [then]\n" QUIET
   s" variable.f" S\" variable V\n: P ( -- bool ) V @ 0 = ;\nP [if] [then]\n" QUIET
   s" constant.f" S\" 2 constant K\n: P ( -- bool ) K 2 = ;\nP [if] [then]\n" QUIET
   s" structure.f" S\" STRUCTURE pt DERIVE addr FIELD x n ;STRUCTURE\n: P ( -- bool ) PT:BYTES 0 > ;\nP [if] [then]\n" QUIET
   s" enum.f" S\" ENUM color red green ;ENUM\n: P ( -- bool ) COLOR:RED drop true ;\nP [if] [then]\n" QUIET
   s" sumtype.f" S\" SUMTYPE res VARIANT ok n ;VARIANT ;SUMTYPE\n: P ( -- bool ) 5 RES:OK drop true ;\nP [if] [then]\n" QUIET
   s" newtype.f" S\" NEWTYPE kid\n: KQ ( kid -- kid ) ;\n" QUIET
   s" typed-variable.f" S\" TYPED-VARIABLE KV [ -- ]\n: P ( -- bool ) [: ;] KV ! true ;\nP [if] [then]\n" QUIET
   s" buffer.f" S\" 2 BUFFER: B\n: P ( -- bool ) B drop true ;\nP [if] [then]\n" QUIET
   s" library.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) READ-ONLY ;FUNCTION\n: P ( -- bool ) GP 0 > ;\nP [if] [then]\n" QUIET ;

public

: MAIN ( -- )
   T-RESET
   s" habu-acts" GT-START
   s" read.txt" S\" ab\n" WRITE
   s" req.f" S\" : RQ ( -- n ) 3 ;\n" WRITE
   s" inc.f" S\" : IQ ( -- n ) 4 ;\n" WRITE
   HAS-IT HAS-IT-NOT
   GT-CLEANUP
   T-REPORT ;

MAIN

;package
