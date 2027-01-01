\ dictionary-full-test.f - a definition, a storage declaration, a does> clause,
\ a package, a qualified head's namespace, an EXPORT, a declaration and a
\ replayed definition that find no dictionary record left are rejected as
\ E-DICTIONARY-FULL, placed at the name they make, a does> clause at its
\ `does>`, a namespace at its qualified head, an EXPORT at its operand, a
\ declaration where it ran out of room and a replayed definition at its `:`,
\ and the load exits 90. The first case uses stdin through a new hb to prove
\ the uncaught CLI outcome. The remaining cases share a real near-full
\ dictionary, then fork independent children to reach their own exact limits.
\ No case depends on the engine's initial record count.
require test/gate-common.f
require test/dictionary-fixture.f
require src/lib/engine-candidate.f
require src/core/rejection.f
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
require src/lib/process-fork.f
[then]
require src/lib/process.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/error.f

package DICTIONARY-FULL-TEST
private

\ Lines 1-3 of each child: LEAVE-FREE ( n -- ) creates words until n records
\ are free.
: PRELUDE$ ( -- str )
   S\" require test/dictionary-fixture.f\n\\ fixture shares the real dictionary generator\n: LEAVE-FREE ( n -- ) DICTIONARY-FIXTURE:LEAVE-FREE ;\n" ;

\ Runs the prelude, then the case's lines from line 4.
: RUN-CASE ( str -- ) {: s:str :}
   GE-SRC-RESET  PRELUDE$ GE-SRC+  s GE-SRC+
   GE-HB-RESET
   GE-HB$ GE-SRC-BUF GE-SRC-U @ >str GE-RUN-STDIN ;

HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
\ Fill one real dictionary to within 32 slots of its production capacity. Each
\ child inherits the prefix by copy-on-write; the original prelude below needs
\ only the final handful of records. A child is still necessary because a
\ full dictionary rejection leaves no spare records for the next program.
: PREFILL ( -- ) 32 DICTIONARY-FIXTURE:LEAVE-FREE ;

PATH-CAP BUFFER: ROOT   variable ROOT-U
PATH-CAP BUFFER: PATH   variable PATH-U
PATH-CAP BUFFER: OUT    variable OUT-U
8192 BUFFER: HELD
variable FORKED
: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: PATH$ ( -- str ) PATH PATH-U @ >str ;
: OUT$ ( -- str ) OUT OUT-U @ >str ;
: SETUP ( -- )
   s" habu-dictionary-fork" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY d STR:LEN ROOT-U !
   ROOT$ s" case.f" PATH FS:JOIN-PATH PATH-U !
   ROOT$ s" err" OUT FS:JOIN-PATH OUT-U ! ;
: CLEAN ( -- ) ROOT$ FS:REMOVE-TREE ;

\ The real file loader runs the same original stdin program, including the
\ original source-line prefix. Capture only the diagnostic, not its outcome:
\ the child exits with the actual caught load status.
: CHILD ( -- )
   REJECTION:CAPTURE
   [: PATH$ included ;] catch {: rc:n :}
   REJECTION:BUFFER-OFF
   OUT$ REJECTION:BUFFER$ FS:WRITE-ALL
   s" " rc die ;

\ Normalize only the generated file path to the stdin case's `<input>`;
\ compare every other byte, including line, column, caret and help.
: NORMAL$ ( str -- str ) {: actual:str :}
   actual PATH$ STR:FIND-SUB MATCH option
      none OF actual ENDOF
      some OF IDX>N {: k:n :}
         SB-RESET actual 0 k STR:SLICE SB-APPEND
         s" <input>" SB-APPEND
         k PATH-U @ + {: i:n :}
         actual i actual STR:LEN i - STR:SLICE SB-APPEND
         SB$
      ENDOF
   ;MATCH ;

: RUN-FORKED ( str str str -- ) {: src:str want:str label:str :}
   GE-SRC-RESET PRELUDE$ GE-SRC+ src GE-SRC+
   PATH$ GE-SRC-BUF GE-SRC-U @ >str FS:WRITE-ALL
   OUT$ s" " FS:WRITE-ALL
   ndict@ {: parent:n :}
   PROC-FORK:CHECKED {: child:pid :}
   child PID>N 0= if ['] CHILD ERROR:CHILD-TOP then
   label T-LABEL
   child PROCESS:WAIT PROCESS:STATUS>RC RC>N 90 T=
   ndict@ parent T=
   OUT$ HELD 8192 FS:READ-ALL {: n:n :}
   HELD n >str NORMAL$ want T$= ;
[then]

: RUN-CLI ( str str str -- ) {: src:str want:str label:str :}
   src RUN-CASE want label GE-EXPECT-ERR 90 label GE-EXPECT-RC ;
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
: CHECK-LOAD ( str str str -- ) FORKED @ if RUN-FORKED else RUN-CLI then ;
[then]
HB-TARGET-LINUX? HB-TARGET-MACOS? or 0= [if]
: CHECK-LOAD ( str str str -- ) RUN-CLI ;
[then]
: EXPECT ( str str str -- )
   {: src:str want:str label:str :}
   src want label CHECK-LOAD
   s" PASS: " type label type cr ;

\ MK and its does> clause take the last two records, so OVER1 finds none.
: DEFINITION ( -- )
   S\" 2 LEAVE-FREE\n: MK ( n -- ) create , does> ( -- n ) @ ;\n: OVER1 ;\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `OVER1`\n --> <input>:6:3\n  |\n6 | : OVER1 ;\n  |   ^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a definition after a does> definer fills the dictionary" EXPECT ;

: DOES-CLAUSE ( -- )
   S\" 1 LEAVE-FREE\n: MK ( n -- ) create , does> ( -- n ) @ ;\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `MK`\n --> <input>:5:24\n  |\n5 | : MK ( n -- ) create , does> ( -- n ) @ ;\n  |                        ^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a does> clause with no record left" EXPECT ;

: FULL-PACKAGE ( -- )
   S\" 0 LEAVE-FREE\npackage FOO\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `FOO`\n --> <input>:5:9\n  |\n5 | package FOO\n  |         ^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a package in a full dictionary" EXPECT ;

: NAMESPACE ( -- )
   S\" 0 LEAVE-FREE\n: NEWNS:W ( -- ) ;\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `NEWNS`\n --> <input>:5:3\n  |\n5 | : NEWNS:W ( -- ) ;\n  |   ^^^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a qualified head in a full dictionary" EXPECT ;

: EXPORTED ( -- )
   S\" package BAR public\n: W ( -- ) ;\n;package\npackage FOO public\n0 LEAVE-FREE\nEXPORT BAR:W\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `W`\n --> <input>:9:8\n  |\n9 | EXPORT BAR:W\n  |        ^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" an EXPORT in a full dictionary" EXPECT ;

\ A declaration makes all its words or none; the record names the first.
: STRUCTURE-DECL ( -- )
   S\" 2 LEAVE-FREE\nSTRUCTURE pt DERIVE addr FIELD x n FIELD y n ;STRUCTURE\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `PT:MAKE`\n --> <input>:5:46\n  |\n5 | STRUCTURE pt DERIVE addr FIELD x n FIELD y n ;STRUCTURE\n  |                                              ^^^^^^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a structure that does not fit" EXPECT ;

: SUMTYPE-DECL ( -- )
   S\" 2 LEAVE-FREE\nSUMTYPE shape VARIANT circle n ;VARIANT VARIANT square n ;VARIANT ;SUMTYPE\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `SHAPE:CIRCLE`\n --> <input>:5:67\n  |\n5 | SUMTYPE shape VARIANT circle n ;VARIANT VARIANT square n ;VARIANT ;SUMTYPE\n  |                                                                   ^^^^^^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a sumtype that does not fit" EXPECT ;

: STORAGE-DECL ( -- )
   S\" 0 LEAVE-FREE\nTYPED-VARIABLE FOO n\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `FOO`\n --> <input>:5:16\n  |\n5 | TYPED-VARIABLE FOO n\n  |                ^^^ no record left\n  = help: define fewer words in this load\n\n"
   s" a storage declaration in a full dictionary" EXPECT ;

\ RPL replays RA and RB while OUTER is parked: RA takes OUTER's slot, the one
\ free record, so RB finds none.
: REPLAY-PARKED ( -- )
   S\" require src/habu/verify-source.f\n: RPL ( str -- ) EFFECT:EMPTY define-word [: s\" : RA ( -- ) ; : RB ( -- ) ;\" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;\n1 LEAVE-FREE\ns\" OUTER\" RPL ;\n"
   S\" error[E-DICTIONARY-FULL]: the dictionary has no record left for `rb`\n --> <input>:1:15\n  |\n1 | : RA ( -- ) ; : RB ( -- ) ;\n  |               ^ no record left\n  = word: rb\n  = help: define fewer words in this load\n\n"
   s" a replay that takes a parked definition's record" EXPECT ;


HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
: COW-CASES ( -- )
   PREFILL 1 FORKED !
   DOES-CLAUSE FULL-PACKAGE NAMESPACE EXPORTED STRUCTURE-DECL SUMTYPE-DECL STORAGE-DECL REPLAY-PARKED T-REPORT ;
\ The near-full state belongs to a child too: the suite image remains reusable.
: COW-RUN ( -- )
   ndict@ {: parent:n :}
   PROC-FORK:CHECKED {: child:pid :}
   child PID>N 0= if ['] COW-CASES ERROR:CHILD-TOP then
   child PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   ndict@ parent T= ;
public
: RUN ( -- )
   T-RESET 0 FORKED ! DEFINITION SETUP ['] COW-RUN ['] CLEAN finally T-REPORT ;
[then]
HB-TARGET-LINUX? HB-TARGET-MACOS? or 0= [if]
\ A host without process fork keeps the original independent fresh loads.
public
: RUN ( -- )
   DEFINITION DOES-CLAUSE FULL-PACKAGE NAMESPACE EXPORTED STRUCTURE-DECL
   SUMTYPE-DECL STORAGE-DECL REPLAY-PARKED ;
[then]
;package
DICTIONARY-FULL-TEST:RUN
