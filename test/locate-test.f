\ locate-test.f - tools/locate.f and tools/where.f in the fixture tree
\ test/fixtures/locate: a qualified and a bare name, a private homonym in
\ another package, a word a library definer makes, a use in a comment and in
\ a string, which are none, a `using` its package's `;package` ends, a word
\ a package's `global` section defines, an EXPORT, a part, a type in stack
\ effects and a locals group, a primitive entry and a qualified definition
\ in another package, and a wrong argument count; the REPL's words; and, in
\ a tree of its own under TMPDIR, so no search of the Habu tree meets it, a
\ file the lexer stops in, a file and a directory that cannot be read and a
\ link to its own directory. Each command reads its argv, so each case
\ spawns hb.
\ Run: bin/hb --load test/locate-test.f

require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/test/assert.f

package LOCATE-TEST
private

PATH-CAP 1 + BUFFER: AT-BUF

\ The working tree's path to name, valid until the next.
: AT$ ( str -- str )
   SOURCE-ROOT:CWD$ swap AT-BUF FS:JOIN-PATH AT-BUF swap >str ;

: STATUS ( PROCESS:ending -- n )
   MATCH PROCESS:ending
      exited OF ENDOF
      signaled OF drop -1 ENDOF
      timeout OF -1 ENDOF
   ;MATCH ;

\ Runs hb --load tool -- args in directory dir: its status is rc and its
\ output want.
: SAYS-IN ( str str n str str CMD:command -- CMD:command )
   >r {: tool:str args:str rc:n want:str dir:str :} r>
   args STR:LEN 0 > if args else tool then T-LABEL
   dir CMD:CWD!
   s" --load" CMD:ARG+  tool AT$ CMD:ARG+  s" --" CMD:ARG+
   args STR:LEN 0 > if args CMD:ARG+ then
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME STATUS rc T=
   CMD:OUT$ want T$= ;

\ The same in the fixture tree.
: SAYS ( str str n str -- )
   s" test/fixtures/locate" AT$ [: SAYS-IN ;] CMD:WITH-COMMAND ;

: LOCATES ( str str -- ) {: name:str want:str :}
   s" tools/locate.f" name 0 want SAYS ;

\ A bare name finds the definition in every package.
: BARE ( -- )
   SB-RESET
   s\" alpha.f:7 LCF-ALPHA public\n" SB-APPEND
   s\" alpha.f:6:\\ Shows a number.\n" SB-APPEND
   s\" alpha.f:7:: LCF-SHOW ( n -- ) drop ;\n\n" SB-APPEND
   s\" alpha.f:15 LCF-BETA private\n" SB-APPEND
   s\" alpha.f:14:\\ LCF-BETA's own.\n" SB-APPEND
   s\" alpha.f:15:: LCF-SHOW ( n -- ) drop ;\n" SB-APPEND
   s\" alpha.f:16:: LCF-RUN ( -- ) 1 LCF-SHOW ;\n" SB-APPEND
   s\" alpha.f:17:;package\n" SB-APPEND
   s" LCF-SHOW" SB$ LOCATES ;

\ A qualified name finds its own package's word, not the homonym.
: QUALIFIED ( -- )
   SB-RESET
   s\" alpha.f:7 LCF-ALPHA public\n" SB-APPEND
   s\" alpha.f:6:\\ Shows a number.\n" SB-APPEND
   s\" alpha.f:7:: LCF-SHOW ( n -- ) drop ;\n" SB-APPEND
   s" LCF-ALPHA:LCF-SHOW" SB$ LOCATES ;

\ A word no definer keyword names is shown by the lines where it is made
\ at top level.
: MADE ( -- )
   s" LCF-CELL" s\" delta.f:3:TYPED-VARIABLE LCF-CELL n\n" LOCATES ;

\ The uses of a qualified name: bare in its package, qualified, and under a
\ `using` of it; not the homonym's, a comment's or a string's, nor one
\ after the `;package` that ends a `using`.
: USES ( -- )
   SB-RESET
   s\" alpha.f:7:: LCF-SHOW ( n -- ) drop ;\n\n" SB-APPEND
   s\" alpha.f:9:: LCF-TWICE ( n -- ) dup LCF-SHOW LCF-SHOW ;\n" SB-APPEND
   s\" gamma.f:5:: LCF-NEAR ( -- ) 2 LCF-SHOW ;\n" SB-APPEND
   s\" gamma.f:7:: LCF-FAR ( -- ) 3 LCF-ALPHA:LCF-SHOW ;\n" SB-APPEND
   s" tools/where.f" s" LCF-ALPHA:LCF-SHOW" 0 SB$ SAYS ;

\ A word a package's `global` section defines is of no package: the bare
\ name finds it and its use, the qualified one neither.
: GLOBAL-BARE ( -- )
   SB-RESET
   s\" zeta.f:7:: LCF-WIDE ( -- ) ;\n\n" SB-APPEND
   s\" zeta.f:10:: LCF-USE ( -- ) LCF-WIDE ;\n" SB-APPEND
   s" tools/where.f" s" LCF-WIDE" 0 SB$ SAYS ;

: GLOBAL-QUALIFIED ( -- )
   SB-RESET
   s" LCF-ZETA:LCF-WIDE: no use in " SB-APPEND
   s" test/fixtures/locate" AT$ SB-APPEND
   s\" \n" SB-APPEND
   s" tools/where.f" s" LCF-ZETA:LCF-WIDE" 0 SB$ SAYS ;

\ `EXPORT LCF-ALPHA:LCF-TWICE` in LCF-ETA defines LCF-ETA's and uses
\ LCF-ALPHA's.
: EXPORTED ( -- )
   SB-RESET
   s\" eta.f:5 LCF-ETA public\n" SB-APPEND
   s\" eta.f:5:EXPORT LCF-ALPHA:LCF-TWICE\n" SB-APPEND
   s\" eta.f:6:;package\n" SB-APPEND
   s" LCF-ETA:LCF-TWICE" SB$ LOCATES
   SB-RESET
   s\" alpha.f:9:: LCF-TWICE ( n -- ) dup LCF-SHOW LCF-SHOW ;\n\n" SB-APPEND
   s\" eta.f:5:EXPORT LCF-ALPHA:LCF-TWICE\n" SB-APPEND
   s" tools/where.f" s" LCF-ALPHA:LCF-TWICE" 0 SB$ SAYS ;

\ A part uses its package's word bare, unless it defines its own.
: PARTS ( -- )
   SB-RESET
   s\" theta.f:4:: LCF-TICK ( -- ) ;\n\n" SB-APPEND
   s\" theta.f:7:: LCF-TOCK ( -- ) LCF-TICK ;\n" SB-APPEND
   s" tools/where.f" s" LCF-THETA:LCF-TICK" 0 SB$ SAYS ;

\ A type is used in stack effects and a locals group's types.
: TYPES ( -- )
   SB-RESET
   s\" kappa.f:5:ENUM lcf-kind lcf-one lcf-two ;ENUM\n" SB-APPEND
   s\" kappa.f:8:: LCF-PICK ( nullable<LCF-KAPPA:lcf-kind> -- n ) drop 0 ;\n"
   SB-APPEND
   s\" kappa.f:10:   {: k:LCF-KAPPA:lcf-kind :} ;\n" SB-APPEND
   s" tools/where.f" s" LCF-KAPPA:lcf-kind" 0 SB$ SAYS ;

\ An `EPRIM:` entry in a package is global; `: LCF-Q:LCF-QY` in
\ LCF-LAMBDA is LCF-Q's public word.
: LABELS ( -- )
   SB-RESET
   s\" lambda.f:4 global\n" SB-APPEND
   s\" lambda.f:4:EPRIM: lcf-prim PE-N PE-IN EPRIM;\n" SB-APPEND
   s" lcf-prim" SB$ LOCATES
   SB-RESET
   s\" lambda.f:6 LCF-Q public\n" SB-APPEND
   s\" lambda.f:6:: LCF-Q:LCF-QY ( -- ) ;\n" SB-APPEND
   s\" lambda.f:7:;package\n" SB-APPEND
   s" LCF-Q:LCF-QY" SB$ LOCATES ;

\ The REPL's words: LOCATE answers, and WHERE with no name is rejected.
: REPL-IN ( CMD:command -- CMD:command )
   s" LOCATE and WHERE in the REPL" T-LABEL
   s" test/fixtures/locate" AT$ CMD:CWD!
   s\" LOCATE LCF-CELL\nWHERE\n" CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME STATUS
   EXIT-STATUS:REJECTED T=
   CMD:OUT$ s\" delta.f:3:TYPED-VARIABLE LCF-CELL n\n" T$=
   CMD:ERR$
   s" error[E-MISSING-NAME]: `WHERE` needs the name of the word to find"
   STR:CONTAINS? TTRUE ;

: REPL ( -- ) [: REPL-IN ;] CMD:WITH-COMMAND ;

PATH-CAP BUFFER: STOP-DIR  variable STOP-DIR-U
PATH-CAP BUFFER: STOP-FILE
: STOP-DIR$ ( -- str ) STOP-DIR STOP-DIR-U @ >str ;

\ Name s in the tree's directory, valid until the next.
: STOP-AT$ ( str -- str )
   STOP-DIR$ swap STOP-FILE FS:JOIN-PATH STOP-FILE swap >str ;

\ The tree: stop.f, shut.f and the directory shut, which cannot be read,
\ and the link again to the tree itself.
: MAKE-TREE ( -- )
   s" stop.f" STOP-AT$
   s\" : LCS-EARLY ( -- ) 4 LCS-WORD ;\nfalse [if] s\\\" \\xZZ\" [then]\n: LCS-LATE ( -- ) 5 LCS-WORD ;\n"
   FS:WRITE-ALL
   s" shut" STOP-AT$ FS:MAKE-DIRS
   s" shut/in.f" STOP-AT$ s\" : LCS-IN ( -- ) 6 LCS-WORD ;\n" FS:WRITE-ALL
   s" shut.f" STOP-AT$ s\" : LCS-SHUT ( -- ) 7 LCS-WORD ;\n" FS:WRITE-ALL
   s" shut.f" STOP-AT$ 0 FS:CHMOD-MODE
   s" shut" STOP-AT$ 0 FS:CHMOD-MODE
   s" ." s" again" STOP-AT$ FS:MAKE-SYMLINK ;

\ The lexer stops at the bad escape on line 2: the use before it is
\ answered, the one after it is not, and a note names the line. What
\ cannot be read is noted, and the link is not followed.
: STOPPED ( -- )
   s" habu-locate" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA STOP-DIR d STR:LEN BYTE-COPY  d STR:LEN STOP-DIR-U !
   [:
      MAKE-TREE
      SB-RESET
      s\" stop.f:1:: LCS-EARLY ( -- ) 4 LCS-WORD ;\n" SB-APPEND
      s\" stop.f:2: not scanned past here\n" SB-APPEND
      s\" shut: not read\nshut.f: not read\n" SB-APPEND
      s" tools/where.f" s" LCS-WORD" 0 SB$
      STOP-DIR$ [: SAYS-IN ;] CMD:WITH-COMMAND
   ;] [:
      s" shut" STOP-AT$ 448 FS:CHMOD-MODE
      STOP-DIR$ FS:REMOVE-TREE
   ;] finally ;

: USAGE ( -- )
   s" tools/where.f" s" " EXIT-STATUS:USAGE s" " SAYS ;

public

: RUN ( -- )
   BARE QUALIFIED MADE USES GLOBAL-BARE GLOBAL-QUALIFIED EXPORTED PARTS
   TYPES LABELS REPL STOPPED USAGE ;

;package

T-RESET
LOCATE-TEST:RUN
T-REPORT
