\ locate-test.f - tools/locate.f and tools/where.f on the files of
\ test/fixtures/locate: a qualified and a bare name, a private homonym in
\ another package, a word a library definer makes, a use in a comment and in
\ a string, which are none, a `using` its package's `;package` ends, a word
\ a package's `global` section defines, an EXPORT, a part, a type in stack
\ effects and a locals group, a primitive entry and a qualified definition
\ in another package, and a wrong argument count; the REPL's words; a file
\ the lexer stops in, a file and a directory that cannot be read and a
\ link to its own directory, a search from a repository's subdirectory, and
\ one from a directory in no repository. Each group runs in a tree of its
\ own under TMPDIR, so no case searches or depends on the checkout. Each
\ command reads its argv, so each case spawns hb.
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

PATH-CAP BUFFER: TREE-DIR  variable TREE-DIR-U
PATH-CAP BUFFER: TREE-FILE
: TREE-DIR$ ( -- str ) TREE-DIR TREE-DIR-U @ >str ;

\ A new directory under TMPDIR, by its canonical path, as hb names its
\ working directory.
: NEW-TREE ( -- )
   s" habu-locate" FS:MKTEMP-DIR SOURCE-ROOT:CANONICAL drop {: d:str :}
   d STR:DATA TREE-DIR d STR:LEN BYTE-COPY  d STR:LEN TREE-DIR-U ! ;

\ Name s in the tree's directory, valid until the next.
: TREE-AT$ ( str -- str )
   TREE-DIR$ swap TREE-FILE FS:JOIN-PATH TREE-FILE swap >str ;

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

\ The same in the tree.
: SAYS ( str str n str -- ) TREE-DIR$ [: SAYS-IN ;] CMD:WITH-COMMAND ;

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
   s" LCF-ZETA:LCF-WIDE: no use in " SB-APPEND  TREE-DIR$ SB-APPEND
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
   TREE-DIR$ CMD:CWD!
   s\" LOCATE LCF-CELL\nWHERE\n" CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME STATUS
   EXIT-STATUS:REJECTED T=
   CMD:OUT$ s\" delta.f:3:TYPED-VARIABLE LCF-CELL n\n" T$=
   CMD:ERR$
   s" error[E-MISSING-NAME]: `WHERE` needs the name of the word to find"
   STR:CONTAINS? TTRUE ;

: REPL ( -- ) [: REPL-IN ;] CMD:WITH-COMMAND ;

: USAGE ( -- )
   s" tools/where.f" s" " EXIT-STATUS:USAGE s" " SAYS ;

: COPY-FIXTURE ( str -- ) {: s:str :}
   s s" .f" STR:ENDS-WITH? if
      s s FS:BASENAME TREE-AT$ FS:COPY-FILE-STREAM
   then ;

\ The fixture cases run in a repository by its `.jj` that holds
\ test/fixtures/locate's files, so none depends on the checkout being one.
: FIXTURES ( -- )
   NEW-TREE
   [:
      s" .jj/repo" TREE-AT$ FS:MAKE-DIRS
      s" test/fixtures/locate" AT$ [: COPY-FIXTURE ;] FS:WALK-FILES
      BARE QUALIFIED MADE USES GLOBAL-BARE GLOBAL-QUALIFIED EXPORTED PARTS
      TYPES LABELS REPL USAGE
   ;] [: TREE-DIR$ FS:REMOVE-TREE ;] finally ;

\ The tree, a repository by its `.jj`: stop.f, shut.f and the directory
\ shut, which cannot be read, and the link again to the tree itself.
: MAKE-TREE ( -- )
   s" .jj/repo" TREE-AT$ FS:MAKE-DIRS
   s" stop.f" TREE-AT$
   s\" : LCS-EARLY ( -- ) 4 LCS-WORD ;\nfalse [if] s\\\" \\xZZ\" [then]\n: LCS-LATE ( -- ) 5 LCS-WORD ;\n"
   FS:WRITE-ALL
   s" shut" TREE-AT$ FS:MAKE-DIRS
   s" shut/in.f" TREE-AT$ s\" : LCS-IN ( -- ) 6 LCS-WORD ;\n" FS:WRITE-ALL
   s" shut.f" TREE-AT$ s\" : LCS-SHUT ( -- ) 7 LCS-WORD ;\n" FS:WRITE-ALL
   s" shut.f" TREE-AT$ 0 FS:CHMOD-MODE
   s" shut" TREE-AT$ 0 FS:CHMOD-MODE
   s" ." s" again" TREE-AT$ FS:MAKE-SYMLINK ;

\ The lexer stops at the bad escape on line 2: the use before it is
\ answered, the one after it is not, and a note names the line. What
\ cannot be read is noted, and the link is not followed.
: STOPPED ( -- )
   NEW-TREE
   [:
      MAKE-TREE
      SB-RESET
      s\" stop.f:1:: LCS-EARLY ( -- ) 4 LCS-WORD ;\n" SB-APPEND
      s\" stop.f:2: not scanned past here\n" SB-APPEND
      s\" shut: not read\nshut.f: not read\n" SB-APPEND
      s" tools/where.f" s" LCS-WORD" 0 SB$
      TREE-DIR$ [: SAYS-IN ;] CMD:WITH-COMMAND
   ;] [:
      s" shut" TREE-AT$ 448 FS:CHMOD-MODE
      TREE-DIR$ FS:REMOVE-TREE
   ;] finally ;

\ A repository by its `.git/HEAD`: lib/one.f defines LCR-ONE, app/two.f uses it.
: MAKE-REPO ( -- )
   s" .git" TREE-AT$ FS:MAKE-DIRS
   s" .git/HEAD" TREE-AT$ s\" ref: refs/heads/main\n" FS:WRITE-ALL
   s" lib" TREE-AT$ FS:MAKE-DIRS
   s" lib/one.f" TREE-AT$ s\" : LCR-ONE ( -- ) ;\n" FS:WRITE-ALL
   s" app" TREE-AT$ FS:MAKE-DIRS
   s" app/two.f" TREE-AT$ s\" : LCR-TWO ( -- ) LCR-ONE ;\n" FS:WRITE-ALL ;

: IN-APP ( str str str -- )
   0 swap s" app" TREE-AT$ [: SAYS-IN ;] CMD:WITH-COMMAND ;

\ From a subdirectory the search covers the whole repository, and paths
\ print from the working directory.
: SIBLING ( -- )
   NEW-TREE
   [:
      MAKE-REPO
      SB-RESET
      s\" ../lib/one.f:1 global\n" SB-APPEND
      s\" ../lib/one.f:1:: LCR-ONE ( -- ) ;\n" SB-APPEND
      s" tools/locate.f" s" LCR-ONE" SB$ IN-APP
      SB-RESET
      s\" ../lib/one.f:1:: LCR-ONE ( -- ) ;\n\n" SB-APPEND
      s\" two.f:1:: LCR-TWO ( -- ) LCR-ONE ;\n" SB-APPEND
      s" tools/where.f" s" LCR-ONE" SB$ IN-APP
   ;] [: TREE-DIR$ FS:REMOVE-TREE ;] finally ;

\ Outside any repository LOCATE answers from the engine's tree, whose paths
\ print whole.
: ENGINE-IN ( CMD:command -- CMD:command )
   s" LOCATE outside a repository" T-LABEL
   TREE-DIR$ CMD:CWD!
   s" --load" CMD:ARG+  s" tools/locate.f" AT$ CMD:ARG+  s" --" CMD:ARG+
   s" LCF-CELL" CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME STATUS 0 T=
   CMD:OUT$ s" /test/fixtures/locate/delta.f:3:TYPED-VARIABLE LCF-CELL n"
   STR:CONTAINS? TTRUE ;

\ A worktree's .git file still marks the repository.
: WORKTREE ( -- )
   NEW-TREE
   [:
      s" .git" TREE-AT$ s\" gitdir: ../main/.git/worktrees/wt\n" FS:WRITE-ALL
      s" one.f" TREE-AT$ s\" : LCR-ONE ( -- ) ;\n" FS:WRITE-ALL
      s" LCR-ONE" s\" one.f:1 global\none.f:1:: LCR-ONE ( -- ) ;\n" LOCATES
   ;] [: TREE-DIR$ FS:REMOVE-TREE ;] finally ;

\ WHERE lists uses in a repository only, so it says none holds the
\ directory.
: OUTSIDE ( -- )
   NEW-TREE
   [:
      s" .git" TREE-AT$ FS:MAKE-DIRS
      s" .jj" TREE-AT$ FS:MAKE-DIRS
      [: ENGINE-IN ;] CMD:WITH-COMMAND
      SB-RESET
      s" LCF-CELL: no repository holds " SB-APPEND  TREE-DIR$ SB-APPEND
      s\" \n" SB-APPEND
      s" tools/where.f" s" LCF-CELL" 0 SB$ TREE-DIR$
      [: SAYS-IN ;] CMD:WITH-COMMAND
   ;] [: TREE-DIR$ FS:REMOVE-TREE ;] finally ;

public

: RUN ( -- )
   FIXTURES STOPPED SIBLING WORKTREE OUTSIDE ;

;package

T-RESET
LOCATE-TEST:RUN
T-REPORT
