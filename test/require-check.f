\ require-check.f - a file calls only the words of files it requires
\ directly: a call of a word only another file's require loaded is rejected,
\ and a file that requires it loads; a boot prefix word and the words of a
\ file it includes need no require. A call in an included file is its
\ includer's, which the rejection names, and so is a provided file's an
\ include reads: its calls are judged and its words are callable only from
\ files that require its includer. The include case loads word.f
\ through sibling.f, which good.f then finds known. A word of a file hb
\ carries beyond the boot prefix is judged the same way, and so is a family a
\ file names in a stack effect, a FIELD, a typed local, a MATCH, a SUMTYPE
\ payload or a definer's qualified EFFECT:NAMED, and a linear type, at its
\ token, cold and warm, and a value record in a stack effect and a construct's
\ global or package family, cold. A program whose MAIN
\ is in a file its source requires builds, plain and under --repl, since the
\ build's own glue that names MAIN is no file's. After an edit a warm build
\ into the cold build's out root rejects as a cold build does: a require
\ dropped from an included file or from its includer, an include made a
\ require, a call before the file's own require of a file a sibling loaded,
\ granted by an include's dropped require, a call only a text's require
\ would grant, and a call in a file a text included, once the file's own text
\ includes it. tools/check.f --verify-only gives each file the load's verdict,
\ at the same place: a call in a body, a top-level token, a `;` that closes no
\ definition, an EXPORT outside a package, a tick, an EXPORT operand, one after
\ a body, an `is` target, a
\ TRUSTED: body or its clause, a word hb carries that another file called first,
\ a `(` comment the source ends inside, at top level or in a body, a `using` of
\ a package no source makes, a `using` past the most that may be open at once
\ (its name's colon first), a name no source defines in a package that declares
\ an error code or a qualified call of such a package's private word, and a
\ top-level definer: learned, a storage definer of a library, or FUNCTION:,
\ whether or not a `using` shadows it. It passes a local or a package's own
\ word that shares a stack word's name with an unrequired global, and a `using`
\ of a package only evaluated text makes, and leaves to the run an EXPORT after
\ text that may open a package. It checks the rest after a definer
\ it rejects; where it stops, a `(` or a bad string escape after rejects nothing,
\ nor does one in a block a false `[if]` skips, which it checks past.
\ A text a word evaluates and a body a definer renders are
\ no file's: their calls are not judged and a require the text makes grants the
\ file that evaluates it nothing, while the words they define are that file's.
\ So are the types a definer's own text or its generates: declaration names. The file's
\ own tokens are judged after such a text, one that throws too, and in such a
\ body. A scan that follows no requires, of a buffer or the child's --index, is
\ judged as no file's. A `names:` declaration's target and a name in a literal are no
\ call. A part's top-level call stays fresh warm while its file is required, and
\ rejects warm once it is not. A file loads with the require its rejection
\ suggests, of an engine file whose name its own root holds, of a file whose
\ path holds blanks and after the file moves its root, and is told a file only
\ the working directory holds by its name there, unless the engine root holds
\ that name. It is told a file hb carries by its name from a root that lacks
\ that name where the engine root's src is a symlink. A require through a
\ symlinked directory below its root resolves as realpath does, a `..` after
\ the link included, and one of a missing file, through the link too, loads
\ once the file is made. A path below a root it entered, the root then
\ replaced by a symlink or removed, resolves as realpath does, and a policy
\ root so replaced rejects a path outside it. On Linux a root it entered is
\ held by one descriptor until a lookup after its removal or SOURCE-INPUT:RESET
\ drops it, and one replaced by a FIFO is not opened. Off Windows a source file
\ that is a FIFO is rejected at once as no regular file, with a byte from a
\ writer in it or with no writer. An entry below its tree that sets its root to
\ the tree by a literal loads the tree's files tree-relative from any
\ directory, and check.f --verify-only follows that root into them, suggests
\ the require that root resolves, and ends a root a file it requires sets with
\ that file.
\ Build and load tests exercise real process boundaries; two verifier cases check
\ the command line, then the remaining cases call its public checker directly.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/span.f
require src/lib/ffi-abi.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require test/gate-common.f
require src/habu/verify-source.f
require src/lib/time.f
require src/lib/task.f
require src/lib/test/wait.f
require src/lib/test/runner.f
require tools/check-core.f
require src/lib/fd.f

package RQC-TEST

private

: BAD-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/bad.f\" required" evaluate-closed ;]
   catch ;

: INCLUDE-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/part-main.f\" required"
      evaluate-closed ;]
   catch ;

: CARRIED-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/carried-bad.f\" required"
      evaluate-closed ;]
   catch ;

: TOP-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/top-bad.f\" required"
      evaluate-closed ;]
   catch ;

: TICK-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/tick-bad.f\" required"
      evaluate-closed ;]
   catch ;

: EXPORT-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/export-bad.f\" required"
      evaluate-closed ;]
   catch ;

: IS-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/is-bad.f\" required"
      evaluate-closed ;]
   catch ;

: TRUSTED-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/trusted-bad.f\" required"
      evaluate-closed ;]
   catch ;

: TRUSTED-HEAD-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/trusted-head.f\" required"
      evaluate-closed ;]
   catch ;

: TRUSTED-CLAUSE-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/trusted-clause.f\" required"
      evaluate-closed ;]
   catch ;

: EXPORT-AFTER-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/export-after.f\" required"
      evaluate-closed ;]
   catch ;

: EXISTS-AGAIN-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/exists-again.f\" required"
      evaluate-closed ;]
   catch ;

: PROV-MAIN-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/prov-main.f\" required"
      evaluate-closed ;]
   catch ;

: PROV-BAD-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/prov-bad.f\" required"
      evaluate-closed ;]
   catch ;

: DEFINER-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/definer-bad.f\" required"
      evaluate-closed ;]
   catch ;

: USER-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/user-bad.f\" required"
      evaluate-closed ;]
   catch ;

: FUNCTION-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/function-bad.f\" required"
      evaluate-closed ;]
   catch ;

: SHADOW-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/shadow-bad.f\" required"
      evaluate-closed ;]
   catch ;

: PLAIN-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/shadow-plain.f\" required"
      evaluate-closed ;]
   catch ;

: TEXT-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/text-bad.f\" required"
      evaluate-closed ;]
   catch ;

: TEXT-MADE-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/text-made-bad.f\" required"
      evaluate-closed ;]
   catch ;

: STRETCH-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/stretch-bad.f\" required"
      evaluate-closed ;]
   catch ;

: BUILT-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/built-bad.f\" required"
      evaluate-closed ;]
   catch ;

: CLAUSE-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/shadow-clause.f\" required"
      evaluate-closed ;]
   catch ;

: GLOBAL-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/shadow-global.f\" required"
      evaluate-closed ;]
   catch ;

: REST-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/definer-rest.f\" required"
      evaluate-closed ;]
   catch ;

: BUFFER-RC ( -- n )
   [: s\" require src/lib/task.f\nTASK:+USER RQC-BUF n\n"
      VERIFY:SOURCE-BUF-IN-SCOPE ;]
   catch ;

: BUFFER-BODY-RC ( -- n )
   [: s" : RQC-BUF-LEN ( -- bool ) 5 BUF:N>BLEN drop true ;"
      VERIFY:SOURCE-BUF-IN-SCOPE ;]
   catch ;

: NAMES-DECL-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/names-row.f\" required"
      evaluate-closed ;]
   catch ;

: NAMES-LIT-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/names-lit.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-SIG-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-sig.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-FIELD-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-field.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-LOCAL-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-local.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-MATCH-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-match.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-LIN-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-lin.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-REC-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-rec.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-NAMED-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-named.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-PAY-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-pay.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-LIT-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-lit-use.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-CON-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-con.f\" required"
      evaluate-closed ;]
   catch ;

: TYPE-CON-PKG-RC ( -- n )
   [: s\" s\" test/fixtures/require-check/type-con-pkg.f\" required"
      evaluate-closed ;]
   catch ;

: HAS ( str -- )
   {: s:str :}
   REJECTION:BUFFER$ s STR:CONTAINS? TTRUE ;

\ A load's rc is the rejection's, which names head and place.
: REJECTED-AT ( n str str -- )
   {: rc:n h:str p:str :}
   rc EXIT-STATUS:REJECTED T=  h HAS  p HAS ;

: BAD-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/bad.f` does not require" ;

: TOP-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/top-bad.f` does not require" ;

: TICK-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/tick-bad.f` does not require" ;

: EXPORT-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/export-bad.f` does not require" ;

: IS-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:LATER` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/is-bad.f` does not require" ;

: TRUSTED-AT ( -- str str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/trusted-bad.f` does not require"
   s" require-check/trusted-bad.f:6:23" ;

: TRUSTED-HEAD-AT ( -- str str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/trusted-head.f` does not require"
   s" require-check/trusted-head.f:6:24" ;

: TRUSTED-CLAUSE-AT ( -- str str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/trusted-clause.f` does not require"
   s" require-check/trusted-clause.f:6:50" ;

: EXPORT-AFTER-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/export-after.f` does not require" ;

: EXISTS-AGAIN-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `FS:EXISTS?` is defined in `src/lib/fs.f`, which `test/fixtures/require-check/exists-again.f` does not require" ;

: PROV-MAIN-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/prov-main.f` does not require" ;

: PROV-BAD-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-PROV-WORD:SEVEN` is defined in `test/fixtures/require-check/prov-sib.f`, which `test/fixtures/require-check/prov-bad.f` does not require" ;

: DEFINER-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-DEFINER:MAKE` is defined in `test/fixtures/require-check/definer.f`, which `test/fixtures/require-check/definer-bad.f` does not require" ;

: USER-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `TASK:+USER` is defined in `src/lib/task.f`, which `test/fixtures/require-check/user-bad.f` does not require" ;

: FUNCTION-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `FUNCTION:` is defined in `src/lib/ffi-abi.f`, which `test/fixtures/require-check/function-bad.f` does not require" ;

: COMMENT-HEAD ( -- str )
   s" error[E-UNTERMINATED-COMMENT]: the comment `(` opens is never closed" ;

: SHADOW-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `CWORK-BUFFER` is defined in `src/compiler/workspace.f`, which `test/fixtures/require-check/shadow-bad.f` does not require" ;

: PLAIN-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-GLOBAL` is defined in `test/fixtures/require-check/global.f`, which `test/fixtures/require-check/shadow-plain.f` does not require" ;

: TEXT-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/text-bad.f` does not require" ;

: TEXT-MADE-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-TEXT-MADE` is defined in `test/fixtures/require-check/text-made.f`, which `test/fixtures/require-check/text-made-bad.f` does not require" ;

: STRETCH-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-DEFINER:MAKE` is defined in `test/fixtures/require-check/definer.f`, which `test/fixtures/require-check/stretch-bad.f` does not require" ;

: BUILT-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/built-bad.f` does not require" ;

: CLAUSE-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `VARIADIC` is defined in `src/lib/ffi-abi.f`, which `test/fixtures/require-check/shadow-clause.f` does not require" ;

: GLOBAL-HEAD ( -- str )
   s" error[E-USING-SHADOW-GLOBAL]: `TYPED-VARIABLE` is both a global word and a public of used package `RQC-SHADOW-GLOBAL`" ;

: REST-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `TASK:+USER` is defined in `src/lib/task.f`, which `test/fixtures/require-check/definer-rest.f` does not require" ;

: REST-LAST-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-DEFINER:MAKE` is defined in `test/fixtures/require-check/definer.f`, which `test/fixtures/require-check/definer-rest.f` does not require" ;

\ A load's rc is the rejection of fixture w's name t of a type.f type at
\ line and column p, with the help a call's rejection gives.
: TYPE-REJECTED ( n str str str -- )
   {: rc:n t:str w:str p:str :}
   rc EXIT-STATUS:REJECTED T=
   SB-RESET  s" error[E-UNREQUIRED]: `" SB-APPEND  t SB-APPEND
   s" ` is defined in `test/fixtures/require-check/type.f`, which `test/fixtures/require-check/"
   SB-APPEND  w SB-APPEND  s" ` does not require" SB-APPEND  SB$ HAS
   SB-RESET  s" require-check/" SB-APPEND  w SB-APPEND  s" :" SB-APPEND
   p SB-APPEND  SB$ HAS
   SB-RESET
   s" = help: add `require test/fixtures/require-check/type.f` to `test/fixtures/require-check/"
   SB-APPEND  w SB-APPEND  s" `" SB-APPEND  SB$ HAS ;

: TYPE-PAY-HEAD ( -- str )
   s" error[E-UNREQUIRED]: `RQC-TYPE:kind` is defined in `test/fixtures/require-check/type.f`, which `test/fixtures/require-check/type-pay.f` does not require" ;

PATH-CAP BUFFER: DIR   variable DIR-U
PATH-CAP BUFFER: PROG  variable PROG-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PROG$ ( -- str ) PROG PROG-U @ >str ;

\ hb-build.f, with flag if it is not empty, builds program.f to PROG$.
: BUILD ( CMD:command str -- CMD:command n )
   {: f:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   f STR:LEN 0<> if f CMD:ARG+ then
   s" test/fixtures/require-check/program.f" CMD:ARG+
   s" -o" CMD:ARG+  PROG$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: BUILT-RUNS ( CMD:command str str -- CMD:command )
   {: f:str w:str :}
   f BUILD {: built:n :}
   built 0<> if CMD:ERR$ type cr then
   w T-LABEL  built 0 T=
   built 0<> if exit then
   CMD:RESET  PROG$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:OUT$ s" ran" STR:CONTAINS? TTRUE  rc 0 T= ;

: PROGRAM-CASES ( CMD:command -- CMD:command )
   s" " s" a program whose MAIN is in a file it requires builds and runs"
   BUILT-RUNS
   s" --repl" s" so does the hb --repl builds with it" BUILT-RUNS ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

PATH-CAP BUFFER: JOINED   PATH-CAP BUFFER: FIX-PATH

\ The file of that name in DIR$, valid until the next.
: IN-DIR ( str -- str )
   {: name:str :}
   DIR$ name JOINED FS:JOIN-PATH {: n:n :}
   JOINED n >str ;

: FIXTURE ( str -- str )
   {: name:str :}
   s" test/fixtures/require-check/warm" name FIX-PATH FS:JOIN-PATH {: n:n :}
   FIX-PATH n >str ;

\ The warm fixture a copied to DIR$'s file b.
: COPY-AS ( str str -- )
   {: a:str b:str :}
   a FIXTURE  b IN-DIR  FS:COPY-FILE-STREAM ;

: COPY-IN ( str -- )
   {: a:str :}
   a a COPY-AS ;

: WARM-SETUP ( -- )
   s" out" IN-DIR GE-WARM-ROOT
   s" m.f" COPY-IN  s" sib.f" COPY-IN
   s" inc-main.f" COPY-IN  s" inc.f" COPY-IN
   s" drop-main.f" COPY-IN  s" drop-part.f" COPY-IN
   s" move-main.f" COPY-IN  s" move-a.f" COPY-IN  s" move-part.f" COPY-IN
   s" order-main.f" COPY-IN  s" order-x.f" COPY-IN  s" order-e.f" COPY-IN
   s" top-main.f" COPY-IN  s" top-part.f" COPY-IN  s" top-a.f" COPY-IN
   s" top-word.f" COPY-IN
   s" text-main.f" COPY-IN  s" text-a.f" COPY-IN  s" text-b.f" COPY-IN
   s" text-own.f" COPY-IN  s" text-inc.f" COPY-IN  s" text-part.f" COPY-IN
   s" ty-main.f" COPY-IN  s" ty-part.f" COPY-IN  s" ty-a.f" COPY-IN
   s" ty-word.f" COPY-IN
   s" tl-main.f" COPY-IN  s" tl-part.f" COPY-IN  s" tl-a.f" COPY-IN
   s" tl-word.f" COPY-IN
   s" tr-main.f" COPY-IN  s" tr-part.f" COPY-IN  s" tr-a.f" COPY-IN
   s" tr-word.f" COPY-IN ;

: WARM-BUILD ( CMD:command str -- CMD:command n )
   {: a:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   a IN-DIR CMD:ARG+  s" -o" CMD:ARG+  s" prog" IN-DIR CMD:ARG+
   s" HABU_OUT" s" out" IN-DIR CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: COLD-BUILDS ( CMD:command str -- CMD:command )
   WARM-BUILD {: rc:n :}
   rc 0<> if CMD:ERR$ type cr then
   rc 0 T= ;

: ERR-HAS ( CMD:command str -- CMD:command )
   {: s:str :}
   CMD:ERR$ s STR:CONTAINS? TTRUE ;

\ DIR$'s file of that name, which the build's working directory is not above.
: NAME+ ( str -- )
   {: name:str :}
   DIR$ SOURCE-ROOT:CANONICAL drop SB-APPEND  s" /" SB-APPEND
   name SB-APPEND ;

\ The head of the rejection of a call of word, of file f, in file w.
: WARM-HEAD ( str str str -- str )
   {: word:str f:str w:str :}
   SB-RESET s" error[E-UNREQUIRED]: `" SB-APPEND word SB-APPEND
   s" ` is defined in `" SB-APPEND  f NAME+
   s" `, which `" SB-APPEND  w NAME+  s" ` does not require" SB-APPEND
   SB$ ;

\ The main file a builds warm and is rejected, the rejection naming the
\ call (word), the file of its word (f) and the file that does not require
\ it (w).
: REJECTS ( CMD:command str str str str -- CMD:command )
   {: a:str word:str f:str w:str :}
   a WARM-BUILD EXIT-STATUS:REJECTED T=
   word f w WARM-HEAD ERR-HAS ;

: M-REJECTS ( CMD:command str str -- CMD:command )
   {: a:str w:str :}
   a s" RQC-WARM-M:SEVEN" s" m.f" w REJECTS ;

PATH-CAP BUFFER: FOUND   variable FOUND-U

: FOUND! ( str -- )
   {: p:str :}
   p STR:DATA FOUND p STR:LEN BYTE-COPY  p STR:LEN FOUND-U ! ;

: PART-SEEN ( str -- )
   {: p:str :}
   p s" /top-part..f+1.hfo" STR:ENDS-WITH? if p FOUND! then ;

\ The change time of the file found.
: FOUND-CHANGED ( -- n n )
   FOUND FOUND-U @ >str FS:FILE-META {: size:n ms:n mns:n cs:n cns:n :}
   cs cns ;

: INC-CASE ( CMD:command -- CMD:command )
   s" an included file's dropped require rejects warm" T-LABEL
   s" inc-main.f" COLD-BUILDS  s" inc-edit.f" s" inc.f" COPY-AS
   s" inc-main.f" s" inc-main.f" M-REJECTS
   s" /inc-main.f:4:15" ERR-HAS ;

: DROP-CASE ( CMD:command -- CMD:command )
   s" an includer's dropped require rejects its included call warm" T-LABEL
   s" drop-main.f" COLD-BUILDS  s" drop-main-edit.f" s" drop-main.f" COPY-AS
   s" drop-main.f" s" drop-main.f" M-REJECTS
   s" /drop-part.f:2:15" ERR-HAS ;

: MOVE-CASE ( CMD:command -- CMD:command )
   s" an include made a require rejects its includer's caller warm" T-LABEL
   s" move-main.f" COLD-BUILDS  s" move-a-edit.f" s" move-a.f" COPY-AS
   s" move-main.f"
   s" RQC-WARM-P:SEVEN" s" move-part.f" s" move-main.f" REJECTS
   s" /move-main.f:3:15" ERR-HAS ;

: ORDER-CASE ( CMD:command -- CMD:command )
   s" a call before the file's own require rejects warm" T-LABEL
   s" order-main.f" COLD-BUILDS  s" order-e-edit.f" s" order-e.f" COPY-AS
   s" order-main.f" s" order-x.f" M-REJECTS
   s" /order-x.f:4:15" ERR-HAS ;

\ The change time of the object of top-part.f's part after its require: a
\ rebuild writes the same bytes, but moves it.
: PART-CHANGED ( -- n n )
   0 FOUND-U !  s" out/obj" IN-DIR ['] PART-SEEN FS:WALK-FILES
   FOUND-CHANGED ;

: TOP-CASE ( CMD:command -- CMD:command )
   s" a part's top-level call builds warm while its file is required" T-LABEL
   s" top-main.f" COLD-BUILDS  PART-CHANGED {: cs:n cns:n :}
   s" top-main.f" COLD-BUILDS
   s" and the part's object is not rebuilt" T-LABEL
   PART-CHANGED cns T= cs T=
   s" and rejects warm once it is not" T-LABEL
   s" top-a-edit.f" s" top-a.f" COPY-AS
   s" top-main.f"
   s" RQC-WARM-T:SEVEN" s" top-word.f" s" top-part.f" REJECTS
   s" /top-part.f:3:1" ERR-HAS
   s" and the part's object is not rebuilt there either" T-LABEL
   PART-CHANGED cns T= cs T= ;

: TEXT-CASE ( CMD:command -- CMD:command )
   s" a call only a text's require would grant rejects warm" T-LABEL
   s" text-main.f" COLD-BUILDS  s" text-main-edit.f" s" text-main.f" COPY-AS
   s" text-main.f" s" text-main.f" M-REJECTS
   s" /text-b.f:2:15" ERR-HAS
   s" and so does a call added to the file that evaluates it" T-LABEL
   s" text-own.f" COLD-BUILDS  s" text-own-edit.f" s" text-own.f" COPY-AS
   s" text-own.f" s" text-own.f" M-REJECTS
   s" /text-own.f:4:15" ERR-HAS
   s" and so does a call in a file its text included, once its own text does"
   T-LABEL
   s" text-inc.f" COLD-BUILDS  s" text-inc-edit.f" s" text-inc.f" COPY-AS
   s" text-inc.f" s" text-inc.f" M-REJECTS
   s" /text-part.f:2:15" ERR-HAS
   s" and it builds again once a text does" T-LABEL
   s" text-inc.f" COPY-IN  s" text-inc.f" COLD-BUILDS ;

: TY-CASE ( CMD:command -- CMD:command )
   s" a part's family that its file no longer requires rejects warm" T-LABEL
   s" ty-main.f" COLD-BUILDS  s" ty-a-edit.f" s" ty-a.f" COPY-AS
   s" ty-main.f"
   s" RQC-WARM-TY:kind" s" ty-word.f" s" ty-part.f" REJECTS
   s" /ty-part.f:3:20" ERR-HAS ;

: TL-CASE ( CMD:command -- CMD:command )
   s" and so does a linear type's" T-LABEL
   s" tl-main.f" COLD-BUILDS  s" tl-a-edit.f" s" tl-a.f" COPY-AS
   s" tl-main.f"
   s" rqc-warm-lin" s" tl-word.f" s" tl-part.f" REJECTS
   s" /tl-part.f:3:20" ERR-HAS ;

: TR-CASE ( CMD:command -- CMD:command )
   s" and so does a value record's" T-LABEL
   s" tr-main.f" COLD-BUILDS  s" tr-a-edit.f" s" tr-a.f" COPY-AS
   s" tr-main.f"
   s" rqc-warm-rec" s" tr-word.f" s" tr-part.f" REJECTS
   s" /tr-part.f:3:20" ERR-HAS ;

: WARM-CASES ( CMD:command -- CMD:command )
   INC-CASE  DROP-CASE  MOVE-CASE  ORDER-CASE  TOP-CASE  TEXT-CASE
   TY-CASE  TL-CASE  TR-CASE ;

\ The text of s past the first b.
: AFTER ( str str -- str )
   {: s:str b:str :}
   s b STR:FIND-SUB MATCH option
     none OF s" " ENDOF
     some OF IDX>N b STR:LEN + {: k:n :}
        s STR:DATA k +  s STR:LEN k - >str ENDOF
   ;MATCH ;

\ The text of s before the first b.
: BEFORE ( str str -- str )
   {: s:str b:str :}
   s b STR:FIND-SUB MATCH option
     none OF s" " ENDOF
     some OF IDX>N {: k:n :}  s STR:DATA k >str ENDOF
   ;MATCH ;

\ The require line the last child's help suggests.
: HELP-LINE$ ( CMD:command -- CMD:command str )
   CMD:ERR$ s" help: add `" AFTER s" ` to `" BEFORE ;

\ DIR$'s file f loaded in DIR$'s directory w, or the suite's where w is empty.
: LOAD-FROM ( CMD:command str str -- CMD:command n )
   {: f:str w:str :}
   CMD:RESET
   w STR:LEN 0 > if w IN-DIR CMD:CWD! then
   s" --load" CMD:ARG+  f IN-DIR CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: LOAD-IN ( CMD:command str -- CMD:command n ) s" " LOAD-FROM ;

\ DIR$'s file f of text h and then t, loaded in DIR$'s directory w, is rejected.
: REJECTED-FROM ( CMD:command str str str str -- CMD:command )
   {: f:str h:str t:str w:str :}
   SB-RESET  h SB-APPEND  t SB-APPEND
   f IN-DIR SB$ FS:WRITE-ALL
   f w LOAD-FROM EXIT-STATUS:REJECTED T= ;

\ DIR$'s file f of h, the require the last rejection suggests and t loads in
\ DIR$'s directory w.
: FOLLOWED-FROM ( CMD:command str str str str -- CMD:command )
   {: f:str h:str t:str w:str :}
   SB-RESET  h SB-APPEND  HELP-LINE$ SB-APPEND  s\" \n" SB-APPEND  t SB-APPEND
   f IN-DIR SB$ FS:WRITE-ALL
   f w LOAD-FROM {: rc:n :}
   rc 0<> if CMD:ERR$ type cr then
   rc 0 T= ;

\ DIR$'s file f of text h and then t is rejected, and loads once the require
\ suggested stands between them.
: FOLLOWED-AFTER ( CMD:command str str str -- CMD:command )
   {: f:str h:str t:str :}
   f h t s" " REJECTED-FROM  f h t s" " FOLLOWED-FROM ;

\ DIR$'s file f of text t is rejected, and loads after the require suggested.
: FOLLOWED ( CMD:command str str -- CMD:command )
   s" " swap FOLLOWED-AFTER ;

: OWN-NAME-CASE ( CMD:command -- CMD:command )
   s" the require suggested of an engine file the root holds the name of loads"
   T-LABEL
   s" own/src/lib" IN-DIR FS:MAKE-DIRS
   s" own/src/lib/fs.f" IN-DIR s\" \\ the root's own\n" FS:WRITE-ALL
   s" own/main.f" s\" : RQC-OWN ( -- bool ) s\q .\q FS:EXISTS? ;\n" FOLLOWED ;

: BLANK-CASE ( CMD:command -- CMD:command )
   s" and of a path that holds blanks" T-LABEL
   s\" blank/my \qlib" IN-DIR FS:MAKE-DIRS  s" blank/app" IN-DIR FS:MAKE-DIRS
   s\" blank/my \qlib/w f.f" IN-DIR s\" : RQC-BLANK ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" blank/app/sib.f" IN-DIR s\" s\\\q ../my \\qlib/w f.f\q required\n" FS:WRITE-ALL
   s" blank/app/main.f"
   s\" require sib.f\n: RQC-BLANK-M ( -- n ) RQC-BLANK ;\n" FOLLOWED ;

: MOVED-CASE ( CMD:command -- CMD:command )
   s" and after the file moves its root" T-LABEL
   s" moved/app" IN-DIR FS:MAKE-DIRS
   s" moved/lib.f" IN-DIR s\" : RQC-MOVED ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" moved/sib.f" IN-DIR s\" require lib.f\n" FS:WRITE-ALL
   s" moved/app/main.f"
   s\" s\q ..\q SOURCE-ROOT:ROOT!\nrequire sib.f\n"
   s\" : RQC-MOVED-M ( -- n ) RQC-MOVED ;\n" FOLLOWED-AFTER ;

\ Two programs read shared/mid/main.f, under the roots shared/mid and shared/app:
\ the line the first is told loads in the other.
: SHARED-CASE ( CMD:command -- CMD:command )
   s" and as the file spells its others, which a second program's root opens"
   T-LABEL
   s" shared/mid" IN-DIR FS:MAKE-DIRS  s" shared/app" IN-DIR FS:MAKE-DIRS
   s" shared/mid/leaf.f" IN-DIR s\" : RQC-LEAF ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" shared/mid/sib.f" IN-DIR s\" require ../mid/leaf.f\n" FS:WRITE-ALL
   s" shared/app/other.f" IN-DIR s\" require ../mid/main.f\n" FS:WRITE-ALL
   s" shared/mid/main.f"
   s\" require ../mid/sib.f\n"
   s\" : RQC-LEAF-M ( -- n ) RQC-LEAF ;\n" FOLLOWED-AFTER
   s" shared/app/other.f" LOAD-IN 0 T= ;

\ The children run in DIR$'s rooted/here, the one root that holds the files
\ the help names: the suite's directory is the tree, hb's engine root.
: ROOTED-CASE ( CMD:command -- CMD:command )
   s" and of a file only the working directory holds, after the root moves"
   T-LABEL
   s" rooted/here" IN-DIR FS:MAKE-DIRS  s" rooted/aside" IN-DIR FS:MAKE-DIRS
   s" rooted/here/rqc-rooted-leaf.f" IN-DIR
   s\" : RQC-ROOTED ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" rooted/here/rqc-rooted-lib.f" IN-DIR
   s\" require rqc-rooted-leaf.f\n" FS:WRITE-ALL
   s" rooted/here/main.f" {: f:str :}
   s\" require rqc-rooted-lib.f\ns\q ../aside\q SOURCE-ROOT:ROOT!\n" {: h:str :}
   s\" : RQC-ROOTED-M ( -- n ) RQC-ROOTED ;\n" {: t:str :}
   s" rooted/here" {: w:str :}
   f h t w REJECTED-FROM
   s" = expected: `require rqc-rooted-leaf.f` in" ERR-HAS
   s" = help: add `require rqc-rooted-leaf.f` to" ERR-HAS
   f h t w FOLLOWED-FROM
   s" and not by a name the engine root holds too" T-LABEL
   s" rooted/here/src/lib" IN-DIR FS:MAKE-DIRS
   s" rooted/here/src/lib/fs.f" IN-DIR
   s\" : RQC-ROOTED-FS ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" rooted/here/rqc-rooted-fs.f" IN-DIR
   s\" require src/lib/fs.f\n" FS:WRITE-ALL
   s" rooted/here/fs-main.f" {: g:str :}
   s\" require rqc-rooted-fs.f\ns\q ../aside\q SOURCE-ROOT:ROOT!\n" {: k:str :}
   s\" : RQC-ROOTED-FS-M ( -- n ) RQC-ROOTED-FS ;\n" {: u:str :}
   g k u w REJECTED-FROM  g k u w FOLLOWED-FROM ;

\ check.f --verify-only of the file f: its rc.
: VERIFY-CLI ( CMD:command str -- CMD:command n )
   {: f:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/check.f" CMD:ARG+  s" --" CMD:ARG+
   s" --verify-only" CMD:ARG+
   f CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The same verifier core, without starting a redundant CLI wrapper.
: VERIFY ( CMD:command str -- CMD:command n )
   {: f:str :}
   LSP-CHECK:RESET
   s" verify-only" LSP-CHECK:OPT
   f LSP-CHECK:FILE
   [: LSP-CHECK:RUN ;] DIR$ [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;] GT-CAPTURE-ACTION
   {: o:len e:len rc:n :}
   o LEN>N GT-OUT-U !  e LEN>N GT-ERR-U !
   rc ;

: VERIFY-ERR-HAS ( CMD:command str -- CMD:command )
   GT-ERR$ swap STR:CONTAINS? TTRUE ;

: VERIFIES ( CMD:command str str -- CMD:command )
   {: f:str w:str :}
   w T-LABEL
   f VERIFY {: rc:n :}
   rc 0<> if GT-ERR$ type cr then
   rc 0 T= ;

\ check.f --verify-only rejects the file f, naming head and place.
: VERIFY-REJECTS ( CMD:command str str str -- CMD:command )
   {: f:str h:str p:str :}
   f VERIFY EXIT-STATUS:REJECTED T=
   h VERIFY-ERR-HAS  p VERIFY-ERR-HAS ;

\ DIR$'s below/test/main.f sets its root to below and requires src/x.f, which
\ requires src/y.f of text y.
: BELOW-TREE ( str -- )
   {: y:str :}
   s" below/test" IN-DIR FS:MAKE-DIRS  s" below/src" IN-DIR FS:MAKE-DIRS
   s" below/src/y.f" IN-DIR y FS:WRITE-ALL
   s" below/src/x.f" IN-DIR
   s\" require src/y.f\n: RQC-BELOW-X ( -- n ) RQC-BELOW-Y ;\n" FS:WRITE-ALL
   s" below/test/main.f" IN-DIR
   s\" s\q ..\q SOURCE-ROOT:ROOT!\nrequire src/x.f\n" FS:WRITE-ALL ;

: BELOW-CASE ( CMD:command -- CMD:command )
   s" an entry below its tree that sets its root loads from any directory"
   T-LABEL
   s\" : RQC-BELOW-Y ( -- n ) 7 ;\n" BELOW-TREE
   s" below/test/main.f" {: f:str :}
   f s" below" LOAD-FROM 0 T=  f s" ." LOAD-FROM 0 T=  f LOAD-IN 0 T=
   s" and check.f --verify-only follows the root it sets" T-LABEL
   f IN-DIR VERIFY 0 T=
   s" and rejects a file it requires there" T-LABEL
   s\" : RQC-BELOW-Y ( -- n ) 7 ;\n: RQC-BELOW-BAD ( -- n ) s\q a\q ;\n"
   BELOW-TREE
   f IN-DIR s" error[E-MISMATCH]: RQC-BELOW-BAD ends with str on the stack"
   s" below/src/y.f:2:26" VERIFY-REJECTS
   s" and suggests the require the root it sets resolves" T-LABEL
   s\" : RQC-BELOW-Y ( -- n ) 7 ;\n" BELOW-TREE
   s" below/test/def.f" IN-DIR
   s\" s\q ..\q SOURCE-ROOT:ROOT!\nrequire src/x.f\n: RQC-BELOW-USE ( -- n ) RQC-BELOW-Y ;\n"
   FS:WRITE-ALL
   s" below/test/def.f" IN-DIR VERIFY EXIT-STATUS:REJECTED T=
   s" error[E-UNREQUIRED]: `RQC-BELOW-Y`" VERIFY-ERR-HAS
   s" = help: add `require src/y.f`" VERIFY-ERR-HAS
   s" and ends a root a file it requires sets with that file" T-LABEL
   s" below/src/src" IN-DIR FS:MAKE-DIRS
   s" below/src/n.f" IN-DIR
   s\" s\q src\q SOURCE-ROOT:ROOT!\n: RQC-BELOW-N ( -- n ) 1 ;\n" FS:WRITE-ALL
   s" below/src/z.f" IN-DIR s\" : RQC-BELOW-Z ( -- n ) 3 ;\n" FS:WRITE-ALL
   s" below/src/src/z.f" IN-DIR
   s\" : RQC-BELOW-Z ( -- n ) s\q trap\q ;\n" FS:WRITE-ALL
   s" below/test/leak.f" IN-DIR
   s\" s\q ..\q SOURCE-ROOT:ROOT!\nrequire src/n.f\nrequire src/z.f\n" FS:WRITE-ALL
   s" below/test/leak.f" IN-DIR VERIFY 0 T= ;

\ below/test/froot.f moves its root to below by its own directory, so a file
\ elsewhere that requires it, whose root ROOT! would move instead, loads it.
: FILE-ROOT-CASE ( CMD:command -- CMD:command )
   s" a file that sets its root by its own directory loads whoever loads it"
   T-LABEL
   s\" : RQC-BELOW-Y ( -- n ) 7 ;\n" BELOW-TREE
   s" below/test/froot.f" {: f:str :}
   f IN-DIR s\" s\q ..\q SOURCE-ROOT:FILE-ROOT!\nrequire src/x.f\n" FS:WRITE-ALL
   s" fother" IN-DIR FS:MAKE-DIRS
   s" fother/main.f" {: o:str :}
   o IN-DIR s\" require ../below/test/froot.f\n" FS:WRITE-ALL
   f s" below" LOAD-FROM 0 T=  f s" ." LOAD-FROM 0 T=  f LOAD-IN 0 T=
   o s" fother" LOAD-FROM 0 T=  o LOAD-IN 0 T=
   s" and check.f --verify-only follows the root it sets" T-LABEL
   f IN-DIR VERIFY 0 T=  o IN-DIR VERIFY 0 T=
   s" and rejects a file it requires there" T-LABEL
   s\" : RQC-BELOW-Y ( -- n ) 7 ;\n: RQC-BELOW-BAD ( -- n ) s\q a\q ;\n"
   BELOW-TREE
   o IN-DIR s" error[E-MISMATCH]: RQC-BELOW-BAD ends with str on the stack"
   s" below/src/y.f:2:26" VERIFY-REJECTS ;

: PATH-CASES ( CMD:command -- CMD:command )
   OWN-NAME-CASE  BLANK-CASE  MOVED-CASE  SHARED-CASE
   ROOTED-CASE  BELOW-CASE  FILE-ROOT-CASE ;

\ check.f --verify-only stops in the file f with no rejection, naming head and
\ place.
: VERIFY-STOPS ( CMD:command str str str -- CMD:command )
   {: f:str h:str p:str :}
   f VERIFY EXIT-STATUS:FAILURE T=
   h VERIFY-ERR-HAS  p VERIFY-ERR-HAS ;

\ check.f --verify-only passes the file f, follows its `[if]` and names no
\ place in the line p the block skips.
: VERIFY-SKIPS ( CMD:command str str str -- CMD:command )
   {: f:str p:str w:str :}
   f w VERIFIES
   GT-ERR$ s" W-CHECK-STOPPED" STR:CONTAINS? TFALSE
   GT-ERR$ p STR:CONTAINS? TFALSE ;

: USE-CASES ( CMD:command -- CMD:command )
   s" check.f --verify-only rejects a top-level token as the load does" T-LABEL
   s" test/fixtures/require-check/top-bad.f" TOP-HEAD
   s" require-check/top-bad.f:4:1" VERIFY-REJECTS
   s" and a tick" T-LABEL
   s" test/fixtures/require-check/tick-bad.f" TICK-HEAD
   s" require-check/tick-bad.f:3:3" VERIFY-REJECTS
   s" and an EXPORT operand" T-LABEL
   s" test/fixtures/require-check/export-bad.f" EXPORT-HEAD
   s" require-check/export-bad.f:5:8" VERIFY-REJECTS
   s" and an is target" T-LABEL
   s" test/fixtures/require-check/is-bad.f" IS-HEAD
   s" require-check/is-bad.f:6:26" VERIFY-REJECTS
   s" and a call in a trusted body" T-LABEL
   s" test/fixtures/require-check/trusted-bad.f" TRUSTED-AT VERIFY-REJECTS
   s" and one in a trusted definer before its does>" T-LABEL
   s" test/fixtures/require-check/trusted-head.f" TRUSTED-HEAD-AT VERIFY-REJECTS
   s" and one in its clause" T-LABEL
   s" test/fixtures/require-check/trusted-clause.f" TRUSTED-CLAUSE-AT VERIFY-REJECTS
   s" and an EXPORT operand after a body" T-LABEL
   s" test/fixtures/require-check/export-after.f" EXPORT-AFTER-HEAD
   s" require-check/export-after.f:7:8" VERIFY-REJECTS
   s" and a word hb carries that another file called first" T-LABEL
   s" test/fixtures/require-check/exists-again.f" EXISTS-AGAIN-HEAD
   s" require-check/exists-again.f:6:29" VERIFY-REJECTS
   s" and a comment the source ends inside at top level" T-LABEL
   s" test/fixtures/require-check/comment-top.f" COMMENT-HEAD
   s" require-check/comment-top.f:2:1" VERIFY-REJECTS
   s" and in a body" T-LABEL
   s" test/fixtures/require-check/comment-body.f" COMMENT-HEAD
   s" require-check/comment-body.f:2:22" VERIFY-REJECTS
   s" and leaves to the run a comment the word it stops at reads" T-LABEL
   s" test/fixtures/require-check/stop-comment.f"
   s" warning[W-CHECK-STOPPED]: the check leaves the source after `RVF2` to the run"
   s" require-check/stop-comment.f:3:1" VERIFY-STOPS
   s" test/fixtures/require-check/if-comment.f"
   s" require-check/if-comment.f:2"
   s" and passes one a false [if] skips" VERIFY-SKIPS
   s" if-escape.f" IN-DIR
   s\" \\ if-escape.f - a bad escape a false `[if]` skips.\nfalse [if] s\\\" \\xZZ\" [then]\n1 drop\n"
   FS:WRITE-ALL
   s" if-escape.f" IN-DIR  s" if-escape.f:2"
   s" and a bad escape a false [if] skips" VERIFY-SKIPS
   s" if-guards.f" IN-DIR
   s\" \\ if-guards.f - nine guards make one flag.\nfalse false false false false false false false false or or or or or or or or [if] s\\\" \\xZZ\" [then]\n1 drop\n"
   FS:WRITE-ALL
   s" if-guards.f" IN-DIR  s" if-guards.f:2"
   s" and one nine guards make false" VERIFY-SKIPS
   s" and a learned definer at top level" T-LABEL
   s" test/fixtures/require-check/definer-bad.f" DEFINER-HEAD
   s" require-check/definer-bad.f:4:3" VERIFY-REJECTS
   s" and a library definer at top level" T-LABEL
   s" test/fixtures/require-check/user-bad.f" USER-HEAD
   s" require-check/user-bad.f:2:1" VERIFY-REJECTS
   s" and FUNCTION:" T-LABEL
   s" test/fixtures/require-check/function-bad.f" FUNCTION-HEAD
   s" require-check/function-bad.f:2:1" VERIFY-REJECTS
   s" and a definer a using shadows, as unrequired" T-LABEL
   s" test/fixtures/require-check/shadow-bad.f" SHADOW-HEAD
   s" require-check/shadow-bad.f:8:4" VERIFY-REJECTS
   s" and such a plain call" T-LABEL
   s" test/fixtures/require-check/shadow-plain.f" PLAIN-HEAD
   s" require-check/shadow-plain.f:8:1" VERIFY-REJECTS
   s" and a call of a global spelled as a stack word" T-LABEL
   s" test/fixtures/require-check/nip-bad.f"
   s" error[E-UNREQUIRED]: `nip` is defined in `test/fixtures/require-check/nip.f`, which `test/fixtures/require-check/nip-bad.f` does not require"
   s" require-check/nip-bad.f:3:41" VERIFY-REJECTS
   s" test/fixtures/require-check/nip-own.f"
   s" and passes a local and a package's own word of that name" VERIFIES
   s" and a call in the file after text that requires its file" T-LABEL
   s" test/fixtures/require-check/text-bad.f" TEXT-HEAD
   s" require-check/text-bad.f:6:1" VERIFY-REJECTS
   s" and a call of a word another file's text makes" T-LABEL
   s" test/fixtures/require-check/text-made-bad.f" TEXT-MADE-HEAD
   s" require-check/text-made-bad.f:3:1" VERIFY-REJECTS
   s" and a definer after a name only evaluated text defines" T-LABEL
   s" test/fixtures/require-check/stretch-bad.f" STRETCH-HEAD
   s" require-check/stretch-bad.f:4:10" VERIFY-REJECTS
   s" and a call in the file in a body another file's definer opened" T-LABEL
   s" test/fixtures/require-check/built-bad.f" BUILT-HEAD
   s" require-check/built-bad.f:3:34" VERIFY-REJECTS
   s" and such a clause" T-LABEL
   s" test/fixtures/require-check/shadow-clause.f" CLAUSE-HEAD
   s" require-check/shadow-clause.f:7:3" VERIFY-REJECTS
   s" and as shadowed where it needs no require" T-LABEL
   s" test/fixtures/require-check/shadow-global.f" GLOBAL-HEAD
   s" require-check/shadow-global.f:7:1" VERIFY-REJECTS
   s" and each rejected token after a definer it rejects" T-LABEL
   s" test/fixtures/require-check/definer-rest.f" REST-HEAD
   s" require-check/definer-rest.f:4:1" VERIFY-REJECTS
   s" error[E-UNDEFINED]: cannot find word `RQC-REST-NAME`" VERIFY-ERR-HAS
   REST-LAST-HEAD VERIFY-ERR-HAS
   s" and `.(`, which no word is" T-LABEL
   s" test/fixtures/require-check/print-paren.f"
   s" error[E-UNDEFINED]: cannot find word `.(`"
   s" require-check/print-paren.f:2:20" VERIFY-REJECTS
   s" and a name no source defines in a package that declares an error code"
   T-LABEL
   s" test/fixtures/require-check/fault-undefined.f"
   s" error[E-UNDEFINED]: cannot find word `RQC-NO-SUCH-WORD`"
   s" require-check/fault-undefined.f:7:16" VERIFY-REJECTS
   s" and a qualified call of another package's private word there" T-LABEL
   s" test/fixtures/require-check/fault-private.f"
   s" error[E-UNDEFINED]: cannot find word `RQC-PL:HIDDEN`"
   s" require-check/fault-private.f:14:20" VERIFY-REJECTS
   s" and a `;` that closes no definition" T-LABEL
   s" test/fixtures/require-check/stray-end.f"
   s" error[E-NO-DEFINITION]: `;` ran with no definition open"
   s" require-check/stray-end.f:2:12" VERIFY-REJECTS
   s" and one after a library whose last call renders source" T-LABEL
   s" test/fixtures/require-check/open-leak.f"
   s" error[E-NO-DEFINITION]: `;` ran with no definition open"
   s" require-check/open-leak.f:3:8" VERIFY-REJECTS
   s" and a second `does>`, before any call its definition makes" T-LABEL
   s" test/fixtures/require-check/does-twice.f"
   s" error[E-DOES-TWICE]: `does>` appears twice in one definition"
   s" require-check/does-twice.f:5:41" VERIFY-REJECTS
   s" and in a trusted body" T-LABEL
   s" test/fixtures/require-check/trusted-twice.f"
   s" error[E-DOES-TWICE]: `does>` appears twice in one definition"
   s" require-check/trusted-twice.f:5:41" VERIFY-REJECTS
   s" and a using of a package no source makes" T-LABEL
   s" test/fixtures/require-check/using-bad.f"
   s" error[E-USING-UNKNOWN]: no package is named `RQC-NO-PACKAGE`"
   s" require-check/using-bad.f:2:7" VERIFY-REJECTS
   s" and an EXPORT outside a package" T-LABEL
   s" test/fixtures/require-check/export-outside.f"
   s" error[E-EXPORT-NO-PACKAGE]: `EXPORT` publishes a word from a package, and no package is open here"
   s" require-check/export-outside.f:2:1" VERIFY-REJECTS
   s" and a using past the most that may be open at once" T-LABEL
   s" test/fixtures/require-check/using-over.f"
   s" error[E-USING-OVERFLOW]: using `RQC-OVER` opens more usings than may be open at once"
   s" require-check/using-over.f:7:7" VERIFY-REJECTS
   s" and a colon in that using's name before its depth" T-LABEL
   s" test/fixtures/require-check/using-over-name.f"
   s" error[E-USING-BAD-NAME]: the package name `RQC-OVER:X` contains a colon"
   s" require-check/using-over-name.f:7:7" VERIFY-REJECTS
   s" and leaves to the run an EXPORT after text that may open a package" T-LABEL
   s" test/fixtures/require-check/export-text.f" VERIFY 0 T=
   s" warning[W-CHECK-DEFERRED]: the check leaves `EXPORT` to the run because rendered source may change what it does"
   VERIFY-ERR-HAS
   s" require-check/export-text.f:5:1" VERIFY-ERR-HAS
   s" and a family a SUMTYPE payload names, at its token" T-LABEL
   s" test/fixtures/require-check/type-pay.f" TYPE-PAY-HEAD
   s" require-check/type-pay.f:5:15" VERIFY-REJECTS
   s" test/fixtures/require-check/type-gen-use.f"
   s" and passes a type a definer's generates: declaration names" VERIFIES
   s" test/fixtures/require-check/gen-end.f"
   s" and a `;` that closes what a generates: definer opened" VERIFIES
   s" test/fixtures/require-check/text-good.f"
   s" and passes a call only evaluated text makes" VERIFIES
   s" test/fixtures/require-check/using-text.f"
   s" and a using of a package only evaluated text makes" VERIFIES
   s" test/fixtures/require-check/gen-using.f"
   s" and one a generates: definer's text makes" VERIFIES
   s" test/fixtures/require-check/built-good.f"
   s" and a call only a definer renders" VERIFIES
   s" test/fixtures/require-check/definer-good.f"
   s" and the definers once their files are required" VERIFIES
   s" test/fixtures/require-check/function-good.f"
   s" and FUNCTION: once its file is required" VERIFIES
   s" test/fixtures/require-check/names-row.f"
   s" and passes a names: declaration's target, which is no call" VERIFIES
   s" test/fixtures/require-check/names-lit.f"
   s" and a name in a literal, which is no call" VERIFIES
   s" test/fixtures/require-check/names-engine.f"
   s" and a names: declaration of an engine word" VERIFIES
   s" test/fixtures/require-check/definer-parses-use.f"
   s" check.f --verify-only reads a definer's parses: declaration, in its file and another" VERIFIES ;

\ The verifier child's --index of a source that calls a library word.
: INDEX-CASE ( CMD:command -- CMD:command )
   s" an --index, which follows no requires, judges no call" T-LABEL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/check-verify-child.f" CMD:ARG+
   s" --" CMD:ARG+  s" test/fixtures/require-check/exists-bad.f" CMD:ARG+
   s" --index" CMD:ARG+
   s\" \n: RQC-INDEXED ( -- bool ) s\" .\" FS:EXISTS? ;\n" CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ s" check-verify: verified" STR:CONTAINS? TTRUE ;

1024 BUFFER: FREE-IN
variable FREE-BOUND

\ Whether LINE is the use of BADY at byte 544 (18:3) bound to the good BADY at
\ byte 521 (17:3).
: FREE-USE? ( str -- bool )
   {: line:str :}
   line S\" check-verify: use {\"byte_start\":544," STR:STARTS-WITH?
   line S\" \"target_start\":521," STR:CONTAINS? and ;

: FREE-NAME-CASE ( CMD:command -- CMD:command )
   s" the verifier leaves a name a multi-error load rejected free" T-LABEL
   s" test/program-diagnostic-free-name.f" {: path:str :}
   10 FREE-IN c!
   path FREE-IN 1+ 1023 FS:READ-ALL {: got:n :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/check-verify-child.f" CMD:ARG+
   s" --" CMD:ARG+  path CMD:ARG+
   FREE-IN got 1+ >str CMD:IN!
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N 0 T=
   CMD:OUT$ s" E-DUPLICATE-DEFINITION" STR:CONTAINS? TFALSE
   0 FREE-BOUND !
   CMD:OUT$ 10 [: FREE-USE? if 1 FREE-BOUND +! then ;] STR:EACH-SPLIT
   FREE-BOUND @ 1 T= ;

: PROV-VERIFY-CASES ( CMD:command -- CMD:command )
   s" check.f --verify-only rejects a call in a provided file it includes"
   T-LABEL
   s" test/fixtures/require-check/prov-main.f" PROV-MAIN-HEAD
   s" require-check/prov-part.f:5:18" VERIFY-REJECTS
   s" and a call of such a file's word without its includer's require"
   T-LABEL
   s" test/fixtures/require-check/prov-bad.f" PROV-BAD-HEAD
   s" require-check/prov-bad.f:6:18" VERIFY-REJECTS
   s" test/fixtures/require-check/prov-good.f"
   s" and passes the file that requires its includer" VERIFIES ;

: VERIFY-CASES ( CMD:command -- CMD:command )
   s" check.f --verify-only rejects a call only another file's require loaded"
   T-LABEL
   s" test/fixtures/require-check/bad.f" VERIFY-CLI EXIT-STATUS:REJECTED T=
   BAD-HEAD ERR-HAS s" require-check/bad.f:5:18" ERR-HAS
   s" and passes the file that requires it" T-LABEL
   s" test/fixtures/require-check/good.f" VERIFY-CLI 0 T=
   s" check.f --verify-only rejects a call of a word hb carries with no require"
   T-LABEL
   s" test/fixtures/require-check/exists-bad.f" VERIFY EXIT-STATUS:REJECTED T=
   s" error[E-UNREQUIRED]: `FS:EXISTS?` is defined in `src/lib/fs.f`, which `test/fixtures/require-check/exists-bad.f` does not require"
   VERIFY-ERR-HAS
   s" test/fixtures/require-check/exists-good.f"
   s" and passes the file that requires it" VERIFIES
   s" test/fixtures/require-check/incl-req.f"
   s" and passes a file that includes a file, then requires it" VERIFIES
   USE-CASES  INDEX-CASE  FREE-NAME-CASE  PROV-VERIFY-CASES ;

public

: UNREQUIRED-CASE ( -- )
   s" a call of a word only another file's require loaded is rejected" T-LABEL
   REJECTION:CAPTURE  BAD-RC  REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   BAD-HEAD HAS
   s" require-check/bad.f:5:18" HAS
   s" = expected: `require test/fixtures/require-check/word.f` in `test/fixtures/require-check/bad.f`"
   HAS
   s" = found: no such require; one made by another file does not count" HAS
   s" = help: add `require test/fixtures/require-check/word.f` to `test/fixtures/require-check/bad.f`"
   HAS ;

: PROGRAM-CASE ( -- )
   s" habu-require-check" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" program" PROG FS:JOIN-PATH PROG-U !
   [: [: PROGRAM-CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally ;

: VERIFY-CASE ( -- )
   s" habu-require-verify" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: [: VERIFY-CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally ;

: LOAD-USE-CASE ( -- )
   s" a top-level call of such a word is rejected" T-LABEL
   REJECTION:CAPTURE  TOP-RC  REJECTION:BUFFER-OFF
   TOP-HEAD s" require-check/top-bad.f:4:1" REJECTED-AT
   s" and a tick of one" T-LABEL
   REJECTION:CAPTURE  TICK-RC  REJECTION:BUFFER-OFF
   TICK-HEAD s" require-check/tick-bad.f:3:3" REJECTED-AT
   s" and an EXPORT of one" T-LABEL
   REJECTION:CAPTURE  EXPORT-RC  REJECTION:BUFFER-OFF
   EXPORT-HEAD s" require-check/export-bad.f:5:8" REJECTED-AT
   s" and an is of one" T-LABEL
   REJECTION:CAPTURE  IS-RC  REJECTION:BUFFER-OFF
   IS-HEAD s" require-check/is-bad.f:6:26" REJECTED-AT
   s" and a call in a trusted body" T-LABEL
   REJECTION:CAPTURE  TRUSTED-RC  REJECTION:BUFFER-OFF
   TRUSTED-AT REJECTED-AT
   s" and one in a trusted definer before its does>" T-LABEL
   REJECTION:CAPTURE  TRUSTED-HEAD-RC  REJECTION:BUFFER-OFF
   TRUSTED-HEAD-AT REJECTED-AT
   s" and one in its clause" T-LABEL
   REJECTION:CAPTURE  TRUSTED-CLAUSE-RC  REJECTION:BUFFER-OFF
   TRUSTED-CLAUSE-AT REJECTED-AT
   s" and an EXPORT of one after a body" T-LABEL
   REJECTION:CAPTURE  EXPORT-AFTER-RC  REJECTION:BUFFER-OFF
   EXPORT-AFTER-HEAD s" require-check/export-after.f:7:8" REJECTED-AT
   s" and a call of a word hb carries that another file called first" T-LABEL
   REJECTION:CAPTURE  EXISTS-AGAIN-RC  REJECTION:BUFFER-OFF
   EXISTS-AGAIN-HEAD s" require-check/exists-again.f:6:29" REJECTED-AT
   s" and a learned definer at top level" T-LABEL
   REJECTION:CAPTURE  DEFINER-RC  REJECTION:BUFFER-OFF
   DEFINER-HEAD s" require-check/definer-bad.f:4:3" REJECTED-AT
   s" and a library definer at top level" T-LABEL
   REJECTION:CAPTURE  USER-RC  REJECTION:BUFFER-OFF
   USER-HEAD s" require-check/user-bad.f:2:1" REJECTED-AT
   s" and FUNCTION:" T-LABEL
   REJECTION:CAPTURE  FUNCTION-RC  REJECTION:BUFFER-OFF
   FUNCTION-HEAD s" require-check/function-bad.f:2:1" REJECTED-AT
   s" and a definer a using shadows, as unrequired" T-LABEL
   REJECTION:CAPTURE  SHADOW-RC  REJECTION:BUFFER-OFF
   SHADOW-HEAD s" require-check/shadow-bad.f:8:4" REJECTED-AT
   s" and such a plain call" T-LABEL
   REJECTION:CAPTURE  PLAIN-RC  REJECTION:BUFFER-OFF
   PLAIN-HEAD s" require-check/shadow-plain.f:8:1" REJECTED-AT
   s" and a call in the file after text that requires its file" T-LABEL
   REJECTION:CAPTURE  TEXT-RC  REJECTION:BUFFER-OFF
   TEXT-HEAD s" require-check/text-bad.f:6:1" REJECTED-AT
   s" and a call of a word another file's text makes" T-LABEL
   REJECTION:CAPTURE  TEXT-MADE-RC  REJECTION:BUFFER-OFF
   TEXT-MADE-HEAD s" require-check/text-made-bad.f:3:1" REJECTED-AT
   s" and a definer after a name only evaluated text defines" T-LABEL
   REJECTION:CAPTURE  STRETCH-RC  REJECTION:BUFFER-OFF
   STRETCH-HEAD s" require-check/stretch-bad.f:4:10" REJECTED-AT
   s" and a call in the file in a body another file's definer opened" T-LABEL
   REJECTION:CAPTURE  BUILT-RC  REJECTION:BUFFER-OFF
   BUILT-HEAD s" require-check/built-bad.f:3:34" REJECTED-AT
   s" and such a clause" T-LABEL
   REJECTION:CAPTURE  CLAUSE-RC  REJECTION:BUFFER-OFF
   CLAUSE-HEAD s" require-check/shadow-clause.f:7:3" REJECTED-AT
   s" and as shadowed where it needs no require" T-LABEL
   REJECTION:CAPTURE  GLOBAL-RC  REJECTION:BUFFER-OFF
   GLOBAL-HEAD s" require-check/shadow-global.f:7:1" REJECTED-AT
   s" and a library definer before other rejected tokens" T-LABEL
   REJECTION:CAPTURE  REST-RC  REJECTION:BUFFER-OFF
   REST-HEAD s" require-check/definer-rest.f:4:1" REJECTED-AT
   s" a buffer's scan, which follows no requires, judges no definer" T-LABEL
   REJECTION:CAPTURE  BUFFER-RC  REJECTION:BUFFER-OFF
   0 T=  REJECTION:BUFFER$ STR:LEN 0 T=
   s" and no call in a body" T-LABEL
   REJECTION:CAPTURE  BUFFER-BODY-RC  REJECTION:BUFFER-OFF
   0 T=  REJECTION:BUFFER$ STR:LEN 0 T=
   s" a names: declaration's target is no call" T-LABEL
   NAMES-DECL-RC 0 T=
   s" nor is a name in a literal" T-LABEL
   NAMES-LIT-RC 0 T= ;

: INCLUDED-CASE ( -- )
   s" a call in an included file is rejected as its includer's" T-LABEL
   REJECTION:CAPTURE  INCLUDE-RC  REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   s" error[E-UNREQUIRED]: `RQC-WORD:SEVEN` is defined in `test/fixtures/require-check/word.f`, which `test/fixtures/require-check/part-main.f` does not require"
   HAS
   s" require-check/part.f:4:21" HAS ;

: PROV-MAIN-CASE ( -- )
   s" a call in a provided file it includes is rejected as its includer's"
   T-LABEL
   REJECTION:CAPTURE  PROV-MAIN-RC  REJECTION:BUFFER-OFF
   PROV-MAIN-HEAD s" require-check/prov-part.f:5:18" REJECTED-AT ;

: PROV-BAD-CASE ( -- )
   s" and its words are rejected for a file not requiring its includer"
   T-LABEL
   REJECTION:CAPTURE  PROV-BAD-RC  REJECTION:BUFFER-OFF
   PROV-BAD-HEAD s" require-check/prov-bad.f:6:18" REJECTED-AT ;

: WARM-CASE ( -- )
   s" habu-require-warm" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: WARM-SETUP  [: WARM-CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally ;

: PATH-CASE ( -- )
   s" habu-require-path" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: [: PATH-CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally ;

: CARRIED-CASE ( -- )
   s" a call of a word of a file hb carries needs its require" T-LABEL
   REJECTION:CAPTURE  CARRIED-RC  REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   s" error[E-UNREQUIRED]: `BUF:N>BLEN` is defined in `src/lib/byte-buffer.f`, which `test/fixtures/require-check/carried-bad.f` does not require"
   HAS
   s" = help: add `require src/lib/byte-buffer.f`" HAS ;

PATH-CAP BUFFER: SAVED   variable SAVED-U
: SAVED$ ( -- str ) SAVED SAVED-U @ >str ;

\ DIR$'s linked/engine, the engine root, holds the suite's engine src through
\ a symlink; linked/reader/main.f calls a word of a file hb carries.
: LINKED-HELP ( -- )
   s" linked/engine" IN-DIR FS:MAKE-DIRS
   s" linked/reader" IN-DIR FS:MAKE-DIRS
   SB-RESET  SAVED$ SB-APPEND  s" /src" SB-APPEND
   SB$ s" linked/engine/src" IN-DIR FS:MAKE-SYMLINK
   s" linked/reader/main.f" IN-DIR
   s\" : RQC-LINKED ( -- bool ) s\q .\q FS:EXISTS? ;\n" FS:WRITE-ALL
   s" linked/engine" IN-DIR SOURCE-ROOT:ENGINE!
   REJECTION:CAPTURE
   [: s" linked/reader/main.f" IN-DIR required ;] catch
   REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   s" = help: add `require src/lib/fs.f`" HAS ;

: LINKED-CASE ( -- )
   s" an engine file is told by its name where the engine root's src is a symlink"
   T-LABEL
   s" habu-require-linked" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   SOURCE-ROOT:ENGINE$ {: e:str :}
   e STR:DATA SAVED e STR:LEN BYTE-COPY  e STR:LEN SAVED-U !
   [: LINKED-HELP ;] [: SAVED$ SOURCE-ROOT:ENGINE!  REMOVE ;] finally ;

\ DIR$'s moved/home/lib.f loads while moved/home is the engine root;
\ moved/reader/main.f calls its word once the root is moved/away.
: ENGINE-MOVED-HELP ( -- )
   s" moved/home" IN-DIR FS:MAKE-DIRS
   s" moved/away" IN-DIR FS:MAKE-DIRS
   s" moved/reader" IN-DIR FS:MAKE-DIRS
   s" moved/home/lib.f" IN-DIR
   s\" package RQC-HOMED\npublic\n: SEVEN ( -- n ) 7 ;\n;package\n" FS:WRITE-ALL
   s" moved/reader/main.f" IN-DIR
   s\" : RQC-HOMED-USE ( -- n ) RQC-HOMED:SEVEN ;\n" FS:WRITE-ALL
   s" moved/home" IN-DIR SOURCE-ROOT:ENGINE!
   s" moved/home/lib.f" IN-DIR required
   s" moved/away" IN-DIR SOURCE-ROOT:ENGINE!
   REJECTION:CAPTURE
   [: s" moved/reader/main.f" IN-DIR required ;] catch
   REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   SB-RESET  s" `RQC-HOMED:SEVEN` is defined in `" SB-APPEND
   s" moved/home/lib.f" NAME+  s" `" SB-APPEND  SB$ HAS
   s" = help: add `require ../home/lib.f`" HAS ;

: ENGINE-MOVED-CASE ( -- )
   s" a file loaded below an engine root is told by its name there once the root moves"
   T-LABEL
   s" habu-require-moved" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   SOURCE-ROOT:ENGINE$ {: e:str :}
   e STR:DATA SAVED e STR:LEN BYTE-COPY  e STR:LEN SAVED-U !
   [: ENGINE-MOVED-HELP ;] [: SAVED$ SOURCE-ROOT:ENGINE!  REMOVE ;] finally ;

\ A require of req under canon resolves to DIR$'s file name, loaded.
: CANON-RESOLVES ( str str -- ) {: req:str name:str :}
   SB-RESET  name NAME+
   req SOURCE-ROOT:RESOLVE TTRUE  SB$ STR:= TTRUE ;

\ A require of req under canon rejects as missing, searched at DIR$'s file
\ name; once name is made, it loads and resolves there.
: CANON-LATE ( str str -- ) {: req:str name:str :}
   REJECTION:CAPTURE  [: req required ;] catch  REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=
   SB-RESET  s" error[E-MISSING-SOURCE]: cannot open `" SB-APPEND
   req SB-APPEND  s" `" SB-APPEND  SB$ HAS
   SB-RESET  name NAME+  SB$ HAS
   name IN-DIR s\" \\ made after its first require\n" FS:WRITE-ALL
   req required
   req name CANON-RESOLVES ;

\ DIR$'s canon/ln is a symlink to deep/real, so ln/../peer.f is deep/peer.f, as
\ realpath reads it, never canon/peer.f; canon/main.f requires both through it.
: CANON-HELP ( -- )
   s" canon/deep/real" IN-DIR FS:MAKE-DIRS
   s" canon/deep/real/lib.f" IN-DIR s\" : RQC-CANON-LIB ( -- n ) 7 ;\n" FS:WRITE-ALL
   s" canon/deep/peer.f" IN-DIR s\" : RQC-CANON-PEER ( -- n ) 8 ;\n" FS:WRITE-ALL
   s" canon/peer.f" IN-DIR s\" : RQC-CANON-LEX ( -- n ) 9 ;\n" FS:WRITE-ALL
   s" deep/real" s" canon/ln" IN-DIR FS:MAKE-SYMLINK
   s" canon/main.f" IN-DIR
   s\" require ln/lib.f\nrequire ln/../peer.f\n" FS:WRITE-ALL
   s" canon/main.f" IN-DIR required
   s" canon" IN-DIR [:
      s" ln/lib.f" s" canon/deep/real/lib.f" CANON-RESOLVES
      s" deep/real/lib.f" s" canon/deep/real/lib.f" CANON-RESOLVES
      s" ln/../peer.f" s" canon/deep/peer.f" CANON-RESOLVES
      s" and a missing file's once it is made" T-LABEL
      s" late.f" s" canon/late.f" CANON-LATE
      s" ln/later.f" s" canon/deep/real/later.f" CANON-LATE
   ;] SOURCE-ROOT:WITH ;

: CANON-CASE ( -- )
   s" a require through a symlinked directory resolves as realpath does"
   T-LABEL
   s" habu-require-canon" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: CANON-HELP ;] ['] REMOVE finally ;

\ DIR$'s swap/kept, entered as a root, then replaced by a symlink to
\ swap/other: a path below it resolves into swap/other, as realpath reads it.
: SWAP-HELP ( -- )
   s" swap/kept" IN-DIR FS:MAKE-DIRS
   s" swap/other" IN-DIR FS:MAKE-DIRS
   s" swap/other/f.f" IN-DIR s\" \\ reached through the link\n" FS:WRITE-ALL
   s" swap/kept" IN-DIR [: ;] SOURCE-ROOT:WITH
   s" swap/kept" IN-DIR FS:REMOVE-TREE
   s" other" s" swap/kept" IN-DIR FS:MAKE-SYMLINK
   SB-RESET  s" swap/other/f.f" NAME+
   s" swap/kept/f.f" IN-DIR SOURCE-ROOT:CANONICAL TTRUE  SB$ STR:= TTRUE ;

PATH-CAP BUFFER: MOVE-TO

\ DIR$'s swap/k, entered as a root, moved to swap/k0 and replaced by a symlink
\ to k0: the link reaches the same directory, so stat64 of k reads k's old
\ st_dev and st_ino, yet a path below k resolves into k0, as realpath reads it.
: MOVE-HELP ( -- )
   s" swap/k" IN-DIR FS:MAKE-DIRS
   s" swap/k/f.f" IN-DIR s\" \\ reached through the link to its own directory\n"
   FS:WRITE-ALL
   s" swap/k" IN-DIR [: ;] SOURCE-ROOT:WITH
   DIR$ s" swap/k0" MOVE-TO FS:JOIN-PATH {: n:n :}
   s" swap/k" IN-DIR  MOVE-TO n >str  FS:RENAME-FILE
   s" k0" s" swap/k" IN-DIR FS:MAKE-SYMLINK
   SB-RESET  s" swap/k0/f.f" NAME+
   s" swap/k/f.f" IN-DIR SOURCE-ROOT:CANONICAL TTRUE  SB$ STR:= TTRUE ;

\ DIR$'s pol, the policy root, replaced by a symlink to out: pol/x.f, which is
\ out/x.f, lies outside the root.
: POLICY-SWAPPED ( -- )
   s" pol" IN-DIR FS:REMOVE-TREE
   s" out" s" pol" IN-DIR FS:MAKE-SYMLINK
   REJECTION:CAPTURE
   [: s" pol/x.f" IN-DIR SOURCE-ROOT:CONFINE drop ;] catch
   REJECTION:BUFFER-OFF
   EXIT-STATUS:REJECTED T=  s" lies outside the source root" HAS ;

: POLICY-SWAP-HELP ( -- )
   s" pol" IN-DIR FS:MAKE-DIRS
   s" out" IN-DIR FS:MAKE-DIRS
   s" out/x.f" IN-DIR s\" \\ outside the policy root\n" FS:WRITE-ALL
   s" pol" IN-DIR [: POLICY-SWAPPED ;] [: ;] SOURCE-ROOT:POLICY-WITH-ROOT ;

\ DIR$'s swap/gone, entered as a root, then removed and not replaced: it and a
\ path below it are missing, as realpath reads them.
: GONE-HELP ( -- )
   s" swap/gone" IN-DIR FS:MAKE-DIRS
   s" swap/gone" IN-DIR [: ;] SOURCE-ROOT:WITH
   s" swap/gone" IN-DIR FS:REMOVE-TREE
   SB-RESET  s" swap/gone" NAME+
   s" swap/gone" IN-DIR SOURCE-ROOT:CANONICAL TFALSE  SB$ STR:= TTRUE
   SB-RESET  s" swap/gone/f.f" NAME+
   s" swap/gone/f.f" IN-DIR SOURCE-ROOT:CANONICAL TFALSE  SB$ STR:= TTRUE ;

HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: MKFIFO-CALL mkfifo ( ^u8 n -- i32 ) ;FUNCTION

PATH-CAP BUFFER: WAKE-AT   variable WAKE-U
variable CALL-DONE   variable WAKE-FD
TASK:MIN-STACK TASK:TASK WAKE-TASK

: WAKE-TRY ( -- bool )
   CALL-DONE atomic@ 0<> if true exit then
   WAKE-AT WAKE-U @ >str FD:TRY-FIFO-WRITER MATCH option
      none OF false ENDOF
      some OF FD>N WAKE-FD !  true ENDOF
   ;MATCH ;

\ Once a reader has WAKE-AT open, writes it a byte and holds its write end until
\ CALL-DONE: an open that waits for a writer returns, and its read takes the
\ byte, so a case whose call would block fails and does not hang.
: WAKE-READER ( -- )
   ['] WAKE-TRY TEST-WAIT:POLL
   WAKE-FD @ 0 >= if
      WAKE-FD @ s" x" write drop
      [: CALL-DONE atomic@ 0<> ;] TEST-WAIT:POLL
      WAKE-FD @ close
   then
   0 TASK:RETURN ;

\ WAKE-READER on the FIFO at path, for the call before WAKE-END.
: WAKE-START ( str -- ) {: path:str :}
   path STR:DATA WAKE-AT path STR:LEN BYTE-COPY  path STR:LEN WAKE-U !
   0 CALL-DONE atomic!  -1 WAKE-FD !
   ['] WAKE-READER WAKE-TASK TASK:ACTIVATE ;

: WAKE-END ( -- )
   1 CALL-DONE atomic!
   WAKE-TASK TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;
[then]

HB-TARGET-LINUX? [if]
PATH-CAP BUFFER: FD-AT   PATH-CAP BUFFER: FD-LINK
variable LINKS

\ A descriptor of this process's, counted when its link reads s; one closed
\ since the listing is not.
: LINK-ENTRY ( str str -- ) {: name:str s:str :}
   s" /proc/self/fd" name FD-AT FS:JOIN-PATH {: n:n :}
   0 [: drop FD-AT n >str FD-LINK PATH-CAP SPAN:MAKE FS:READ-LINK ;] catch
   {: code:n :}
   code 0<> if drop exit then
   FD-LINK swap >str s STR:= if 1 LINKS +! then ;

\ This process's descriptors whose /proc/self/fd links read s.
: LINKS-TO ( str -- n ) {: s:str :}
   0 LINKS !  s" /proc/self/fd" [: s LINK-ENTRY ;] FS-LIST:EACH  LINKS @ ;

\ This process's descriptors on DIR$'s directory of that name, and on it once
\ removed, whose link the kernel then ends with " (deleted)".
: HELD ( str -- n ) SB-RESET NAME+ SB$ LINKS-TO ;
: HELD-GONE ( str -- n ) SB-RESET NAME+ s"  (deleted)" SB-APPEND SB$ LINKS-TO ;

\ DIR$'s hold/a, entered as a root, is held by one descriptor until a lookup
\ after its removal, as GONE-HELP removes swap/gone, makes REAL? drop it;
\ hold/b, live, until SOURCE-INPUT:RESET drops every kept root.
: HELD-HELP ( -- )
   s" hold/a" IN-DIR FS:MAKE-DIRS
   s" hold/a" IN-DIR [: ;] SOURCE-ROOT:WITH
   s" hold/a" HELD 1 T=
   s" hold/a" IN-DIR FS:REMOVE-TREE
   s" hold/a" IN-DIR SOURCE-ROOT:CANONICAL TFALSE drop
   s" hold/a" HELD-GONE 0 T=
   s" hold/b" IN-DIR FS:MAKE-DIRS
   s" hold/b" IN-DIR [: ;] SOURCE-ROOT:WITH
   s" hold/b" HELD 1 T=
   SOURCE-INPUT:RESET
   s" hold/b" HELD 0 T= ;

\ Inside hold/f, entered as a root: hold/f replaced by a FIFO, a missing
\ request below it leaves no descriptor on the FIFO.
: FIFO-SWAPPED ( -- )
   s" hold/f" IN-DIR FS:REMOVE-TREE
   s" hold/f" IN-DIR FS:>PATHZ $180 MKFIFO-CALL 0 T=
   s" hold/f" IN-DIR WAKE-START
   [: s" missing.f" SOURCE-ROOT:RESOLVE drop drop ;] ['] WAKE-END finally
   s" hold/f" HELD 0 T= ;

: FIFO-HELP ( -- )
   s" hold/f" IN-DIR FS:MAKE-DIRS
   s" hold/f" IN-DIR [: FIFO-SWAPPED ;] SOURCE-ROOT:WITH ;

: HELD-CASE ( -- )
   s" a kept root is held by one descriptor until it is dropped" T-LABEL
   s" habu-require-held" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: HELD-HELP
      s" and one replaced by a FIFO is not opened" T-LABEL
      FIFO-HELP ;] ['] REMOVE finally ;
[then]

HB-TARGET-WINDOWS? 0= [if]
1 BUFFER: FIFO-SINK

\ 0 0 0: an empty file's stamp.
: FIFO-READ-RC ( -- n )
   REJECTION:CAPTURE
   [: s" " s" pipe.f" IN-DIR FIFO-SINK 0 0 0 SOURCE-ROOT:READ-STAMPED ;] catch
   REJECTION:BUFFER-OFF ;

\ DIR$'s pipe.f is read with a byte in it from a writer this test holds open,
\ which a read would take as the file changing, and with no writer until a
\ reader waits on it.
: FIFO-SOURCE ( -- )
   s" pipe.f" IN-DIR FS:>PATHZ $180 MKFIFO-CALL 0 T=
   s" pipe.f" IN-DIR FS:OPEN-RDWR-NOFOLLOW {: fifo:fd :}
   fifo FD>N s" x" write 1 T=
   FIFO-READ-RC EXIT-STATUS:IOERR T=  s" is not a regular file" HAS
   fifo FD>N close
   s" pipe.f" IN-DIR WAKE-START  FIFO-READ-RC  WAKE-END
   EXIT-STATUS:IOERR T=  s" is not a regular file" HAS ;

: FIFO-CASE ( -- )
   s" a source file that is a FIFO is rejected at once, before any read" T-LABEL
   s" habu-require-fifo" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   ['] FIFO-SOURCE ['] REMOVE finally ;
[then]

: SWAP-CASE ( -- )
   s" a path below a root replaced by a symlink resolves as realpath does"
   T-LABEL
   s" habu-require-swap" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   [: SWAP-HELP
      s" and one moved and replaced by a symlink to itself resolves as realpath does"
      T-LABEL
      MOVE-HELP
      s" and one removed and not replaced is missing, as realpath reads it"
      T-LABEL
      GONE-HELP
      s" and a policy root so replaced rejects a path outside it" T-LABEL
      POLICY-SWAP-HELP ;] ['] REMOVE finally ;

: TYPE-CASE ( -- )
   s" a family named in a stack effect only another file's require loaded is rejected"
   T-LABEL
   REJECTION:CAPTURE  TYPE-SIG-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-sig.f" s" 4:18" TYPE-REJECTED
   s" and in a FIELD" T-LABEL
   REJECTION:CAPTURE  TYPE-FIELD-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-field.f" s" 3:45" TYPE-REJECTED
   s" and in a typed local" T-LABEL
   REJECTION:CAPTURE  TYPE-LOCAL-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-local.f" s" 3:47" TYPE-REJECTED
   s" and in a MATCH" T-LABEL
   REJECTION:CAPTURE  TYPE-MATCH-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-match.f" s" 4:27" TYPE-REJECTED
   s" and a global family in a construct" T-LABEL
   REJECTION:CAPTURE  TYPE-CON-RC  REJECTION:BUFFER-OFF
   s" rqc-type-gk" s" type-con.f" s" 3:33" TYPE-REJECTED
   s" and its package's family in a construct" T-LABEL
   REJECTION:CAPTURE  TYPE-CON-PKG-RC  REJECTION:BUFFER-OFF
   s" kind" s" type-con-pkg.f" s" 4:24" TYPE-REJECTED
   s" and a linear type in a stack effect" T-LABEL
   REJECTION:CAPTURE  TYPE-LIN-RC  REJECTION:BUFFER-OFF
   s" rqc-type-lin" s" type-lin.f" s" 3:18" TYPE-REJECTED
   s" and a value record in a stack effect" T-LABEL
   REJECTION:CAPTURE  TYPE-REC-RC  REJECTION:BUFFER-OFF
   s" rqc-type-rec" s" type-rec.f" s" 3:18" TYPE-REJECTED
   s" and a family a definer names by EFFECT:NAMED qualified" T-LABEL
   REJECTION:CAPTURE  TYPE-NAMED-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-named.f" s" 5:32" TYPE-REJECTED
   s" and in a SUMTYPE payload, at its token" T-LABEL
   REJECTION:CAPTURE  TYPE-PAY-RC  REJECTION:BUFFER-OFF
   s" RQC-TYPE:kind" s" type-pay.f" s" 5:15" TYPE-REJECTED
   s" a type or word only a definer's own text names needs no require" T-LABEL
   REJECTION:CAPTURE  TYPE-LIT-RC  REJECTION:BUFFER-OFF
   0 T=  REJECTION:BUFFER$ STR:LEN 0 T= ;

;package

T-RESET
RQC-TEST:UNREQUIRED-CASE
RQC-TEST:LOAD-USE-CASE
RQC-TEST:INCLUDED-CASE
s" it loads once it requires the file, with prefix and included words" T-LABEL
require test/fixtures/require-check/good.f
RQC-GOOD:SUM 21 T=
RQC-GOOD:SAME? TTRUE
RQC-TEST:PROV-MAIN-CASE
s" a provided file's words it includes load for its includer's requirer"
T-LABEL
require test/fixtures/require-check/prov-good.f
RQC-PROV-GOOD:SEVEN 7 T=
RQC-TEST:PROV-BAD-CASE
s" the definers run once their files are required" T-LABEL
require test/fixtures/require-check/definer-good.f
RQC-GOOD-FIVE 5 T=
require test/fixtures/require-check/function-good.f
RQC-GOOD-PID 0 > TTRUE
s" and words of text or a definer's body that call it load" T-LABEL
require test/fixtures/require-check/text-good.f
require test/fixtures/require-check/built-good.f
RQC-BUILT-SEVEN 7 T=  RQC-BUILT-TEXT 7 T=
RQC-TEST:CARRIED-CASE
s" it loads once it requires the carried file" T-LABEL
require test/fixtures/require-check/carried-good.f
RQC-CARRIED-GOOD:TOUCH TTRUE
RQC-TEST:TYPE-CASE
s" it loads once it requires the family's file" T-LABEL
require test/fixtures/require-check/type-good.f
RQC-TYPE-GOOD 1 T=
RQC-TEST:PROGRAM-CASE
RQC-TEST:WARM-CASE
RQC-TEST:PATH-CASE
RQC-TEST:VERIFY-CASE
RQC-TEST:LINKED-CASE
RQC-TEST:ENGINE-MOVED-CASE
RQC-TEST:CANON-CASE
RQC-TEST:SWAP-CASE
HB-TARGET-LINUX? [if] RQC-TEST:HELD-CASE [then]
HB-TARGET-WINDOWS? 0= [if] RQC-TEST:FIFO-CASE [then]
T-REPORT
