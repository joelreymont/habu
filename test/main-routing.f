\ main-routing.f - exercise the emitted engine's stdin and argv routing,
\ `--check`, `--json` and `--root` before a route included.
\ Needs HABU_UNDER_TEST set to the emitted candidate.

require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/string.f
require src/lib/string-option.f
require test/gate-common.f
require src/core/bytes.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package MAIN-ROUTING-TEST

private

create PATH-BUF PATH-CAP allot

: FILE$ ( -- str )
   s" route.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: READ$ ( -- str )
   s" read.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: STACK$ ( -- str )
   s" stack.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: ODD$ ( -- str )
   S\" q\"\\\nd.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: CHECK-A$ ( -- str )
   s" check-a.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: CHECK-B$ ( -- str )
   s" check-b.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: APP-SRC$ ( -- str )
   s" app.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: APP$ ( -- str )
   s" app" PATH-BUF GT-PATH PATH-BUF swap >str ;

: ROOTS$ ( -- str )
   s" roots.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: ROOTS-APP-SRC$ ( -- str )
   s" roots-app.f" PATH-BUF GT-PATH PATH-BUF swap >str ;

: ROOTS-APP$ ( -- str )
   s" roots-app" PATH-BUF GT-PATH PATH-BUF swap >str ;

\ A directory a root names, holding a seen.f.
: ZEN-DIR$ ( str -- str ) PATH-BUF GT-PATH PATH-BUF swap >str ;

\ A stdin program of several MiB, which the stream grows many times to hold.
$480000 constant LONG-SIZE
DYNAMIC-BUFFER PADDED u8

: RUN ( str [ -- ] -- ) {: input:str args :}
   GE-HB-RESET
   args execute
   GE-HB$ input GE-RUN-STDIN ;

: PASS ( str str -- ) {: want:str label:str :}
   label GE-EXPECT-OK
   want label GE-EXPECT-OUT
   s" " label GE-EXPECT-ERR ;

: FILE-ARG ( -- )
   FILE$ GE-ARG+ ;

: STACK-ARG ( -- )
   STACK$ GE-ARG+ ;

: PLAIN ( -- )
   S\" s\" PIPE\" type cr\n" [: FILE-ARG ;] RUN
   S\" FILE\n" s" a named file runs over a nonempty stdin" PASS
   s" Q" [: READ$ GE-ARG+ ;] RUN
   S\" Q\n" s" plain leaves stdin alone" PASS ;

: LOAD-ROUTE ( -- )
   s" Q" [: s" --load" GE-ARG+ READ$ GE-ARG+ ;] RUN
   S\" Q\n" s" load leaves stdin alone" PASS ;

: ODD-LOAD ( -- )
   s" " [: s" --load" GE-ARG+ ODD$ GE-ARG+ ;] RUN
   S\" ODD\n" s" load takes a path holding a quote, a backslash and a line feed" PASS ;

: NO-ARGS ( -- )
   S\" s\" PIPE\" type cr\n" [: ;] RUN
   S\" PIPE\n" s" no args reads stdin" PASS ;

\ A standalone engine flag does not read or run its stdin.
: VERSION ( -- )
   S\" s\" PIPE\" type cr\n" [: s" --version" GE-ARG+ ;] RUN
   s" version reports without running stdin" GE-EXPECT-OK
   s" 🐍 Habu — Checked Forth " s" version names the product" GE-EXPECT-OUT-HAS
   s" PIPE" s" version does not interpret its stdin" GE-EXPECT-OUT-LACKS
   s" " s" version writes no diagnostics" GE-EXPECT-ERR ;

: STACK-SCOPE ( -- )
   s" " [: STACK-ARG ;] RUN
   70 s" root file closes the user stack" GE-EXPECT-RC
   s" error[E-EVAL-RESIDUE]" s" root file closes the user stack" GE-EXPECT-ERR-HAS
   s" stack.f:1:1" s" root file closes the user stack" GE-EXPECT-ERR-HAS
   s" " [: s" --load" GE-ARG+ STACK-ARG ;] RUN
   70 s" required file closes the user stack" GE-EXPECT-RC
   s" error[E-EVAL-RESIDUE]" s" required file closes the user stack" GE-EXPECT-ERR-HAS ;

\ `s" A" type`, newlines, then `s" B" type cr`, LONG-SIZE bytes in all.
: LONG-TEXT ( -- )
   LONG-SIZE PADDED-RESERVE
   LONG-SIZE 0 do $0A i PADDED c! loop
   S\" s\" A\" type" {: head:str :}
   S\" s\" B\" type cr" {: tail:str :}
   head STR:DATA 0 PADDED head STR:LEN BYTE-COPY
   tail STR:DATA LONG-SIZE tail STR:LEN - 1 - PADDED tail STR:LEN BYTE-COPY ;

: LONG-STDIN ( -- )
   LONG-TEXT
   GE-HB-RESET
   GE-HB$ 0 PADDED LONG-SIZE >str GE-RUN-STDIN
   PADDED-RELEASE
   S\" AB\n" s" a stdin program past the stream's first sizes" GE-EXPECT-OUT
   s" " s" a stdin program past the stream's first sizes" GE-EXPECT-ERR
   s" a stdin program past the stream's first sizes" GE-EXPECT-OK ;

\ A check prints nothing to standard output: what the program types goes to the
\ null device, and its rejections to standard error.
: CHECK-STDIN ( -- )
   S\" s\" PIPE\" type cr\n: BAD ( -- n ) 1 2 ;\n" [: s" --check" GE-ARG+ ;] RUN
   s" check takes the program on stdin" {: label:str :}
   70 label GE-EXPECT-RC
   s" " label GE-EXPECT-OUT
   s" error[E-MISMATCH]" label GE-EXPECT-ERR-HAS ;

\ check-b.f defines BAD only when AW, from check-a.f, counts the two arguments.
: CHECK-LOAD ( -- )
   s" " [: s" --check" GE-ARG+ s" --load" GE-ARG+ CHECK-A$ GE-ARG+ CHECK-B$ GE-ARG+
      s" --" GE-ARG+ s" u" GE-ARG+ s" v" GE-ARG+ ;] RUN
   s" check loads the files before `--` and passes the arguments after it" {: label:str :}
   70 label GE-EXPECT-RC
   s" " label GE-EXPECT-OUT
   s" error[E-MISMATCH]" label GE-EXPECT-ERR-HAS
   s" check-b.f:2:" label GE-EXPECT-ERR-HAS ;

: CHECK-USAGE ( -- )
   s" " [: s" --check" GE-ARG+ s" --zork" GE-ARG+ ;] RUN
   64 s" check rejects an unknown flag as a usage error" GE-EXPECT-RC
   s" " [: s" --check" GE-ARG+ s" --load" GE-ARG+ ;] RUN
   64 s" check rejects a load of no file as a usage error" GE-EXPECT-RC
   s" " [: s" --check" GE-ARG+ s" --check" GE-ARG+ ;] RUN
   s" check rejects a second `--check` as a usage error" {: label:str :}
   64 label GE-EXPECT-RC
   s" error[E-HB-USAGE]: unknown flag `--check`" label GE-EXPECT-ERR-HAS ;

\ A check of BAD on stdin whose records are JSON.
: JSON-PASS ( str -- ) {: label:str :}
   70 label GE-EXPECT-RC
   s" " label GE-EXPECT-OUT
   S\" {\"severity\":\"error\",\"code\":\"E-MISMATCH\"," label GE-EXPECT-ERR-HAS
   s" error[" label GE-EXPECT-ERR-LACKS ;

: BAD$ ( -- str ) S\" : BAD ( -- n ) 1 2 ;\n" ;

: CHECK-JSON ( -- )
   BAD$ [: s" --check" GE-ARG+ s" --json" GE-ARG+ ;] RUN
   s" --json after --check" JSON-PASS
   BAD$ [: s" --json" GE-ARG+ s" --check" GE-ARG+ ;] RUN
   s" --json before --check" JSON-PASS
   BAD$ [: s" --json" GE-ARG+ s" --root" GE-ARG+ s" zen=/z" GE-ARG+ s" --check" GE-ARG+ ;] RUN
   s" --json, --root and --check share the leading flags" JSON-PASS ;

: JSON-USAGE ( str str -- ) {: want:str label:str :}
   64 label GE-EXPECT-RC
   s" " label GE-EXPECT-OUT
   SB-RESET  S\" {\"severity\":\"error\",\"code\":\"E-HB-USAGE\",\"message\":\"" SB-APPEND
   want SB-APPEND  SB$ label GE-EXPECT-ERR-HAS
   s" error[" label GE-EXPECT-ERR-LACKS ;

: CHECK-JSON-USAGE ( -- )
   s" " [: s" --json" GE-ARG+ FILE-ARG ;] RUN
   s" --json without --check is an unknown flag" {: label:str :}
   64 label GE-EXPECT-RC
   s" error[E-HB-USAGE]: unknown flag `--json`" label GE-EXPECT-ERR-HAS
   s" " [: s" --check" GE-ARG+ s" --json" GE-ARG+ s" --json" GE-ARG+ FILE-ARG ;] RUN
   s" unknown flag `--json`" s" check rejects a second `--json` as a usage error" JSON-USAGE
   s" " [: s" --check" GE-ARG+ s" --json" GE-ARG+ s" --root" GE-ARG+ s" zen" GE-ARG+ FILE-ARG ;] RUN
   s" `--root` takes NAME=DIR, not `zen`" s" a bad --root after --json is JSON" JSON-USAGE ;

\ `--overlay` takes the frames on stdin, so the program is never there.
: CHECK-OVERLAY-USAGE ( -- )
   s" " [: s" --overlay" GE-ARG+ FILE-ARG ;] RUN
   s" --overlay without --check is an unknown flag" {: label:str :}
   64 label GE-EXPECT-RC
   s" error[E-HB-USAGE]: unknown flag `--overlay`" label GE-EXPECT-ERR-HAS
   s" " [: s" --overlay" GE-ARG+ s" --check" GE-ARG+ s" --json" GE-ARG+ s" --overlay" GE-ARG+ FILE-ARG ;] RUN
   s" unknown flag `--overlay`" s" check rejects a second `--overlay` as a usage error" JSON-USAGE
   BAD$ [: s" --check" GE-ARG+ s" --overlay" GE-ARG+ s" --json" GE-ARG+ ;] RUN
   s" no program to check" s" --overlay with no program is a usage error" JSON-USAGE ;

\ roots.f shows the roots zen, none and a, then its first argument.
: ROOTS-LOAD ( -- )
   s" " [: s" --root" GE-ARG+ s" zen=/z" GE-ARG+ s" --root" GE-ARG+ s" a=b=c" GE-ARG+
      s" --load" GE-ARG+ ROOTS$ GE-ARG+ s" --" GE-ARG+ s" q" GE-ARG+ ;] RUN
   S\" /z\n-\nb=c\nq\n" s" --root names roots a loaded program reads, an absent name none" PASS
   s" " [: s" --root" GE-ARG+ s" zen=rel" GE-ARG+ ROOTS$ GE-ARG+ s" q" GE-ARG+ ;] RUN
   S\" rel\n-\n-\nq\n" s" --root keeps its directory as given before a program file" PASS
   s" " [: s" --root" GE-ARG+ s" zen=/z" GE-ARG+ s" --check" GE-ARG+ ROOTS$ GE-ARG+ s" q" GE-ARG+ ;] RUN
   s" " s" --root and --check share the leading flags" PASS ;

: BAD-ROOT ( str str -- ) {: want:str label:str :}
   64 label GE-EXPECT-RC
   s" error[E-HB-USAGE]: " label GE-EXPECT-ERR-HAS
   want label GE-EXPECT-ERR-HAS
   s" = help: give `--root NAME=DIR`" label GE-EXPECT-ERR-HAS
   s" " label GE-EXPECT-OUT ;

: ROOTS-USAGE ( -- )
   s" " [: s" --root" GE-ARG+ ;] RUN
   s" `--root` has no NAME=DIR after it" s" --root needs a NAME=DIR" BAD-ROOT
   s" " [: s" --root" GE-ARG+ s" zen" GE-ARG+ ROOTS$ GE-ARG+ ;] RUN
   s" `--root` takes NAME=DIR, not `zen`" s" --root rejects a value with no =" BAD-ROOT
   s" " [: s" --root" GE-ARG+ s" =/z" GE-ARG+ ROOTS$ GE-ARG+ ;] RUN
   s" not `=/z`" s" --root rejects an empty name" BAD-ROOT
   s" " [: s" --root" GE-ARG+ s" zen=" GE-ARG+ ROOTS$ GE-ARG+ ;] RUN
   s" not `zen=`" s" --root rejects an empty directory" BAD-ROOT
   s" " [: s" --root" GE-ARG+ s" zen=/a" GE-ARG+ s" --root" GE-ARG+ s" zen=/b" GE-ARG+
      ROOTS$ GE-ARG+ ;] RUN
   s" `--root` names `zen` twice" s" --root rejects a name given twice" BAD-ROOT ;

\ hb-build compiles roots-app.f, which requires seen.f from the directory zen
\ names, or zen-a's when no `--root` names zen, inside hb: built under
\ zen=<dir>, the program runs that dir's SEEN. An empty dir gives no `--root`.
: ROOTS-BUILD ( str -- ) {: dir:str :}
   GE-HB-RESET
   dir STR:LEN 0 > if
      s" --root" GE-ARG+  SB-RESET s" zen=" SB-APPEND dir SB-APPEND SB$ GE-ARG+
   then
   s" --load" GE-ARG+ s" tools/hb-build.f" GE-ARG+ s" --" GE-ARG+
   ROOTS-APP-SRC$ GE-ARG+ s" -o" GE-ARG+ ROOTS-APP$ GE-ARG+
   GE-HB$ GE-RUN-ENV
   s" an entry builds with or without --root" GE-EXPECT-OK ;

\ The builds after the first are warm: roots-app.f's part read zen, so it
\ compiles again when zen's directory changes, when zen goes and when it comes
\ back.
: ROOTS-BUILT ( -- )
   s" zen-a" ZEN-DIR$ ROOTS-BUILD
   GE-HB-RESET  s" --root" GE-ARG+ s" zen=/z" GE-ARG+  ROOTS-APP$ GE-RUN-ENV
   S\" A\n--root\n" s" an entry sees the builder's root as it compiles; the built program takes none" PASS
   s" zen-b" ZEN-DIR$ ROOTS-BUILD
   GE-HB-RESET  s" x" GE-ARG+  ROOTS-APP$ GE-RUN-ENV
   S\" B\nx\n" s" a warm build under another root compiles the entry again" PASS
   s" " ROOTS-BUILD
   GE-HB-RESET  s" x" GE-ARG+  ROOTS-APP$ GE-RUN-ENV
   S\" A\nx\n" s" a warm build without the root compiles the entry again" PASS
   s" zen-b" ZEN-DIR$ ROOTS-BUILD
   GE-HB-RESET  s" x" GE-ARG+  ROOTS-APP$ GE-RUN-ENV
   S\" B\nx\n" s" a warm build once the root is back compiles the entry again" PASS ;

: CHECK-BUILT ( -- )
   GE-HB-RESET
   s" --load" GE-ARG+ s" tools/hb-build.f" GE-ARG+ s" --" GE-ARG+
   APP-SRC$ GE-ARG+ s" -o" GE-ARG+ APP$ GE-ARG+
   GE-HB$ GE-RUN-ENV
   s" a program to give `--check` builds" GE-EXPECT-OK
   GE-HB-RESET  s" --check" GE-ARG+  APP$ GE-RUN-ENV
   S\" --check\n" s" a built program takes `--check` as its own argument" PASS ;

public

: MAIN ( -- )
   T-RESET
   s" habu-main-routing" GT-START
   FILE$ S\" s\" FILE\" type cr\n" FS:WRITE-ALL
   READ$ S\" create MAIN-ROUTE-READ-BYTE 1 allot\n0 MAIN-ROUTE-READ-BYTE 1 SPAN:MAKE read drop\nMAIN-ROUTE-READ-BYTE 1 >str type cr\n" FS:WRITE-ALL
   STACK$ S\" 7\n" FS:WRITE-ALL
   ODD$ S\" s\" ODD\" type cr\n" FS:WRITE-ALL
   CHECK-A$ S\" : AW ( -- n ) 2 ;\n" FS:WRITE-ALL
   CHECK-B$ S\" require check-a.f\nSCRIPT-ARGC AW = [if] : BAD ( -- n ) 1 2 ; [then]\n" FS:WRITE-ALL
   APP-SRC$ S\" : MAIN ( -- ) 0 SCRIPT-ARGV$ type cr ;\n" FS:WRITE-ALL
   ROOTS$ S\" : SHOW ( str -- ) SOURCE-ROOT:NAMED if type else drop s\" -\" type then cr ;\ns\" zen\" SHOW  s\" none\" SHOW  s\" a\" SHOW  0 SCRIPT-ARGV$ type cr\n" FS:WRITE-ALL
   SB-RESET
   S\" : ZEN ( -- str ) s\" zen\" SOURCE-ROOT:NAMED 0= if drop s\" " SB-APPEND
   s" zen-a" ZEN-DIR$ SB-APPEND
   S\" \" then ;\nZEN SOURCE-ROOT:ROOT!\nrequire seen.f\n: MAIN ( -- ) SEEN  0 SCRIPT-ARGV$ type cr ;\n" SB-APPEND
   ROOTS-APP-SRC$ SB$ FS:WRITE-ALL
   s" zen-a" ZEN-DIR$ FS:MAKE-DIRS  s" zen-a/seen.f" ZEN-DIR$ S\" : SEEN ( -- ) s\" A\" type cr ;\n" FS:WRITE-ALL
   s" zen-b" ZEN-DIR$ FS:MAKE-DIRS  s" zen-b/seen.f" ZEN-DIR$ S\" : SEEN ( -- ) s\" B\" type cr ;\n" FS:WRITE-ALL
   PLAIN LOAD-ROUTE ODD-LOAD NO-ARGS VERSION STACK-SCOPE LONG-STDIN
   CHECK-STDIN CHECK-LOAD CHECK-USAGE CHECK-JSON CHECK-JSON-USAGE
   CHECK-OVERLAY-USAGE CHECK-BUILT
   ROOTS-LOAD ROOTS-USAGE ROOTS-BUILT
   GT-CLEANUP
   T-REPORT ;

MAIN

;package
