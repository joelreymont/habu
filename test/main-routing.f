\ main-routing.f - exercise the emitted engine's stdin and argv routing,
\ `--check` before a route included.
\ Needs HABU_UNDER_TEST set to the emitted candidate.

require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/string.f
require test/gate-common.f
require src/core/bytes.f
require src/lib/fs.f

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
   64 s" check rejects a load of no file as a usage error" GE-EXPECT-RC ;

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
   PLAIN LOAD-ROUTE ODD-LOAD NO-ARGS STACK-SCOPE LONG-STDIN
   CHECK-STDIN CHECK-LOAD CHECK-USAGE CHECK-BUILT
   GT-CLEANUP
   T-REPORT ;

MAIN

;package
