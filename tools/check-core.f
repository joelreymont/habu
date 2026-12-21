\ check-core.f - the checked engine core behind tools/check.f: the pre-pass
\ (tools/check-verify-core.f) and the run stage in a child on the engine
\ src/lib/engine-candidate.f names, its output captured and replayed under the
\ subject's name. --verify-only stops before the run stage.

require src/core/exit-status.f
require src/lib/date.f
require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f                \ the run stage spawns with an environment
require src/lib/engine-candidate.f           \ and on the engine this names
require src/lib/signal.f                     \ check.f answers SIGTERM, SIGINT and SIGHUP
require src/lib/fmt.f                        \ the answer names a step that throws
require src/lib/source.f
require src/lib/argv.f
require tools/lint/text.f
require src/lib/source-lex.f
require tools/json-only-core.f
require tools/check-all-errors-core.f    \ loads src/habu/verify-source.f
require src/lib/adt/result.f
\ The require closure, and LSP-CHECK:VERIFY-BYTES: the check that stops before the
\ run stage, which --verify-only makes.
require tools/check-verify-core.f

package LSP-CHECK
using SOURCE                             \ the shared source-string emitters
using SOURCE-ROOT

$8000 constant CHK-OUT-CAP
$20000 constant CHK-ERR-CAP
\ --deadline-ms bounds the stage the call asks for: the run stage's child in
\ a check, the verifier child under --verify-only; without it that child has
\ CHK-DEADLINE-MS. A check's pre-pass verifier always has CHK-DEADLINE-MS. A
\ capture waits in poll(2), whose wait is an int of milliseconds, so no
\ deadline is longer than CHK-DEADLINE-MAX.
120000 constant CHK-DEADLINE-MS
$7FFFFFFF constant CHK-DEADLINE-MAX

0 constant CHK-SEL-NONE
1 constant CHK-SEL-SOURCE
2 constant CHK-SEL-FILE
3 constant CHK-SEL-LIST

10 constant CHK-LF
32 constant CHK-SP
45 constant CHK-DASH

create CHK-ROOT-BUF PATH-CAP allot
create CHK-SRC-PATH-BUF PATH-CAP allot
create CHK-RUN-PATH-BUF PATH-CAP allot
create CHK-SUBJECT-PATH-BUF PATH-CAP allot
create CHK-REPORT-PATH-BUF PATH-CAP allot
create CHK-SUBJ-BUF PATH-CAP allot
create CHK-SEL-LABEL-BUF PATH-CAP allot
create CHK-ONE 1 allot

\ The lazily allocated byte buffers hold addresses, so each is a declared
\ pointer cell: a raw `variable` would launder the address through a cell of
\ unknown type.
TYPED-VARIABLE CHK-OUT-BUF-A ^u8
TYPED-VARIABLE CHK-ERR-BUF-A ^u8

\ A buffer that holds a source, or text built from one, grows to what it
\ holds: the engine loads a source file of any size (src/core/include.f), so
\ the check rejects none for its size. The run file is the subject behind a
\ prefix.
DYNAMIC-BUFFER CHK-SRC-MEM u8
DYNAMIC-BUFFER CHK-RUN-MEM u8
DYNAMIC-BUFFER CHK-SEL-SRC-MEM u8
DYNAMIC-BUFFER CHK-REPORT-MEM u8
\ Each positional path whole: CHK-POS-MEM holds its bytes, CHK-POS-SPANS its
\ offset then length. CHK-POS-SET may move a span an earlier CHK-POS$ answered.
DYNAMIC-BUFFER CHK-POS-MEM u8
DYNAMIC-BUFFER CHK-POS-SPANS n
variable CHK-ARG-I
variable CHK-POS-N
variable CHK-POS-U
TYPED-VARIABLE CHK-JSON bool
variable CHK-ALL
variable CHK-VERIFY
variable CHK-STDIN-PATH-A
variable CHK-STDIN-PATH-U
variable CHK-DEADLINE                    \ the --deadline-ms value, 0 when none was given
variable CHK-SEL-MODE
variable CHK-SEL-SRC-U
variable CHK-SEL-LABEL-U
variable CHK-SRC-U
variable CHK-RUN-U
variable CHK-OUT-U
variable CHK-ERR-U
variable CHK-RC
variable CHK-LABEL-A
variable CHK-LABEL-U
variable CHK-SRC-A
variable CHK-SRC-PATH-U
variable CHK-RUN-PATH-U
variable CHK-SUBJECT-PATH-U
variable CHK-REPORT-PATH-U
variable CHK-SUBJ-U                      \ a named file's canonical path, 0 for any other input
variable CHK-ROOT-U
variable CHK-EXP-OUT-U

: CHK-PTR-U8-FIELD ( ^a -- ^^u8 )
   0 ptr-field ;

: CHK-PTR-U8@ ( ^a -- ^u8 )
   CHK-PTR-U8-FIELD @ ;

: CHK-PTR-U8! ( ^u8 ^a -- )
   CHK-PTR-U8-FIELD ! ;

: CHK-ALLOC-BUF ( n -- ^u8 )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop ;

\ A ROOM word makes room for n bytes and answers its buffer and that room, at
\ least one byte so the answer is always an address. Growth may move the
\ buffer, so a caller takes its address after the room it needs.
: CHK-SRC-ROOM ( n -- ^u8 n )
   1 max dup CHK-SRC-MEM-RESERVE 0 CHK-SRC-MEM swap ;

: CHK-SRC-BUF ( -- ^u8 )
   1 CHK-SRC-ROOM drop ;

\ Reads the file at a path into CHK-SRC whole. The buffer may move as it grows,
\ so a caller takes CHK-SRC-BUF after the read.
: CHK-SRC-READ ( str -- n )
   [: CHK-SRC-ROOM drop ;] READ-WHOLE-FILE ;

: CHK-RUN-ROOM ( n -- str )
   1 max dup CHK-RUN-MEM-RESERVE 0 CHK-RUN-MEM swap >str ;

: CHK-RUN-BUF ( -- ^u8 )
   1 CHK-RUN-ROOM STR:DATA ;

: CHK-OUT-BUF ( -- ^u8 )
   CHK-OUT-BUF-A @ 0= if CHK-OUT-CAP CHK-ALLOC-BUF CHK-OUT-BUF-A ! then
   CHK-OUT-BUF-A @ ;

: CHK-ERR-BUF ( -- ^u8 )
   CHK-ERR-BUF-A @ 0= if CHK-ERR-CAP CHK-ALLOC-BUF CHK-ERR-BUF-A ! then
   CHK-ERR-BUF-A @ ;

: CHK-SEL-SRC-ROOM ( n -- str )
   1 max dup CHK-SEL-SRC-MEM-RESERVE 0 CHK-SEL-SRC-MEM swap >str ;

: CHK-SEL-SRC-BUF ( -- ^u8 )
   1 CHK-SEL-SRC-ROOM STR:DATA ;

: CHK-WRITE ( n str -- ) {: fd:n s:str :}
   s STR:LEN 0= if exit then
   fd s write s STR:LEN <> if E-FS-IO throw then ;

: CHK-OUT ( str -- )
   1 swap CHK-WRITE ;

: CHK-ERR ( str -- )
   2 swap CHK-WRITE ;

: CHK-C! ( u8 -- )
   CHK-ONE c! ;

: CHK-ERR-C ( u8 -- )
   CHK-C!
   2 CHK-ONE 1 >str CHK-WRITE ;

: CHK-ERR-LN ( str -- )
   CHK-ERR
   CHK-LF CHK-ERR-C ;

: CHK-OUT-C ( u8 -- )
   CHK-C!
   1 CHK-ONE 1 >str CHK-WRITE ;

: CHK-OUT-LN ( str -- )
   CHK-OUT
   CHK-LF CHK-OUT-C ;

\ Prose that is no diagnostic goes to stdout under --verify-only, beside the
\ verifier's report, and under --json-errors, whose stderr carries packets
\ only; else to stderr.
: CHK-PROSE-OUT? ( -- bool )
   CHK-VERIFY @ 0<> CHK-JSON @ or ;

: CHK-EXPLAIN ( str -- )
   CHK-PROSE-OUT? if CHK-OUT else CHK-ERR then ;

: CHK-EXPLAIN-LN ( str -- )
   CHK-PROSE-OUT? if CHK-OUT-LN else CHK-ERR-LN then ;

\ A rejected command line is one record with no place: no source holds an
\ argument. CHK-USAGE-OPEN opens it and CHK-USAGE ends it, after any notes.
: CHK-USAGE-OPEN ( -- )
   CHK-JSON @ REJECTION:JSON!
   s" E-CHECK-USAGE" REJECTION:OPEN ;

: CHK-USAGE-ARG ( str -- )
   96 REJECTION:EMIT1  REJECTION:EMIT-STR  96 REJECTION:EMIT1 ;

\ Opens the record with the message pre, the argument s, then post.
: CHK-USAGE-SAY ( str str str -- ) {: pre:str s:str post:str :}
   CHK-USAGE-OPEN
   pre REJECTION:EMIT-STR  s CHK-USAGE-ARG  post REJECTION:EMIT-STR ;

: CHK-USAGE ( -- )
   REJECTION:HELP
   s" usage: tools/check.f [--json-errors] [--all-errors] [--deadline-ms ms] [--verify-only [--stdin-path path]] [--source-list file ... | prog.f]; --deadline-ms bounds the run, or the verifier under --verify-only" REJECTION:EMIT-STR
   EXIT-STATUS:USAGE REJECTION:STOP ;

: CHK-REJECT-ARG ( str str str -- )
   CHK-USAGE-SAY CHK-USAGE ;

: CHK-TWICE ( str -- )
   s" " swap s"  is given twice" CHK-REJECT-ARG ;

: CHK-NO-VALUE ( str -- )
   s" " swap s"  takes a value, and none follows it" CHK-REJECT-ARG ;

: CHK-THROW ( n -- )
   throw ;

: CHK-ARG$ ( n -- str )
   SCRIPT-ARGV$ ;

: CHK-ARG= ( n str -- bool ) {: idx:n s:str :}
   idx CHK-ARG$ s LINT-STR= ;

\ --stdin-path and --deadline-ms each consume the next token as their value.
: CHK-VALUED-ARG? ( n -- bool ) {: idx:n :}
   idx s" --stdin-path" CHK-ARG= idx s" --deadline-ms" CHK-ARG= or ;

\ Establish the output stream before parsing can reject an earlier argument:
\ whether option s is given. A valued option's value is skipped; -- ends
\ option parsing.
: CHK-OPT? ( str -- bool )
   {: s:str :}
   0 begin dup SCRIPT-ARGC < while
      dup s" --" CHK-ARG= if drop false exit then
      dup CHK-VALUED-ARG? if
         2 +
      else
         dup s CHK-ARG= if drop true exit then
         1+
      then
   repeat drop false ;

: CHK-DASH? ( str -- bool ) {: s:str :}
   s STR:LEN 0 > if s STR:DATA c@ CHK-DASH = else 0 0= 0= then ;

\ Positional path idx; every caller passes an idx from 0 below CHK-POS-N.
: CHK-POS$ ( n -- str ) {: idx:n :}
   idx 2 * CHK-POS-SPANS @ CHK-POS-MEM
   idx 2 * 1+ CHK-POS-SPANS @ >str ;

: CHK-POS-SET ( str n -- ) {: s:str idx:n :}
   CHK-POS-U @ {: off:n :}
   off s STR:LEN + 1+ CHK-POS-MEM-RESERVE
   s STR:DATA off CHK-POS-MEM s STR:LEN BYTE-COPY
   off s STR:LEN + CHK-POS-U !
   idx 2 * {: at:n :}
   at 2 + CHK-POS-SPANS-RESERVE
   off at CHK-POS-SPANS !  s STR:LEN at 1+ CHK-POS-SPANS ! ;

: CHK-ADD-POS ( str -- )
   CHK-POS-N @ CHK-POS-SET
   CHK-POS-N @ 1+ CHK-POS-N ! ;

\ The program given comes after the one selected before it.
: CHK-SECOND ( str -- )
   s" a second program " swap s" ; check.f checks one, or the files a `--source-list` names"
   CHK-USAGE-SAY
   CHK-SEL-MODE @ CHK-SEL-FILE = if s" first" REJECTION:NOTE  0 CHK-POS$ REJECTION:EMIT-STR then
   CHK-SEL-MODE @ CHK-SEL-SOURCE = if
      s" first" REJECTION:NOTE  CHK-SEL-LABEL-BUF CHK-SEL-LABEL-U @ >str REJECTION:EMIT-STR
   then
   CHK-USAGE ;

: CHK-LIST-OPT ( -- )
   CHK-SEL-MODE @
   case
      CHK-SEL-NONE of CHK-SEL-LIST CHK-SEL-MODE ! endof
      CHK-SEL-FILE of CHK-SEL-LIST CHK-SEL-MODE ! endof
      CHK-SEL-LIST of endof
      s" `--source-list` after the source text " CHK-SEL-LABEL-BUF CHK-SEL-LABEL-U @ >str s" "
      CHK-REJECT-ARG
   endcase ;

: CHK-OPT ( str -- ) {: s:str :}
   s s" json-errors" LINT-STR= if LINT-TRUE CHK-JSON ! exit then
   s s" all-errors" LINT-STR= if LINT-TRUE CHK-ALL ! exit then
   s s" source-list" LINT-STR= if CHK-LIST-OPT exit then
   s s" verify-only" LINT-STR= if LINT-TRUE CHK-VERIFY ! exit then
   s" unknown option " s s" " CHK-REJECT-ARG ;

public

: OPT ( str -- )
   CHK-OPT ;

: FILE ( str -- ) {: path:str :}
   CHK-SEL-MODE @
   case
      CHK-SEL-NONE of
         path CHK-ADD-POS
         CHK-SEL-FILE CHK-SEL-MODE !
      endof
      CHK-SEL-LIST of path CHK-ADD-POS endof
      path CHK-SECOND
   endcase ;

private

: CHK-PARSE-ONE ( str -- ) {: s:str :}
   s s" --json-errors" LINT-STR= if s" json-errors" OPT exit then
   s s" --all-errors" LINT-STR= if s" all-errors" OPT exit then
   s s" --source-list" LINT-STR= if s" source-list" OPT exit then
   s s" --verify-only" LINT-STR= if s" verify-only" OPT exit then
   s CHK-DASH? if s" unknown flag " s s" " CHK-REJECT-ARG then
   s FILE ;

: CHK-COLLECT-REST ( -- )
   begin CHK-ARG-I @ SCRIPT-ARGC < while
      CHK-ARG-I @ CHK-ARG$ FILE
      CHK-ARG-I @ 1+ CHK-ARG-I !
   repeat ;

: CHK-STDIN-PATH$ ( -- str )
   CHK-STDIN-PATH-A CHK-PTR-U8@ CHK-STDIN-PATH-U @ >str ;

\ The path stdin's text stands for under --verify-only, given once.
: CHK-PARSE-STDIN-PATH ( -- )
   CHK-ARG-I @ 1+ CHK-ARG-I !
   CHK-ARG-I @ SCRIPT-ARGC >= if s" --stdin-path" CHK-NO-VALUE then
   CHK-STDIN-PATH-U @ 0<> if s" --stdin-path" CHK-TWICE then
   CHK-ARG-I @ CHK-ARG$ {: s:str :}
   s STR:LEN 0= if s" " s" --stdin-path" s"  names an empty path" CHK-REJECT-ARG then
   s STR:DATA CHK-STDIN-PATH-A CHK-PTR-U8!
   s STR:LEN CHK-STDIN-PATH-U ! ;

: CHK-BAD-DEADLINE ( str -- ) {: s:str :}
   CHK-USAGE-OPEN
   s" `--deadline-ms` takes a whole number of milliseconds from 1 to " REJECTION:EMIT-STR
   CHK-DEADLINE-MAX REJECTION:EMIT-U  s" , not " REJECTION:EMIT-STR  s CHK-USAGE-ARG
   CHK-USAGE ;

: CHK-DEADLINE-SET ( str n -- ) {: s:str ms:n :}
   ms 1 < ms CHK-DEADLINE-MAX > or if s CHK-BAD-DEADLINE then
   ms CHK-DEADLINE ! ;

\ The deadline of the stage asked for, in milliseconds, given once: a whole
\ number from 1 to CHK-DEADLINE-MAX.
: CHK-PARSE-DEADLINE ( -- )
   CHK-ARG-I @ 1+ CHK-ARG-I !
   CHK-ARG-I @ SCRIPT-ARGC >= if s" --deadline-ms" CHK-NO-VALUE then
   CHK-DEADLINE @ 0<> if s" --deadline-ms" CHK-TWICE then
   CHK-ARG-I @ CHK-ARG$ {: s:str :}
   s STR:>NUMBER? MATCH option
      none OF s CHK-BAD-DEADLINE ENDOF
      some OF {: ms:n :} s ms CHK-DEADLINE-SET ENDOF

   ;MATCH ;

: CHK-PARSE-AT ( -- )
   CHK-ARG-I @ s" --stdin-path" CHK-ARG= if CHK-PARSE-STDIN-PATH exit then
   CHK-ARG-I @ s" --deadline-ms" CHK-ARG= if CHK-PARSE-DEADLINE exit then
   CHK-ARG-I @ CHK-ARG$ CHK-PARSE-ONE ;

: CHK-PARSE ( -- )
   0 CHK-ARG-I !
   begin CHK-ARG-I @ SCRIPT-ARGC < while
      CHK-ARG-I @ s" --" CHK-ARG= if
         CHK-ARG-I @ 1+ CHK-ARG-I !
         CHK-COLLECT-REST
         exit
      then
      CHK-PARSE-AT
      CHK-ARG-I @ 1+ CHK-ARG-I !
   repeat ;

: CHK-SELECT-CLEAR ( -- )
   CHK-SEL-NONE CHK-SEL-MODE !
   0 CHK-SEL-SRC-U !
   0 CHK-SEL-LABEL-U !
   0 CHK-POS-N !
   0 CHK-POS-U ! ;

: CHK-RUN-TEMP-CLEAR ( -- )
   0 CHK-SRC-U !
   0 CHK-RUN-U !
   0 CHK-OUT-U !
   0 CHK-ERR-U !
   0 CHK-RC !
   0 CHK-LABEL-U !
   s" " STR:DATA CHK-LABEL-A CHK-PTR-U8!
   s" " STR:DATA CHK-SRC-A CHK-PTR-U8!
   0 CHK-EXP-OUT-U !
   0 CHK-SUBJ-U ! ;

: CHK-RESET-CFG ( -- )
   0 CHK-ARG-I !
   false CHK-JSON !
   0 CHK-ALL !
   0 CHK-VERIFY !
   0 CHK-STDIN-PATH-U !
   0 CHK-DEADLINE !
   CHK-SELECT-CLEAR
   CHK-RUN-TEMP-CLEAR ;

: CHK-COPY! ( str ^u8 ^n -- ) {: s:str dst:^ lenp:^ :}
   s STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN lenp ! ;

: CHK-ROOT ( -- str )
   CHK-ROOT-BUF CHK-ROOT-U @ >str ;

: CHK-SRC-PATH ( -- str )
   CHK-SRC-PATH-BUF CHK-SRC-PATH-U @ >str ;

: CHK-RUN-PATH ( -- str )
   CHK-RUN-PATH-BUF CHK-RUN-PATH-U @ >str ;

: CHK-SUBJECT-PATH ( -- str )
   CHK-SUBJECT-PATH-BUF CHK-SUBJECT-PATH-U @ >str ;

: CHK-REPORT-PATH ( -- str )
   CHK-REPORT-PATH-BUF CHK-REPORT-PATH-U @ >str ;

: CHK-SUBJ$ ( -- str )
   CHK-SUBJ-BUF CHK-SUBJ-U @ >str ;

: CHK-SUBJ! ( str -- ) {: s:str :}
   s STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   s STR:DATA CHK-SUBJ-BUF s STR:LEN BYTE-COPY
   s STR:LEN CHK-SUBJ-U ! ;

: CHK-TEMP-CLEAN ( -- )
   CHK-ROOT-U @ 0= if exit then
   CHK-ROOT dup FS:EXISTS? if FS:REMOVE-TREE else drop then
   CHK-ROOT FS:CLEANUP-FORGET
   0 CHK-ROOT-U !
   0 CHK-SRC-PATH-U !
   0 CHK-RUN-PATH-U !
   0 CHK-SUBJECT-PATH-U !
   0 CHK-REPORT-PATH-U ! ;

: CHK-SESSION-CLEAR ( -- )
   CHK-RESET-CFG ;

public

: RESET ( -- )
   [: CHK-TEMP-CLEAN ;] catch {: rc:n :}
   CHK-SESSION-CLEAR
   rc 0<> if rc throw then ;

private

: CHK-LABEL-STDIN ( -- )
   s" <stdin>" dup STR:LEN CHK-LABEL-U !  STR:DATA CHK-LABEL-A CHK-PTR-U8! ;

: CHK-LABEL ( -- str )
   CHK-LABEL-A CHK-PTR-U8@ CHK-LABEL-U @ >str ;

: CHK-SOURCE ( -- str )
   CHK-SRC-A CHK-PTR-U8@ CHK-SRC-U @ >str ;

: CHK-SOURCE-BYTES ( -- str )
   CHK-SRC-PATH CHK-SRC-READ
   CHK-SRC-BUF swap >str ;

: CHK-LABEL! ( str -- ) {: s:str :}
   s STR:LEN CHK-LABEL-U !
   s STR:DATA CHK-LABEL-A CHK-PTR-U8! ;

: CHK-SOURCE! ( str -- ) {: s:str :}
   s STR:LEN CHK-SRC-U !
   s STR:DATA CHK-SRC-A CHK-PTR-U8! ;

: CHK-ENTRY$ ( str -- str )
   ENTRY-RESOLVE drop ;

\ The --all-errors core writes its records into a new report file, in the run's
\ mode; the caller closes the descriptor answered and gives the core stderr back.
: CHK-ALL-STREAM ( -- fd )
   CHK-REPORT-PATH FS:MODE-0644 FS:CREATE-NEW {: file:fd :}
   file CHECK-ALL-ERRORS:STREAM!
   CHK-JSON @ REJECTION:JSON!
   file ;

: CHK-WRITE-EXPANDED-SOURCE ( -- )
   CHK-SRC-PATH CHK-SRC-BUF CHK-EXP-OUT-U @ LEN>N >str FS:WRITE-ALL
   CHK-SRC-PATH CHK-SOURCE! ;

: CHK-EXP-APP ( str -- ) {: s:str :}
   s
   CHK-EXP-OUT-U @ LEN>N s STR:LEN + CHK-SRC-ROOM >LEN CHK-EXP-OUT-U SOURCE-APPEND-BYTES ;

: CHK-EXP-C ( n -- )
   CHK-EXP-OUT-U @ LEN>N 1+ CHK-SRC-ROOM >LEN CHK-EXP-OUT-U SOURCE-APPEND-C ;

\ A record of check.f's own stands in no source: it names the file NO-FILE$, as the loader
\ names a missing entry, and is in the run's mode.
: CHK-OPEN ( str -- ) {: code:str :}
   CHK-JSON @ REJECTION:JSON!
   REJECTION:NO-FILE$ REJECTION:FILE!
   code REJECTION:OPEN ;

\ Input given as bytes, on stdin or through SOURCE, has no file to name.
: CHK-RERUN ( -- )
   CHK-SEL-MODE @
   case
      CHK-SEL-FILE of
         s" run the program with `bin/hb " REJECTION:EMIT-STR  CHK-LABEL REJECTION:EMIT-STR
         s" `" REJECTION:EMIT-STR
      endof
      CHK-SEL-LIST of s" run each listed file alone with `bin/hb FILE`" REJECTION:EMIT-STR endof
      s" pipe the program to `bin/hb`" REJECTION:EMIT-STR
   endcase ;

: CHK-UNSAFE-BYTE? ( ^u8 -- bool ) {: p:^ :}
   [: p 1 >str SOURCE-QPATH-CHECK ;] catch {: rc:n :}
   rc E-FS-PATH-UNSAFE = if true exit then
   rc 0<> if rc throw then
   false ;

\ The offset of the first byte of s SOURCE-QPATH-CHECK rejects, else its length.
: CHK-UNSAFE-AT ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do  s STR:DATA i + CHK-UNSAFE-BYTE? if i unloop exit then  loop
   s STR:LEN ;

: CHK-BYTE-NAME ( n -- ) {: c:n :}
   c 34 = if s" a double quote" REJECTION:EMIT-STR exit then
   c 92 = if s" a backslash" REJECTION:EMIT-STR exit then
   c 10 = if s" a LF" REJECTION:EMIT-STR exit then
   c 13 = if s" a CR" REJECTION:EMIT-STR exit then
   c 0= if s" a NUL" REJECTION:EMIT-STR exit then
   s" the byte " REJECTION:EMIT-STR  c REJECTION:EMIT-U ;

\ w is what was judged, a path or a label; h says how to change it.
: CHK-PATH-UNSAFE ( str str str -- ) {: s:str w:str h:str :}
   s CHK-UNSAFE-AT {: at:n :}
   s" E-FS-PATH-UNSAFE" CHK-OPEN
   s" the " REJECTION:EMIT-STR  w REJECTION:EMIT-STR  s"  `" REJECTION:EMIT-STR
   s REJECTION:EMIT-ESC
   s" ` holds a double quote, backslash, CR, LF or NUL, so the run cannot quote it" REJECTION:EMIT-STR
   s" found" REJECTION:NOTE
   s STR:DATA at + c@ CHK-BYTE-NAME  s"  at byte " REJECTION:EMIT-STR  at REJECTION:EMIT-U
   REJECTION:HELP  h REJECTION:EMIT-STR
   REJECTION:KEEP
   EXIT-STATUS:USAGE CHK-THROW ;

: CHK-QPATH-JUDGE ( str str str -- ) {: s:str w:str h:str :}
   [: s SOURCE-QPATH-CHECK ;] catch {: rc:n :}
   rc 0= if exit then
   rc E-FS-PATH-UNSAFE = if s w h CHK-PATH-UNSAFE then
   rc throw ;

: CHK-EXP-QPATH ( str -- ) {: s:str :}
   s s" path" s" rename or move the file so its path holds none of them" CHK-QPATH-JUDGE
   s
   CHK-EXP-OUT-U @ LEN>N s STR:LEN SOURCE-QPATH-BYTES + CHK-SRC-ROOM >LEN
   CHK-EXP-OUT-U SOURCE-APPEND-QPATH ;

\ A named file is loaded the way the command line loads it: the engine turns
\ `--load PATH` into `s" PATH" script-required`, which resolves PATH as an
\ entry, so the file's own relative requires resolve against its directory. The
\ path is the canonical one the file's closure entry holds, so the child's
\ working directory does not matter. The child's own JSON diagnostics for a file
\ it loads by path carry that file's line and column, which the engine counts
\ itself.
: CHK-APPEND-ENTRY ( str -- )
   CHK-EXP-QPATH
   CHK-SP CHK-EXP-C
   s" script-required" CHK-EXP-APP
   CHK-LF CHK-EXP-C ;

\ A source list loads its files as `bin/hb --load` loads the files it names:
\ each is an entry, so a listed file's own relative requires resolve against
\ its directory. A `required` would make the working directory the root of a
\ file below it (src/core/include.f SEARCH-ROOTS), and resolve them there.
\ Boot-owned dependencies are recorded portably relative to the current tree.
\ Materializing their canonical absolute spelling makes the child miss its boot
\ entry and reload a family such as option; paths outside the tree remain
\ absolute and retain their distinct application identity.
: CHK-APPEND-LISTED ( str -- )
   SOURCE-ROOT:CWD$ SOURCE-ROOT:RELATIVE CHK-APPEND-ENTRY ;

\ Standard input holds a source of any size, read to its end into CHK-SRC with
\ no size to start from.
: CHK-READ-STDIN ( -- n )
   0 [: CHK-SRC-ROOM drop ;] READ-WHOLE-FD ;

\ A source given as bytes, on stdin or through SOURCE, is the file CHK-SRC-PATH
\ the run loads, so its requires resolve as they will there.
: CHK-MATERIALIZE-BYTES ( -- )
   CHK-SRC-PATH CHK-SRC-BUF CHK-SRC-U @ >str FS:WRITE-ALL
   CHK-SRC-PATH CHK-SOURCE! ;

: CHK-MATERIALIZE-STDIN ( -- )
   CHK-LABEL-STDIN
   CHK-READ-STDIN CHK-SRC-U !
   CHK-MATERIALIZE-BYTES ;

\ Whether q holds for every position. An input set that is all sources the
\ engine provides is rejected at each input: a run loads nothing from one.
: CHK-INPUTS-ALL? ( [ str -- bool ] -- bool ) {: q :}
   CHK-POS-N @ 0 ?do
      i CHK-POS$ q execute 0= if unloop false exit then
   loop
   true ;

\ The canonical path of a command-line path; the loader place after it is empty.
: CHK-CANON-PATH ( str str -- str bool )
   drop CANONICAL ;

\ Position idx becomes its canonical path when it exists. A missing one stays
\ as written, so its entry's resolution rejects it as the load does.
: CHK-RESOLVE-POS ( n -- bool ) {: idx:n :}
   idx CHK-POS$ {: pos:str :}
   s" " pos [: CHK-CANON-PATH ;] LOADER:RESOLVE {: path:str exists:bool :}
   exists if path idx CHK-POS-SET then
   exists ;

\ An existing input that is no file gets the load's record: a directory's
\ EISDIR, or for any other non-file the stamping reader's.
: CHK-NO-INPUT ( str -- ) {: s:str :}
   s" " s CHK-IRREGULAR ;


: CHK-ENGINE-PROVIDED ( str -- ) {: s:str :}
   s" E-ENGINE-PROVIDED" CHK-OPEN
   s" the engine provides `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" `, so a check loads nothing from it" REJECTION:EMIT-STR
   REJECTION:HELP
   s" rebuild bin/hb to check a change to it" REJECTION:EMIT-STR
   REJECTION:KEEP ;

: CHK-CHECK-INPUTS ( -- )
   CHK-POS-N @ 0 ?do  i CHK-RESOLVE-POS drop  loop
   [: REQUIRE-REG:ENGINE-PROVIDES? ;] CHK-INPUTS-ALL? 0= if exit then
   CHK-POS-N @ 0 ?do  i CHK-POS$ CHK-ENGINE-PROVIDED  loop
   EXIT-STATUS:REJECTED CHK-THROW ;

\ The run stage quotes the label into REJECTION:LABEL! only after the stages
\ that read the source, so a label the materializer takes from its caller is
\ judged as soon as it is set. stdin and a source list carry fixed labels.
: CHK-CHECK-LABEL ( -- )
   CHK-LABEL s" label" s" pass a label that holds none of them" CHK-QPATH-JUDGE ;

\ Both spellings the run quotes, the entry in the loader line and the label,
\ are the canonical path.
: CHK-MATERIALIZE-FILE ( -- )
   CHK-CHECK-INPUTS
   0 CHK-POS$ CHK-LABEL!
   0 CHK-EXP-OUT-U !
   CHK-LABEL CHK-ENTRY$ CHK-SUBJ!
   CHK-SUBJ$ CHK-APPEND-ENTRY
   CHK-JSON @ if CHK-SUBJ$ CHK-LABEL! else CHK-CHECK-LABEL then
   CHK-WRITE-EXPANDED-SOURCE ;

: CHK-MATERIALIZE-SOURCE ( -- )
   CHK-SEL-SRC-U @ CHK-SRC-ROOM drop
   {: dst:^ :}
   CHK-SEL-SRC-BUF dst CHK-SEL-SRC-U @ BYTE-COPY
   CHK-SEL-SRC-U @ CHK-SRC-U !
   CHK-SEL-LABEL-BUF CHK-SEL-LABEL-U @ >str CHK-LABEL!
   CHK-CHECK-LABEL
   CHK-MATERIALIZE-BYTES ;

\ Every listed file resolves before any is checked, as `--load` resolves its
\ files before any runs.
: CHK-LIST-RESOLVES ( -- )
   CHK-POS-N @ 0 ?do
      s" " i CHK-POS$ [: drop ENTRY-RESOLVE ;] LOADER:RESOLVE drop drop
   loop ;

: CHK-MATERIALIZE-LIST ( -- )
   CHK-POS-N @ 0= if s" " s" --source-list" s"  names no file" CHK-REJECT-ARG then
   CHK-CHECK-INPUTS
   CHK-LIST-RESOLVES
   s" <source-list>" CHK-LABEL!
   0 CHK-EXP-OUT-U !
   0 begin dup CHK-POS-N @ < while
      dup CHK-POS$ CHK-APPEND-LISTED
      1+
   repeat drop
   CHK-WRITE-EXPANDED-SOURCE ;

public

: SOURCE ( str str -- )
   {: src:str label:str :}
   CHK-SEL-MODE @ CHK-SEL-NONE <> if label CHK-SECOND then
   label STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   src STR:LEN CHK-SEL-SRC-ROOM STR:DATA
   {: dst:^ :}
   src STR:DATA dst src STR:LEN BYTE-COPY
   label STR:DATA CHK-SEL-LABEL-BUF label STR:LEN BYTE-COPY
   src STR:LEN CHK-SEL-SRC-U !
   label STR:LEN CHK-SEL-LABEL-U !
   CHK-SEL-SOURCE CHK-SEL-MODE ! ;

private

\ The root is canonical, as the engine names a loaded file, and registered for
\ removal at exit when held: a `die` below never unwinds to CHK-TEMP-CLEAN.
: CHK-MAKE-TEMP ( -- )
   s" habu-check" FS:MKTEMP-DIR SOURCE-ROOT:CANON-OS 0= if E-FS-IO throw then
   CHK-ROOT-BUF CHK-ROOT-U CHK-COPY!
   CHK-ROOT FS:CLEANUP-TREE+
   CHK-ROOT s" source.f" CHK-SRC-PATH-BUF FS:JOIN-PATH CHK-SRC-PATH-U !
   CHK-ROOT s" run.f" CHK-RUN-PATH-BUF FS:JOIN-PATH CHK-RUN-PATH-U !
   CHK-ROOT s" subject.f" CHK-SUBJECT-PATH-BUF FS:JOIN-PATH CHK-SUBJECT-PATH-U !
   CHK-ROOT s" report" CHK-REPORT-PATH-BUF FS:JOIN-PATH CHK-REPORT-PATH-U !
   CHK-SUBJECT-PATH s" path"
   s" set TMPDIR to a directory whose path holds none of them" CHK-QPATH-JUDGE ;

: CHK-MATERIALIZE ( -- )
   CHK-MAKE-TEMP
   CHK-SEL-MODE @
   case
      CHK-SEL-NONE of CHK-MATERIALIZE-STDIN endof
      CHK-SEL-SOURCE of CHK-MATERIALIZE-SOURCE endof
      CHK-SEL-FILE of CHK-MATERIALIZE-FILE endof
      CHK-SEL-LIST of CHK-MATERIALIZE-LIST endof
      E-TBL-BOUNDS throw
   endcase ;

: CHK-RUN-RESET ( -- )
   0 CHK-RUN-U ! ;

: CHK-RUN+ ( str -- ) {: s:str :}
   CHK-RUN-U @ s STR:LEN + CHK-RUN-ROOM drop
   s STR:DATA CHK-RUN-BUF CHK-RUN-U @ + s STR:LEN BYTE-COPY
   CHK-RUN-U @ s STR:LEN + CHK-RUN-U ! ;

: CHK-RUN-C ( u8 -- ) {: c:u8 :}
   CHK-RUN-U @ 1+ CHK-RUN-ROOM drop
   c CHK-RUN-BUF CHK-RUN-U @ + c!
   CHK-RUN-U @ 1+ CHK-RUN-U ! ;

: CHK-RUN-SP ( str -- )
   CHK-RUN+
   CHK-SP CHK-RUN-C ;

: CHK-RUN-LN ( str -- )
   CHK-RUN+
   CHK-LF CHK-RUN-C ;

: CHK-RUN-QPATH+ ( str -- ) {: s:str :}
   s
   CHK-RUN-U @ s STR:LEN SOURCE-QPATH-BYTES + CHK-RUN-ROOM dup STR:DATA swap STR:LEN >LEN
   CHK-RUN-U SOURCE-APPEND-QPATH ;

: CHK-SEL-BYTES? ( -- bool )
   CHK-SEL-MODE @ dup CHK-SEL-NONE = swap CHK-SEL-SOURCE = or ;

\ The run file's prefix names the subject for the checker's diagnostics.
: CHK-BUILD-PREFIX ( -- )
   CHK-LABEL CHK-RUN-QPATH+
   CHK-SEL-BYTES? if
      CHK-SP CHK-RUN-C  CHK-SRC-PATH CHK-RUN-QPATH+
      s"  REJECTION:FILE-LABEL!" CHK-RUN-SP
   else
      s"  REJECTION:LABEL!" CHK-RUN-SP
   then
   CHK-JSON @ if s" true REJECTION:JSON!" CHK-RUN-SP then ;

: CHK-RUN-SOURCE+ ( str -- )
   CHK-SRC-READ {: len:n :}
   CHK-SRC-BUF len >str CHK-RUN+ ;

\ A copy of the subject, which the run reads for the subject's canonical path,
\ so a rejection in the subject names its own line and column.
: CHK-WRITE-SUBJECT ( -- )
   CHK-SUBJ$ CHK-SRC-READ {: len:n :}
   CHK-SUBJECT-PATH CHK-SRC-BUF len >str FS:WRITE-ALL ;

: CHK-BUILD-READER ( -- )
   CHK-LF CHK-RUN-C
   s" : CHECK-F-READ ( str -- str ) {: p :}" CHK-RUN-LN
   s" p " CHK-RUN+  CHK-SUBJ$ CHK-RUN-QPATH+  s"  STR:= if" CHK-RUN-LN
   CHK-SUBJECT-PATH CHK-RUN-QPATH+  s"  SOURCE-ROOT:READ-OS exit then" CHK-RUN-LN
   s" p SOURCE-ROOT:READ-OS ;" CHK-RUN-LN
   s" : CHECK-F-INPUT ( -- ) ['] SOURCE-ROOT:CANON-OS [: CHECK-F-READ ;] SOURCE-INPUT:USE ;" CHK-RUN-LN
   s" CHECK-F-INPUT" CHK-RUN-LN ;

: CHK-BUILD-ACT ( -- )
   CHK-SUBJ-U @ 0 > if CHK-WRITE-SUBJECT then
   CHK-BUILD-PREFIX
   CHK-SUBJ-U @ 0 > if CHK-BUILD-READER then
   CHK-SEL-BYTES? if
      CHK-LF CHK-RUN-C
      CHK-SRC-PATH CHK-RUN-QPATH+  s"  script-required" CHK-RUN-LN
      exit
   then
   CHK-SOURCE CHK-RUN-SOURCE+ ;

: CHK-BUILD-RUN ( -- )
   CHK-RUN-RESET
   CHK-BUILD-ACT ;

: CHK-LOAD-RESET ( -- )
   PROC-ARGV-ENV-RESET
   s" --load" CHK-ARG+ ;

\ The deadline of the stage the call asks for.
: CHK-DEADLINE@ ( -- ms )
   CHK-DEADLINE @ dup 0= if drop CHK-DEADLINE-MS then >MS ;

\ The verifier child's deadline: under --verify-only it is the stage asked for.
: CHK-VERIFIER-DEADLINE@ ( -- ms )
   CHK-VERIFY @ if CHK-DEADLINE@ exit then
   CHK-DEADLINE-MS >MS ;

\ The checked program runs with check.f's own environment: PATH for a TOOL
\ lookup, HOME and TMPDIR for a scratch tree. An env-less spawn hands it a
\ one-NULL envp, and a program that resolves an executable through $PATH then
\ fails in the run stage while `--load` of the same file passes.
\
\ It runs on the engine src/lib/engine-candidate.f names: a gate's HABU_UNDER_TEST,
\ else the engine running check.f, never a bin/hb of the working directory.
: CHK-RUN-CAPTURE ( -- )
   PROC-ENV-INHERIT-MISSING
   CHK-ENGINE$ CHK-OUT-BUF CHK-OUT-CAP >LEN
   CHK-ERR-BUF CHK-ERR-CAP >LEN CHK-DEADLINE@
   RUN-ARGV-ENV-CAPTURE MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: outu:len erru:len :}
             0 CHK-RC !
             erru LEN>N CHK-ERR-U !
             outu LEN>N CHK-OUT-U ! ENDOF
     err OF PCAP-FAILED:UNMAKE  {: outu:len erru:len rc:rc :}
             rc RC>N CHK-RC !
             erru LEN>N CHK-ERR-U !
             outu LEN>N CHK-OUT-U ! ENDOF
   ;MATCH ;

: CHK-SUBJECT ( str -- ) {: s:str :}
   CHK-LABEL REJECTION:EMIT-STR  s" : " REJECTION:EMIT-STR  s REJECTION:EMIT-STR ;

\ The run's output is captured to be replayed, CHK-OUT-CAP bytes of standard
\ output and CHK-ERR-CAP of standard error. A run that writes past either is
\ killed by the capture, whose code names the stream that overflowed; the
\ record names that code, that stream and its bound.
: CHK-RUN-TOO-BIG ( str str n -- ) {: c:str st:str cap:n :}
   c CHK-OPEN
   s" the run wrote past its capture" CHK-SUBJECT
   st REJECTION:NOTE  s" at most " REJECTION:EMIT-STR
   cap REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   REJECTION:HELP
   CHK-RERUN  s"  to see its whole output, or make it write less" REJECTION:EMIT-STR
   REJECTION:KEEP
   EXIT-STATUS:REJECTED CHK-THROW ;

\ The help says how to give this child a longer deadline: --deadline-ms
\ where it sets it; a check's pre-pass verifier, which keeps CHK-DEADLINE-MS,
\ gets one only under --verify-only.
: CHK-LATE-HELP ( bool -- ) {: set:bool :}
   REJECTION:HELP
   set 0= if
      s" verify it with `--verify-only` and a longer `--deadline-ms`, up to "
      REJECTION:EMIT-STR
   else
      s" check it with a longer `--deadline-ms`, up to " REJECTION:EMIT-STR
   then
   CHK-DEADLINE-MAX REJECTION:EMIT-U ;

\ A child still going at its deadline: what s names, the run or the verifier.
\ set is whether --deadline-ms sets that deadline.
: CHK-LATE ( str ms bool -- ) {: s:str deadline set:bool :}
   s" E-PROC-TIMEOUT" CHK-OPEN
   s CHK-SUBJECT  s"  passed its deadline" REJECTION:EMIT-STR
   s" deadline" REJECTION:NOTE
   deadline MS>N REJECTION:EMIT-U  s"  ms" REJECTION:EMIT-STR
   set CHK-LATE-HELP
   REJECTION:KEEP ;

\ What a run still going at its deadline wrote is not replayed.
: CHK-RUN-LATE ( -- )
   s" the run" CHK-DEADLINE@ true CHK-LATE
   EXIT-STATUS:REJECTED CHK-THROW ;

: CHK-RUN-CAPPED ( -- )
   [: CHK-RUN-CAPTURE ;] catch {: rc:n :}
   rc 0= if exit then
   rc E-PROC-STDOUT-CAPACITY = if
      s" E-PROC-STDOUT-CAPACITY" s" stdout" CHK-OUT-CAP CHK-RUN-TOO-BIG
   then
   rc E-PROC-STDERR-CAPACITY = if
      s" E-PROC-STDERR-CAPACITY" s" stderr" CHK-ERR-CAP CHK-RUN-TOO-BIG
   then
   rc E-PROC-TIMEOUT = if CHK-RUN-LATE then
   rc throw ;

: CHK-REPLAY ( -- )
   CHK-OUT-BUF CHK-OUT-U @ >str CHK-OUT
   CHK-ERR-BUF CHK-ERR-U @ >str CHK-ERR ;

\ Whether the run text is entry text, a named file's or a source list's.
: CHK-ENTRY-TEXT? ( -- bool )
   CHK-SEL-MODE @ CHK-SEL-FILE =  CHK-SEL-MODE @ CHK-SEL-LIST =  or ;

\ Definition verification follows the loader composition in one checker scope
\ and one multi-error session, so a definition a loaded file makes before its
\ loader's next statement is in scope there, and a rejected definition's
\ declared signature stands for it, as at a whole-file check. The composition
\ reads each file a loader loads, so it meets each lexer defect where it lies.
: CHK-RUN-ALL ( -- )
   CHK-ENTRY-TEXT? if
      CHK-SOURCE-BYTES CHK-SRC-PATH CHECK-ALL-ERRORS:COMPOSE-ENTRY exit
   then
   CHK-SOURCE-BYTES CHK-SRC-PATH CHK-LABEL CHECK-ALL-ERRORS:COMPOSE-BUF ;

: CHK-REPORT-ROOM ( n -- str )
   1 max dup CHK-REPORT-MEM-RESERVE 0 CHK-REPORT-MEM swap >str ;

: CHK-REPORT-SEND ( -- )
   CHK-REPORT-PATH [: CHK-REPORT-ROOM STR:DATA ;] READ-WHOLE-FILE {: len:n :}
   1 CHK-REPORT-ROOM STR:DATA len >str CHK-ERR ;

\ A verifier child that exited or died of a signal before it answered.
: CHK-VERIFIER-ENDED ( str n -- ) {: s:str v:n :}
   s" E-VERIFIER-ENDED" CHK-OPEN
   s" the verifier ended with " CHK-SUBJECT  s REJECTION:EMIT-STR  v REJECTION:EMIT-U
   s"  before it answered" REJECTION:EMIT-STR
   REJECTION:HELP
   s" an engine defect stopped the verifier; " REJECTION:EMIT-STR
   CHK-RERUN  s"  to see where" REJECTION:EMIT-STR
   REJECTION:KEEP ;

\ How a verifier child that gave no answer ended, closing its report.
: CHK-VERIFIER-STATUS ( PROCESS:ending -- )
   MATCH PROCESS:ending
      exited OF {: v:n :} s" exit " v CHK-VERIFIER-ENDED ENDOF
      signaled OF {: v:n :} s" signal " v CHK-VERIFIER-ENDED ENDOF
      timeout OF
         s" the verifier" CHK-VERIFIER-DEADLINE@ CHK-VERIFY @ 0<> CHK-LATE
      ENDOF
   ;MATCH ;

\ check.f's verifier child runs alone, never in a batch, so its stderr cap is
\ VFY-ERR-CAP.
: CHK-VERIFIER-TRUNCATED ( -- )
   s" E-PROC-STDERR-CAPACITY" CHK-OPEN
   s" the verifier wrote past its capture of standard error" CHK-SUBJECT
   s" stderr" REJECTION:NOTE  s" at most " REJECTION:EMIT-STR
   VFY-ERR-CAP REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   REJECTION:HELP
   s" an engine defect wrote it, its stderr is shown above; " REJECTION:EMIT-STR
   CHK-RERUN
   REJECTION:KEEP ;

\ The verifier child's stderr as prose, its last line ended so a record after
\ it starts a line of its own.
: CHK-VERIFIER-LOG ( -- )
   VERIFY-LOG$ {: s:str :}
   s STR:LEN 0= if exit then
   s CHK-EXPLAIN
   s STR:DATA s STR:LEN + 1- c@ CHK-LF <> if s" " CHK-EXPLAIN-LN then ;

\ The verifier child's records on stderr, then its stderr.
: CHK-VERIFIER-RELAY ( -- )
   VERIFY-OUT$ CHK-ERR
   CHK-VERIFIER-LOG ;

\ The verifier child's stderr comes first, and its records with it when it stops
\ the check: a pass's records are warnings, which the run writes.
: CHK-PREVERIFY-REPORT ( result<n,PROCESS:ending> -- )
   MATCH result
      ok OF {: rc:n :}
         rc 0= if CHK-VERIFIER-LOG else CHK-VERIFIER-RELAY rc CHK-THROW then
      ENDOF
      err OF CHK-VERIFIER-RELAY CHK-VERIFIER-STATUS EXIT-STATUS:UNAVAILABLE CHK-THROW ENDOF
   ;MATCH ;

: CHK-PREVERIFY-ACT ( -- )
   CHK-ENTRY-TEXT? if
      CHK-SOURCE-BYTES CHK-SRC-PATH CHK-VERIFIER-DEADLINE@ CHK-JSON @
      PREVERIFY-ENTRY
      CHK-PREVERIFY-REPORT exit
   then
   CHK-SOURCE-BYTES CHK-SRC-PATH CHK-LABEL CHK-VERIFIER-DEADLINE@
   CHK-JSON @ PREVERIFY-BYTES
   CHK-PREVERIFY-REPORT ;

\ More output than the child's capture holds leaves no answer: the records and
\ stderr received before it, and a closing record.
: CHK-RUN-PREVERIFY ( -- )
   [: CHK-PREVERIFY-ACT ;] catch {: rc:n :}
   rc 0= if exit then
   rc E-PROC-STDERR-CAPACITY <> if rc throw then
   CHK-VERIFIER-RELAY
   CHK-VERIFIER-TRUNCATED
   EXIT-STATUS:UNAVAILABLE CHK-THROW ;

: CHK-RUN-HB ( -- )
   CHK-RUN-PATH CHK-RUN-BUF CHK-RUN-U @ >str FS:WRITE-ALL
   CHK-LOAD-RESET
   CHK-RUN-PATH CHK-ARG+
   CHK-RUN-CAPPED ;

\ The run's packets on stderr; its prose, when it wrote no packet, on stdout.
: CHK-RUN-JSON-ONLY ( -- )
   FD:STDERR FD:STDOUT JSON-ONLY-FDS!
   CHK-ERR-BUF CHK-ERR-U @ >str JSON-ONLY-FILTER ;

\ The run's output is routed the same way whether it passed or failed: under
\ --json-errors its stderr goes through CHK-RUN-JSON-ONLY, so stderr holds only
\ packets, else both streams are replayed as written.
: CHK-HANDLE-HB ( -- )
   CHK-JSON @ if
      CHK-OUT-BUF CHK-OUT-U @ >str CHK-OUT
      CHK-RUN-JSON-ONLY

   else
      CHK-REPLAY
   then
   CHK-RC @ {: rc:n :}
   rc 0<> if rc CHK-THROW then ;

\ A composition that stops the check writes its report; a passing one's report
\ holds only warnings, which the run writes.
: CHK-RUN-ALL-ERRORS ( -- )
   CHK-ALL-STREAM {: file:fd :}
   [: CHK-RUN-ALL ;] catch {: rc:n :}
   file FD>N FS:CLOSE-FD drop
   FD:STDERR CHECK-ALL-ERRORS:STREAM!
   rc 0<> if CHK-REPORT-SEND rc throw then ;

: CHK-RUN-CURRENT ( -- )
   CHK-JSON @ REJECTION:JSON!
   CHK-ALL @ if CHK-RUN-ALL-ERRORS else CHK-RUN-PREVERIFY then
   CHK-BUILD-RUN
   CHK-RUN-HB
   CHK-HANDLE-HB ;

\ Outermost boundary of one check run. Everything inside it is work on the
\ subject source, so the whole run starts at neutral top level and the caller's
\ package is restored when the run ends, however it ends.
: CHK-RUN-SCOPED ( -- )
   [: CHK-RUN-CURRENT ;] CHECK:SCOPED ;

\ --verify-only is VERIFY-BYTES over a file's or stdin's bytes, nothing more:
\ stderr gets records in the run's mode, a closing one when no verdict came;
\ stdout gets prose.

\ A named file is read as the loader reads it, and one it cannot read or that
\ changes while read is the loader's rejection at its canonical path, unplaced;
\ a missing one is the load's, named as written.
: CHK-VERIFY-FILE ( -- str )
   0 CHK-RESOLVE-POS 0= if 0 CHK-POS$ s" " true SOURCE-ROOT:MISSING-SOURCE then
   0 CHK-POS$ {: s:str :}
   s FS:FILE? 0= if s CHK-NO-INPUT then
   s" " {: t:str :}
   t s SOURCE-ROOT:STAMP-SOURCE {: sec:n ns:n size:n :}
   t s size 0 max CHK-SRC-ROOM drop sec ns size SOURCE-ROOT:READ-STAMPED
   size CHK-SRC-U !
   s ;

\ stdin's path need not exist.
: CHK-VERIFY-STDIN ( -- str )
   CHK-STDIN-PATH-U @ 0= if
      s" " s" --verify-only" s"  names no program, and no `--stdin-path` for one on stdin"
      CHK-REJECT-ARG
   then
   CHK-READ-STDIN CHK-SRC-U !
   s" " CHK-STDIN-PATH$ [: CHK-CANON-PATH ;] LOADER:RESOLVE drop drop

   CHK-STDIN-PATH$ ;

\ Read the bytes into the source buffer: the path they stand for.
: CHK-VERIFY-SELECT ( -- str )
   CHK-SEL-MODE @ CHK-SEL-FILE = if
      CHK-STDIN-PATH-U @ 0<> if
         s" both the program " 0 CHK-POS$ s"  and `--stdin-path`; `--verify-only` checks one"
         CHK-REJECT-ARG
      then
      CHK-VERIFY-FILE exit
   then
   CHK-SEL-MODE @ CHK-SEL-LIST = if
      s" " s" --verify-only" s"  checks one program, not the files a `--source-list` names"
      CHK-REJECT-ARG
   then
   CHK-SEL-MODE @ CHK-SEL-SOURCE = if
      s" " s" --verify-only" s"  checks a file or stdin, not the source text " CHK-USAGE-SAY
      CHK-SEL-LABEL-BUF CHK-SEL-LABEL-U @ >str CHK-USAGE-ARG
      CHK-USAGE
   then
   CHK-VERIFY-STDIN ;

: CHK-VERIFY-REPORT ( verdict str -- ) {: path:str :}
   CHK-VERIFIER-RELAY
   MATCH verdict
      verified OF ENDOF
      rejected OF VERIFY-STATUS CHK-THROW ENDOF
      engine-provided OF
         path CHK-ENGINE-PROVIDED  EXIT-STATUS:REJECTED CHK-THROW
      ENDOF
      held OF
         s" E-VERIFIER-HOLDS" CHK-OPEN
         s" the verifier's own image holds the source, so it cannot verify it" CHK-SUBJECT
         REJECTION:HELP
         CHK-RERUN
         REJECTION:KEEP
         EXIT-STATUS:UNAVAILABLE CHK-THROW
      ENDOF
      incomplete OF CHK-VERIFIER-STATUS EXIT-STATUS:UNAVAILABLE CHK-THROW ENDOF
      deferred OF
         s" check.f: a stretch or definition deferred to the run is not verified" CHK-OUT-LN
         VERIFY-STATUS {: st:n :}
         st 0<> if st CHK-THROW then
      ENDOF
   ;MATCH ;

\ The path verified is the label check.f's own records name.
: CHK-VERIFY-ACT ( -- )
   CHK-VERIFY-SELECT {: path:str :}
   path CHK-LABEL!
   CHK-SRC-BUF CHK-SRC-U @ >str path [: drop ;] CHK-VERIFIER-DEADLINE@
   CHK-JSON @ VERIFY-BYTES
   path CHK-VERIFY-REPORT ;


\ More output than the verifier's capture holds leaves no verdict: the packets
\ received before it, the prose and a closing record.
: CHK-RUN-VERIFY ( -- )
   [: CHK-VERIFY-ACT ;] catch {: rc:n :}
   rc 0= if exit then
   rc E-PROC-STDERR-CAPACITY <> if rc throw then
   CHK-VERIFIER-RELAY
   CHK-VERIFIER-TRUNCATED
   EXIT-STATUS:UNAVAILABLE CHK-THROW ;

\ A record this process writes is in the run's mode.
: CHK-RUN-INNER ( -- )
   CHK-JSON @ REJECTION:JSON!
   CHK-VERIFY @ if CHK-RUN-VERIFY exit then
   CHK-STDIN-PATH-U @ 0<> if s" " s" --stdin-path" s"  is given without `--verify-only`" CHK-REJECT-ARG then
   CHK-MATERIALIZE
   CHK-RUN-SCOPED ;

public

\ The run between two cleans of the temporary directory; a failed final clean
\ clears the session. The earliest code is thrown on after every clean, from
\ the local its catch bound, so a rejection's saved record stays carried.
: RUN ( -- )
   CHK-RUN-TEMP-CLEAR
   [: CHK-TEMP-CLEAN ;] catch {: pre-rc:n :}
   pre-rc 0= if [: CHK-RUN-INNER ;] else [: ;] then catch {: run-rc:n :}
   [: CHK-TEMP-CLEAN ;] catch {: temp-rc:n :}
   temp-rc 0<> if CHK-SESSION-CLEAR else CHK-RUN-TEMP-CLEAR then
   pre-rc 0<> if pre-rc throw then
   run-rc 0<> if run-rc throw then
   temp-rc 0<> if temp-rc throw then ;

private

\ ---- a signal that stops check.f -----------------------------------------------
\ check.f answers SIGTERM, SIGINT and SIGHUP as the gate root does (src/lib/signal.f
\ CATCH-STOPS): under the default action its run stage's child, a process group of its own,
\ runs on under init beside the temporary directory, out of reach of a `timeout` that kills
\ check.f's group. MAIN catches the three before it makes that directory, the capture waiting
\ on the child hears them (src/lib/process.f PROCESS:STOP), and MAIN asks once more after the
\ run's cleanup. RUN catches nothing: a program that checks in process keeps its own answer.
\ The answer kills and reaps the child's processes (PROCESS:KILL-CAPTURE), removes the temporary
\ directory and dies of the signal; a step that throws is named and the answer goes on. A run
\ that ended before its child started leaves its pid 0 or PROCESS:NO-PID, and PROCESS:KILL-CAPTURE
\ kills nothing for either: kill(0) is check.f's own process group.
: CHK-SAY-THROW ( str n -- ) {: what:str code:n :}
   code 0= if exit then
   s" check: " CHK-ERR what CHK-ERR s"  threw " CHK-ERR
   SB-RESET code FMT:SB-INT SB$ CHK-ERR-LN ;

: CHK-SIGNAL-ANSWER ( n -- ) {: sig:n :}
   s" child kill" [: PROCESS:KILL-CAPTURE ;] catch CHK-SAY-THROW
   s" check: signal" sig SIGNAL:DIE-OF ;

: CHK-SIGNAL-CHECK ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF CHK-SIGNAL-ANSWER ENDOF
      timeout OF ENDOF
   ;MATCH ;

: CHK-CATCH-STOPS ( -- )
   SIGNAL:CATCH-STOPS
   SIGNAL:FD FD>N PROCESS:STOP-FD !
   [: CHK-SIGNAL-CHECK ;] is PROCESS:STOP ;

: CHK-MAIN-RUN ( -- )
   RESET
   s" --verify-only" CHK-OPT? CHK-VERIFY !
   s" --json-errors" CHK-OPT? CHK-JSON !
   CHK-PARSE
   RUN ;

\ A throw that is no exit status ends the check with the engine's record of an
\ uncaught throw, in the mode the command line asks for: a run whose cleanup
\ failed clears the session's.
: CHK-MAIN-UNCAUGHT ( n -- n )
   {: rc:n :}
   rc 0 >= rc 256 < and if rc exit then
   s" --json-errors" CHK-OPT? REJECTION:JSON!
   rc ERROR:UNCAUGHT
   rc ERROR:STATUS ;

public

: MAIN ( -- )
   CHK-CATCH-STOPS
   [: CHK-MAIN-RUN ;] catch CHK-MAIN-UNCAUGHT {: rc:n :}
   CHK-SIGNAL-CHECK
   rc 0 <> if rc throw then ;

;using
;using
;package
