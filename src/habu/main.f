\ main.f - the engine's command line in Habu.
\ `--load` and stdin build one source stream, interpreted once, open, through
\ SOURCE-ROOT:RUN-ROOT; the program file of `hb prog.f` is a loaded file the
\ loader reads and runs (SOURCE-ROOT:RUN-PROGRAM). MAIN reads the
\ process's argv and stdin. `--check` before any of these loads the same program
\ without running what acts outside the process (src/habu/check-run.f),
\ `--json` beside it writes each rejection, file, load, definition and use as
\ one JSON object on one line of standard output (src/habu/check-facts.f), `--overlay` beside it
\ reads files' texts from stdin (src/habu/overlay.f), and `--root NAME=DIR`
\ names a root the program reads (SOURCE-ROOT:NAMED).

require src/core/exit-status.f
require src/lib/error.f
require src/lib/adt/nullable.f
require src/lib/string.f
require src/lib/fs.f
require src/core/bytes.f
require src/habu/layout.f
require src/core/include.f
require src/core/rejection.f
require src/os/env-base.f
require src/habu/interpreter.f
require src/lib/line-editor.f
require src/lib/fd.f
require src/lib/process-reaper.f
require src/lib/os-limit.f
require src/lib/os-file.f
require src/habu/check-run.f
require src/habu/check-facts.f
require src/habu/overlay.f
HB-TARGET-LINUX? [if] require src/habu/memory-profiler.f [then]

package COMMAND-LINE

private

EXPORT BOOT:data-base
EXPORT BOOT:xt!
EXPORT INTERPRETER:REPL
EXPORT FD:STD!
EXPORT SOURCE-ROOT:RUN-ROOT
EXPORT SOURCE-ROOT:NAMED!
EXPORT SOURCE-ROOT:NAMED-SPLIT
EXPORT CHECK-RUN:START
EXPORT CHECK-RUN:FINISH
EXPORT CHECK-RUN:REJECTED-END
EXPORT CHECK-FACTS:WITH-USES
EXPORT CHECK-FACTS:OPERAND+
EXPORT OVERLAY:TAKE
EXPORT REJECTION:LINES-TO

$2D constant DASH
$23 constant HASH
$21 constant BANG
$5C constant BACKSLASH
$20 constant BLANK

create NL $0A c,
create BUILD-REVISION 64 allot
variable BUILD-REVISION-U
\ The fingerprint of the sources hb was built from, and a line per file: its
\ SHA-256 and its path under the engine's tree.
create SOURCES-DIGEST 64 allot
variable SOURCES-DIGEST-U
DYNAMIC-BUFFER SOURCE-LINES u8
variable SOURCE-LINES-U
PERSISTED-PTR-VARIABLE SOURCES-AT
variable SOURCES-U

: VERSION$ ( -- str ) s" 1.3.0" ;

: SHOW-VERSION ( -- )
   s" 🐍 Habu — Checked Forth " type VERSION$ type s"  (" type
   BUILD-REVISION-U @ dup 0= if drop s" unknown"
   else BUILD-REVISION swap >str then type
   s" )" type cr ;

\ The fingerprint, then the lines; `unknown` for an hb built without them.
: SHOW-SOURCES ( -- )
   SOURCES-DIGEST-U @ 0= if s" unknown" type cr exit then
   SOURCES-DIGEST SOURCES-DIGEST-U @ >str type cr
   SOURCES-AT @ SOURCES-U @ >str type ;

ENUM route load plain ;ENUM

: LOAD$ ( -- str ) s" --load" ;
: SEP$ ( -- str ) s" --" ;
: CHECK$ ( -- str ) s" --check" ;
: JSON$ ( -- str ) s" --json" ;
: OVERLAY$ ( -- str ) s" --overlay" ;
: ROOT$ ( -- str ) s" --root" ;
: PROFILE$ ( -- str ) s" --memory-profile" ;

\ Argument idx of an argv vector, a NUL-terminated string.
: ARG ( ^^u8 n -- str )
   ptr-field @ dup ZLEN >str ;

\ The open record has no place: no source holds an argument or stdin.
: REJECT ( n -- ) {: rc:n :}
   REJECTION:KEEP  s" " rc die ;

\ The usage help lists the routes ROUTE knows.
: USAGE-HELP ( -- )
   REJECTION:HELP
   s" usage: hb file.f [args ...], hb --load file.f ... [-- args ...], or hb with the program on stdin; hb --check before any of these checks the program without running what acts outside the process, and --json among the flags before the program writes each of its rejections, and each file, load, definition and use the check reads, as one JSON object on one line of standard output, and --overlay there reads from stdin the texts that stand in for files', each a line `PU U`, then PU bytes of the file's path and U bytes of its text; hb --root NAME=DIR, repeatable, before any of these names a source root the program reads with SOURCE-ROOT:NAMED; on Linux, hb --memory-profile FILE before any of these records the program's memory by caller into FILE; hb --version reports the engine version and source revision; hb --sources prints the digest of the source files the engine was built from, then each one's SHA-256 and path under its tree"
   REJECTION:EMIT-STR ;

: USAGE ( str -- ) {: flag:str :}
   s" E-HB-USAGE" REJECTION:OPEN
   s" unknown flag `" REJECTION:EMIT-STR  flag REJECTION:EMIT-STR  96 REJECTION:EMIT1
   USAGE-HELP  EXIT-STATUS:USAGE REJECT ;

\ No file to load: `--load` with nothing before the end or a `--`.
: NO-FILES ( -- )
   s" E-HB-USAGE" REJECTION:OPEN
   s" no source file to load" REJECTION:EMIT-STR
   USAGE-HELP  EXIT-STATUS:USAGE REJECT ;

\ A read of the program on stdin failed with errno e, 0 for none.
: CANNOT-READ ( n -- ) {: e:n :}
   s" E-UNREADABLE-SOURCE" REJECTION:OPEN
   s" cannot read the program on stdin" REJECTION:EMIT-STR
   e 0<> if
      s" : " REJECTION:EMIT-STR  e SOURCE-ROOT:ERRNO-WHY$ SOURCE-ROOT:UNREAD-WHY
   then
   REJECTION:HELP
   s" give hb a readable program on stdin, or name a file: `hb file.f`" REJECTION:EMIT-STR
   EXIT-STATUS:IOERR REJECT ;

\ argv[1] picks it. `--load` takes the files after it up to the first `--`;
\ what follows is the program's arguments (src/os/script-argv.f).
\ Any other argument starting with `-` is an unknown flag (USAGE).
\ Anything else, `--` included, is the program file. Past argv[1] only `--` is
\ special: `--load a.f --x` loads a file named `--x`.
: ROUTE ( str -- route ) {: arg:str :}
   arg LOAD$ STR:= if construct route load exit then
   arg SEP$ STR:= if construct route plain exit then
   arg STR:LEN 0 > if arg STR:DATA c@ DASH = if arg USAGE then then
   construct route plain ;

\ The first `--` from argv[2] on, or argc: where a list's files end.
: LIST-END ( ^^u8 n -- n ) {: argv:^ argc:n :}
   argc 2 ?do
      argv i ARG SEP$ STR:= if i unloop exit then
   loop
   argc ;

\ The argv indices [first, end) of the files a route loads.
: FILES ( ^^u8 n route -- n n ) {: argv:^ argc:n r:route :}
   r MATCH route
      plain OF 1 2 ENDOF
      load OF 2 argv argc LIST-END ENDOF
   ;MATCH ;

\ The root source stream, USED bytes of it. It grows only before it runs, so
\ the address STREAM and STDIN answer holds for the rest of the process.
DYNAMIC-BUFFER TEXT u8
variable USED

\ Bytes one read asks for: a Linux pipe's default capacity.
$10000 constant READ-SIZE

: APPEND ( str -- ) {: s:str :}
   s STR:LEN {: u:n :}
   USED @ u + TEXT-RESERVE
   s STR:DATA USED @ TEXT u BYTE-COPY
   USED @ u + USED ! ;

\ The byte at p spelled so an `s\"` literal decodes it back.
: APPEND-ESCAPED ( ^u8 -- ) {: p:^ :}
   p c@ {: c:n :}
   c [char] " = c BACKSLASH = or if S\" \\" APPEND  p 1 >str APPEND exit then
   c BLANK < c $7F >= or if
      s" 0123456789ABCDEF" STR:DATA {: hex:^ :}
      S\" \\x" APPEND  hex c 4 rshift + 1 >str APPEND
      hex c $0F and + 1 >str APPEND exit
   then
   p 1 >str APPEND ;

\ One `s\" <path>" <word>` line. Through script-required the registry loads
\ each file in its own include frame and skips one the engine holds.
: LINE ( str str -- ) {: path:str word:str :}
   S\" s\\\" " APPEND
   path STR:LEN 0 ?do path STR:DATA i + APPEND-ESCAPED loop
   S\" \" " APPEND  word APPEND  NL 1 >str APPEND ;

\ One read past USED; whether the file has ended.
: STEP ( n -- bool ) {: fd:n :}
   USED @ READ-SIZE + TEXT-RESERVE
   fd USED @ TEXT READ-SIZE >span read {: got:n :}
   got 0 < if FS:ERRNO CANNOT-READ then
   USED @ got + USED !
   got 0 = ;

\ A file that starts `#!` starts a line comment instead.
: SHEBANG ( SPAN:span<u8> -- ) {: s :}
   s SPAN:LEN 2 < if exit then
   s 0 SPAN:U8@ HASH <> if exit then
   s 1 SPAN:U8@ BANG <> if exit then
   BACKSLASH s 0 SPAN:U8!
   BLANK s 1 SPAN:U8! ;

: START-STREAM ( -- ) 0 USED ! ;

\ The program file's argv string, 0 off the plain route: PROGRAM-FILE-CELL
\ (src/habu/layout.f), from which src/core/include.f derives the program's
\ canonical path and its directory, the top-level root.
: PROGRAM-ARG ( -- ^^u8 )
   data-base PROGRAM-FILE-CELL + 0 ptr-field ;

\ Files [first, end) each resolve before any runs, else the first that does not
\ is rejected as its own load would reject it and none runs; a file the engine
\ knows resolves.
: RESOLVES ( ^^u8 n n -- ) {: argv:^ first:n end:n :}
   end first ?do
      s" " argv i ARG [: drop SOURCE-ROOT:ENTRY-RESOLVE ;] LOADER:RESOLVE
      drop drop
   loop ;

\ The stream for files [first, end): one line per file, a newline between.
: STREAM ( ^^u8 n n -- str ) {: argv:^ first:n end:n :}
   START-STREAM
   end first ?do
      i first > if NL 1 >str APPEND then
      argv i ARG s" script-required" LINE
   loop
   0 TEXT USED @ >str ;

: STDIN ( -- str )
   START-STREAM
   begin 0 STEP until
   0 TEXT USED @ SPAN:MAKE SHEBANG
   0 TEXT USED @ >str ;

\ APP-ENTRY holds an executable token supplied by the image writer. Keep the
\ cell intact: SCRIPT-ARGC uses its nonzero value to choose the app convention.
CAST: APP-ACTION ( n -- [ -- ] )

: APP-RUN ( -- )
   data-base APP-ENTRY:XT-CELL + @ APP-ACTION execute ;

: APP? ( -- bool )
   data-base APP-ENTRY:XT-CELL + @ 0<> ;

: RUN-FILE ( str -- ) {: file:str :}
   file STR:DATA PROGRAM-ARG !  file SOURCE-ROOT:RUN-PROGRAM ;

\ The route and the argv indices [first, end) of its files, else a usage rejection.
\ argv[0] alone has none: the assembly sends that vector to the REPL first.
: ROUTE-FILES ( ^^u8 n -- route n n ) {: argv:^ argc:n :}
   argc 2 < if NO-FILES then
   argv 1 ARG ROUTE {: r:route :}
   argv argc r FILES {: first:n end:n :}
   first end >= if NO-FILES then
   r first end ;

: LOAD-FILES ( ^^u8 route n n -- ) {: argv:^ r:route first:n end:n :}
   r MATCH route
      load OF
         argv first end RESOLVES
         argv first end STREAM false RUN-ROOT
      ENDOF
      plain OF argv first ARG RUN-FILE ENDOF
   ;MATCH ;

: RUN ( ^^u8 n -- ) {: argv:^ argc:n :}
   argv argc ROUTE-FILES {: r:route first:n end:n :}
   argv r first end LOAD-FILES ;

\ ---- --check and --root ------------------------------------------------------------

: ROOT-HELP ( -- )
   REJECTION:HELP
   s" give `--root NAME=DIR` before `--load` or the program: a name holding no `=`, then `=`, then a directory, each name once"
   REJECTION:EMIT-STR ;

\ `--root` without a NAME=DIR after it: arg, or nothing when given is false.
: BAD-ROOT ( str bool -- ) {: arg:str given:bool :}
   s" E-HB-USAGE" REJECTION:OPEN
   given if
      s" `--root` takes NAME=DIR, not `" REJECTION:EMIT-STR
      arg REJECTION:EMIT-STR  96 REJECTION:EMIT1
   else
      s" `--root` has no NAME=DIR after it" REJECTION:EMIT-STR
   then
   ROOT-HELP  EXIT-STATUS:USAGE REJECT ;

: ROOT-TWICE ( str -- ) {: name:str :}
   s" E-HB-USAGE" REJECTION:OPEN
   s" `--root` names `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` twice" REJECTION:EMIT-STR
   ROOT-HELP  EXIT-STATUS:USAGE REJECT ;

\ ---- --memory-profile ------------------------------------------------------------

: PROFILE-HELP ( -- )
   REJECTION:HELP
   s" give `--memory-profile FILE` before `--load` or the program, FILE a path hb can create and write"
   REJECTION:EMIT-STR ;

\ `--memory-profile` without a FILE after it.
: NO-PROFILE ( -- )
   s" E-HB-USAGE" REJECTION:OPEN
   s" `--memory-profile` has no FILE after it" REJECTION:EMIT-STR
   PROFILE-HELP  EXIT-STATUS:USAGE REJECT ;

\ A FILE the profile cannot create or map.
: CANNOT-PROFILE ( str -- ) {: arg:str :}
   s" E-UNWRITABLE-PROFILE" REJECTION:OPEN
   s" `--memory-profile` cannot create and map `" REJECTION:EMIT-STR
   arg REJECTION:EMIT-STR  96 REJECTION:EMIT1
   PROFILE-HELP  EXIT-STATUS:IOERR REJECT ;

HB-TARGET-LINUX? [if]
: PROFILES? ( -- bool ) true ;
: PROFILE-TO ( ^u8 -- bool ) MEMORY-PROFILER:START ;
[then]
HB-TARGET-LINUX? 0= [if]
: PROFILES? ( -- bool ) false ;
: PROFILE-TO ( ^u8 -- bool ) drop false ;
[then]

\ The vector index the flags TAKE-FLAGS reads have reached, the roots it has
\ taken, and the `--check`, `--json`, `--overlay` and `--memory-profile` flags
\ among them.
variable FLAG-AT
variable ROOT-N
variable CHECK-N
variable JSON-N
variable OVERLAY-N
variable PROFILE-N
TYPED-VARIABLE PROFILE-Z nullable<u8>   \ the FILE after `--memory-profile`

\ Takes the `--memory-profile` at FLAG-AT and the FILE after it.
: TAKE-PROFILE ( -- )
   FLAG-AT @ 1+ ARGC < 0= if NO-PROFILE then
   ARGV-BASE FLAG-AT @ 1+ ptr-field @ NULLABLE:SOME PROFILE-Z !
   1 PROFILE-N +!  2 FLAG-AT +! ;

\ A check keeps no descriptor it inherited; the profile opens its own after.
: START-PROFILE ( -- )
   CHECK-N @ 0 > if OS-FILE:CLOSE-INHERITED 0 < if E-FS-IO throw then then
   PROFILE-Z @ MATCH nullable
      none OF ENDOF
      some OF {: z:^ :}
         z PROFILE-TO 0= if z dup ZLEN >str CANNOT-PROFILE then
      ENDOF
   ;MATCH ;

\ Whether argv[FLAG-AT] is `--root`, the first `--check`, `--json` or `--overlay`
\ or, on Linux, the first `--memory-profile`; ROUTE rejects a second one of these
\ four as an unknown flag.
: FLAG? ( -- bool )
   FLAG-AT @ ARGC < 0= if false exit then
   ARGV-BASE FLAG-AT @ ARG {: a:str :}
   a CHECK$ STR:=  CHECK-N @ 0=  and  a ROOT$ STR:=  or
   a JSON$ STR:=  JSON-N @ 0=  and  or
   a OVERLAY$ STR:=  OVERLAY-N @ 0=  and  or
   a PROFILE$ STR:=  PROFILE-N @ 0=  and  PROFILES? and  or ;

\ Takes the `--root` at FLAG-AT and the NAME=DIR after it, which moves to the
\ vector's slot ROOT-N: argv[0] was kept and every slot below FLAG-AT was read.
: TAKE-ROOT ( -- )
   FLAG-AT @ 1+ ARGC < 0= if s" " false BAD-ROOT then
   ARGV-BASE FLAG-AT @ 1+ ptr-field @ {: z:^ :}
   z NAMED-SPLIT {: name:str dir:str :}
   name STR:LEN 0=  dir STR:LEN 0=  or if z dup ZLEN >str true BAD-ROOT then
   ROOT-N @ 0 ?do
      ARGV-BASE i ptr-field @ NAMED-SPLIT drop name STR:= if name ROOT-TWICE then
   loop
   z ARGV-BASE ROOT-N @ ptr-field !
   1 ROOT-N +!  2 FLAG-AT +! ;

\ Takes the `--json` at FLAG-AT; what is rejected from here on is JSON on
\ standard output.
: TAKE-JSON ( -- )
   true REJECTION:JSON!  1 LINES-TO  1 JSON-N +!  1 FLAG-AT +! ;

\ Takes the flag FLAG? found at FLAG-AT.
: TAKE-FLAG ( -- )
   ARGV-BASE FLAG-AT @ ARG {: a:str :}
   a CHECK$ STR:= if 1 CHECK-N +!  1 FLAG-AT +! exit then
   a JSON$ STR:= if TAKE-JSON exit then
   a OVERLAY$ STR:= if 1 OVERLAY-N +!  1 FLAG-AT +! exit then
   a PROFILE$ STR:= if TAKE-PROFILE exit then
   TAKE-ROOT ;

\ Without `--check`, flag, met n times, is an unknown flag.
: NEEDS-CHECK ( n str -- ) {: n:n flag:str :}
   n 0=  CHECK-N @ 0<>  or if exit then
   false REJECTION:JSON!  -1 LINES-TO  flag USAGE ;

\ Takes the leading `--check`, `--json`, `--overlay`, `--memory-profile FILE`
\ and `--root NAME=DIR` flags, in any order, off the vector, so every reader of it
\ sees the command without them: argv[0] moves up to the first argument left,
\ and the roots' strings to the vector's start, where SOURCE-ROOT:NAMED reads
\ them. Whether `--check` was among them.
: TAKE-FLAGS ( -- bool )
   1 FLAG-AT !  0 ROOT-N !  0 CHECK-N !  0 JSON-N !  0 OVERLAY-N !  0 PROFILE-N !
   NULLABLE:NONE PROFILE-Z !
   ARGC 2 < if false exit then
   ARGV-BASE {: argv:^ :}
   argv @ {: prog:^ :}
   begin FLAG? while TAKE-FLAG repeat
   JSON-N @ JSON$ NEEDS-CHECK  OVERLAY-N @ OVERLAY$ NEEDS-CHECK
   argv ROOT-N @ NAMED!
   FLAG-AT @ 1- {: gone:n :}
   gone 0 > if
      prog  argv gone ptr-field !
      argv gone ptr-field  data-base ARGV-CELL CELL / ptr-field !
      ARGC gone - data-base ARGC-CELL + !
   then
   CHECK-N @ 0 > ;

\ Standard input and output become the null device; a check's records go to
\ standard error, or under `--json` to the copy of standard output START made.
: TO-NULL ( -- )
   OS-FILE:NULL-PATH STR:DATA FS:O-RDWR 0 OS-FILE:OPEN {: n:n :}
   n 0 < if E-PROC-OUTPUT throw then
   n >FD 0 STD!  n >FD 1 STD!
   n 2 > if n OS-FILE:CLOSE then ;

\ Loads the program q runs as a check.
: CHECKED ( [ -- ] -- ) {: q :}
   START
   TO-NULL
   [: q WITH-USES ;] catch {: rc:n :}
   FINISH 0= if rc 0<> if rc throw then exit then
   rc 0 <  rc 255 >  or if rc ERROR:UNCAUGHT then
   REJECTED-END ;

: NO-PROGRAM ( -- )
   s" E-HB-USAGE" REJECTION:OPEN
   s" no program to check" REJECTION:EMIT-STR
   USAGE-HELP  EXIT-STATUS:USAGE REJECT ;

\ Whether hb carries the file an argument names. A missing program file is the
\ load's to reject, but the load skips a missing listed file hb carries.
: CARRIED? ( str route -- bool ) {: file:str r:route :}
   file SOURCE-ROOT:CANONICAL {: path:str found:bool :}
   r MATCH route plain OF found ENDOF load OF true ENDOF ;MATCH
   path REQUIRE-REG:ENGINE-PROVIDES? and ;

\ CARRIED?, with a path longer than a file's may be left to the load to reject.
: CARRIES? ( str route -- bool ) {: file:str r:route :}
   [: file r CARRIED? ;] catch {: rc:n :}
   rc 0= if exit then
   drop  rc E-PATH-RANGE <> if rc throw then
   false ;

: ALL-CARRIED? ( ^^u8 route n n -- bool )
   {: argv:^ r:route first:n end:n :}
   end first ?do
      argv i ARG r CARRIES? 0= if false unloop exit then
   loop
   true ;

: SAY-CARRIED ( str -- ) {: file:str :}
   s" E-ENGINE-PROVIDED" REJECTION:OPEN
   s" the engine provides `" REJECTION:EMIT-STR
   file SOURCE-ROOT:CANONICAL drop REJECTION:EMIT-STR
   s" `, so a check loads nothing from it" REJECTION:EMIT-STR
   REJECTION:HELP
   s" rebuild bin/hb to check a change to it" REJECTION:EMIT-STR
   REJECTION:KEEP ;

\ Rejects a command line whose every file hb carries: its load would read none
\ of them, or read one into the package hb sealed. One before a file hb does
\ not carry is that file's prerequisite.
: REJECT-CARRIED ( ^^u8 route n n -- )
   {: argv:^ r:route first:n end:n :}
   argv r first end ALL-CARRIED? 0= if exit then
   end first ?do argv i ARG SAY-CARRIED loop
   s" " EXIT-STATUS:REJECTED die ;

\ Tells the facts the files the command line names, as the route's load resolves
\ them.
: OPERANDS ( ^^u8 route n n -- ) {: argv:^ r:route first:n end:n :}
   end first ?do
      s" " argv i ARG r MATCH route
         load OF [: drop SOURCE-ROOT:ENTRY-RESOLVE ;] LOADER:RESOLVE ENDOF
         plain OF [: drop SOURCE-ROOT:CANONICAL ;] LOADER:RESOLVE ENDOF
      ;MATCH
      drop OPERAND+
   loop ;

: LOAD-CHECKED ( ^^u8 route n n -- ) {: argv:^ r:route first:n end:n :}
   JSON-N @ 0<> if argv r first end OPERANDS then
   argv r first end LOAD-FILES ;

\ The command line is rejected before CHECKED: its usage errors are not the
\ program's, so they keep the usage status. Standard input is the program only
\ where it holds no frames.
: CHECK-ROUTED ( -- )
   ARGC 1 > if
      ARGV-BASE ARGC ROUTE-FILES {: r:route first:n end:n :}
      OVERLAY-N @ 0<> if TAKE then
      ARGV-BASE r first end REJECT-CARRIED
      [: ARGV-BASE r first end LOAD-CHECKED ;] CHECKED exit
   then
   OVERLAY-N @ 0<>  LINE-EDITOR:TTY?  or if NO-PROGRAM then
   STDIN drop  [: 0 TEXT USED @ >str true RUN-ROOT ;] CHECKED ;

\ An application's MAIN takes the arguments, then stdin is the source. Off
\ one, an argument names what runs and stdin is its data; else stdin is source.
: ROUTED ( -- )
   PROCESS:REAPER-ENTRY
   [: FD:OPEN-STANDARD ;] ERROR:TOP-LEVEL
   OS-LIMIT:RAISE-OPEN-FILES
   APP? if
      [: APP-RUN ;] ERROR:TOP-LEVEL
   else
      ARGC 2 = if
         ARGV-BASE 1 ARG s" --version" STR:= if SHOW-VERSION exit then
         ARGV-BASE 1 ARG s" --sources" STR:= if SHOW-SOURCES exit then
      then
      TAKE-FLAGS {: checks:bool :}
      [: START-PROFILE ;] ERROR:TOP-LEVEL
      checks if [: CHECK-ROUTED ;] ERROR:TOP-LEVEL exit then
      ARGC 1 > if [: ARGV-BASE ARGC RUN ;] ERROR:TOP-LEVEL exit then
   then
   [: LINE-EDITOR:TTY? if SHOW-VERSION REPL else STDIN true RUN-ROOT then ;] ERROR:TOP-LEVEL ;

\ Normal completion follows die's deliberate exit path, which runs the hook.
: MAIN ( -- )
   ROUTED
   s" " EXIT-STATUS:SUCCESS die ;

public

\ The build's end file sets this in the image, never at process startup.
: BUILD-REVISION! ( str -- ) {: s:str :}
   s STR:LEN 64 min {: n:n :}
   s STR:DATA BUILD-REVISION n BYTE-COPY
   n BUILD-REVISION-U ! ;

\ The build's end file adds each source file's line, then calls SOURCES! once.
: SOURCE+ ( str -- ) {: s:str :}
   SOURCE-LINES-U @ s STR:LEN + 1+ SOURCE-LINES-RESERVE
   s STR:DATA  SOURCE-LINES-U @ SOURCE-LINES  s STR:LEN BYTE-COPY
   s STR:LEN SOURCE-LINES-U +!
   10  SOURCE-LINES-U @ SOURCE-LINES  c!
   1 SOURCE-LINES-U +! ;

\ The build's end file lays the lines in the image with the fingerprint.
: SOURCES! ( str -- ) {: s:str :}
   s STR:LEN 64 min {: n:n :}
   s STR:DATA SOURCES-DIGEST n BYTE-COPY
   n SOURCES-DIGEST-U !
   SOURCE-LINES-U @ {: u:n :}
   here {: at:^ :}
   u allot align
   u 0 > if 0 SOURCE-LINES at u BYTE-COPY then
   at SOURCES-AT !
   u SOURCES-U !
   SOURCE-LINES-RELEASE
   0 SOURCE-LINES-U ! ;

\ The fingerprint SOURCES! laid, empty in an hb built without it.
: SOURCES$ ( -- str ) SOURCES-DIGEST SOURCES-DIGEST-U @ >str ;

\ Install MAIN as the entry the engine boot calls.
: INSTALL ( -- )
   ['] MAIN data-base ENGINE-MAIN:XT-CELL + xt! ;

;package
