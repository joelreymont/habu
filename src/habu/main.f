\ main.f - the engine's command line in Habu.
\ `--load` and stdin build one source stream, interpreted once, open, through
\ SOURCE-ROOT:RUN-ROOT; the program file of `hb prog.f` is a loaded file the
\ loader reads and runs (SOURCE-ROOT:RUN-PROGRAM). MAIN reads the
\ process's argv and stdin. `--check` before any of these loads the same program
\ without running what acts outside the process (src/habu/check-run.f).

require src/core/exit-status.f
require src/lib/error.f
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
require src/lib/at-exit.f
require src/lib/os-file.f
require src/habu/check-run.f

package COMMAND-LINE

private

EXPORT BOOT:data-base
EXPORT BOOT:xt!
EXPORT INTERPRETER:REPL
EXPORT FD:STD!
EXPORT FD:ERRNO-FAIL
EXPORT CHECK-RUN:START
EXPORT CHECK-RUN:FINISH
EXPORT CHECK-RUN:EXITING

$2D constant DASH
$23 constant HASH
$21 constant BANG
$5C constant BACKSLASH
$20 constant BLANK

create NL $0A c,

ENUM route load plain ;ENUM

: LOAD$ ( -- str ) s" --load" ;
: SEP$ ( -- str ) s" --" ;
: CHECK$ ( -- str ) s" --check" ;

\ Argument idx of an argv vector, a NUL-terminated string.
: ARG ( ^^u8 n -- str )
   ptr-field @ dup ZLEN >str ;

\ The open record has no place: no source holds an argument or stdin.
: REJECT ( n -- ) {: rc:n :}
   REJECTION:KEEP  s" " rc die ;

\ The usage help lists the routes ROUTE knows.
: USAGE-HELP ( -- )
   REJECTION:HELP
   s" usage: hb file.f [args ...], hb --load file.f ... [-- args ...], or hb with the program on stdin; hb --check before any of these checks the program without running what acts outside the process"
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

\ The root stream runs open, as the engine's loop runs it: a stream that
\ leaves cells still exits 0 (src/core/include.f SOURCE-ROOT:RUN-ROOT).
: RUN-TEXT ( str -- ) SOURCE-ROOT:RUN-ROOT ;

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
      load OF argv first end STREAM RUN-TEXT ENDOF
      plain OF argv first ARG RUN-FILE ENDOF
   ;MATCH ;

: RUN ( ^^u8 n -- ) {: argv:^ argc:n :}
   argv argc ROUTE-FILES {: r:route first:n end:n :}
   argv r first end LOAD-FILES ;

\ ---- --check ---------------------------------------------------------------------

\ Whether the first argument is `--check`, which comes off the vector, so every
\ reader of it sees the command without it.
: TAKE-CHECK ( -- bool )
   ARGC 2 < if false exit then
   ARGV-BASE 1 ARG CHECK$ STR:= 0= if false exit then
   ARGV-BASE @  ARGV-BASE 1 ptr-field !
   ARGV-BASE 1 ptr-field  data-base ARGV-CELL CELL / ptr-field !
   ARGC 1 - data-base ARGC-CELL + !
   true ;

\ Standard input and output become the null device; a check's records go to
\ standard error.
: TO-NULL ( -- )
   OS-FILE:NULL-PATH STR:DATA FS:O-RDWR 0 OS-FILE:OPEN {: n:n :}
   n 0 < if E-PROC-OUTPUT ERRNO-FAIL then
   n >FD 0 STD!  n >FD 1 STD!
   n 2 > if n OS-FILE:CLOSE then ;

\ Loads the program q runs as a check. A rejected definition makes the status
\ the load's, whatever the program did after it.
: CHECKED ( [ -- ] -- ) {: q :}
   TO-NULL
   [: EXITING ;] AT-EXIT:ADD
   START
   q catch {: rc:n :}
   FINISH 0= if rc 0<> if rc throw then exit then
   rc 0 <  rc 255 >  or if rc ERROR:UNCAUGHT then
   s" " EXIT-STATUS:REJECTED die ;

: NO-PROGRAM ( -- )
   s" E-HB-USAGE" REJECTION:OPEN
   s" no program to check" REJECTION:EMIT-STR
   USAGE-HELP  EXIT-STATUS:USAGE REJECT ;

\ The command line is rejected before CHECKED: its usage errors are not the
\ program's, so they keep the usage status.
: CHECK-ROUTED ( -- )
   ARGC 1 > if
      ARGV-BASE ARGC ROUTE-FILES {: r:route first:n end:n :}
      [: ARGV-BASE r first end LOAD-FILES ;] CHECKED exit
   then
   LINE-EDITOR:TTY? if NO-PROGRAM then
   STDIN drop  [: 0 TEXT USED @ >str RUN-TEXT ;] CHECKED ;

\ An application's MAIN takes the arguments, then stdin is the source. Off
\ one, an argument names what runs and stdin is its data; else stdin is source.
: ROUTED ( -- )
   PROCESS:REAPER-ENTRY
   [: FD:OPEN-STANDARD ;] ERROR:TOP-LEVEL
   OS-LIMIT:RAISE-OPEN-FILES
   APP? if
      [: APP-RUN ;] ERROR:TOP-LEVEL
   else
      TAKE-CHECK if [: CHECK-ROUTED ;] ERROR:TOP-LEVEL exit then
      ARGC 1 > if [: ARGV-BASE ARGC RUN ;] ERROR:TOP-LEVEL exit then
   then
   [: LINE-EDITOR:TTY? if REPL else STDIN RUN-TEXT then ;] ERROR:TOP-LEVEL ;

\ Normal completion follows die's deliberate exit path, which runs the hook.
: MAIN ( -- )
   ROUTED
   s" " EXIT-STATUS:SUCCESS die ;

public

\ Install MAIN as the entry the engine boot calls.
: INSTALL ( -- )
   ['] MAIN data-base ENGINE-MAIN:XT-CELL + xt! ;

;package
