\ overlay.f - the texts `hb --check --overlay` takes from standard input in
\ place of the files they are of, as an editor's unsaved ones. A load that reads
\ a framed file reads the frame's text, and one no disk holds yet is found where
\ a frame names it.

require src/core/exit-status.f
require src/core/rejection.f
require src/core/include.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/core/bytes.f

HB-TARGET-LINUX? [if] require src/lib/ffi-abi.f [then]

package OVERLAY
private

\ A server starts an overlaid check and may be killed while the program it
\ checks loops, so on Linux the kernel kills the check as the thread that
\ started it ends.
\ macOS has no such call, and on Windows the job a child runs in
\ (src/lib/os-process/windows.f JOB-FOR) has no kill at its last handle's close,
\ so there the check runs on.
HB-TARGET-LINUX? [if]
1 constant PR-SET-PDEATHSIG             \ linux/prctl.h
9 constant SIGKILL

PROCESS-SYMBOLS
FUNCTION: PROCESS-CONTROL prctl ( n n n n n -- i32 ) 1 VARIADIC ;FUNCTION
FUNCTION: PARENT getppid ( -- i32 ) ;FUNCTION

\ A parent gone before the call sends no signal: getppid then names another.
: ENDS-WITH-PARENT ( -- )
   PARENT {: was:n :}
   PR-SET-PDEATHSIG SIGKILL 0 0 0 PROCESS-CONTROL 0<>  PARENT was <>  or if
      s" " EXIT-STATUS:FAILURE die
   then ;
[then]
HB-TARGET-LINUX? 0= [if]
: ENDS-WITH-PARENT ( -- ) ;
[then]

$10000 constant READ-SIZE               \ bytes asked of one read: a Linux pipe's default capacity
10 constant LF

DYNAMIC-BUFFER IN u8                    \ standard input's bytes
variable IN-U
variable POS                            \ where the next frame starts in IN
DYNAMIC-BUFFER PATHS u8                 \ the frames' canonical paths
variable PATHS-U
4 constant FRAME-CELLS
DYNAMIC-BUFFER FRAMES n                 \ each frame's path's offset in PATHS and length, its text's in IN
variable FRAME-N

: CANNOT-READ ( n -- ) {: e:n :}
   s" E-UNREADABLE-SOURCE" REJECTION:OPEN
   s" cannot read the frames on standard input: " REJECTION:EMIT-STR
   e SOURCE-ROOT:ERRNO-WHY$ SOURCE-ROOT:UNREAD-WHY
   REJECTION:HELP
   s" give `hb --check --overlay` a readable standard input" REJECTION:EMIT-STR
   REJECTION:KEEP  s" " EXIT-STATUS:IOERR die ;

: READ-IN ( -- )
   begin
      IN-U @ READ-SIZE + IN-RESERVE
      0 IN-U @ IN READ-SIZE >span read {: got:n :}
      got 0 < if FS:ERRNO CANNOT-READ then
      IN-U @ got + IN-U !
   got 0 = until ;

\ Rejects the frames, which have something other than want at offset at of IN.
: BAD-FRAME ( n str -- ) {: at:n want:str :}
   s" E-CHECK-FRAME" REJECTION:OPEN
   s" standard input does not hold the frames `--overlay` reads: expected " REJECTION:EMIT-STR
   want REJECTION:EMIT-STR  s"  at byte " REJECTION:EMIT-STR  at REJECTION:EMIT-U
   REJECTION:HELP
   s" each frame is a line `PU U`, counts in decimal, then PU bytes of a file's path and U bytes of its text; the input ends after the last one"
   REJECTION:EMIT-STR
   REJECTION:KEEP  s" " EXIT-STATUS:DATAERR die ;

\ The count in IN from POS up to the byte c, POS moved past c; want names both.
: COUNT-TO ( n str -- n ) {: c:n want:str :}
   POS @ {: at:n :}
   at IN IN-U @ at - >str c STR:INDEX-OF MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: k:n :}
   k 0 < if at want BAD-FRAME then
   at IN k >str STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH {: count:n :}
   count 0 < if at want BAD-FRAME then
   at k + 1+ POS !
   count ;

: PATH+ ( str -- ) {: s:str :}
   PATHS-U @ s STR:LEN + PATHS-RESERVE
   s STR:DATA PATHS-U @ PATHS s STR:LEN BYTE-COPY
   PATHS-U @ s STR:LEN + PATHS-U ! ;

\ The frame at POS, which moves past its text.
: FRAME+ ( -- )
   STR:SPACE s" a path's length and a space" COUNT-TO {: pu:n :}
   LF s" a text's length and a newline" COUNT-TO {: tu:n :}
   POS @ {: at:n :}
   IN-U @ at - {: rest:n :}
   pu rest >  tu rest pu - >  or if at s" as many bytes as the path's and the text's lengths" BAD-FRAME then
   FRAME-N @ FRAME-CELLS * {: slot:n :}
   slot FRAME-CELLS + FRAMES-RESERVE
   PATHS-U @ slot FRAMES !
   at IN pu >str SOURCE-ROOT:CANONICAL drop PATH+
   PATHS-U @ slot FRAMES @ - slot 1+ FRAMES !
   at pu + slot 2 + FRAMES !
   tu slot 3 + FRAMES !
   at pu + tu + POS !
   1 FRAME-N +! ;

: PATH$ ( n -- str )
   FRAME-CELLS * {: slot:n :}
   slot FRAMES @ PATHS slot 1+ FRAMES @ >str ;

: TEXT$ ( n -- str )
   FRAME-CELLS * {: slot:n :}
   slot 2 + FRAMES @ IN slot 3 + FRAMES @ >str ;

\ Whether a frame gives the text of this canonical path.
: FRAMED? ( str -- bool ) {: path:str :}
   FRAME-N @ 0 ?do i PATH$ path STR:= if true unloop exit then loop
   false ;

\ The loader's reader: the text of the first frame of this canonical path, else
\ the file's.
: READ ( str -- str ) {: path:str :}
   FRAME-N @ 0 ?do
      i PATH$ path STR:= if i TEXT$ unloop exit then
   loop
   path SOURCE-ROOT:READ-OS ;

\ Whether the path s, which resolves to no file, spells frame k's: the same last
\ name in the same directory, or the same bytes where that is not there either.
: SPELLS? ( str n -- bool ) {: s:str k:n :}
   k PATH$ {: path:str :}
   s path STR:= if true exit then
   s FS:BASENAME path FS:BASENAME STR:= 0= if false exit then
   s SOURCE-ROOT:DIRNAME SOURCE-ROOT:CANON-OS
   if path SOURCE-ROOT:DIRNAME STR:= else drop false then ;

\ The loader's canon: realpath's answer, else the frame's path s spells.
: CANON ( str -- str bool ) {: s:str :}
   s SOURCE-ROOT:CANON-OS if true exit then
   FRAME-N @ 0 ?do
      s i SPELLS? if drop i PATH$ true unloop exit then
   loop
   false ;

\ Ties the check to its starter and reads the frames, which every load from
\ here on sees.
: TAKE ( -- )
   ENDS-WITH-PARENT
   READ-IN
   begin POS @ IN-U @ < while FRAME+ repeat
   ['] CANON ['] READ SOURCE-INPUT:USE ;

;package
