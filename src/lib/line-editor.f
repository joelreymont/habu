\ line-editor.f - the terminal line editor: READ-LINE answers one edited line,
\ with the tty raw per line and canonical while the line executes, and keeps
\ every line in its history. The session owns prompts, pending definitions and
\ recovery; this file owns editing.
\ STORAGE CLASS. PROCESS-WIDE: the terminal mode copies, the line and the
\ history (one terminal per process); the line and the history are heap
\ vectors made at first use, which a build leaves out.

require src/lib/fd.f
require src/lib/heap.f
require src/lib/vector.f
HB-TARGET-WINDOWS? [if] require src/lib/ffi-abi.f [then]

package LINE-EDITOR
private

\ A termios, or on Windows the console's input mode at 0 and output mode at 4.
create TIOB0 80 SCRATCH-ALLOT   \ original (canonical) mode, saved at READ-LINE
create TIOB 80 SCRATCH-ALLOT    \ working mode
create KB 8 SCRATCH-ALLOT       \ 1-byte key buffer
TYPED-VARIABLE LINE-VEC ^VEC:vector<u8> SCRATCH-ONLY  \ line under edit
TYPED-VARIABLE HIST-VEC ^VEC:vector<u8> SCRATCH-ONLY  \ every saved line's bytes, oldest first
TYPED-VARIABLE ENDS-VEC ^VEC:vector<n> SCRATCH-ONLY   \ where each saved line ends in them
SCRATCH-VARIABLE LPOS           \ cursor
SCRATCH-VARIABLE HV             \ browse index
SCRATCH-VARIABLE DONE           \ 0 editing, 1 accepted, 2 eof

-1 constant KEY-EOF             \ KEY's no-key answer; no byte collides with it

: LINE ( -- ^VEC:vector<u8> )
   LINE-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW LINE-VEC ! then
   LINE-VEC @ ;

: HIST ( -- ^VEC:vector<u8> )
   HIST-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HIST-VEC ! then
   HIST-VEC @ ;

: ENDS ( -- ^VEC:vector<n> )
   ENDS-VEC @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] n VEC:NEW ENDS-VEC ! then
   ENDS-VEC @ ;

: LLEN ( -- n ) LINE VEC:COUNT ;

\ The line's first byte; a growth of the line moves it.
: LBUF ( -- ^u8 ) LINE 0 VEC:AT ;

: HN ( -- n ) ENDS VEC:COUNT ;

: TIO32@ ( ^u8 -- n ) {: a:^ :}
   a c@  a 1 + c@ 8 lshift or
   a 2 + c@ 16 lshift or
   a 3 + c@ 24 lshift or ;

: TIO32! ( n ^u8 -- ) {: x a:^ :}
   x >U8 a c!
   x 8 rshift >U8 a 1 + c!
   x 16 rshift >U8 a 2 + c!
   x 24 rshift >U8 a 3 + c! ;

HB-TARGET-WINDOWS? [if]
LIBRARY KERNEL32.dll
FUNCTION: STD-HANDLE GetStdHandle ( n -- n ) ;FUNCTION
FUNCTION: CONSOLE-MODE GetConsoleMode ( n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-CONSOLE-MODE SetConsoleMode ( n n -- i32 ) ;FUNCTION

\ Processed, line and echo input; virtual-terminal input; processed and
\ virtual-terminal output, so the console reads and writes escape sequences.
$7 constant COOKED-IN
$200 constant VT-IN
$5 constant VT-OUT

: IN-HANDLE ( -- n )  -10 STD-HANDLE ;
: OUT-HANDLE ( -- n )  -11 STD-HANDLE ;

: MODES@ ( ^u8 -- ) {: a:^ :}
   IN-HANDLE a CONSOLE-MODE drop
   OUT-HANDLE a 4 + CONSOLE-MODE drop ;

: MODES! ( ^u8 -- ) {: a:^ :}
   IN-HANDLE a TIO32@ SET-CONSOLE-MODE drop
   OUT-HANDLE a 4 + TIO32@ SET-CONSOLE-MODE drop ;

: MODE-SAVE ( -- )  TIOB0 MODES@ ;

: RAW-ON ( -- )
   TIOB MODES@
   TIOB TIO32@  COOKED-IN invert and  VT-IN or  TIOB TIO32!
   TIOB 4 + TIO32@  VT-OUT or  TIOB 4 + TIO32!
   TIOB MODES! ;

: RAW-OFF ( -- )  TIOB0 MODES! ;
[then]
HB-TARGET-WINDOWS? 0= [if]
\ Linux's termios, its requests and its offsets are one on aarch64 and x86-64,
\ so one Linux value serves both.
: TIO-GET ( -- n ) HB-TARGET-MACOS? if $40487413 else $5401 then ;
: TIO-SET ( -- n ) HB-TARGET-MACOS? if $80487414 else $5402 then ;
: RAW-MASK ( -- n ) HB-TARGET-MACOS? if $188 else $B then ;
: LFLAG-OFF ( -- n ) HB-TARGET-MACOS? if 24 else 12 then ;
: VMIN-OFF ( -- n ) HB-TARGET-MACOS? if 48 else 23 then ;
: VTIME-OFF ( -- n ) HB-TARGET-MACOS? if 49 else 22 then ;
: LFLAG-32? ( -- bool ) HB-TARGET-MACOS? if false else true then ;

: TIO-LFLAG-U8 ( -- ^u8 )
   TIOB LFLAG-OFF + ;

: TIO-LFLAG-CELL ( -- ^n )
   TIOB LFLAG-OFF + ;

: TIO-LFLAG@ ( -- n )
   LFLAG-32? IF TIO-LFLAG-U8 TIO32@ ELSE TIO-LFLAG-CELL @ THEN ;

: TIO-LFLAG! ( n -- ) {: x :}
   LFLAG-32? IF x TIO-LFLAG-U8 TIO32! exit THEN
   x TIO-LFLAG-CELL ! ;

: RAW-ON ( -- )
   0 TIO-GET TIOB ioctl drop
   TIO-LFLAG@  RAW-MASK invert and  TIO-LFLAG!
   1 TIOB VMIN-OFF + c!  0 TIOB VTIME-OFF + c!
   0 TIO-SET TIOB ioctl drop ;

: RAW-OFF ( -- )  0 TIO-SET TIOB0 ioctl drop ;

: MODE-SAVE ( -- )  0 TIO-GET TIOB0 ioctl drop ;
[then]

public

: TTY? ( -- bool )  FD:STDIN FD:TERMINAL? ;

\ Reads descriptor 0 whatever the task's output device. A read answering 0
\ (hangup) or -1 (any failure, EINTR included) leaves no byte in KB: end of input.
: KEY ( -- n )
   0 KB 1 SPAN:MAKE read 1 < IF KEY-EOF exit THEN
   KB c@ ;

private

: REDRAW ( -- )
   13 emit  27 emit  91 emit  75 emit
   s" 🐍> " type
   LINE VEC:BYTES type
   LLEN LPOS @ - 0 ?do 8 emit loop ;

: CLEARLN ( -- )  LINE 0 VEC:RESIZE  0 LPOS ! ;

: INSCH ( n -- ) {: c :}
   LINE VEC:PUSH drop
   LBUF {: b:^ :}
   LLEN 1 - begin dup LPOS @ > while
      dup 1 - b + c@  over b + c!  1 - repeat drop
   c >U8 LPOS @ b + c!
   LPOS @ 1 + LPOS ! ;

: DELCH ( -- )
   LPOS @ 0 > IF
      LBUF {: b:^ :}
      LPOS @ begin dup LLEN < while
         dup b + c@  over 1 - b + c!  1 + repeat drop
      LINE LLEN 1 - VEC:RESIZE-N  LPOS @ 1 - LPOS ! THEN ;

: HSAVE ( -- )
   LLEN 0 > IF
      LINE VEC:BYTES HIST VEC:APPEND
      HIST VEC:COUNT ENDS VEC:PUSH ! THEN ;

\ Saved line n, from the end of the one before it to its own.
: HLOAD ( n -- ) {: k:n :}
   k 0 = IF 0 ELSE ENDS k 1 - VEC:AT @ THEN {: from:n :}
   ENDS k VEC:AT @ {: to:n :}
   LINE 0 VEC:RESIZE
   HIST 0 VEC:AT from +  to from - >str  LINE VEC:APPEND
   LLEN LPOS ! ;

: HUP ( -- )
   HV @ 0 > IF  HV @ 1 - HV !  HV @ HLOAD  REDRAW THEN ;

: HDOWN ( -- )
   HV @ HN < IF
      HV @ 1 + HV !
      HV @ HN = IF CLEARLN ELSE HV @ HLOAD THEN
      REDRAW THEN ;

: ESCKEY ( n -- ) {: k :}
   k 68 = IF LPOS @ 0 > IF LPOS @ 1 - LPOS ! REDRAW THEN exit THEN
   k 67 = IF LPOS @ LLEN < IF LPOS @ 1 + LPOS ! REDRAW THEN exit THEN
   k 65 = IF HUP exit THEN
   k 66 = IF HDOWN THEN ;

: DOKEY ( n -- ) {: c :}
   c KEY-EOF = IF 2 DONE ! exit THEN
   c 13 =  c 10 = or IF 13 emit 10 emit  1 DONE !  exit THEN
   c 4 = IF LLEN 0 = IF 2 DONE ! THEN exit THEN
   c 3 = IF CLEARLN REDRAW exit THEN
   c 1 = IF 0 LPOS ! REDRAW exit THEN
   c 5 = IF LLEN LPOS ! REDRAW exit THEN
   c 11 = IF LINE LPOS @ VEC:RESIZE-N REDRAW exit THEN
   c 127 =  c 8 = or IF DELCH REDRAW exit THEN
   c 27 = IF KEY 91 = IF KEY ESCKEY THEN exit THEN
   c 31 >  c 127 < and IF c INSCH  LPOS @ LLEN = IF c emit ELSE REDRAW THEN THEN ;

public

\ The outer session sees only whole lines; the answer's bytes last until the
\ next READ-LINE. An echo the terminal does not take throws.
: READ-LINE ( -- str bool )
   TTY? 0= IF s" " false exit THEN
   MODE-SAVE
   [: RAW-ON  CLEARLN  HN HV !  0 DONE !  REDRAW
      begin KEY DOKEY DONE @ 0 = 0= until ;]
   [: RAW-OFF ;] finally
   DONE @ 2 = IF s" " false ELSE HSAVE  LINE VEC:BYTES true THEN ;

;package
