\ spawn-test.f - focused tests for src/lib/spawn.f.
\ Run: bin/hb --load src/lib/spawn-test.f
\ A script names a child's fd as /dev/fd/N, which dash and macOS sh open for any
\ N, so a test places a pipe on any closed parent fd and patches its number in.
\ Environment cases use the first inherited entry not named DYLD_* (macOS strips
\ those from env and printenv) nor starting with = (cmd.exe's set hides those);
\ without one, each fails. Windows runs cmd.exe builtins, whose lines end with
\ CRLF.

require src/lib/error.f
require src/lib/fd.f
require src/lib/memory.f
require src/lib/os-file.f
require src/lib/ffi-abi.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/os-process.f
require src/lib/reason.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-memory.f
require src/lib/test/mapped.f
require src/lib/test/fd-limit.f
require src/core/exit-status.f

package SPAWN-TEST
private

1 constant F-GETFD                       \ fcntl's F_GETFD on Darwin and Linux alike
2 constant ENOENT
9 constant EBADF
13 constant EACCES
$3D constant EQUAL-BYTE
$0A constant LF-BYTE

\ Windows has no process groups.
HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: GETPGRP getpgrp ( -- i32 ) ;FUNCTION
FUNCTION: GETPGID getpgid ( n -- i32 ) ;FUNCTION
FUNCTION: GETSID getsid ( n -- i32 ) ;FUNCTION
[then]

$1000 constant READ-CHUNK
DYNAMIC-BUFFER OUT u8
variable OUT-LEN
$1000 constant FILL-CAP
FILL-CAP BUFFER: FILL-BYTES
$100 constant SCRIPT-CAP
SCRIPT-CAP BUFFER: SCRIPT-BYTES
variable SCRIPT-LEN


: SH ( PROCESS:request str -- PROCESS:request )
   {: script:str :}
   s" -c" PROCESS:ARG
   script PROCESS:ARG ;


: FILL$ ( n u8 -- str )
   {: len c :}
   len 0 ?do c FILL-BYTES i + c! loop
   FILL-BYTES len >str ;


: SCRIPT! ( str -- )
   {: src:str :}
   src STR:DATA SCRIPT-BYTES src STR:LEN BYTE-COPY
   src STR:LEN SCRIPT-LEN ! ;

: SCRIPT$ ( -- str ) SCRIPT-BYTES SCRIPT-LEN @ >str ;

: SCRIPT+ ( str -- )
   {: src:str :}
   src STR:DATA SCRIPT-BYTES SCRIPT-LEN @ + src STR:LEN BYTE-COPY
   src STR:LEN SCRIPT-LEN +! ;

\ The shell's path; SHELL starts a request that runs a line through it.
HB-TARGET-WINDOWS? 0= [if]
: SHELL$ ( -- str ) s" /bin/sh" ;
: SHELL ( str -- PROCESS:request ) {: line:str :} SHELL$ PROCESS:NEW line SH ;
: EOL$ ( -- str ) s\" \n" ;
\ The first text on POSIX, the second on Windows.
: OS$ ( str str -- str ) {: posix:str win:str :} posix ;
: ECHO ( -- PROCESS:request ) s" /bin/echo" PROCESS:NEW ;
: ENV-LIST ( -- PROCESS:request ) s" /usr/bin/env" PROCESS:NEW ;
: ROOT$ ( -- str ) s" /" ;
[then]
HB-TARGET-WINDOWS? [if]
PATH-CAP BUFFER: SYS-BYTES
variable SYS-LEN

: SYS+ ( str -- )
   {: src:str :}
   src STR:DATA SYS-BYTES SYS-LEN @ + src STR:LEN BYTE-COPY
   src STR:LEN SYS-LEN +! ;

\ The path of the named program in System32.
: SYS$ ( str -- str )
   {: name:str :}
   0 SYS-LEN !
   s" SystemRoot" GETENV drop SYS+  s" \System32\" SYS+  name SYS+
   SYS-BYTES SYS-LEN @ >str ;

: SHELL$ ( -- str ) s" cmd.exe" SYS$ ;
: SHELL ( str -- PROCESS:request )
   {: line:str :}
   SHELL$ PROCESS:NEW s" /c" PROCESS:ARG line PROCESS:ARG ;
: EOL$ ( -- str ) s\" \r\n" ;
: OS$ ( str str -- str ) {: posix:str win:str :} win ;
: ECHO ( -- PROCESS:request ) s" echo" SHELL ;
: ENV-LIST ( -- PROCESS:request ) s" set" SHELL ;
: ROOT$ ( -- str ) s" SystemRoot" GETENV drop ;
[then]


: MARKER-AT ( n -- n )
   {: c :}
   0 begin dup SCRIPT-LEN @ < if dup SCRIPT-BYTES + c@ c <> else false then while 1+ repeat ;

\ Writes fd's decimal digits over the first byte c, moving the bytes after it.
: PATCH ( n n -- )
   {: fd c :}
   c MARKER-AT {: at :}
   at SCRIPT-LEN @ < 0= if exit then
   fd FMT:INT$ {: d:str :}
   SCRIPT-LEN @ 1- d STR:LEN + {: len :}
   len SCRIPT-CAP > if s" spawn-test: script too long" EXIT-STATUS:FAILURE die then
   SCRIPT-LEN @ begin 1- dup at > while
      dup SCRIPT-BYTES + c@ over d STR:LEN + 1- SCRIPT-BYTES + c!
   repeat drop
   d STR:DATA SCRIPT-BYTES at + d STR:LEN BYTE-COPY
   len SCRIPT-LEN ! ;


\ Windows has no fcntl or dup2, and gives a child no fd past 2.
HB-TARGET-WINDOWS? 0= [if]
: FD-OPEN? ( n -- bool ) F-GETFD 0 fcntl 0 >= ;

\ The first fd at or above n this process has closed.
: CLOSED-FD ( n -- n )
   begin dup FD-OPEN? while 1+ repeat ;
[then]


: DRAIN ( fd -- )
   {: r:fd :}
   0 OUT-LEN !
   begin
      OUT-LEN @ READ-CHUNK + OUT-RESERVE
      r FD>N OUT-LEN @ OUT READ-CHUNK SPAN:MAKE read dup 0 > while
      OUT-LEN +!
   repeat drop
   r FD>N close ;

: OUT$ ( -- str ) 0 OUT OUT-LEN @ >str ;

: WAIT ( pid -- n ) PROCESS:WAIT PROCESS:STATUS>RC RC>N ;


: NAME-LEN ( str -- n )
   {: z:str :}
   z STR:LEN 0= if 0 exit then
   1 begin dup z STR:LEN < if dup z STR:DATA + c@ EQUAL-BYTE <> else false then while 1+ repeat ;

: SAFE-ENTRY? ( n -- bool )
   ENVP dup ZLEN >str {: z:str :}
   z NAME-LEN {: nu :}
   nu 0 > nu z STR:LEN < and
   z STR:DATA nu >str s" DYLD_" STR:STARTS-WITH? 0= and
   z STR:DATA nu >str s" =" STR:STARTS-WITH? 0= and ;

: PARENT-ENTRY ( -- n )
   0 begin
      dup ENVP 0= if drop -1 exit then
      dup SAFE-ENTRY? 0= while 1+ repeat ;

: PARENT-NAME$ ( n -- str )
   ENVP dup ZLEN >str {: z:str :}
   z STR:DATA z NAME-LEN >str ;

: PARENT-VALUE$ ( n -- str )
   ENVP dup ZLEN >str {: z:str :}
   z NAME-LEN {: nu :}
   z STR:DATA nu + 1+ z STR:LEN nu - 1- >str ;


: AT? ( n str -- bool )
   {: pos s:str :}
   pos s STR:LEN + OUT-LEN @ > if false exit then
   pos OUT s STR:LEN >str s STR:= ;

: LINE-IS? ( n str -- bool )
   {: pos s:str :}
   pos s AT? 0= if false exit then
   pos s STR:LEN + EOL$ AT? ;

: PAST-NAME ( n str -- n )
   {: pos name:str :}
   pos name AT? 0= if -1 exit then
   pos name STR:LEN + {: at :}
   at OUT-LEN @ < if at OUT c@ EQUAL-BYTE = if at 1+ exit then then
   -1 ;

: ENTRY-LINE? ( n str str -- bool )
   {: pos name:str val:str :}
   pos name PAST-NAME dup 0< if drop false exit then
   val LINE-IS? ;

: NEXT-LINE ( n -- n )
   begin dup OUT-LEN @ < if dup OUT c@ LF-BYTE <> else false then while 1+ repeat
   1+ ;

: NAME-LINES ( str -- n )
   {: name:str :}
   0 0 begin dup OUT-LEN @ < while
      dup name PAST-NAME 0 >= if swap 1+ swap then
      NEXT-LINE
   repeat drop ;

: ENTRY-LINES ( str str -- n )
   {: name:str val:str :}
   0 0 begin dup OUT-LEN @ < while
      dup name val ENTRY-LINE? if swap 1+ swap then
      NEXT-LINE
   repeat drop ;


HB-TARGET-WINDOWS? 0= [if]
\ 1: each target is the other's source, so a source must survive the first
\ placement.
: TEST-CROSSING ( -- )
   s" a crossing map: child fd a is parent fd b and child fd b is parent fd a" T-LABEL
   FD:PIPE-PAIR {: r1:fd w1:fd :}
   FD:PIPE-PAIR {: r2:fd w2:fd :}
   3 CLOSED-FD {: a :}
   w1 FD>N a dup2 drop
   w1 FD>N close
   a 1+ CLOSED-FD {: b :}
   w2 FD>N b dup2 drop
   w2 FD>N close
   s" printf A >/dev/fd/@; printf B >/dev/fd/#" SCRIPT!
   a [char] @ PATCH
   b [char] # PATCH
   s" /bin/sh" PROCESS:NEW
   SCRIPT$ SH
   a >FD b >FD PROCESS:FD
   b >FD a >FD PROCESS:FD
   PROCESS:SPAWN {: pid :}
   a close
   b close
   r1 DRAIN
   OUT$ s" B" T$=
   r2 DRAIN
   OUT$ s" A" T$=
   pid WAIT 0 T= ;


\ 2: parent fd d is open and unmapped, inside the gap the map's child fd d+1
\ opened.
: TEST-GAP ( -- )
   s" a map grown past its end leaves the gap closed" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   3 CLOSED-FD {: d :}
   w FD>N d dup2 drop
   s" exec 2>/dev/null; echo x >/dev/fd/#; echo y >/dev/fd/@ || exit 7" SCRIPT!
   d [char] @ PATCH
   d 1+ [char] # PATCH
   s" /bin/sh" PROCESS:NEW
   SCRIPT$ SH
   d 1+ >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   d close
   r DRAIN
   OUT$ S\" x\n" T$=
   pid WAIT 7 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-CROSSING ( -- ) ;
: TEST-GAP ( -- ) ;
[then]


\ 3: cmd.exe's echo answers 0 with stdout closed.
HB-TARGET-WINDOWS? 0= [if]
: TEST-CLOSED ( -- )
   s" CLOSED 1 starts the child with fd 1 closed" T-LABEL
   s" /bin/sh" PROCESS:NEW
   s" exec 2>/dev/null; printf z || exit 7" SH
   1 >FD PROCESS:CLOSED
   PROCESS:SPAWN WAIT 7 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-CLOSED ( -- ) ;
[then]

\ A Windows exit code is 32 bits: 256 reads whole, never as its low byte 0.
HB-TARGET-WINDOWS? [if]
: TEST-WIDE-EXIT ( -- )
   s" a child that exits 256 reads as exited 256" T-LABEL
   s" exit 256" SHELL PROCESS:SPAWN PROCESS:WAIT
   MATCH PROCESS:status
     exited OF 256 = ENDOF
     signaled OF drop false ENDOF
   ;MATCH TTRUE ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: TEST-WIDE-EXIT ( -- ) ;
[then]


\ 4
: TEST-CWD ( -- )
   s" CWD starts the child in the directory" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" pwd" s" cd" OS$ SHELL
   ROOT$ PROCESS:CWD
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT-LEN @ ROOT$ STR:LEN EOL$ STR:LEN + T=
   0 ROOT$ LINE-IS? TTRUE
   pid WAIT 0 T= ;


\ 5: the arguments reach the child in the order ARG gave them, after the path.
: TEST-ARG-ORDER ( -- )
   s" ARG appends argv[1] onward in order" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   ECHO
   s" a" PROCESS:ARG
   s" b" PROCESS:ARG
   s" c" PROCESS:ARG
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT$ S\" a b c\n" S\" a b c\r\n" OS$ T$=
   pid WAIT 0 T= ;


HB-TARGET-WINDOWS? 0= [if]
: HERMETIC-OUT ( -- ) OUT$ S\" SPAWNT=one\n" T$= ;
[then]
\ The child keeps SystemRoot; cmd.exe adds COMSPEC, PATHEXT and PROMPT to an
\ environment that lacks them.
HB-TARGET-WINDOWS? [if]
: LINE-COUNT ( -- n )
   0 0 begin dup OUT-LEN @ < while swap 1+ swap NEXT-LINE repeat drop ;

: HERMETIC-OUT ( -- )
   s" SPAWNT" s" one" ENTRY-LINES 1 T=
   s" SystemRoot" ROOT$ ENTRY-LINES 1 T=
   LINE-COUNT 5 T= ;
[then]

\ 6: the value bytes are rewritten before the spawn; the request keeps a copy.
: TEST-HERMETIC ( -- )
   s" HERMETIC gives the child only the request's entries, copied" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" one" SCRIPT!
   ENV-LIST
   PROCESS:HERMETIC
   s" SPAWNT" SCRIPT$ PROCESS:ENV
   s" two" SCRIPT!
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   HERMETIC-OUT
   pid WAIT 0 T= ;


\ 7
HB-TARGET-WINDOWS? 0= [if]
: TEST-INHERIT ( -- )
   s" a request inherits this process's environment" T-LABEL
   PARENT-ENTRY {: at :}
   at 0 >= dup TTRUE 0= if exit then
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /usr/bin/printenv" PROCESS:NEW
   at PARENT-NAME$ PROCESS:ARG
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   at PARENT-VALUE$ {: val:str :}
   OUT-LEN @ val STR:LEN 1+ T=
   0 val LINE-IS? TTRUE
   pid WAIT 0 T= ;
[then]
\ cmd.exe's set lists every entry, so the entry's line is looked for.
HB-TARGET-WINDOWS? [if]
: TEST-INHERIT ( -- )
   s" a request inherits this process's environment" T-LABEL
   PARENT-ENTRY {: at :}
   at 0 >= dup TTRUE 0= if exit then
   FD:PIPE-PAIR {: r:fd w:fd :}
   ENV-LIST
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   at PARENT-NAME$ at PARENT-VALUE$ ENTRY-LINES 1 T=
   pid WAIT 0 T= ;
[then]


\ 8: one entry of the name reaches the child, the request's.
: TEST-OVERRIDE ( -- )
   s" an ENV entry replaces the inherited entry of its name" T-LABEL
   PARENT-ENTRY {: at :}
   at 0 >= dup TTRUE 0= if exit then
   FD:PIPE-PAIR {: r:fd w:fd :}
   ENV-LIST
   at PARENT-NAME$ s" over" PROCESS:ENV
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   at PARENT-NAME$ NAME-LINES 1 T=
   at PARENT-NAME$ s" over" ENTRY-LINES 1 T=
   pid WAIT 0 T= ;


: ARGV-CHUNKS ( PROCESS:request -- PROCESS:request )
   s\" for a; do printf '%s%.1s ' \"${#a}\" \"$a\"; done" SH
   s" sh" PROCESS:ARG
   3000 [char] a FILL$ PROCESS:ARG
   3000 [char] b FILL$ PROCESS:ARG
   3000 [char] c FILL$ PROCESS:ARG
   3000 [char] d FILL$ PROCESS:ARG
   3000 [char] e FILL$ PROCESS:ARG
   s" f" PROCESS:ARG ;


\ 9: five 3000-byte arguments need five 4 KiB chunks, so the request's chunk table
\ grows and copies its entries more than once. cmd.exe reads a line of at most
\ 8191 characters, under these arguments.
HB-TARGET-WINDOWS? 0= [if]
: TEST-ARGV-CHUNKS ( -- )
   s" argv arguments past one chunk reach the child whole" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /bin/sh" PROCESS:NEW
   ARGV-CHUNKS
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT$ s" 3000a 3000b 3000c 3000d 3000e 1f " T$=
   pid WAIT 0 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-ARGV-CHUNKS ( -- ) ;
[then]


variable CAUGHT-CODE

\ The spawn's text, read at its catch; its code goes to CAUGHT-CODE.
: CAUGHT$ ( [ -- ] -- str )
   catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code CAUGHT-CODE !
   t ;

\ The text states E-PROC-SPAWN's cause: it starts with the prefix and holds the
\ host's text for the errno ERRNO keeps.
: STATES? ( str str n -- ) {: t:str prefix:str errno:n :}
   CAUGHT-CODE @ E-PROC-SPAWN T=
   PROCESS:ERRNO errno T=
   t prefix STR:STARTS-WITH? TTRUE
   t errno FS:ERRNO$ STR:CONTAINS? TTRUE ;


HB-TARGET-WINDOWS? 0= [if]
create REAP-STATUS-BUF 8 allot
create REAP-USE OS-PROCESS:USAGE-CAP allot
\ wait4(-1, WNOHANG): above 0 only for a child left unreaped.
: UNREAPED? ( -- bool ) -1 REAP-STATUS-BUF REAP-USE OS-PROCESS:TRY-STATUS 0 > ;
[then]
HB-TARGET-WINDOWS? [if]
: UNREAPED? ( -- bool ) false ;
[then]

\ 10
: TEST-MISSING ( -- )
   s" a missing program throws ENOENT in ERRNO and the next spawn clears it" T-LABEL
   [: s" /nonexistent" PROCESS:NEW PROCESS:SPAWN drop ;] CAUGHT$
   s" cannot start `/nonexistent`: " ENOENT STATES?
   UNREAPED? TFALSE
   s" exit 0" SHELL
   PROCESS:SPAWN {: pid :}
   PROCESS:ERRNO 0 T=
   pid WAIT 0 T= ;


HB-TARGET-WINDOWS? 0= [if]
384 constant MODE-0600

\ A file with no execute bit, which no user may run.
: NOEXEC-CAUSE ( -- )
   [: s" /etc/passwd" PROCESS:NEW PROCESS:SPAWN drop ;] CAUGHT$ {: t:str :}
   t s" cannot start `/etc/passwd`: " EACCES STATES?
   t s" the path must name an executable file this user may run" STR:CONTAINS? TTRUE ;

\ A directory with no search bit, which this user may not enter.
: NOSEARCH-CAUSE ( -- )
   FS:CLEANUP-RESET
   s" spawn-test" FS:MKTEMP-DIR {: d:str :}
   d FS:CLEANUP-TREE+
   d MODE-0600 FS:CHMOD-MODE
   [: s" /bin/sh" PROCESS:NEW d PROCESS:CWD PROCESS:SPAWN drop ;] CAUGHT$ {: t:str :}
   CAUGHT-CODE @ E-PROC-SPAWN T=
   t s" , and the directory must be one this user may enter" STR:CONTAINS? TTRUE
   FS:CLEANUP-RUN ;
[then]
HB-TARGET-WINDOWS? [if]
: NOEXEC-CAUSE ( -- ) ;
: NOSEARCH-CAUSE ( -- ) ;
[then]

\ 10a
: TEST-CAUSE ( -- )
   s" a failed spawn states the path, its directory and the host's reason" T-LABEL
   s" cannot start `" SCRIPT!  SHELL$ SCRIPT+
   s" ` in directory `/nonexistent-dir`: " SCRIPT+
   [: SHELL$ PROCESS:NEW s" /nonexistent-dir" PROCESS:CWD
      PROCESS:SPAWN drop ;] CAUGHT$ {: t:str :}
   t SCRIPT$ ENOENT STATES?
   t s" and the directory an existing directory" STR:CONTAINS? TTRUE
   NOEXEC-CAUSE
   NOSEARCH-CAUSE ;


variable DEAD-FD

\ 11: an explicit slot keeps its closed parent fd, unlike a default one (case 12).
HB-TARGET-WINDOWS? 0= [if]
: CLOSED-PARENT ( -- )
   3 CLOSED-FD DEAD-FD !
   [: s" /bin/sh" PROCESS:NEW 0 >FD DEAD-FD @ >FD PROCESS:FD PROCESS:SPAWN drop ;]
   E-PROC-SPAWN TTHROWSQ
   PROCESS:ERRNO EBADF T= ;
[then]
HB-TARGET-WINDOWS? [if]
: CLOSED-PARENT ( -- ) ;
[then]

: TEST-REJECTIONS ( -- )
   s" a negative child fd, an empty directory, a bad name and a closed parent fd are rejected" T-LABEL
   [: s" /bin/sh" PROCESS:NEW -1 >FD 1 >FD PROCESS:FD PROCESS:SPAWN drop ;] E-PROC-OUTPUT TTHROWSQ
   [: s" /bin/sh" PROCESS:NEW s" " PROCESS:CWD PROCESS:SPAWN drop ;] E-PROC-PATH TTHROWSQ
   [: s" /bin/sh" PROCESS:NEW s" " s" v" PROCESS:ENV PROCESS:SPAWN drop ;] E-PROC-ENV TTHROWSQ
   [: s" /bin/sh" PROCESS:NEW s" A=B" s" v" PROCESS:ENV PROCESS:SPAWN drop ;] E-PROC-ENV TTHROWSQ
   CLOSED-PARENT ;


\ 11a: each string a request copies is rejected at the copy, so no child runs on
\ a truncated one.
: TEST-NUL ( -- )
   s" a 0 byte in a path, argument, environment name or value, or directory is rejected" T-LABEL
   [: s\" /usr/bin/\ztrue" PROCESS:NEW PROCESS:SPAWN drop ;] E-FFI-NUL TTHROWSQ
   [: s" /usr/bin/true" PROCESS:NEW s\" a\zb" PROCESS:ARG PROCESS:SPAWN drop ;] E-FFI-NUL TTHROWSQ
   [: s" /usr/bin/true" PROCESS:NEW s" K" s\" b\zC=x" PROCESS:ENV PROCESS:SPAWN drop ;] E-FFI-NUL TTHROWSQ
   [: s" /usr/bin/true" PROCESS:NEW s\" K\zL" s" v" PROCESS:ENV PROCESS:SPAWN drop ;] E-FFI-NUL TTHROWSQ
   [: s" /usr/bin/true" PROCESS:NEW s\" /tmp\zx" PROCESS:CWD PROCESS:SPAWN drop ;] E-FFI-NUL TTHROWSQ ;

HB-TARGET-WINDOWS? 0= [if]
: CLOSED-STDOUT-CHILD ( -- n )
   s" /bin/sh" PROCESS:NEW
   s" exec 2>/dev/null; printf z || exit 7" SH
   PROCESS:SPAWN WAIT ;


\ 12: this process's fd 1 is closed for the spawn and restored after it.
: TEST-CLOSED-STDIO ( -- )
   s" a default stdio slot whose parent fd is closed starts closed" T-LABEL
   1 FD:F-DUPFD-CLOEXEC 10 fcntl {: saved :}
   saved 0 >= TTRUE
   1 close
   0 [: drop CLOSED-STDOUT-CHILD ;] catch {: rc :}
   saved 1 dup2 drop
   saved close
   rc 0<> if drop rc throw then
   7 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-CLOSED-STDIO ( -- ) ;
[then]


\ 13: the request's record and each member it maps is one page.
\ Six ARGs grow argv past its first mapping and child fd 5 grows the map, on
\ POSIX: Windows gives a child no fd past 2.
HB-TARGET-WINDOWS? 0= [if]
: GROW-MAP ( PROCESS:request -- PROCESS:request ) 5 >FD 1 >FD PROCESS:FD ;
[then]
HB-TARGET-WINDOWS? [if]
: GROW-MAP ( PROCESS:request -- PROCESS:request ) ;
[then]

: DISCARDED ( -- )
   ECHO
   s" a" PROCESS:ARG s" b" PROCESS:ARG s" c" PROCESS:ARG
   s" d" PROCESS:ARG s" e" PROCESS:ARG s" f" PROCESS:ARG
   s" P" s" 1" PROCESS:ENV s" Q" s" 2" PROCESS:ENV
   GROW-MAP
   PROCESS:DISCARD ;

: TEST-DISCARD ( -- )
   s" a discarded request frees its record and its members" T-LABEL
   [: DISCARDED ;] MAPPED:RELEASED? TTRUE ;


\ 14-16: Windows has no fcntl to find a closed fd, no process groups, and
\ no /dev/fd or System32 program that reads a passed handle.
HB-TARGET-WINDOWS? 0= [if]
\ 14
: TEST-CHECK-FD ( -- )
   s" CHECK-FD rejects a closed fd and states it; an open one leaves ERRNO" T-LABEL
   3 CLOSED-FD DEAD-FD !
   [: DEAD-FD @ >FD PROCESS:CHECK-FD ;] CAUGHT$
   s" cannot give the child a closed descriptor: " EBADF STATES?
   FD:STDOUT PROCESS:CHECK-FD
   PROCESS:ERRNO EBADF T= ;


: TEST-WITH-CALLER ( -- )
   s" WITH-CALLER starts the child in the caller's process group" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /bin/sh" PROCESS:NEW
   s" printf %s $(ps -o pgid= -p $$)" SH
   1 >FD w PROCESS:FD
   PROCESS:WITH-CALLER
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT$ GETPGRP FMT:INT$ T$=
   pid WAIT 0 T= ;

: TEST-PASS-FD ( -- )
   s" PASS-FD gives the child a pipe it reads by the number PASS-FD answers" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   FD:PIPE-PAIR {: pr:fd pw:fd :}
   pw s" passed" FD:WRITE-FULL
   pw FD>N close
   s" /bin/sh" PROCESS:NEW
   pr PROCESS:PASS-FD {: n :}
   s" cat /dev/fd/@" SCRIPT!
   n [char] @ PATCH
   SCRIPT$ SH
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   pr FD>N close
   r DRAIN
   OUT$ s" passed" T$=
   pid WAIT 0 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: TEST-CHECK-FD ( -- ) ;
: TEST-WITH-CALLER ( -- ) ;
: TEST-PASS-FD ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
67108864 constant DATA-BYTES             \ 64 MiB, which `ulimit -d` reports in KiB

\ A child given the data limit n prints want for `ulimit -d` and exits 0.
: DATA-LIMIT-SHOWS ( n str -- )
   {: n want:str :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" ulimit -d" SHELL
   n PROCESS:DATA-LIMIT
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT$ want T$=
   pid WAIT 0 T= ;

\ The child given none inherits this process's limit, so its "unlimited" shows
\ the first spawn left this process's own unchanged.
: TEST-DATA-LIMIT ( -- )
   s" DATA-LIMIT bounds the child's data, never this process's" T-LABEL
   DATA-BYTES s\" 65536\n" DATA-LIMIT-SHOWS
   0 s\" unlimited\n" DATA-LIMIT-SHOWS ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-DATA-LIMIT ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
\ A child given the soft limit n on open files prints want for `ulimit -Sn` and
\ exits 0.
: OPEN-FILES-SHOWS ( n n -- )
   {: n want:n :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" ulimit -Sn" SHELL
   n PROCESS:OPEN-FILES-LIMIT
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   OUT$ STR:RTRIM want FMT:INT$ T$=
   pid WAIT 0 T= ;

\ The child given none inherits this process's limit, so its value shows the
\ first spawn left this process's own unchanged.
: TEST-OPEN-FILES-LIMIT ( -- )
   s" OPEN-FILES-LIMIT bounds the child's open files, never this process's" T-LABEL
   FD-LIMIT:SOFT {: own :}
   200 200 OPEN-FILES-SHOWS
   0 own OPEN-FILES-SHOWS ;

\ Writes the text a spawned hb runs: 100 pipes, then a shell that prints its
\ soft limit on open files.
: MANY-PIPES ( fd -- )
   {: w:fd :}
   w s\" require src/lib/fd.f require src/lib/spawn.f\n" FD:WRITE-FULL
   w s\" require src/lib/process.f\n" FD:WRITE-FULL
   w s\" : GO ( -- ) 100 0 ?do FD:PIPE-PAIR 2drop loop\n" FD:WRITE-FULL
   w s\" s\" /bin/sh\" PROCESS:NEW s\" -c\" PROCESS:ARG\n" FD:WRITE-FULL
   w s\" s\" ulimit -Sn\" PROCESS:ARG\n" FD:WRITE-FULL
   w s\" PROCESS:SPAWN PROCESS:WAIT drop ; GO\n" FD:WRITE-FULL ;

\ Under test: the program entry's raise, and the limit a child starts at.
: TEST-OPEN-FILES-START ( -- )
   s" a program started at 64 open files opens more; its child starts at 64" T-LABEL
   FD:PIPE-PAIR {: pr:fd pw:fd :}
   pw MANY-PIPES
   pw FD>N close
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" bin/hb" PROCESS:NEW
   64 PROCESS:OPEN-FILES-LIMIT
   0 >FD pr PROCESS:FD
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   pr FD>N close
   r DRAIN
   OUT$ STR:RTRIM s" 64" T$=
   pid WAIT 0 T= ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-OPEN-FILES-LIMIT ( -- ) ;
: TEST-OPEN-FILES-START ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: MADVISE madvise ( ^u8 n n -- i32 ) ;FUNCTION
15 constant MADV-NOHUGEPAGE
32 1024 * 1024 * constant COW-BYTES

\ This process's minor faults so far, field 10 of /proc/<pid>/stat, which a
\ child reads.
: MINOR-FAULTS ( -- n )
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" exec cut -d' ' -f10 /proc/$PPID/stat" SHELL
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   r DRAIN
   pid WAIT 0 T=
   OUT$ STR:RTRIM STR:>NUMBER?
   MATCH option some OF ENDOF none OF -1 ENDOF ;MATCH ;

: WRITE-PAGES ( ^u8 -- )
   {: at:^ :}
   OS-MEMORY:PAGE-SIZE {: page :}
   COW-BYTES 0 ?do 1 at i + c! page +loop ;

\ Were a spawn to share memory copy-on-write, as fork does, each page written
\ before it would fault again; a huge page would fault once for all it holds.
: TEST-UNSHARED ( -- )
   s" a spawn leaves this process's memory unshared" T-LABEL
   COW-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES {: at:^ len :}
   s" /sys/kernel/mm/transparent_hugepage" FS:EXISTS? if
      at COW-BYTES MADV-NOHUGEPAGE MADVISE 0 T=
   then
   at WRITE-PAGES
   MINOR-FAULTS {: before :}
   at WRITE-PAGES
   MINOR-FAULTS before -  COW-BYTES OS-MEMORY:PAGE-SIZE / 4 /  < TTRUE
   at len MEM:RELEASE-BYTES ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-UNSHARED ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
\ The shell prints its pid, which exec keeps, and env lists the entries: one
\ LISTEN_PID, that pid and the one SPAWN answered, and one LISTEN_FDS, the two
\ descriptors FD and PASS-FD map past 2.
: ACTIVATED-SHOWS ( PROCESS:request -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   FD:PIPE-PAIR {: a:fd b:fd :}
   s" echo $$; exec /usr/bin/env" SH
   PROCESS:SOCKET-ACTIVATED
   3 >FD a PROCESS:FD
   b PROCESS:PASS-FD drop
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close  a FD>N close  b FD>N close
   r DRAIN
   pid PID>N FMT:INT$ {: own:str :}
   0 own LINE-IS? TTRUE
   s" LISTEN_PID" own ENTRY-LINES 1 T=
   s" LISTEN_PID" NAME-LINES 1 T=
   s" LISTEN_FDS" s" 2" ENTRY-LINES 1 T=
   s" LISTEN_FDS" NAME-LINES 1 T=
   pid WAIT 0 T= ;

\ A closed slot at 3, by FD's gap fill or by CLOSED.
: GAP-REJECTED ( [ -- ] -- )
   CAUGHT$ {: t:str :}
   t s" cannot pass sockets to the child: " OS-FILE:EINVAL STATES?
   t s" without a gap, but slot 3 is closed" STR:CONTAINS? TTRUE
   UNREAPED? TFALSE ;

\ Writes the text a spawned hb runs: env twice, SOCKET-ACTIVATED, the second
\ request setting LISTEN_FDNAMES itself.
: FDNAMES-PROGRAM ( fd -- )
   {: w:fd :}
   w s\" require src/lib/spawn.f require src/lib/process.f\n" FD:WRITE-FULL
   w s\" : RUN ( PROCESS:request -- ) PROCESS:SOCKET-ACTIVATED\n" FD:WRITE-FULL
   w s\" PROCESS:SPAWN PROCESS:WAIT drop ;\n" FD:WRITE-FULL
   w s\" : ENV-LIST ( -- PROCESS:request ) s\" /usr/bin/env\" PROCESS:NEW ;\n"
   FD:WRITE-FULL
   w s\" : GO ( -- ) ENV-LIST RUN\n" FD:WRITE-FULL
   w s\" ENV-LIST s\" LISTEN_FDNAMES\" s\" own\" PROCESS:ENV RUN ; GO\n"
   FD:WRITE-FULL ;

\ Under test: an hb whose own environment holds LISTEN_FDNAMES.
: FDNAMES-SHOWN ( -- )
   FD:PIPE-PAIR {: pr:fd pw:fd :}
   pw FDNAMES-PROGRAM
   pw FD>N close
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" bin/hb" PROCESS:NEW
   s" LISTEN_FDNAMES" s" parent" PROCESS:ENV
   0 >FD pr PROCESS:FD
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: pid :}
   w FD>N close
   pr FD>N close
   r DRAIN
   s" LISTEN_PID" NAME-LINES 2 T=
   s" LISTEN_FDNAMES" NAME-LINES 1 T=
   s" LISTEN_FDNAMES" s" own" ENTRY-LINES 1 T=
   pid WAIT 0 T= ;

\ The second request's own LISTEN_PID and LISTEN_FDS are replaced.
: TEST-SOCKET-ACTIVATED ( -- )
   s" SOCKET-ACTIVATED gives the child its own pid and its fd count" T-LABEL
   SHELL$ PROCESS:NEW ACTIVATED-SHOWS
   SHELL$ PROCESS:NEW
   s" LISTEN_PID" s" 1" PROCESS:ENV
   s" LISTEN_FDS" s" 9" PROCESS:ENV
   ACTIVATED-SHOWS
   s" and rejects a closed descriptor between 3 and the map's end" T-LABEL
   [: SHELL$ PROCESS:NEW PROCESS:SOCKET-ACTIVATED
      4 >FD 1 >FD PROCESS:FD PROCESS:SPAWN drop ;] GAP-REJECTED
   [: SHELL$ PROCESS:NEW PROCESS:SOCKET-ACTIVATED
      3 >FD 1 >FD PROCESS:FD 4 >FD 1 >FD PROCESS:FD
      3 >FD PROCESS:CLOSED PROCESS:SPAWN drop ;] GAP-REJECTED
   s" and keeps this process's LISTEN_FDNAMES from it" T-LABEL
   FDNAMES-SHOWN ;
[then]
HB-TARGET-LINUX? 0= [if]
: TEST-SOCKET-ACTIVATED ( -- ) ;
[then]

10000 constant KILLED-MS                \ ms; SLEEPER runs 30 s, so only a kill ends it within the wait
HB-TARGET-WINDOWS? 0= [if]
: SLEEPER ( -- PROCESS:request ) s" /bin/sleep" PROCESS:NEW s" 30" PROCESS:ARG ;
[then]
HB-TARGET-WINDOWS? [if]
: SLEEPER ( -- PROCESS:request )
   s" ping.exe" SYS$ PROCESS:NEW
   s" -n" PROCESS:ARG s" 30" PROCESS:ARG s" 127.0.0.1" PROCESS:ARG ;
[then]

: ENDS-KILLED ( pid -- )
   {: pid:pid :}
   pid PROCESS:KILL-TREE
   pid KILLED-MS >MS PROCESS:WAIT-BOUNDED
   MATCH PROCESS:ending
     exited OF drop false ENDOF
     signaled OF PROCESS:SIGKILL = ENDOF
     timeout OF false ENDOF
   ;MATCH TTRUE ;

HB-TARGET-WINDOWS? 0= [if]
: TEST-DETACHED-SESSION ( -- )
   s" a DETACHED child leads a session of its own; a plain one keeps this one" T-LABEL
   SLEEPER PROCESS:DETACHED PROCESS:SPAWN {: apart:pid :}
   SLEEPER PROCESS:SPAWN {: plain:pid :}
   apart PID>N GETSID apart PID>N T=
   apart PID>N GETPGID apart PID>N T=
   plain PID>N GETSID 0 GETSID T=
   apart ENDS-KILLED
   plain ENDS-KILLED ;

: TARGET-TESTS ( -- ) TEST-DETACHED-SESSION ;
[then]

HB-TARGET-WINDOWS? [if]
: TEST-DETACHED-KILL ( -- )
   s" KILL-TREE ends a DETACHED child, which WAIT then reaps" T-LABEL
   SLEEPER PROCESS:DETACHED PROCESS:SPAWN ENDS-KILLED ;

22 constant EINVAL

: TEST-FD-PAST-2 ( -- )
   s" FD rejects a Windows child fd past 2 and states it" T-LABEL
   [: s" cmd.exe" PROCESS:NEW 5 >FD FD:STDOUT PROCESS:FD PROCESS:DISCARD ;]
   CAUGHT$ {: t:str :}
   t s" cannot place a descriptor in the child: " EINVAL STATES?
   t s" fd must be 0, 1 or 2, not 5" STR:CONTAINS? TTRUE ;

: TEST-PASS-CLOSED ( -- )
   s" PASS-FD of a closed descriptor states the host's reason" T-LABEL
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N OS-FILE:CLOSE  r FD>N OS-FILE:CLOSE
   [: s" cmd.exe" PROCESS:NEW r PROCESS:PASS-FD drop PROCESS:DISCARD ;]
   CAUGHT$ s" cannot pass a descriptor to the child: " EBADF STATES? ;

: TARGET-TESTS ( -- ) TEST-DETACHED-KILL TEST-FD-PAST-2 TEST-PASS-CLOSED ;
[then]

public

: SPAWN-TEST-MAIN ( -- )
   TEST-CROSSING
   TEST-GAP
   TEST-CLOSED
   TEST-WIDE-EXIT
   TEST-CWD
   TEST-ARG-ORDER
   TEST-HERMETIC
   TEST-INHERIT
   TEST-OVERRIDE
   TEST-ARGV-CHUNKS
   TEST-MISSING
   TEST-CAUSE
   TEST-REJECTIONS
   TEST-NUL
   TEST-CLOSED-STDIO
   TEST-DISCARD
   TEST-CHECK-FD
   TEST-WITH-CALLER
   TEST-PASS-FD
   TEST-DATA-LIMIT
   TEST-OPEN-FILES-LIMIT
   TEST-OPEN-FILES-START
   TEST-UNSHARED
   TEST-SOCKET-ACTIVATED
   TARGET-TESTS
   T-REPORT
   s" spawn-test: ok" type cr ;

;package

SPAWN-TEST:SPAWN-TEST-MAIN
