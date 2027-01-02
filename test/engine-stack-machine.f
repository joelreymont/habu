\ A stack overflow in Habu code is a throw of 102 on its thread, after its
\ record on fd 2 from the crash handler on the thread's alternate signal stack:
\ under a catch, the catch answers 102 and the next line runs; a task's join
\ answers it with the stack's text while the other threads run on. Uncaught
\ in hb, the record is the one package REJECTION writes for the same parts,
\ byte for byte, in prose and in JSON, and hb exits 102; a stripped program
\ whose MAIN has no catch ends at the record with exit 102. Control: a memory
\ fault's JSON record, which has notes and no help. On Linux, a callback's C
\ entry overflowing before its DATA loads is other code's, note `at`, and one
\ entered under a catch of its caller's never throws to that catch: an
\ overflow before its dispatch's catch is the record and exit 102.
\ Every subject recurses through a self call with work after it, so it cannot
\ become a jump.
require test/gate-common.f
require src/lib/engine-candidate.f
require src/lib/test/runner.f
require src/lib/fs.f
require src/lib/fmt.f

package MACHINE-STACK-TEST
private

create SUBJECT PATH-CAP allot
create IMAGE PATH-CAP allot
variable SUBJECT-U
variable IMAGE-U

: SUBJECT$ ( -- str ) SUBJECT SUBJECT-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: MACHINE$ ( -- str )
   S\" error[E-STACK-BOUNDS]: the machine stack ran past its bounds\n" ;

: SELF$ ( -- str ) S\" TRUSTED: R ( -- ) recurse recurse ;\nR\n" ;
: CELLS$ ( -- str ) S\" : R ( n -- n ) 1 + recurse 1 + ;\n0 R\n" ;

\ stderr starts with the record's first line.
: EXPECT-LINE ( str str -- ) {: want:str label:str :}
   GT-ERR$ want STR:STARTS-WITH? 0= if label GE-FAIL then ;

: RUN-SRC ( str -- ) {: src:str :}
   GE-HB-RESET
   GE-HB$ src GE-RUN-STDIN ;

: MACHINE-EXIT ( str -- ) {: label:str :}
   102 label GE-EXPECT-RC
   MACHINE$ label EXPECT-LINE ;

: MACHINE ( str str -- ) {: src:str label:str :}
   src RUN-SRC
   label MACHINE-EXIT ;

: REPRODUCERS ( -- )
   SELF$ s" a word calling itself, tier 0" MACHINE
   CELLS$ s" a word adding a cell per call, tier 0" MACHINE
   s" PASS: the reproducers" type cr ;

\ One subject per stack: X holds a data cell per call, Y a return cell, Z a
\ loop frame, M only its call. X and M exit on a negative input, which their
\ 0 never reaches, so the checker lets code follow their catch. SAYS prints
\ the code and `ok` when REASON:TEXT$ names the stack and the word, the text
\ itself when not.
: SUBJECTS ( -- )
   s" require src/lib/adt/result.f" GE-SRC-LINE
   s" require src/lib/reason.f" GE-SRC-LINE
   s" require src/lib/task.f" GE-SRC-LINE
   s" : X ( n -- ) dup 0< if drop exit then dup 1 + recurse drop ;" GE-SRC-LINE
   s" : X0 ( -- ) 0 X ;" GE-SRC-LINE
   s" : Y ( -- ) 1 >r recurse r> drop ;" GE-SRC-LINE
   s" : Z ( -- ) 1 0 do recurse loop ;" GE-SRC-LINE
   s" : M ( n -- n ) dup 0< if exit then 1 + recurse 1 + ;" GE-SRC-LINE
   s" : M0 ( -- ) 0 M drop ;" GE-SRC-LINE
   s" : SAYS ( n str str -- ) {: rc:n kind:str word:str :}" GE-SRC-LINE
   s"    rc .  rc REASON:TEXT$ {: t:str :}" GE-SRC-LINE
   S\"    t kind STR:STARTS-WITH?  t word STR:ENDS-WITH?  and if .\" ok\" else t type then cr ;" GE-SRC-LINE
   S\" : X$ ( -- str str ) s\" the data stack ran past its bounds, address 0x\" s\" , in X\" ;" GE-SRC-LINE
   S\" : Y$ ( -- str str ) s\" the return stack ran past its bounds, address 0x\" s\" , in Y\" ;" GE-SRC-LINE
   S\" : Z$ ( -- str str ) s\" the loop stack ran past its bounds, address 0x\" s\" , in Z\" ;" GE-SRC-LINE
   S\" : M$ ( -- str str ) s\" the machine stack ran past its bounds, address 0x\" s\" , in M\" ;" GE-SRC-LINE ;

\ Four tasks end with an overflow of their own stack, one more catches all
\ four and returns, and main catches all four twice: each catch and each join
\ answers 102 with its stack's text, and main runs on.
: TASKS ( -- )
   s" an overflow of each stack in tasks and main" {: label:str :}
   GE-SRC-RESET  SUBJECTS
   s" : ALL ( -- )" GE-SRC-LINE
   s"    ['] X0 catch X$ SAYS  ['] Y catch Y$ SAYS  ['] Z catch Z$ SAYS  ['] M0 catch M$ SAYS ;" GE-SRC-LINE
   s" : CATCHER ( -- ) ALL 0 TASK:RETURN ;" GE-SRC-LINE
   s" : JOINED ( result<n,n> str str -- ) {: kind:str word:str :}" GE-SRC-LINE
   S\"    MATCH result ok OF .\" returned \" . ENDOF err OF kind word SAYS ENDOF ;MATCH ;" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TC" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TX" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TY" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TZ" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TM" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   S\"    ['] CATCHER TC TASK:ACTIVATE  TC TASK:JOIN s\" \" s\" \" JOINED" GE-SRC-LINE
   s"    ['] X0 TX TASK:ACTIVATE  TX TASK:JOIN X$ JOINED" GE-SRC-LINE
   s"    ['] Y TY TASK:ACTIVATE  TY TASK:JOIN Y$ JOINED" GE-SRC-LINE
   s"    ['] Z TZ TASK:ACTIVATE  TZ TASK:JOIN Z$ JOINED" GE-SRC-LINE
   s"    ['] M0 TM TASK:ACTIVATE  TM TASK:JOIN M$ JOINED" GE-SRC-LINE
   S\"    ALL ALL  .\" main runs on\" cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET
   4 0 ?do S\" 102\nok\n" SB-APPEND loop
   S\" returned 0\n" SB-APPEND
   12 0 ?do S\" 102\nok\n" SB-APPEND loop
   S\" main runs on\n" SB-APPEND
   SB$ label GE-EXPECT-OUT
   GT-ERR$ s" error[E-STACK-BOUNDS]" STR:COUNT-SUB 16 <> if label GE-FAIL then
   s" PASS: an overflow of each stack in tasks and main is caught and joined" type cr ;

\ MAIN catches a load from address 0, prints its code and overflows the machine
\ stack; given `data`, it overflows the data stack with no catch frame, and
\ given another argument, it leaves the load uncaught.
: STRIPPED-SRC$ ( -- str )
   SB-RESET
   S\" TRUSTED: R ( -- ) recurse recurse ;\n: W ( -- ) NULL-PTR BYTE-VIEW c@ drop ;\n" SB-APPEND
   S\" : X ( n -- ) dup 0< if drop exit then dup 1 + recurse drop ;\n" SB-APPEND
   S\" : MAIN ( -- ) ARGC 1 > if 1 ARGV$ s\" data\" STR:= if 0 X then W then ['] W catch . R ;\n" SB-APPEND
   SB$ ;

\ The fault record's first line, written on fd 2 at the fault, caught or not.
: FAULT-LINE$ ( -- str )
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n" ;

: FAULT-LINE ( str -- ) {: label:str :}
   GT-ERR$ FAULT-LINE$ STR:STARTS-WITH? 0= if label GE-FAIL then ;

\ The data stack's record where no catch frame takes the overflow and no word
\ is named: the address after `at: 0x` is 16 hex digits.
: DATA-HEAD$ ( -- str )
   S\" error[E-STACK-BOUNDS]: the data stack ran past its bounds\n  = at: 0x" ;
: DATA-TAIL$ ( -- str )
   S\" \n  = help: give a recursion an exit, or keep fewer values on the stack\n\n" ;

: DATA-RECORD ( str -- ) {: label:str :}
   GT-ERR$ {: err:str :}
   DATA-HEAD$ STR:LEN {: at:n :}
   err STR:LEN  at 16 + DATA-TAIL$ STR:LEN +  <> if label GE-FAIL then
   err DATA-HEAD$ STR:STARTS-WITH? 0= if label GE-FAIL then
   err DATA-TAIL$ STR:ENDS-WITH? 0= if label GE-FAIL then
   16 0 ?do err STR:DATA at + i + c@ STR:HEX-DIGIT? 0= if label GE-FAIL then loop ;

\ The stripped application's own startup registers the alternate stack before it
\ installs the handler (src/arch/arm64/boot.f START,: ENTRY, then STACKS,). It has no interpreter
\ catch: its own text faults, its uncaught throw reaches its own reporter, and
\ its data stack's overflow, with no catch frame to throw to, is the record.
: STRIPPED ( -- )
   SUBJECT$ STRIPPED-SRC$ FS:WRITE-ALL
   GE-HB-RESET
   ENGINE-CANDIDATE:PATH$ GE-ARGV+
   s" --load" GE-ARG+ s" tools/hb-build.f" GE-ARG+
   s" --" GE-ARG+ SUBJECT$ GE-ARG+
   s" -o" GE-ARG+ IMAGE$ GE-ARG+
   ENGINE-CANDIDATE:PATH$ GE-RUN-ENV
   s" stripped application build" GE-EXPECT-OK
   GE-HB-RESET
   IMAGE$ GE-ARGV+
   IMAGE$ GE-RUN-ENV
   S\" 110\n" s" a stripped application's caught fault" GE-EXPECT-OUT
   s" a stripped application's caught fault" FAULT-LINE
   102 s" a stripped application" GE-EXPECT-RC
   MACHINE$ s" a stripped application" GE-EXPECT-ERR-HAS
   GE-HB-RESET
   IMAGE$ GE-ARGV+ s" uncaught" GE-ARG+
   IMAGE$ GE-RUN-ENV
   110 s" a stripped application's uncaught fault"
   GE-EXPECT-RC
   s" a stripped application's uncaught fault" FAULT-LINE
   GE-HB-RESET
   IMAGE$ GE-ARGV+ s" data" GE-ARG+
   IMAGE$ GE-RUN-ENV
   102 s" a stripped application's data-stack overflow" GE-EXPECT-RC
   s" a stripped application's data-stack overflow" DATA-RECORD
   s" PASS: a stripped application, its fault caught and uncaught, its data stack overflowed" type cr ;

: OVERFLOW$ ( -- str ) S\" : X ( n -- ) begin dup recurse again ;\n0 X\n" ;

\ M overflows the machine stack.
: DEEP$ ( -- str ) S\" : M ( n -- n ) dup 0< if exit then 1 + recurse 1 + ;\n0 M\n" ;

: DATA$ ( -- str ) s" the data stack ran past its bounds" ;

\ The record of a stack's overflow in the word, which `0 WORD` on line 2 runs.
: PROSE$ ( str str -- str ) {: msg:str word:str :}
   SB-RESET
   S\" error[E-STACK-BOUNDS]: " SB-APPEND  msg SB-APPEND
   S\" \n --> <input>:2:3\n  |\n2 | 0 " SB-APPEND  word SB-APPEND
   S\" \n  |   ^ this faulted\n  = in: " SB-APPEND  word SB-APPEND
   S\" \n  = help: give a recursion an exit, or keep fewer values on the stack\n\n" SB-APPEND
   SB$ ;

\ The JSON record of a fault in W at byte at of line 3, which tail ends.
: JSON$ ( str str str n n str str -- str )
   {: code:str msg:str word:str column:n at:n line:str tail:str :}
   SB-RESET
   S\" {\"severity\":\"error\",\"code\":\"" SB-APPEND  code SB-APPEND
   S\" \",\"message\":\"" SB-APPEND  msg SB-APPEND
   S\" \",\"file\":\"<input>\",\"line\":3,\"column\":" SB-APPEND  column FMT:SB-U
   S\" ,\"byte_start\":" SB-APPEND  at FMT:SB-U
   S\" ,\"byte_end\":" SB-APPEND  at 1+ FMT:SB-U
   S\" ,\"token\":\"" SB-APPEND  word SB-APPEND
   S\" \",\"source_line\":\"" SB-APPEND  line SB-APPEND
   S\" \",\"label\":\"this faulted\",\"notes\":{" SB-APPEND  tail SB-APPEND
   S\" }\n" SB-APPEND
   SB$ ;

\ An overflow no catch of the program's takes: hb's own catch ends it with
\ exit 102 and stderr is the record alone.
: CONTROL ( str str str -- ) {: src:str want:str label:str :}
   src RUN-SRC
   102 label GE-EXPECT-RC
   want label GE-EXPECT-ERR ;

: CONTROLS ( -- )
   OVERFLOW$  DATA$ s" X" PROSE$  s" a data-stack overflow" CONTROL
   S\" true REJECTION:JSON!\n: X ( n -- ) begin dup recurse again ;\n0 X\n"
   s" E-STACK-BOUNDS" DATA$ s" X" 3 62 s" 0 X"
   S\" \"in\":\"X\"},\"help\":\"give a recursion an exit, or keep fewer values on the stack\"" JSON$
   s" a data-stack overflow in JSON" CONTROL
   DEEP$  s" the machine stack ran past its bounds" s" M" PROSE$
   s" a machine-stack overflow" CONTROL
   s" PASS: the uncaught data-stack and machine-stack records, in prose and in JSON" type cr ;

: FAULT$ ( -- str )
   S\" true REJECTION:JSON!\n: W ( -- ) NULL-PTR BYTE-VIEW c@ drop ;\nW\n" ;

\ The record closes its notes and itself, so it parses.
: FAULT-CONTROL ( -- )
   s" a memory fault in JSON" {: label:str :}
   FAULT$ RUN-SRC
   110 label GE-EXPECT-RC
   s" E-MEMORY-FAULT" s" a read or write faulted" s" W" 1 61 s" W"
   S\" \"address\":\"0x0000000000000000\",\"in\":\"W\"}" JSON$
   label GE-EXPECT-ERR
   GT-ERR$ S\" }}\n" STR:ENDS-WITH? 0= if label GE-FAIL then
   s" PASS: a memory fault's JSON record, notes and no help" type cr ;

\ A child's declarations and RUN, which enters the callback ENTERED on a
\ context whose stack of size bytes sits on a PROT_NONE page, uc_link the
\ source text link: `0`, or `main`, the context swapcontext saves, so a return
\ comes back. glibc's ucontext_t on both Linux machines: uc_link at 8, ss_sp at
\ 16, ss_size at 32.
: GUARDED-RUN ( str n -- ) {: link:str size:n :}
   SB-RESET
   S\" require src/lib/ffi-abi.f\nrequire src/lib/ffi-callback.f\nrequire src/lib/task.f\n" SB-APPEND
   S\" package GUARDED\nprivate\nPROCESS-SYMBOLS\n" SB-APPEND
   S\" FUNCTION: G-MMAP mmap ( n n n n n n -- n ) ;FUNCTION\n" SB-APPEND
   S\" FUNCTION: G-MPROTECT mprotect ( n n n -- i32 ) ;FUNCTION\n" SB-APPEND
   S\" FUNCTION: G-PAGE getpagesize ( -- i32 ) ;FUNCTION\n" SB-APPEND
   S\" FUNCTION: G-GET getcontext ( n -- i32 ) ;FUNCTION\n" SB-APPEND
   S\" FUNCTION: G-MAKE makecontext ( n n n -- ) 3 VARIADIC ;FUNCTION\n" SB-APPEND
   S\" FUNCTION: G-SWAP swapcontext ( n n -- i32 ) ;FUNCTION\n" SB-APPEND
   S\" CALLBACK: ENTERED ( -- ) ;CALLBACK\nCAST: >C ( n -- ^n )\n" SB-APPEND
   S\" : RUN ( -- )\n   G-PAGE {: pg:n :}\n" SB-APPEND
   S\"    0 pg 2 * 16384 + 3 $22 -1 0 G-MMAP {: base:n :}\n" SB-APPEND
   S\"    base pg 0 G-MPROTECT drop\n" SB-APPEND
   S\"    base pg 2 * + {: main:n :}  main 8192 + {: ctx:n :}\n" SB-APPEND
   S\"    ctx G-GET drop\n" SB-APPEND
   s"    " SB-APPEND  link SB-APPEND
   S\"  ctx 8 + >C !  base pg + ctx 16 + >C !  " SB-APPEND
   size FMT:SB-U  S\"  ctx 32 + >C !\n" SB-APPEND
   S\"    ctx  ENTERED TASK:SELF-CONTEXT FFI-CB:ENTRY  0 G-MAKE\n" SB-APPEND
   S\"    main ctx G-SWAP drop ;\npublic\n" SB-APPEND ;

\ A callback's C entry entered on a 64-byte stack, so a store of its frame
\ faults before DATA loads (arm64: the first; x86-64: the sixth push,
\ makecontext leaving rsp 24 bytes below the top) with C's x20 (r13) in hand.
\ The entry clears that register first, so the overflow is other code's: the
\ machine stack's record with note `at`, exit 102.
: GUARDED$ ( -- str )
   s" 0" 64 GUARDED-RUN
   S\" : GO ( -- ) RUN ;\n;package\n" SB-APPEND
   S\" GUARDED:GO\ns\" after\" type cr\n" SB-APPEND
   SB$ ;

: GUARDED ( -- )
   HB-TARGET-LINUX? 0= if exit then
   s" a callback's C entry on a guarded stack" {: label:str :}
   GUARDED$ RUN-SRC
   label MACHINE-EXIT
   S\" \n  = at: 0x" label GE-EXPECT-ERR-HAS
   s" PASS: a callback's C entry overflowing before its DATA loads is other code's" type cr ;

\ RUN entered from inside GO's catch, its context returning to swapcontext's:
\ `returned` when swapcontext returns, `outer N` when that catch receives N.
: CAUGHT$ ( n -- str ) {: size:n :}
   s" main" size GUARDED-RUN
   S\" : GO ( -- )\n   ['] RUN catch {: n:n :}\n" SB-APPEND
   S\"    n 0<> if .\" outer \" n . else .\" returned\" then cr ;\n" SB-APPEND
   S\" ;package\nGUARDED:GO\n" SB-APPEND
   SB$ ;

: CAUGHT-FAIL ( n str -- ) {: size:n label:str :}
   s" stack bytes: " type size FMT:.INT cr
   label GE-FAIL ;

\ True when the child at size does not exit 102; one that does wrote the
\ machine stack's record.
: CAUGHT-RETURNS? ( n str -- bool ) {: size:n label:str :}
   size CAUGHT$ RUN-SRC
   GT-RC@ 102 <> if true exit then
   GT-ERR$ MACHINE$ STR:STARTS-WITH? 0= if size label CAUGHT-FAIL then
   false ;

variable CAUGHT-LO
variable CAUGHT-HI

\ Without the entry clearing HND-CELL, an overflow between its DATA load and
\ its dispatch's catch throws to GO's catch over C's frames. The search finds
\ the first stack size, 16-byte steps from 64 to 4096, whose child does not
\ exit 102: every smaller probe ended at the record, and that child returned.
: CAUGHT ( -- )
   HB-TARGET-LINUX? 0= if exit then
   s" a callback's C entry under a catch" {: label:str :}
   64 CAUGHT-LO !  4096 16 + CAUGHT-HI !
   begin CAUGHT-LO @ CAUGHT-HI @ < while
      CAUGHT-LO @  CAUGHT-HI @ CAUGHT-LO @ - 32 / 16 * +
      dup label CAUGHT-RETURNS? if CAUGHT-HI ! else 16 + CAUGHT-LO ! then
   repeat
   CAUGHT-LO @ {: size:n :}
   size 4096 > if size label CAUGHT-FAIL then
   size CAUGHT$ RUN-SRC
   GT-OUT$ S\" returned\n" STR:= 0= if size label CAUGHT-FAIL then
   s" PASS: a callback's C entry under a catch overflows to the record, never to that catch" type cr ;

: BODY ( -- )
   s" engine-stack-machine" GT-START
   s" subject.f" SUBJECT GT-PATH SUBJECT-U !
   s" application" IMAGE GT-PATH IMAGE-U !
   REPRODUCERS TASKS STRIPPED CONTROLS FAULT-CONTROL GUARDED CAUGHT ;

public
: RUN ( -- ) [: BODY ;] [: GT-CLEANUP ;] finally ;

;package

MACHINE-STACK-TEST:RUN
