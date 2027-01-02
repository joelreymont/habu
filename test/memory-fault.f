\ A load through a bad address in Habu code, or a jump there, throws 110
\ on the faulting thread: a catch receives it and the program runs on, a task
\ ends with it, and uncaught it exits 110 after its record on fd 2, with no
\ register dump. A fault in foreign code, a jump inside a foreign call, a
\ fault in a signal handler and an illegal instruction still dump the registers
\ and die by the signal.
\ Each case is its own child: its process's end is what it checks.
require test/gate-common.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/test/runner.f

package MEMORY-FAULT-TEST
private

\ The uncaught fault's record: the token on line 2 whose run faulted, the
\ address and the word that read it.
: RECORD-0$ ( -- str )
   SB-RESET
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n" SB-APPEND
   S\"  --> <input>:2:1\n  |\n2 | W\n  | ^ this faulted\n" SB-APPEND
   S\"   = address: 0x0000000000000000\n  = in: W\n\n" SB-APPEND
   SB$ ;

\ The jump's record: its place's lines, none for a caught one, the address's 16
\ hex digits and the word that executed it.
: RECORD-JUMP$ ( str str str -- str ) {: place:str addr:str name:str :}
   SB-RESET
   S\" error[E-MEMORY-FAULT]: a jump to an address holding no code\n" SB-APPEND
   place SB-APPEND
   S\"   = address: 0x" SB-APPEND  addr SB-APPEND
   S\" \n  = in: " SB-APPEND
   name SB-APPEND  S\" \n\n" SB-APPEND
   SB$ ;

: RUN-BUF ( -- )
   GE-HB-RESET
   GE-HB$ GE-SRC-BUF GE-SRC-U @ >str GE-RUN-STDIN ;


\ Only the children expected to die by signal opt out of core reports
\ on Linux, by prctl PR_SET_DUMPABLE (4) 0: a core_pattern that pipes to a
\ handler such as apport runs it even under RLIMIT_CORE 0, about a second and
\ a log entry per death. Habu's stderr diagnostic and wait status are unchanged.
: CRASH-SRC-RESET ( -- )
   GE-SRC-RESET
   HB-TARGET-LINUX? if
      s" require src/lib/ffi-abi.f" GE-SRC-LINE
      s" PROCESS-SYMBOLS" GE-SRC-LINE
      s" FUNCTION: CORE-REPORT prctl ( n n n n n -- i32 ) 1 VARIADIC ;FUNCTION" GE-SRC-LINE
      s" : NO-CORE ( -- ) 4 0 0 0 0 CORE-REPORT 0 <> if -1 throw then ;" GE-SRC-LINE
      s" NO-CORE" GE-SRC-LINE
   then ;

\ The child ended by the signal, not by an exit: crash.f EMIT-CRASH-HANDLER
\ re-raises it after the dump. An exit of 128 + n is no signal death.
: KILLED-BY ( n str -- ) {: sig:n label:str :}
   GT-OUTCOME@ MATCH PROCESS:ending
     exited OF drop label GE-FAIL ENDOF
     signaled OF sig <> if label GE-FAIL then ENDOF
     timeout OF label GE-FAIL ENDOF
   ;MATCH ;

: UNCAUGHT ( -- )
   GE-SRC-RESET
   s" TRUSTED: W ( -- ) 0 @ drop ;" GE-SRC-LINE
   s" W" GE-SRC-LINE
   RUN-BUF
   110 s" an uncaught load from address 0" GE-EXPECT-RC
   RECORD-0$ s" an uncaught load from address 0" GE-EXPECT-ERR
   s" PASS: an uncaught fault exits 110 after its record" type cr ;

: CAUGHT ( -- )
   GE-SRC-RESET
   s" require src/lib/task.f" GE-SRC-LINE
   s" : W ( -- ) NULL-PTR BYTE-VIEW c@ . ;" GE-SRC-LINE
   S\" : PLAIN ( -- ) .\" normal word ran\" cr ;" GE-SRC-LINE
   S\" : FAULT-TEXT ( -- ) s\" NULL-PTR BYTE-VIEW c@ .\"" GE-SRC+
   s"  evaluate-closed ;" GE-SRC-LINE
   s" : CATCHES ( -- )" GE-SRC-LINE
   S\"    ['] W catch .\" first catch \" ." GE-SRC-LINE
   S\"    ['] W catch .\" second catch \" ." GE-SRC-LINE
   s"    PLAIN" GE-SRC-LINE
   S\"    ['] FAULT-TEXT catch .\" evaluate-closed catch \" ." GE-SRC-LINE
   S\"    ['] FAULT-TEXT catch .\" evaluate-closed catch again \" ." GE-SRC-LINE
   s"    PLAIN ;" GE-SRC-LINE
   s" CATCHES" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK FAULTER" GE-SRC-LINE
   s" : REPORT ( result<n,n> -- )" GE-SRC-LINE
   s"    MATCH result" GE-SRC-LINE
   S\"      ok OF .\" task returned \" . ENDOF" GE-SRC-LINE
   S\"      err OF .\" task ended with \" . ENDOF" GE-SRC-LINE
   s"    ;MATCH ;" GE-SRC-LINE
   s" : TASK-RUN ( -- )" GE-SRC-LINE
   s"    ['] W FAULTER TASK:ACTIVATE" GE-SRC-LINE
   s"    FAULTER TASK:JOIN REPORT" GE-SRC-LINE
   S\"    .\" main thread runs on\" cr ;" GE-SRC-LINE
   s" TASK-RUN" GE-SRC-LINE
   s" faults caught and a faulting task" GE-HB-RUN-STDIN
   SB-RESET
   S\" first catch 110\nsecond catch 110\nnormal word ran\n" SB-APPEND
   S\" evaluate-closed catch 110\nevaluate-closed catch again 110\n" SB-APPEND
   S\" normal word ran\ntask ended with 110\nmain thread runs on\n" SB-APPEND
   SB$ s" faults caught and a faulting task" GE-EXPECT-OUT
   s" PASS: a caught fault and a faulting task run on" type cr ;

\ Appends a caught fault's REASON:TEXT$ 110, the kind, the address's 16 hex
\ digits and the word, as a line.
: TEXT-AT+ ( str str str -- ) {: kind:str addr:str name:str :}
   kind SB-APPEND
   s" , address 0x" SB-APPEND  addr SB-APPEND
   s" , in " SB-APPEND  name SB-APPEND  S\" \n" SB-APPEND ;

: READ-AT+ ( str str -- ) {: addr:str name:str :}
   s" a read or write faulted" addr name TEXT-AT+ ;

\ The child's source opens with REASON and W, which reads address 8.
: TEXT-SRC-RESET ( -- )
   GE-SRC-RESET
   s" require src/lib/reason.f" GE-SRC-LINE
   s" : W ( -- ) NULL-PTR BYTE-VIEW 8 + c@ . ;" GE-SRC-LINE ;

\ The text and the stamp of the fault's own throw, the same at a second read.
: CAUGHT-TEXT ( -- )
   s" a caught fault's text and stamp" {: label:str :}
   TEXT-SRC-RESET
   s" : RUN ( -- )" GE-SRC-LINE
   s"    REJECTION:NEXT-THROW {: k:n :}" GE-SRC-LINE
   s"    ['] W catch {: rc:n :}" GE-SRC-LINE
   s"    rc . rc REASON:TEXT$ type cr" GE-SRC-LINE
   S\"    rc REASON:STAMP k = if .\" stamp ok\" else .\" stamp wrong\" then cr" GE-SRC-LINE
   s"    rc REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" 110\n" SB-APPEND  s" 0000000000000008" s" W" READ-AT+
   S\" stamp ok\n" SB-APPEND  s" 0000000000000008" s" W" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a caught fault states its kind, address and word" type cr ;

\ A `finally` whose body faults keeps that fault's address and word past a
\ cleanup that reads the text and then faults itself elsewhere.
: CLEANUP-TEXT ( -- )
   s" a fault in the cleanup of a faulting body" {: label:str :}
   TEXT-SRC-RESET
   s" : X ( -- ) NULL-PTR BYTE-VIEW 16 + c@ . ;" GE-SRC-LINE
   s" : CLEANUP ( -- )" GE-SRC-LINE
   s"    110 REASON:TEXT$ type cr" GE-SRC-LINE
   s"    ['] X catch REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   s"    [: [: W ;] [: CLEANUP ;] finally ;] catch" GE-SRC-LINE
   s"    REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET
   s" 0000000000000008" s" W" READ-AT+
   s" 0000000000000010" s" X" READ-AT+
   s" 0000000000000008" s" W" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a fault in the cleanup leaves the body's fault text" type cr ;

\ A failed text drops a word whose xt stays; the word faults, and a definition a
\ cleanup makes takes its record before the text is read: the address stands.
: DROPPED-TEXT ( -- )
   s" a fault in a dropped word" {: label:str :}
   TEXT-SRC-RESET
   s" TYPED-VARIABLE KEPT [ -- ]" GE-SRC-LINE
   s" : FAILS ( -- )" GE-SRC-LINE
   S\"    s\" : GONE ( -- ) NULL-PTR BYTE-VIEW 8 + c@ . ; ' GONE KEPT ! 5 throw\"" GE-SRC-LINE
   s"    evaluate-closed ;" GE-SRC-LINE
   S\" : CLEANUP ( -- ) s\" : TAKES ( -- ) 7 . ;\" evaluate-closed ;" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   s"    ['] FAILS catch ." GE-SRC-LINE
   s"    [: [: KEPT @ execute ;] [: CLEANUP ;] finally ;] catch" GE-SRC-LINE
   s"    REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   S\" 5\na read or write faulted, address 0x0000000000000008, at 0x" label GE-EXPECT-OUT-HAS
   s" PASS: a fault in a dropped word never names the word that took its record" type cr ;

\ Two tasks released together fault in their own words at their own addresses
\ while main faults in a third: each catch answers its own task's text, every
\ round.
: TASKS-TEXT ( -- )
   s" tasks faulting at once" {: label:str :}
   TEXT-SRC-RESET
   s" require src/lib/adt/result.f" GE-SRC-LINE
   s" require src/lib/task.f" GE-SRC-LINE
   s" : WA ( -- ) NULL-PTR BYTE-VIEW 8 + c@ . ;" GE-SRC-LINE
   s" : WB ( -- ) NULL-PTR BYTE-VIEW 16 + c@ . ;" GE-SRC-LINE
   s" : WM ( -- ) NULL-PTR BYTE-VIEW 24 + c@ . ;" GE-SRC-LINE
   s" TASK:SEMAPHORE GO" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TA" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK TB" GE-SRC-LINE
   s" : ONE ( [ -- ] str -- bool ) {: w want:str :}" GE-SRC-LINE
   s"    w catch {: rc:n :}  rc 110 =  rc REASON:TEXT$ want STR:=  and ;" GE-SRC-LINE
   s" : SPIN ( [ -- ] str -- n ) {: w want:str :}" GE-SRC-LINE
   s"    0  50 0 ?do w want ONE if 1+ then loop ;" GE-SRC-LINE
   s" : RUN-A ( -- ) GO TASK:WAIT-SEM ['] WA" GE-SRC+
   S\"  s\" a read or write faulted, address 0x0000000000000008, in WA\"" GE-SRC+
   s"  SPIN TASK:RETURN ;" GE-SRC-LINE
   s" : RUN-B ( -- ) GO TASK:WAIT-SEM ['] WB" GE-SRC+
   S\"  s\" a read or write faulted, address 0x0000000000000010, in WB\"" GE-SRC+
   s"  SPIN TASK:RETURN ;" GE-SRC-LINE
   S\" : SHOW ( result<n,n> -- ) MATCH result ok OF . ENDOF err OF .\" err \" . ENDOF ;MATCH ;" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   s"    0 GO TASK:SEMAPHORE-INIT" GE-SRC-LINE
   s"    ['] RUN-A TA TASK:ACTIVATE  ['] RUN-B TB TASK:ACTIVATE" GE-SRC-LINE
   s"    GO TASK:SIGNAL-SEM  GO TASK:SIGNAL-SEM" GE-SRC-LINE
   s"    ['] WM" GE-SRC+
   S\"  s\" a read or write faulted, address 0x0000000000000018, in WM\"" GE-SRC+
   s"  SPIN ." GE-SRC-LINE
   s"    TA TASK:JOIN SHOW  TB TASK:JOIN SHOW ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   S\" 50\n50\n50\n" label GE-EXPECT-OUT
   s" PASS: tasks faulting at once each read their own text" type cr ;

\ The joiner of a task a fault ended reads the fault's text in err. The word
\ that faults is defined after the task started, past the record count it holds.
: JOIN-TEXT ( -- )
   s" a faulting task's joiner" {: label:str :}
   TEXT-SRC-RESET
   s" require src/lib/adt/result.f" GE-SRC-LINE
   s" require src/lib/task.f" GE-SRC-LINE
   s" TASK:SEMAPHORE GO" GE-SRC-LINE
   s" TYPED-VARIABLE WORD [ -- ]" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK T" GE-SRC-LINE
   s" : WORK ( -- ) GO TASK:WAIT-SEM WORD @ execute ;" GE-SRC-LINE
   s" 0 GO TASK:SEMAPHORE-INIT  ' WORK T TASK:ACTIVATE" GE-SRC-LINE
   s" : LATE ( -- ) NULL-PTR BYTE-VIEW 8 + c@ . ;" GE-SRC-LINE
   s" ' LATE WORD !  GO TASK:SIGNAL-SEM" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   s"    T TASK:JOIN MATCH result" GE-SRC-LINE
   S\"      ok OF .\" ok \" . ENDOF" GE-SRC-LINE
   s"      err OF dup . REASON:TEXT$ type ENDOF" GE-SRC-LINE
   s"    ;MATCH cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" 110\n" SB-APPEND  s" 0000000000000008" s" LATE" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a faulting task's joiner reads its text, of a word newer than the task" type cr ;

\ A fault never read leaves a later stated 110 its own text, and a later fault
\ its own.
: STATED-AFTER ( -- )
   s" a stated 110 after an unread fault" {: label:str :}
   TEXT-SRC-RESET
   s" : W16 ( -- ) NULL-PTR BYTE-VIEW 16 + c@ . ;" GE-SRC-LINE
   s" : RUN ( -- )" GE-SRC-LINE
   s"    ['] W catch drop" GE-SRC-LINE
   S\"    [: s\" stated\" 110 REASON:THROW ;] catch dup . REASON:TEXT$ type cr" GE-SRC-LINE
   s"    ['] W16 catch dup . REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" 110\nstated\n110\n" SB-APPEND  s" 0000000000000010" s" W16" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: an unread fault leaves later texts their own" type cr ;

\ A finally between the fault and the catch carries the text on.
: FINALLY-TEXT ( -- )
   s" a fault through a finally" {: label:str :}
   TEXT-SRC-RESET
   S\" : RUN ( -- ) [: ['] W [: .\" cleanup \" ;] finally ;] catch dup . REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" cleanup 110\n" SB-APPEND  s" 0000000000000008" s" W" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a fault's text crosses a finally" type cr ;

\ A catch handler composing a text between OPEN and STOP appends the fault's.
: OPEN-TEXT ( -- )
   s" a fault's text inside OPEN and STOP" {: label:str :}
   TEXT-SRC-RESET
   s" : WRAP ( n -- ) {: c:n :}" GE-SRC-LINE
   S\"    REASON:OPEN  s\" wrapped: \" REASON:APPEND  c REASON:TEXT$ REASON:APPEND  c REASON:STOP ;" GE-SRC-LINE
   s" : RUN ( -- ) ['] W catch {: rc:n :} [: rc WRAP ;] catch dup . REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" 110\nwrapped: " SB-APPEND  s" 0000000000000008" s" W" READ-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a fault's text appends inside OPEN and STOP" type cr ;

\ With the address space capped below its use and the heap eaten at every size
\ up to 4096 bytes, so no free block is left, a caught fault's TEXT$ answers
\ the kind, every read.
: REFUSED-TEXT ( -- )
   s" a fault's text the heap refuses" {: label:str :}
   TEXT-SRC-RESET
   s" require src/lib/os-limit.f" GE-SRC-LINE
   s" variable RC" GE-SRC-LINE
   s" : EAT ( n -- ) {: s:n :}" GE-SRC-LINE
   s"    begin [: HEAP:ALLOCATOR s ALLOC:BYTES 2drop ;] catch RC !  RC @ 0<> until" GE-SRC-LINE
   s"    RC @ E-MEM-MAP <> if RC @ throw then ;" GE-SRC-LINE
   s" : STARVE ( -- )" GE-SRC-LINE
   s"    OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET nip 0 swap OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET" GE-SRC-LINE
   s"    4096 0 do 4096 i - EAT loop ;" GE-SRC-LINE
   s" : RUN ( -- ) STARVE ['] W catch {: rc:n :} rc . rc REASON:TEXT$ type cr rc REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   S\" 110\na read or write faulted\na read or write faulted\n" label GE-EXPECT-OUT
   s" PASS: a fault's text the heap refuses states the kind" type cr ;

PATH-CAP BUFFER: BUILT-ROOT   variable BUILT-ROOT-U
PATH-CAP BUFFER: BUILT-SRC    variable BUILT-SRC-U
PATH-CAP BUFFER: BUILT-OUT    variable BUILT-OUT-U

: BUILT-ROOT$ ( -- str ) BUILT-ROOT BUILT-ROOT-U @ >str ;
: BUILT-SRC$ ( -- str ) BUILT-SRC BUILT-SRC-U @ >str ;
: BUILT-OUT$ ( -- str ) BUILT-OUT BUILT-OUT-U @ >str ;

\ The built program's record of its caught read at address 8, up to the 16 hex
\ digits of the code address its `at` note names.
: AT-RECORD$ ( -- str )
   SB-RESET
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n" SB-APPEND
   S\"   = address: 0x0000000000000008\n  = at: 0x" SB-APPEND
   SB$ ;

: BUILT-RUN ( -- )
   s" a caught fault's text in a built program" {: label:str :}
   TEXT-SRC-RESET
   s" : MAIN ( -- ) ['] W catch dup . REASON:TEXT$ type cr ;" GE-SRC-LINE
   BUILT-SRC$ GE-SRC-BUF GE-SRC-U @ >str FS:ATOMIC-WRITE-FILE
   label GT-PROGRESS-RUN
   GE-HB-RESET
   s" --load" GE-ARG+  s" tools/hb-build.f" GE-ARG+  s" --" GE-ARG+
   BUILT-SRC$ GE-ARG+  s" -o" GE-ARG+  BUILT-OUT$ GE-ARG+
   GE-HB$ s" " GE-RUN-STDIN
   label GE-EXPECT-OK
   GE-HB-RESET
   BUILT-OUT$ s" " GE-RUN-STDIN
   label GE-EXPECT-OK
   AT-RECORD$ {: head:str :}
   GT-ERR$ {: err:str :}
   err STR:LEN head STR:LEN 18 + <>  err head STR:STARTS-WITH? 0=  or if
      label GE-FAIL
   then
   err head STR:LEN 16 STR:SLICE {: at:str :}
   SB-RESET
   S\" 110\na read or write faulted, address 0x0000000000000008, at 0x" SB-APPEND
   at SB-APPEND  S\" \n" SB-APPEND
   SB$ label GE-EXPECT-OUT
   label GT-PROGRESS-PASS ;

: REMOVE-BUILT ( -- ) BUILT-ROOT$ FS:REMOVE-TREE ;

\ hb-build without --repl makes a program with no dictionary, so the code a
\ caught fault ran is no word's: its text names that code's address, as its
\ record's `at` note does.
: BUILT-TEXT ( -- )
   s" habu-fault-built" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA BUILT-ROOT d STR:LEN BYTE-COPY  d STR:LEN BUILT-ROOT-U !
   BUILT-ROOT$ s" prog.f" BUILT-SRC FS:JOIN-PATH BUILT-SRC-U !
   BUILT-ROOT$ s" prog" BUILT-OUT FS:JOIN-PATH BUILT-OUT-U !
   ['] BUILT-RUN ['] REMOVE-BUILT finally
   s" PASS: a caught fault in no word's code names its code address" type cr ;

\ strlen reads address 0, in the unmapped first page: the fault's pc is in the
\ C library, ucrtbase.dll on Windows and the process's libc elsewhere.
: FOREIGN ( -- )
   CRASH-SRC-RESET
   HB-TARGET-WINDOWS? if s" LIBRARY ucrtbase.dll" else s" PROCESS-SYMBOLS" then
   GE-SRC-LINE
   s" FUNCTION: STRLEN$ strlen ( ^u8 -- n ) ;FUNCTION" GE-SRC-LINE
   s" NULL-PTR BYTE-VIEW STRLEN$ ." GE-SRC-LINE
   RUN-BUF
   11 s" a fault in foreign code" KILLED-BY
   s" habu-crash regs [sig" s" a fault in foreign code" GE-EXPECT-ERR-HAS
   s" error[E-MEMORY-FAULT]" s" a fault in foreign code" GE-EXPECT-ERR-LACKS
   s" PASS: a fault in foreign code dies by the signal" type cr ;

\ Calls a data symbol (ntdll's NlsMbCodePageTag, libc's optind): the jump faults
\ inside the foreign call, which dumps as a C fault does, under a catch too.
: FOREIGN-JUMP ( -- )
   CRASH-SRC-RESET
   s" require src/lib/ffi-abi.f" GE-SRC-LINE
   HB-TARGET-WINDOWS? if
     s" LIBRARY ntdll.dll" GE-SRC-LINE
     s" FUNCTION: NOTCODE NlsMbCodePageTag ( n -- n ) ;FUNCTION" GE-SRC-LINE
   else
     s" PROCESS-SYMBOLS" GE-SRC-LINE
     s" FUNCTION: NOTCODE optind ( n -- n ) ;FUNCTION" GE-SRC-LINE
   then
   S\" : RUN ( -- ) [: 5 NOTCODE drop ;] catch s\" caught \" type . cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   RUN-BUF
   11 s" a jump inside a foreign call" KILLED-BY
   s" habu-crash regs [sig" s" a jump inside a foreign call" GE-EXPECT-ERR-HAS
   s" error[E-MEMORY-FAULT]" s" a jump inside a foreign call" GE-EXPECT-ERR-LACKS
   s" PASS: a jump inside a foreign call dies by the signal" type cr ;

\ Habu code jumps to address 16, in the unmapped first page: the fetch faults
\ with pc = the fault address, and the record names the word that executed it.
: WILD-JUMP ( -- )
   GE-SRC-RESET
   s" TRUSTED: JUMP16 ( -- ) 16 execute ;" GE-SRC-LINE
   s" JUMP16" GE-SRC-LINE
   RUN-BUF
   110 s" an uncaught jump to address 16" GE-EXPECT-RC
   S\"  --> <input>:2:1\n  |\n2 | JUMP16\n  | ^^^^^^ this faulted\n"
   s" 0000000000000010" s" JUMP16" RECORD-JUMP$ s" an uncaught jump to address 16" GE-EXPECT-ERR
   GE-SRC-RESET
   s" TRUSTED: JUMP16 ( -- ) 16 execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) ['] JUMP16 catch .\" caught \" . ;" GE-SRC-LINE
   S\" RUN RUN .\" runs on\" cr" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\ncaught 110\nruns on\n" s" a caught jump to address 16" GE-EXPECT-OUT
   s" PASS: a jump to an unmapped address throws 110" type cr ;

\ A caught jump's text names the jump, the address and the word.
: JUMP-TEXT ( -- )
   s" a caught jump's text" {: label:str :}
   GE-SRC-RESET
   s" require src/lib/reason.f" GE-SRC-LINE
   s" TRUSTED: JUMP16 ( -- ) 16 execute ;" GE-SRC-LINE
   s" : RUN ( -- ) ['] JUMP16 catch dup . REASON:TEXT$ type cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   label GE-HB-RUN-STDIN
   SB-RESET  S\" 110\n" SB-APPEND
   s" a jump to an address holding no code" s" 0000000000000010" s" JUMP16" TEXT-AT+
   SB$ label GE-EXPECT-OUT
   s" PASS: a caught jump states its kind, address and word" type cr ;

\ catch's own frame takes the throw; the record names the word that called it.
: CATCH-JUMP ( -- )
   GE-SRC-RESET
   s" TYPED-VARIABLE V [ -- ]" GE-SRC-LINE
   s" TRUSTED: AIM ( -- ) 16 V ! ;" GE-SRC-LINE
   S\" : CATCH16 ( -- ) V @ catch .\" caught \" . ;" GE-SRC-LINE
   s" AIM CATCH16" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n" s" a jump to address 16 through catch" GE-EXPECT-OUT
   s" " s" 0000000000000010" s" CATCH16" RECORD-JUMP$ s" a jump to address 16 through catch" GE-EXPECT-ERR
   s" PASS: a jump through catch names its caller" type cr ;

\ Under a catch the main DATA's HND-CELL holds its frame's address, on the
\ machine stack: executing it faults within MACHINE-REACH of sp, a jump all the
\ same, not an overflow.
: STACK-JUMP ( -- )
   GE-SRC-RESET
   s" require src/habu/layout.f" GE-SRC-LINE
   s" TRUSTED: JS ( -- ) DATA-VA HND-CELL + @ execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) [: JS ;] catch s\" caught \" type . cr ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   S\" s\" runs on\" type cr" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n\nruns on\n" s" a jump near the machine sp" GE-EXPECT-OUT
   s" a jump to an address holding no code" s" a jump near the machine sp" GE-EXPECT-ERR-HAS
   s" PASS: a jump near the machine sp throws 110" type cr ;

\ Habu code jumps into the data stack's low guard page. A fetch is no stack's,
\ so the jump throws 110 with its record, not the underdepth reject or the
\ stack's exit 102.
: GUARD-JUMP ( -- )
   s" a jump into the data stack's guard" {: label:str :}
   GE-SRC-RESET
   s" require src/habu/layout.f" GE-SRC-LINE
   s" require src/habu/stack-abi.f" GE-SRC-LINE
   s" TRUSTED: JG ( -- ) DATA-VA STACK-ABI:BASE-CELL + @ STACK-ABI:PAGE-BYTES - execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) ['] JG catch .\" caught \" . ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n" label GE-EXPECT-OUT
   s" a jump to an address holding no code" label GE-EXPECT-ERR-HAS
   s" PASS: a jump into the data stack's guard throws 110" type cr ;

\ Habu code jumps into the code area's unwritten zero bytes, below its end and
\ at the code pointer: arm64 decodes 0 as udf, whose SIGILL the crash handler
\ takes as a fetch, so the jump throws 110 with its record on every machine.
: AREA-JUMP-AT ( str str -- ) {: aim:str label:str :}
   GE-SRC-RESET
   S\" : A ( -- n ) " GE-SRC+  aim GE-SRC+  s"  ;" GE-SRC-LINE
   s" TRUSTED: JUMPER ( -- ) A execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) ['] JUMPER catch .\" caught \" . ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n" label GE-EXPECT-OUT
   s" a jump to an address holding no code" label GE-EXPECT-ERR-HAS ;

: AREA-JUMP ( -- )
   s" CODE:END 4 -" s" a jump to the code area's last word" AREA-JUMP-AT
   s" cp@" s" a jump to the code pointer" AREA-JUMP-AT
   s" PASS: a jump into the code area's zeros throws 110" type cr ;

\ arm64 only, where $00000001 is udf #1 (on x86-64 these bytes run): a TRUSTED
\ word writes it at CODE:END 8 - through the region's writable alias and
\ another executes it under a catch. A SIGILL on a nonzero word is a real
\ illegal instruction, not taken for a jump: it dumps and dies by the signal.
: AREA-UDF ( -- )
   CRASH-SRC-RESET
   s" TRUSTED: PLACE ( -- ) 1 CODE:END 8 - DATA-VA REGION-ALIAS:DELTA-CELL + @ + l! ;" GE-SRC-LINE
   s" TRUSTED: JUMPER ( -- ) CODE:END 8 - execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) PLACE ['] JUMPER catch .\" caught \" . ;" GE-SRC-LINE
   s" RUN" GE-SRC-LINE
   RUN-BUF
   4 s" an illegal instruction in the code area" KILLED-BY
   s" habu-crash regs [sig" s" an illegal instruction in the code area" GE-EXPECT-ERR-HAS
   s" error[E-MEMORY-FAULT]" s" an illegal instruction in the code area" GE-EXPECT-ERR-LACKS
   s" PASS: an illegal instruction in the code area dies by the signal" type cr ;

\ Loads at the machine stack's end, under a limit above the depth in use (macOS
\ rejects a lower one): each catch that returns, on a fault or on an overflow it
\ took, prints a c; the last overflow, which no catch took, exits 102.
: STACK-END ( -- )
   s" loads at the machine stack's end" {: label:str :}
   GE-SRC-RESET
   s" require src/lib/os-limit.f" GE-SRC-LINE
   S\" : R ( n -- n ) [: NULL-PTR BYTE-VIEW c@ drop ;] catch drop  s\" c\" type  1+ recurse 1- ;" GE-SRC-LINE
   s" 262144 OS-LIMIT:STACK OS-LIMIT:GET nip OS-LIMIT:STACK OS-LIMIT:SET" GE-SRC-LINE
   s" 0 R" GE-SRC-LINE
   RUN-BUF
   102 label GE-EXPECT-RC
   s" the machine stack ran past its bounds" label GE-EXPECT-ERR-HAS
   GT-ERR$ s" error[E-MEMORY-FAULT]" STR:COUNT-SUB {: faults:n :}
   GT-ERR$ s" error[E-STACK-BOUNDS]" STR:COUNT-SUB {: overflows:n :}
   faults 0=  overflows 0= or
   GT-OUT$ STR:LEN  faults overflows + 1-  <> or  if label GE-FAIL then
   s" PASS: a load at the machine stack's end throws 110" type cr ;

\ An execution token that is no canonical address: x86-64 raises a #GP at the
\ call, with no fault address, and the record still names the jump's target.
: FAR-JUMP ( -- )
   GE-SRC-RESET
   s" TYPED-VARIABLE V [ -- ]" GE-SRC-LINE
   s" TRUSTED: AIM ( -- ) $0001000000000010 V ! ;" GE-SRC-LINE
   s" : FAR ( -- ) V @ execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) ['] FAR catch .\" caught \" . ;" GE-SRC-LINE
   s" AIM RUN" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n" s" a jump to a non-canonical address" GE-EXPECT-OUT
   s" " s" 0001000000000010" s" FAR" RECORD-JUMP$ s" a jump to a non-canonical address" GE-EXPECT-ERR
   s" PASS: a jump to a non-canonical address names its caller" type cr ;

\ A watchpoint at address 16 makes the trap handler itself load from the
\ unmapped first page when SUBJECT's breakpoint fires.
: TRAP-FAULT ( -- )
   CRASH-SRC-RESET
   s" require src/habu/debug.f" GE-SRC-LINE
   s" : SUBJECT ( n -- n ) 1 + ;" GE-SRC-LINE
   s" NULL-PTR BYTE-VIEW 16 + CELL-VIEW DEBUG:BPW+" GE-SRC-LINE
   s" ' SUBJECT DEBUG:BP+" GE-SRC-LINE
   s" 2 SUBJECT ." GE-SRC-LINE
   RUN-BUF
   11 s" a fault in the trap handler" KILLED-BY
   s" habu-crash regs [sig" s" a fault in the trap handler" GE-EXPECT-ERR-HAS
   s" error[E-MEMORY-FAULT]" s" a fault in the trap handler" GE-EXPECT-ERR-LACKS
   s" PASS: a fault in the trap handler dies by the signal" type cr ;

UNCAUGHT
CAUGHT
CAUGHT-TEXT
CLEANUP-TEXT
DROPPED-TEXT
TASKS-TEXT
JOIN-TEXT
STATED-AFTER
FINALLY-TEXT
OPEN-TEXT
\ The address-space limit bounds the heap on Linux, where this runs.
HB-TARGET-LINUX? [if] REFUSED-TEXT [then]
BUILT-TEXT
FOREIGN
FOREIGN-JUMP
WILD-JUMP
JUMP-TEXT
CATCH-JUMP
STACK-JUMP
GUARD-JUMP
AREA-JUMP
HB-TARGET-ARM64? [if] AREA-UDF [then]
\ Windows has no stack limit to cut.
HB-TARGET-WINDOWS? 0= [if] STACK-END [then]
FAR-JUMP
\ Windows has no debug breakpoints yet.
HB-TARGET-WINDOWS? 0= [if] TRAP-FAULT [then]

;package
