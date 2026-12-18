\ A load through a bad address in Habu code, or a jump there, throws 110
\ on the faulting thread: a catch receives it and the program runs on, a task
\ ends with it, and uncaught it exits 110 after its record on fd 2, with no
\ register dump. A fault in foreign code, a jump inside a foreign call and a
\ fault in a signal handler still dump the registers and die by the signal.
\ Each case is its own child: its process's end is what it checks.
require test/gate-common.f
require src/lib/process.f
require src/lib/test/runner.f

package MEMORY-FAULT-TEST
private

\ The uncaught fault's record: the address and the word that read it.
: RECORD-0$ ( -- str )
   SB-RESET
   S\" error[E-MEMORY-FAULT]: a read or write faulted\n" SB-APPEND
   S\"   = address: 0x0000000000000000\n  = in: W\n\n" SB-APPEND
   SB$ ;

\ The jump's record: the address's 16 hex digits and the word that executed it.
: RECORD-JUMP$ ( str str -- str ) {: addr:str name:str :}
   SB-RESET
   S\" error[E-MEMORY-FAULT]: a jump to an address holding no code\n" SB-APPEND
   S\"   = address: 0x" SB-APPEND  addr SB-APPEND
   S\" \n  = in: " SB-APPEND
   name SB-APPEND  S\" \n\n" SB-APPEND
   SB$ ;

: RUN-BUF ( -- )
   GE-HB-RESET
   GE-HB$ GE-SRC-BUF GE-SRC-U @ >str GE-RUN-STDIN ;


\ Only the three children expected to die by signal opt out of kernel core
\ reports on Linux. Habu's stderr diagnostic and wait status are unchanged.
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
   s" 0000000000000010" s" JUMP16" RECORD-JUMP$ s" an uncaught jump to address 16" GE-EXPECT-ERR
   GE-SRC-RESET
   s" TRUSTED: JUMP16 ( -- ) 16 execute ;" GE-SRC-LINE
   S\" : RUN ( -- ) ['] JUMP16 catch .\" caught \" . ;" GE-SRC-LINE
   S\" RUN RUN .\" runs on\" cr" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\ncaught 110\nruns on\n" s" a caught jump to address 16" GE-EXPECT-OUT
   s" PASS: a jump to an unmapped address throws 110" type cr ;

\ catch's own frame takes the throw; the record names the word that called it.
: CATCH-JUMP ( -- )
   GE-SRC-RESET
   s" TYPED-VARIABLE V [ -- ]" GE-SRC-LINE
   s" TRUSTED: AIM ( -- ) 16 V ! ;" GE-SRC-LINE
   S\" : CATCH16 ( -- ) V @ catch .\" caught \" . ;" GE-SRC-LINE
   s" AIM CATCH16" GE-SRC-LINE
   RUN-BUF
   S\" caught 110\n" s" a jump to address 16 through catch" GE-EXPECT-OUT
   s" 0000000000000010" s" CATCH16" RECORD-JUMP$ s" a jump to address 16 through catch" GE-EXPECT-ERR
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

\ Loads at the machine stack's end, under a limit above the depth in use (macOS
\ rejects a lower one): one read finds no room; each catch that returns prints a c.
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
   faults 0=  GT-OUT$ STR:LEN faults <>  or if label GE-FAIL then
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
   s" 0001000000000010" s" FAR" RECORD-JUMP$ s" a jump to a non-canonical address" GE-EXPECT-ERR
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
FOREIGN
FOREIGN-JUMP
WILD-JUMP
CATCH-JUMP
STACK-JUMP
\ Windows has no stack limit to cut.
HB-TARGET-WINDOWS? 0= [if] STACK-END [then]
FAR-JUMP
\ Windows has no debug breakpoints yet.
HB-TARGET-WINDOWS? 0= [if] TRAP-FAULT [then]

;package
