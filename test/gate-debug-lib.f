\ gate-debug-lib.f - profiler and debugger gate cases, included by
\ test/gate-debug.f.

require src/lib/error.f
require src/lib/json/value.f
require src/lib/string.f
require src/lib/string-option.f
require tools/code-dump-core.f
require test/gate-common.f
require src/lib/test/eval.f
require src/lib/test/runner.f

using CODE-DUMP    \ DECODE / FIND-XT / LOAD-PROGRAM, called bare in GDB-CODE-DUMP

\ A program on stdin gets no requires of this file: one that calls the profiler
\ requires it on its first line.
: GDB-SRC-PROF ( -- )
   GE-SRC-RESET
   s" require src/habu/profiler.f" GE-SRC-LINE ;

: GDB-PROFILER-SOURCE ( -- )
   GDB-SRC-PROF
   s" : LONG-PROFILER-BUSY-WORD ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" : GO ( -- ) 100000 prof-on LONG-PROFILER-BUSY-WORD prof-report ;" GE-SRC-LINE
   s" GO" GE-SRC-LINE ;

: GDB-PROFILER ( -- )
   GE-HB-RESET
   GDB-PROFILER-SOURCE
   s" profiler long dictionary names" GE-HB-RUN-STDIN
   s" LONG-PROFILER-BUSY-WORD" s" profiler long-name output" GE-EXPECT-OUT-HAS
   s" PASS: profiler long dictionary names" type cr ;

\ --- profiler report regressions ---
\ Every report opens with one header line that states its own accounting:
\
\   profiler samples N words W other O new X defer D spill S foreign F ... usec U
\
\ W + O + X + D + S + F == N is the identity the counting cases read, by field name, so
\ a report that grows a column stays checked. F counts the foreign samples
\ charged to no word; the ones charged to a calling word are inside W. A busy word whose loop inlines its
\ primitives keeps every interrupted pc inside its own range, so its samples
\ land in one deterministic bucket.

variable GDB-I        \ GDB-NUM-AT's cursor
variable GDB-D        \ the digit run's first byte
variable GDB-CUT      \ GDB-AFTER's cut point

\ What separates a field name from its value: a space in the text report, a
\ quote and a colon in the JSON one. Both reports are read by the same helper.
: GDB-GAP? ( n -- bool ) {: c:n :}
   c STR:SPACE = c [char] " = or c [char] : = or ;

: GDB-NUM-AT ( n str -- n )   \ the digit run at or after offset i, -1 when none
   {: i:n s:str :}
   i GDB-I !
   begin GDB-I @ s STR:LEN < if s STR:DATA GDB-I @ + c@ GDB-GAP? else STR:FALSE then while
      GDB-I @ 1+ GDB-I !
   repeat
   GDB-I @ GDB-D !
   begin GDB-I @ s STR:LEN < if s STR:DATA GDB-I @ + c@ STR:DIGIT? else STR:FALSE then while
      GDB-I @ 1+ GDB-I !
   repeat
   GDB-I @ GDB-D @ = if -1 exit then
   s STR:DATA GDB-D @ + GDB-I @ GDB-D @ - >str STR:>NUMBER? MATCH option
     none OF -1 ENDOF
     some OF ENDOF
   ;MATCH ;

: GDB-FIELD ( str str -- n )   \ the integer printed after <name>, -1 when absent
   {: s:str t:str :}
   s t STR:FIND-SUB MATCH option
     none OF -1 ENDOF
     some OF IDX>N t STR:LEN + s GDB-NUM-AT ENDOF
   ;MATCH ;

: GDB-AFTER ( str str -- str )   \ the tail past the first <b>, empty when absent
   {: s:str t:str :}
   s t STR:FIND-SUB MATCH option
     none OF s STR:DATA 0 >str ENDOF
     some OF IDX>N t STR:LEN + GDB-CUT !  s STR:DATA GDB-CUT @ +  s STR:LEN GDB-CUT @ - >str  ENDOF
   ;MATCH ;

\ The bytes before the first line feed, all of them when none.
: GDB-LINE$ ( str -- str )
   {: s:str :}
   s S\" \n" STR:FIND-SUB MATCH option
     none OF s ENDOF
     some OF IDX>N s STR:DATA swap >str ENDOF
   ;MATCH ;

\ The sample total, from either report: "profiler samples N" or {"samples":N}.
: GDB-SAMPLES ( str -- n )
   s" samples" GDB-FIELD ;

\ The header's own identity, plus the limit the sample total must reach (-1:
\ none). A sample counts the intervals since the last one, so the one that
\ reaches the limit may carry the total past it.
: GDB-BUCKETS ( str -- n ) {: s:str :}
   s s" words" GDB-FIELD
   s s" other" GDB-FIELD +
   s s" new" GDB-FIELD +
   s s" defer" GDB-FIELD +
   s s" spill" GDB-FIELD +
   s s" foreign" GDB-FIELD + ;

: GDB-ACCOUNT ( str n -- ) {: s:str want:n :}
   s GDB-SAMPLES {: tot:n :}
   tot 0 < if s" profiler report has no header line" GE-FAIL then
   want 0 >= tot want < and if
      s" profiler sample total is below the limit" GE-FAIL
   then
   s GDB-BUCKETS tot <> if
      s" profiler header: the named buckets do not add up to samples" GE-FAIL
   then ;

: GDB-PROF-SRC ( n -- )   \ emit a busy word + "<n> prof-on GDB-BUSY" into GE-SRC
   GDB-SRC-PROF
   s" : GDB-BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   GE-SRC-U+
   s"  prof-on GDB-BUSY" GE-SRC-LINE ;

: GDB-PROF-RUN ( -- )   \ run the accumulated GE-SRC through the candidate over stdin
   GE-HB$ GE-SRC-BUF GE-SRC-U @ >str
   GE-RUN-STDIN ;

\ A package whose inner word is only ever reached through the outer one, so the
\ caller rows under the inner word's row have exactly one right answer.
: GDB-PROF-PKG-SRC ( -- )
   GDB-SRC-PROF
   s" package GDBPKG" GE-SRC-LINE
   s" public" GE-SRC-LINE
   s" : BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   \ OUTER's last word is not a call: a tail-called BUSY would run after OUTER's
   \ frame is released, so its samples would carry no OUTER caller row.
   s" : OUTER ( -- n ) BUSY 5 ;" GE-SRC-LINE
   s" ;package" GE-SRC-LINE ;

\ --- the SIGALRM handler reads nothing from the interrupted context's live
\ registers: a foreign callee (libc's dlsym here) may reuse x20/x26/x27. On
\ arm64 a tick inside it is charged to the Habu word that called it and counted
\ in the header's foreign charged to callers field; on x86-64, where C may use
\ rbp for anything, it names no caller and counts as foreign. The profiler's total and limit do
\ not share $1E0/$1E8 with GTOD-SCRATCH, so a clock query after prof-on cannot
\ turn the next tick into an early report and exit 99.
\ GDB-SYM-FOR calls dlsym for n ms of the monotonic clock, not a call count, so
\ the sample total follows the timer rather than the host's call speed. On spark
\ (ARM64 Linux, glibc, the default 1000 us rate) 100,000 calls took 8 or 9
\ ticks and none inside dlsym came up by chance; 200 ms gave 200 ticks in
\ each of 20 runs, 64 to 86 of them (38% overall) inside dlsym.
: GDB-PROFILER-FOREIGN ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" require src/lib/ffi-abi.f" GE-SRC-LINE
   s" 16 SPAN-BUFFER: GDB-SYM" GE-SRC-LINE
   s" : GDB-SYM-FOR ( n -- ) 1000000 * mono-ns + {: stop:n :} begin 0 GDB-SYM SPAN:$ str> drop FFI:DLSYM drop mono-ns stop >= until ;" GE-SRC-LINE
   S\" : GDB-SYM-NAME ( -- ) s\" strlen\" GDB-SYM FFI:CSTR drop ; GDB-SYM-NAME" GE-SRC-LINE
   S\" 100000 prof-on 200 GDB-SYM-FOR s\" dlsym loop done\" type cr prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler foreign-context ticks" GE-EXPECT-OK
   s" dlsym loop done" s" profiler foreign loop completes" GE-EXPECT-OUT-HAS
   HB-TARGET-ARM64? if
      GT-OUT$ s" foreign charged to callers" GDB-FIELD 0 <= if
         s" profiler charged no dlsym tick to its caller" GE-FAIL
      then
   else
      GT-OUT$ s" foreign charged to callers" GDB-FIELD 0<> if
         s" profiler charged a dlsym tick to a caller" GE-FAIL
      then
      GT-OUT$ s" foreign" GDB-FIELD 0 <= if
         s" profiler counted no dlsym tick as foreign" GE-FAIL
      then
   then
   GT-OUT$ -1 GDB-ACCOUNT
   s" habu-crash" s" profiler foreign no-crash" GE-EXPECT-ERR-LACKS
   s" PASS: profiler counts ticks inside foreign code instead of dying" type cr ;

\ BURN-ONE's first call looks memset up and leaves a return address into
\ FFI:FN-LOOKUP in a stack cell no later call writes, which the frame records
\ do not name. GDB-LATE's loop runs with its own call's return address in the
\ link register; so does GDB-PASS's, a body its entry unit called, whose caller
\ GDB-PASS-OUT is one too: its own caller's return lies four frame records
\ out. A sample in memset names its callers on arm64 only: on x86-64 C names no
\ caller. BURN-ONE and MID are marked `keep-call`, so neither is copied into its
\ caller.
: GDB-PROFILER-FFI-CHAIN ( -- )
   HB-TARGET-ARM64? 0= if exit then
   GE-HB-RESET
   GDB-SRC-PROF
   s" require src/lib/ffi-abi.f" GE-SRC-LINE
   s" package GDBFFI public PROCESS-SYMBOLS" GE-SRC-LINE
   s" FUNCTION: BURN-CALL memset ( ^u8 n n -- ^u8 ) ;FUNCTION" GE-SRC-LINE
   s" create GDBFFI-BUF 1048576 allot" GE-SRC-LINE
   s" : BURN-ONE ( -- ) GDBFFI-BUF 0 1048576 BURN-CALL drop ; keep-call" GE-SRC-LINE
   s" : BURNER ( -- ) 20000 0 do BURN-ONE loop ;" GE-SRC-LINE
   s" : MID ( -- n ) BURNER 1 ; keep-call" GE-SRC-LINE
   s" : SPIN ( n -- ) begin 1- dup 0= until drop ;" GE-SRC-LINE
   s" : RUN ( [ -- ] -- n ) execute 1 ;" GE-SRC-LINE
   s" : RUN1 ( n [ n -- n ] -- n ) execute ;" GE-SRC-LINE
   s" ;package" GE-SRC-LINE
   s" 0 prof-on : GDB-NEW ( -- n ) GDBFFI:MID 1+ ; GDB-NEW drop" GE-SRC-LINE
   s" : GDB-LEAF ( -- ) 80000000 begin 1- dup 0= until drop ;" GE-SRC-LINE
   s" : GDB-OVER ( -- n ) GDB-LEAF 1 ; GDB-OVER drop" GE-SRC-LINE
   s" : GDB-LATE ( -- ) 9 GDBFFI:SPIN 80000000 begin 1- dup 0= until drop ;" GE-SRC-LINE
   s" : GDB-PASS ( n -- n ) 9 GDBFFI:SPIN begin 1- dup 0= until ;" GE-SRC-LINE
   s" : GDB-PASS-OUT ( n -- n ) 9 GDBFFI:SPIN GDB-PASS 1+ ;" GE-SRC-LINE
   s" ' GDB-LATE GDBFFI:RUN drop 80000000 ' GDB-PASS-OUT GDBFFI:RUN1 drop prof-off prof-json" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler FFI caller chain" GE-EXPECT-OK
   GT-OUT$ -1 GDB-ACCOUNT
   S\" {\"word\":\"GDBFFI:BURN-CALL\",\"caller\":\"GDBFFI:BURN-ONE\""
   s" no edge from the FUNCTION: word to its caller" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDBFFI:BURN-ONE\",\"caller\":\"GDBFFI:BURNER\""
   s" no edge from the FUNCTION: word's caller to its own" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"FFI:ffi-call-3\",\"caller\":\"FFI:FN-LOOKUP\""
   s" a stale stack cell named ffi-call-3's caller" GE-EXPECT-OUT-LACKS
   S\" {\"word\":\"GDBFFI:MID\",\"caller\":\"(unknown)\""
   s" a caller compiled after prof-on is not (unknown)" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDB-OVER\",\"caller\":\"INTERPRETER:execute-floor\""
   s" a caller only the report names lost its own caller" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDB-LATE\",\"caller\":\"GDBFFI:RUN\""
   s" a word compiled after prof-on lost its caller after a call" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDB-PASS\",\"caller\":\"GDB-PASS-OUT\""
   s" a body its entry unit called lost its caller" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDB-PASS-OUT\",\"caller\":\"GDBFFI:RUN1\""
   s" a caller past two entry units lost the word that executed it" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"GDB-PASS-OUT\",\"caller\":\"(unknown)\""
   s" a caller past two entry units names no caller" GE-EXPECT-OUT-LACKS
   S\" {\"word\":\"GDB-PASS\",\"caller\":\"GDB-PASS\""
   s" a body its entry unit called names itself as its caller" GE-EXPECT-OUT-LACKS
   S\" {\"word\":\"GDB-PASS\",\"caller\":\"(unknown)\""
   s" a body its entry unit called names no caller" GE-EXPECT-OUT-LACKS
   s" PASS: profiler charges an FFI call's samples up its caller chain" type cr ;

\ A task that runs prof-on gets its own ticks while the main thread waits in
\ its join: Linux's timer signals the task, macOS's main thread forwards them.
: GDB-PROFILER-TASK ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" require src/lib/task.f" GE-SRC-LINE
   s" : GDB-BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK GDB-WORKER" GE-SRC-LINE
   s" : GDB-PROFILE ( -- ) 0 prof-on GDB-BUSY prof-off prof-report 0 TASK:RETURN ;" GE-SRC-LINE
   S\" : GDB-JOIN ( -- ) GDB-WORKER TASK:JOIN MATCH result ok OF drop ENDOF err OF drop s\" task failed\" 78 die ENDOF ;MATCH ;" GE-SRC-LINE
   s" : GDB-GO ( -- ) ['] GDB-PROFILE GDB-WORKER TASK:ACTIVATE GDB-JOIN ; GDB-GO" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler on a task" GE-EXPECT-OK
   s" GDB-BUSY" s" a task's profile names its busy word" GE-EXPECT-OUT-HAS
   GT-OUT$ GDB-SAMPLES 0 <= if
      s" a task's profile took no sample" GE-FAIL
   then
   GT-OUT$ -1 GDB-ACCOUNT
   s" PASS: a task that runs prof-on gets its own samples" type cr ;

\ A task's walk reaches the task's entry: the frames of two `finally` and a
\ `catch`, 74 cells, outgrow the PROF-WALK-CELLS a walk off the owner's stack
\ reads, so GDB-D1 had no caller and finally's caller was (unknown).
: GDB-PROFILER-TASK-FINALLY ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" require src/lib/task.f" GE-SRC-LINE
   s" : GDB-BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" : GDB-D3 ( -- ) [: GDB-BUSY ;] catch drop ;" GE-SRC-LINE
   s" : GDB-D2 ( -- ) [: GDB-D3 ;] [: ;] finally ;" GE-SRC-LINE
   s" : GDB-D1 ( -- ) [: GDB-D2 ;] [: ;] finally ;" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK GDB-WORKER" GE-SRC-LINE
   s" : GDB-PROFILE ( -- ) 0 prof-on GDB-D1 prof-off prof-json 0 TASK:RETURN ;" GE-SRC-LINE
   S\" : GDB-JOIN ( -- ) GDB-WORKER TASK:JOIN MATCH result ok OF drop ENDOF err OF drop s\" task failed\" 78 die ENDOF ;MATCH ;" GE-SRC-LINE
   s" : GDB-GO ( -- ) ['] GDB-PROFILE GDB-WORKER TASK:ACTIVATE GDB-JOIN ; GDB-GO" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler under finally on a task" GE-EXPECT-OK
   GT-OUT$ -1 GDB-ACCOUNT
   S\" {\"word\":\"GDB-D1\",\"caller\":\"GDB-PROFILE\""
   s" a task's walk stopped below the word that called finally" GE-EXPECT-OUT-HAS
   S\" {\"word\":\"finally\",\"caller\":\"(unknown)\""
   s" a task's walk named no caller for finally" GE-EXPECT-OUT-LACKS
   s" PASS: a task's walk reaches the callers above finally and catch" type cr ;

\ The owner blocks SIGALRM while it joins. A tick pending at the unblock arrives
\ after prof-off: macOS's forward, or Linux's own on a kernel that keeps it.
: GDB-PROFILER-OWNER ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" require src/lib/ffi-abi.f" GE-SRC-LINE
   s" require src/lib/task.f" GE-SRC-LINE
   s" package PROF-OWNER-CHILD" GE-SRC-LINE
   s" PROCESS-SYMBOLS" GE-SRC-LINE
   s" FUNCTION: PROF-OWNER-SIGMASK pthread_sigmask ( n ^u8 ^u8 -- i32 )" GE-SRC-LINE
   s" ;FUNCTION" GE-SRC-LINE
   s" FUNCTION: PROF-OWNER-SIGEMPTY sigemptyset ( ^u8 -- i32 )" GE-SRC-LINE
   s" ;FUNCTION" GE-SRC-LINE
   s" FUNCTION: PROF-OWNER-SIGADD sigaddset ( ^u8 n -- i32 )" GE-SRC-LINE
   s" ;FUNCTION" GE-SRC-LINE
   \ glibc's sigset_t is 128 bytes and macOS's 4; SIGALRM is 14 on both, and
   \ SIG_BLOCK and SIG_UNBLOCK are 0 and 1 on Linux, 1 and 2 on macOS.
   s" create PROF-OWNER-SET 128 allot" GE-SRC-LINE
   S\" : PROF-OWNER-MASK ( n -- ) HB-TARGET-LINUX? 0= if 1+ then PROF-OWNER-SET PROF-OWNER-SIGEMPTY drop PROF-OWNER-SET 14 PROF-OWNER-SIGADD drop PROF-OWNER-SET NULL-PTR PROF-OWNER-SIGMASK 0 <> if s\" prof-owner: pthread_sigmask failed\" 78 die then ;" GE-SRC-LINE
   s" : PROF-OWNER-LATE? ( n -- bool ) mono-ns <= ;" GE-SRC-LINE
   s" : PROF-OWNER-TASK-SPIN ( -- ) 200000000 mono-ns + begin dup PROF-OWNER-LATE? until drop ;" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK PROF-OWNER-WORKER" GE-SRC-LINE
   s" : PROF-OWNER-TASK ( -- ) PROF-OWNER-TASK-SPIN 0 TASK:RETURN ;" GE-SRC-LINE
   \ Sample the owner in Habu, not nearly always in mono-ns on busy hosts.
   s" : PROF-OWNER-MAIN-SPIN ( -- ) 100000000 mono-ns + begin 250000 begin 1- dup dup * drop dup 0= until drop dup mono-ns <= until drop ;" GE-SRC-LINE
   S\" : PROF-OWNER-JOIN ( -- ) PROF-OWNER-WORKER TASK:JOIN MATCH result ok OF drop ENDOF err OF drop s\" prof-owner: task failed\" 78 die ENDOF ;MATCH ;" GE-SRC-LINE
   \ The task starts before the block: a thread inherits its creator's mask.
   s" : PROF-OWNER-GO ( -- ) 0 prof-on PROF-OWNER-MAIN-SPIN ['] PROF-OWNER-TASK PROF-OWNER-WORKER TASK:ACTIVATE 0 PROF-OWNER-MASK PROF-OWNER-JOIN prof-off prof-json cr 1 PROF-OWNER-MASK prof-json cr ;" GE-SRC-LINE
   s" PROF-OWNER-GO" GE-SRC-LINE
   s" ;package" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler owner" GE-EXPECT-OK
   s\" \qword\q:\qPROF-OWNER-CHILD:PROF-OWNER-MAIN-SPIN\q" s" the owner's word has samples" GE-EXPECT-OUT-HAS
   s\" \qword\q:\qPROF-OWNER-CHILD:PROF-OWNER-TASK\q" s" the task's entry has no sample" GE-EXPECT-OUT-LACKS
   s\" \qword\q:\qPROF-OWNER-CHILD:PROF-OWNER-TASK-SPIN\q" s" the task's spin has no sample" GE-EXPECT-OUT-LACKS
   s\" \qword\q:\qPROF-OWNER-CHILD:PROF-OWNER-LATE?\q" s" the task's clock test has no sample" GE-EXPECT-OUT-LACKS
   GT-OUT$ GDB-SAMPLES {: before:n :}
   0  GT-OUT$ s\" \n{\qsamples\q:" GDB-AFTER  GDB-NUM-AT {: after:n :}
   before 0 <= if s" the owner's profile took no sample" GE-FAIL then
   before after <> if
      s" a tick delivered after prof-off was counted: the second report moved" GE-FAIL
   then
   s" PASS: only the thread that ran prof-on counts, and nothing after prof-off" type cr ;

: GDB-PROFILER-CLOCK ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" : GDB-BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" 100000 prof-on epoch-seconds drop GDB-BUSY prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler clock query" GE-EXPECT-OK
   s" GDB-BUSY" s" profiler output after a clock query" GE-EXPECT-OUT-HAS
   GT-OUT$ -1 GDB-ACCOUNT
   s" PASS: profiler state survives a clock query" type cr ;

: GDB-PROFILER-LIMIT1 ( -- )   \ limit 1 must attribute (not drop) the only sample
   GE-HB-RESET
   1 GDB-PROF-SRC
   GDB-PROF-RUN
   99 s" profiler limit 1 auto-report exit(99)" GE-EXPECT-RC
   GT-OUT$ 1 GDB-ACCOUNT
   s" PASS: profiler limit 1 attributes the interrupted sample" type cr ;

: GDB-PROFILER-EXACT ( n -- )   \ the buckets sum to samples, at least the limit, at the auto-report
   {: lim:n :}
   GE-HB-RESET
   lim GDB-PROF-SRC
   GDB-PROF-RUN
   99 s" profiler exact-totals auto-report exit(99)" GE-EXPECT-RC
   GT-OUT$ lim GDB-ACCOUNT ;

: GDB-PROFILER-EXACT-ALL ( -- )
   1 GDB-PROFILER-EXACT
   2 GDB-PROFILER-EXACT
   5 GDB-PROFILER-EXACT
   s" PASS: profiler sample totals are exact (sum == samples >= limit)" type cr ;

\ GDBLATE compiles after prof-on, so only the report's replay of deferred
\ samples names its words. `keep-call` keeps LEAF from being copied into BUSY.
\ Each LEAF call and each spin of BUSY's own between them runs 20M loop steps,
\ several ms at one step a cycle, longer than the 1 ms tick: the one-shot timer
\ re-arms a tick after each sample, so every run that long holds a sample.
: GDB-PROF-LATE-SRC ( -- )
   GDB-SRC-PROF
   s" 0 prof-on" GE-SRC-LINE
   s" package GDBLATE" GE-SRC-LINE
   s" public" GE-SRC-LINE
   s" : LEAF ( n -- n ) 20000000 begin 1- dup 0= until drop ; keep-call" GE-SRC-LINE
   s" : BUSY ( -- ) 4 begin LEAF 20000000 begin 1- dup dup * drop dup 0= until drop 1- dup 0= until drop ;" GE-SRC-LINE
   s" : OUTER ( -- n ) BUSY 0 ;" GE-SRC-LINE
   s" ;package" GE-SRC-LINE
   s" GDBLATE:OUTER drop prof-off prof-report" GE-SRC-LINE ;

: GDB-PROFILER-DEFER ( -- )
   GE-HB-RESET
   GDB-PROF-LATE-SRC
   GDB-PROF-RUN
   s" profiler deferred attribution" GE-EXPECT-OK
   s" GDBLATE:LEAF" s" profiler did not name a word compiled after prof-on" GE-EXPECT-OUT-HAS
   \ LEAF calls nothing, so each LEAF sample returns into BUSY. BUSY's own
   \ samples name OUTER or no caller, by machine, but never BUSY.
   GT-OUT$ S\" GDBLATE:LEAF\n" GDB-AFTER GDB-LINE$ {: row:str :}
   row s" <-" STR:CONTAINS?  row s" 100.0 GDBLATE:BUSY" STR:CONTAINS? and 0= if
      s" profiler did not name BUSY as the caller of every LEAF sample" GE-FAIL
   then
   GT-OUT$ S\"   GDBLATE:BUSY\n" GDB-AFTER GDB-LINE$ {: top:str :}
   top s" <-" STR:CONTAINS?  top s" GDBLATE:BUSY" STR:CONTAINS? and if
      s" profiler named BUSY as the caller of its own deferred samples" GE-FAIL
   then
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ s" defer" GDB-FIELD 0 <> if
      s" prof-report left deferred samples unattributed" GE-FAIL
   then
   GT-OUT$ s" spill" GDB-FIELD 0 <> if
      s" the deferred buffer overflowed on a one-word phase" GE-FAIL
   then
   GT-OUT$ s" new" GDB-FIELD  GT-OUT$ GDB-SAMPLES 100 / > if
      s" more than one percent of samples stayed unnamed after the sync" GE-FAIL
   then
   s" PASS: a word compiled after prof-on is named by the report, not bucketed" type cr
   s" PASS: every sample of a leaf compiled after prof-on names its caller" type cr
   s" PASS: no deferred sample names its own word as its caller" type cr
   s" PASS: prof-report attributes every deferred sample" type cr ;

\ Runs GDB-BUSY under one prof-on line, which prints the ns from before prof-on
\ to after prof-off (outer) and those GDB-BUSY took (inner).
: GDB-PROF-RATE-RUN ( str -- )
   {: arm:str :}
   GE-HB-RESET
   GDB-SRC-PROF
   s" : GDB-BUSY ( -- ) 800000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" : GDB-SPANS ( n n n n -- ) {: a:n b:n c:n d:n :}" GE-SRC-LINE
   s\"    s\" outer \" type d a - .  s\" inner \" type c b - . cr ;" GE-SRC-LINE
   arm GE-SRC-LINE
   GDB-PROF-RUN ;

\ The samples weigh whole intervals of armed time, which a late signal does not
\ shorten, so at usec they come to at most outer; GDB-BUSY being nearly all of
\ it, at least half of inner.
: GDB-RATE-HELD? ( n -- bool ) {: usec:n :}
   GT-OUT$ GDB-SAMPLES usec * 1000 * {: took:n :}
   took  GT-OUT$ s" outer" GDB-FIELD <=
   took 2 *  GT-OUT$ s" inner" GDB-FIELD >= and ;

: GDB-PROFILER-RATE ( -- )
   s" 100 prof-rate mono-ns 0 prof-on mono-ns GDB-BUSY mono-ns prof-off mono-ns GDB-SPANS prof-report"
   GDB-PROF-RATE-RUN
   s" profiler non-default rate" GE-EXPECT-OK
   GT-OUT$ s" usec" GDB-FIELD 100 <> if
      s" prof-rate did not take: the report names another interval" GE-FAIL
   then
   100 GDB-RATE-HELD? 0= if
      s" the samples at 100 us do not weigh the time armed" GE-FAIL
   then
   s" mono-ns 0 prof-on mono-ns GDB-BUSY mono-ns prof-off mono-ns GDB-SPANS prof-report"
   GDB-PROF-RATE-RUN
   s" profiler default rate" GE-EXPECT-OK
   GT-OUT$ s" usec" GDB-FIELD 1000 <> if
      s" the default sampling interval is not 1000 us" GE-FAIL
   then
   1000 GDB-RATE-HELD? 0= if
      s" the samples at the default 1000 us do not weigh the time armed" GE-FAIL
   then
   s" PASS: prof-rate sets the interval the next prof-on arms" type cr ;

\ --- prof-on arms an interval of a second or more, prof-reset holds the clock
\ for its clears, prof-rate throws a negative interval back to its caller, and a
\ rejected arm is named and fatal.
\ GDB-DELAY ( n -- ): spin until n more nanoseconds have passed by mono-ns.
: GDB-DELAY-SRC ( -- )
   s" : GDB-DELAY ( n -- ) mono-ns + begin dup mono-ns <= until drop ;" GE-SRC-LINE ;

\ A phase at 1.5 s over four seconds of wall clock ticks at 1.5 s and 3 s.
: GDB-PROFILER-SLOW ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   GDB-DELAY-SRC
   s" 1500000 prof-rate 0 prof-on 4000000000 GDB-DELAY prof-off prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler 1.5 s interval" GE-EXPECT-OK
   GT-OUT$ s" usec" GDB-FIELD 1500000 <> if
      s" the report names another interval than 1500000 us" GE-FAIL
   then
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ GDB-SAMPLES {: n:n :}
   n 2 < if s" a 1.5 s interval took fewer than two samples in four seconds" GE-FAIL then
   n 3 > if s" a 1.5 s interval sampled more often than every 1.5 s" GE-FAIL then
   s" PASS: prof-on arms an interval of a second or more" type cr ;

\ Linux's mono-ns calls libc's clock_gettime, outside Habu's code; macOS's calls
\ no C. The phase is one word, so every sample is a word's, its caller's or, on
\ x86-64, foreign: new is 0.
: GDB-PROFILER-CLOCK-CALLER ( -- )
   HB-TARGET-LINUX? 0= if exit then
   GE-HB-RESET
   GDB-SRC-PROF
   GDB-DELAY-SRC
   s" : GDB-CLOCK-PHASE ( -- ) 0 prof-on 300000000 GDB-DELAY prof-off ; GDB-CLOCK-PHASE prof-json" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler clock caller" GE-EXPECT-OK
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ s" new" GDB-FIELD 0 <> if
      s" profiler filed a sample inside libc's clock_gettime under new" GE-FAIL
   then
   GT-OUT$ s" foreign charged to callers" GDB-FIELD {: charged:n :}
   HB-TARGET-ARM64? 0= if
      \ x86-64: C may use rbp for anything, so a sample there names no caller.
      charged 0<> if s" profiler charged a clock_gettime sample to a caller" GE-FAIL then
      GT-OUT$ s" foreign" GDB-FIELD 1 < if
         s" profiler counted no clock_gettime sample as foreign" GE-FAIL
      then
      s" PASS: profiler counts a sample in C outside Habu's code as foreign" type cr exit
   then
   charged 1 < if s" profiler charged no clock_gettime sample to its caller" GE-FAIL then
   GT-OUT$ S\" {\"word\":\"GDB-DELAY\"," GDB-AFTER S\" \"incl\":" GDB-FIELD charged < if
      s" GDB-DELAY's inclusive count lacks the clock samples charged under it" GE-FAIL
   then
   s" PASS: profiler charges a sample in C outside Habu's code to its caller" type cr ;

\ The text reports in a run's output: how many, and how many whose header's
\ buckets do not add up to its samples.
variable GDB-SEEN
variable GDB-SKEWED
: GDB-HEADER ( str -- ) {: s:str :}
   1 GDB-SEEN +!
   s GDB-BUCKETS s GDB-SAMPLES <> if 1 GDB-SKEWED +! then ;
: GDB-HEADERS ( str -- n n )
   0 GDB-SEEN !  0 GDB-SKEWED !
   begin s" profiler " GDB-AFTER dup STR:LEN 0 > while dup GDB-HEADER repeat drop
   GDB-SEEN @ GDB-SKEWED @ ;

\ prof-reset 1000 times at 50 us, each time followed by prof-off and a report
\ whose header must keep its identity. Under load Darwin delivers a tick after
\ the timer stopped in a few of 1000 stops, so the identity holds only because
\ a held or stopped clock counts nothing (src/habu/profiler.f, PROF-ARMED).
\ Each turn arms afresh, so a reset run straight after the arm would always
\ start a whole interval before the first tick; a delay of 64 steps of 800 ns
\ between the two moves the reset's start across the interval.
: GDB-PROFILER-RESETS ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   GDB-DELAY-SRC
   s" : GDB-RESETS ( -- ) 1000 0 do 0 prof-on i 63 and 800 * GDB-DELAY prof-reset prof-off" GE-SRC-LINE
   s"    prof-report loop ;" GE-SRC-LINE
   s" 50 prof-rate GDB-RESETS" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler resets in a hot loop" GE-EXPECT-OK
   GT-OUT$ GDB-HEADERS {: seen:n skewed:n :}
   seen 1000 <> if s" the child printed another count of reports than 1000" GE-FAIL then
   skewed 0<> if
      s" a tick counted while prof-reset or prof-off held the clock" GE-FAIL
   then
   s" PASS: a held clock counts nothing, so the identity survives 1000 resets at 50 us" type cr ;

\ The head and place lines of the record of an uncaught throw of code c
\ thrown at `at`, a PATH:L:C.
: GDB-THROWN$ ( n str -- str )
   {: c:n at:str :}
   SB-RESET c TEST-EVAL:THROWN-HEAD$ SB-APPEND
   GE-SB-LF s"  --> " SB-APPEND at SB-APPEND GE-SB-LF
   SB$ ;

\ prof-rate rejects a negative interval and one past the OS timer's longest,
\ keeping the rate; GDB-FIELD reads digits, so the code is printed negated.
: GDB-PROFILER-RATE-REJECTED ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" -1 prof-rate" GE-SRC-LINE
   S\" s\" prof-rate took -1\" type cr" GE-SRC-LINE
   GDB-PROF-RUN
   EXIT-STATUS:UNCAUGHT s" an uncaught prof-rate -1 exits 85" GE-EXPECT-RC
   E-PROF-RATE s" <input>:2:4" GDB-THROWN$
   s" an uncaught prof-rate -1 reports E-PROF-RATE" GE-EXPECT-ERR-HAS
   GT-OUT$ STR:LEN 0<> if s" the line after an uncaught prof-rate -1 ran" GE-FAIL then
   S\" : GDB-REJECT ( -- n ) [: -1 prof-rate ;] catch ; : GDB-PAST ( -- n ) [: 9223372036000000 prof-rate ;] catch ; : GDB-MAX ( -- n ) [: 100000000999999 prof-rate ;] catch ; GDB-MAX s\" within \" type . cr 250 prof-rate GDB-REJECT negate s\" rejected \" type . cr GDB-PAST negate s\" past \" type . cr 0 prof-on GDB-BUSY prof-off prof-report"
   GDB-PROF-RATE-RUN
   s" a caught prof-rate -1" GE-EXPECT-OK
   GT-OUT$ s" rejected" GDB-FIELD E-PROF-RATE negate <> if
      s" prof-rate -1 threw another code than E-PROF-RATE" GE-FAIL
   then
   GT-OUT$ s" past" GDB-FIELD E-PROF-RATE negate <> if
      s" prof-rate past the OS timer's longest threw another code than E-PROF-RATE" GE-FAIL
   then
   GT-OUT$ s" within" GDB-FIELD 0 <> if
      s" prof-rate rejected 100000000999999, within both OS timers" GE-FAIL
   then
   GT-OUT$ s" usec" GDB-FIELD 250 <> if
      s" a caught prof-rate -1 or past the longest changed the rate the next prof-on arms" GE-FAIL
   then
   s" PASS: prof-rate throws E-PROF-RATE for a negative interval and one past the OS timer's longest, and keeps the rate" type cr ;

\ A phase word - the caller that encloses the work - takes no exclusive samples
\ at all, so no exclusive ranking will ever show it. The inclusive section, the
\ complete JSON, and prof-row are the three ways to read one.
: GDB-PROF-PHASE-SRC ( -- )
   GDB-SRC-PROF
   s" require src/lib/string.f" GE-SRC-LINE
   s" package GDBPH" GE-SRC-LINE
   s" public" GE-SRC-LINE
   s" variable GDBPH-ACC" GE-SRC-LINE
   s" : BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   \ PHASE ends with a value, not a call, so BUSY runs inside PHASE's frame (see
   \ GDB-PROF-PKG-SRC).
   s" : PHASE ( -- n ) BUSY 5 ;" GE-SRC-LINE
   s" : FIND-REC ( str -- n ) {: want :}" GE-SRC-LINE
   s"    -1 GDBPH-ACC !" GE-SRC-LINE
   s"    ndict@ 0 ?do i XREF-REC {: rec:^ :}" GE-SRC-LINE
   s"       rec XREF-RETIRED? 0= if rec XREF-NAME$ want STR:= if i GDBPH-ACC ! then then" GE-SRC-LINE
   s"    loop GDBPH-ACC @ ;" GE-SRC-LINE
   s" ;package" GE-SRC-LINE ;

: GDB-PROFILER-INCLUSIVE ( -- )
   GE-HB-RESET
   GDB-PROF-PHASE-SRC
   s" 0 prof-on GDBPH:PHASE drop prof-off prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler inclusive section" GE-EXPECT-OK
   s" by inclusive" s" profiler printed no inclusive section" GE-EXPECT-OUT-HAS
   s" GDBPH:PHASE" s" the inclusive section did not surface the phase word" GE-EXPECT-OUT-HAS
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ s" attributed" GDB-FIELD 1 < if
      s" profiler header does not count the words it attributed" GE-FAIL
   then
   s" PASS: the inclusive section shows a word no exclusive ranking would" type cr ;

: GDB-PROFILER-ROW ( -- )
   GE-HB-RESET
   GDB-PROF-PHASE-SRC
   s" 0 prof-on GDBPH:PHASE drop prof-off" GE-SRC-LINE
   S\" s\" PHASE\" GDBPH:FIND-REC prof-row" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler chosen row" GE-EXPECT-OK
   s" GDBPH:PHASE" s" prof-row printed no row for the word it was given" GE-EXPECT-OUT-HAS
   GT-OUT$ s" by inclusive" STR:CONTAINS? if
      s" prof-row printed a whole report instead of one row" GE-FAIL
   then
   s" PASS: prof-row prints a chosen word whatever its rank" type cr ;

\ Every attributed word, not a top-N, and every caller edge.
: GDB-PROFILER-JSON-ALL ( -- )
   GE-HB-RESET
   GDB-PROF-PHASE-SRC
   s" 0 prof-on GDBPH:PHASE drop prof-off prof-json" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler json completeness" GE-EXPECT-OK
   S\" \"word\":\"GDBPH:BUSY\"" s" json is missing the hot word" GE-EXPECT-OUT-HAS
   S\" \"word\":\"GDBPH:PHASE\"" s" json is missing the phase word: it is not a top-N" GE-EXPECT-OUT-HAS
   S\" ,\"edges\":[" s" json carries no edge array" GE-EXPECT-OUT-HAS
   S\" \"caller\":\"GDBPH:PHASE\"" s" json edge does not name the caller" GE-EXPECT-OUT-HAS
   GT-OUT$ s" attributed" GDB-FIELD 1 < if
      s" json header does not count the words it attributed" GE-FAIL
   then
   \ An inclusive count above the sample total would say a word ran longer than
   \ the program did. The conservative walk can see one word twice in a sample,
   \ so the handler stamps each record with the sample serial and counts it once.
   GT-OUT$ S\" \"incl\":" GDB-FIELD  GT-OUT$ GDB-SAMPLES > if
      s" an inclusive count is greater than the sample total" GE-FAIL
   then
   s" PASS: prof-json carries every attributed word and every caller edge" type cr
   s" PASS: no inclusive count passes the sample total" type cr ;

\ A word counted during the phase and retired before the report loses its index
\ entry: the sync rebuilds the index from the dictionary as it then stands. The
\ header sums records, not index entries; summing entries lost those samples
\ (397 of 92,013 on a self-build).
: GDB-PROFILER-RETIRED ( -- )
   GE-HB-RESET
   GDB-SRC-PROF
   s" : GDBRET-BUSY ( -- ) 80000000 begin 1- dup dup * drop dup 0= until drop ;" GE-SRC-LINE
   s" 0 prof-on GDBRET-BUSY prof-off" GE-SRC-LINE
   s" undefine GDBRET-BUSY" GE-SRC-LINE
   s" prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler retired word" GE-EXPECT-OK
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ GDB-SAMPLES 0 <= if
      s" profiler retired-word case collected no sample" GE-FAIL
   then
   s" PASS: a word retired before the report keeps its samples in the total" type cr ;

\ The profiler's surface: package-qualified rows, the caller
\ under each row, a stop that keeps the counters, a reset that clears them, and
\ the same walk as JSON.

: GDB-PROFILER-QUAL ( -- )
   GE-HB-RESET
   GDB-PROF-PKG-SRC
   s" 0 prof-on GDBPKG:OUTER drop prof-off prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler qualified rows" GE-EXPECT-OK
   s" GDBPKG:BUSY" s" profiler row is not package-qualified" GE-EXPECT-OUT-HAS
   s" GDBPKG:OUTER" s" profiler caller row is not package-qualified" GE-EXPECT-OUT-HAS
   s" <- " s" profiler printed no caller line" GE-EXPECT-OUT-HAS
   GT-OUT$ -1 GDB-ACCOUNT
   GT-OUT$ GDB-SAMPLES 0 <= if
      s" profiler collected no sample for the qualified-row case" GE-FAIL
   then
   s" PASS: profiler rows and callers carry the package-qualified spelling" type cr ;

: GDB-PROFILER-OFF ( -- )   \ prof-off stops the clock and keeps the counters
   GE-HB-RESET
   GDB-PROF-PKG-SRC
   s" 0 prof-on GDBPKG:OUTER drop prof-off prof-report GDBPKG:OUTER drop prof-report prof-reset prof-report" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler stop and reset" GE-EXPECT-OK
   GT-OUT$ GDB-SAMPLES {: first:n :}
   GT-OUT$ s" profiler samples" GDB-AFTER {: rest:str :}
   rest GDB-SAMPLES {: second:n :}
   rest s" profiler samples" GDB-AFTER GDB-SAMPLES {: third:n :}
   first 0 <= if s" profiler stop case collected no sample" GE-FAIL then
   first second <> if
      s" prof-off did not stop sampling: the second report moved" GE-FAIL
   then
   third 0 <> if s" prof-reset left samples behind" GE-FAIL then
   s" PASS: prof-off stops sampling, keeps the counters, prof-reset clears them" type cr ;

\ A word may be named with a quote and a backslash, which the report escapes.
: GDB-ROW-NAMED? ( bool JSON:value -- bool )
   s" word" JSON:GET  S\" GDB-A\"B\\C" JSON:STRING=  or ;

: GDB-NAME-INTACT ( -- )
   false  GT-OUT$ JSON:PARSE s" rows" JSON:GET
   [: GDB-ROW-NAMED? ;] JSON:EACH 0= if
      s" profiler json lost a name's quote or backslash" GE-FAIL
   then ;

: GDB-PROFILER-JSON ( -- )
   GE-HB-RESET
   GDB-PROF-PKG-SRC
   S\" : GDB-A\"B\\C ( -- ) 80000000 begin 1- dup 0= until drop ;" GE-SRC-LINE
   S\" 0 prof-on GDBPKG:OUTER drop GDB-A\"B\\C prof-off prof-json" GE-SRC-LINE
   GDB-PROF-RUN
   s" profiler json report" GE-EXPECT-OK
   S\" {\"samples\":" s" profiler json has no samples field" GE-EXPECT-OUT-HAS
   S\" \"word\":\"GDBPKG:BUSY\"" s" profiler json row is not qualified" GE-EXPECT-OUT-HAS
   S\" ,\"edges\":[" s" profiler json has no edge array" GE-EXPECT-OUT-HAS
   [: GDB-NAME-INTACT ;] catch 0<> if
      s" profiler json does not parse" GE-FAIL
   then
   s" PASS: profiler json reports the same walk as the text report" type cr
   s" PASS: profiler json escapes a quote and a backslash in a name" type cr ;

: GDB-CODE-DUMP ( -- )
   GE-HB-RESET
   [: s" : CODE-DUMP-SMOKE ( -- i64 ) 7 ;" LOAD-PROGRAM
      s" CODE-DUMP-SMOKE" FIND-XT DECODE ;] GE-CAPTURE-ACTION
   s" code-dump direct core" GE-EXPECT-OK
   s" mov" s" code-dump decodes a real move" GE-EXPECT-OUT-HAS
   s" ret" s" code-dump direct core output" GE-EXPECT-OUT-HAS
   s" PASS: code-dump direct core" type cr ;

\ An engine-text target can share a page with patch32 itself: opening that
\ page RW removes execute permission from the patcher's next instruction.
\ Rejection must precede both the patch and publication of a breakpoint slot, so
\ BP. lists the one valid breakpoint after the rejected arm and after a BP- of
\ an xt with none, and nothing once that one is removed. The child prints
\ VALID's xt first; BP.'s line starts with it.
\ atomic-cas is a primitive, whose tick is an opaque xt no typed slot admits, so
\ the child stores it through a TRUSTED setter.
: GDB-BREAKPOINT-REJECTION ( -- )
   GE-HB-RESET GE-SRC-RESET
   s" require src/habu/code-bytes.f" GE-SRC-LINE
   s" require src/habu/debug.f" GE-SRC-LINE
   s" package GDBBP private" GE-SRC-LINE
   s" : VALID ( n -- n ) 1+ ; TYPED-VARIABLE VALID-XT [ n -- n ] ' VALID VALID-XT !" GE-SRC-LINE
   s" TYPED-VARIABLE TARGET-XT [ n n ^n -- n ] TRUSTED: TARGET-SET ( -- ) ['] atomic-cas TARGET-XT ! ; TARGET-SET" GE-SRC-LINE
   s" TYPED-VARIABLE NONE-XT [ n -- n ]" GE-SRC-LINE
   s" CAST: TARGET>ADDR ( [ n n ^n -- n ] -- n )" GE-SRC-LINE
   s" CAST: VALID>ADDR ( [ n -- n ] -- n )" GE-SRC-LINE
   s" : HEXOUT ( n -- ) 16 0 ?do dup 60 i 4 * - rshift 15 and dup 10 < if 48 + else 87 + then emit loop drop cr ;" GE-SRC-LINE
   s" create SAVED-CODE 16 allot" GE-SRC-LINE
   s" : SUBJECT ( -- ^u8 ) TARGET-XT @ TARGET>ADDR 16 CODE-BYTES:AT str> drop ;" GE-SRC-LINE
   s" : ARM ( -- ) TARGET-XT @ DEBUG:BP+ ;" GE-SRC-LINE
   s" : CHECK ( -- ) VALID-XT @ VALID>ADDR HEXOUT VALID-XT @ DEBUG:BP+ SUBJECT SAVED-CODE 16 BYTE-COPY DEBUG:BP." GE-SRC-LINE
   s" ['] ARM catch . DEBUG:BP." GE-SRC-LINE
   s" SUBJECT 16 >str SAVED-CODE 16 >str STR:= if 1 else 0 then . NONE-XT @ DEBUG:BP- DEBUG:BP." GE-SRC-LINE
   s" VALID-XT @ DEBUG:BP- DEBUG:BP. ; CHECK ;package" GE-SRC-LINE
   s" unsupported breakpoint target" GE-HB-RUN-STDIN
   GT-OUT$ GDB-LINE$ {: xt:str :}
   GT-OUT$ {: out:str :}
   out STR:DATA xt STR:LEN 1 + +  out STR:LEN xt STR:LEN 1 + - 0 max  >str GDB-LINE$
   {: at:str :}
   at xt STR:STARTS-WITH? 0= if s" BP. lists the breakpoint's word by its xt" GE-FAIL then
   SB-RESET
   xt SB-APPEND S\" \n" SB-APPEND
   at SB-APPEND S\" \n-9300\n" SB-APPEND
   at SB-APPEND S\" \n1\n" SB-APPEND
   at SB-APPEND S\" \n" SB-APPEND
   SB$ s" named breakpoint rejection preserves the listing and code" GE-EXPECT-OUT
   s" PASS: unsupported breakpoint rejects before changing slots or code" type cr ;

\ The debugger's names live in package DEBUG, so a program defines its own FIND
\ and STEP beside the baked debugger.
: GDB-DEBUG-NAMES ( -- )
   GE-HB-RESET GE-SRC-RESET
   S\" : FIND ( ^u8 -- n ) drop 0 ; : STEP ( -- ) ; s\" ok\" type" GE-SRC-LINE
   GDB-PROF-RUN
   s" a program defines FIND and STEP" GE-EXPECT-OK
   s" ok" s" FIND and STEP beside the baked debugger" GE-EXPECT-OUT
   s" PASS: a program defines FIND and STEP beside the baked debugger" type cr ;

\ A baked package is sealed: no source reopens DEBUG.
: GDB-DEBUG-SEALED ( -- )
   GE-HB-RESET GE-SRC-RESET
   s" package DEBUG ;package" GE-SRC-LINE
   GDB-PROF-RUN
   70 s" reopening package DEBUG exits 70" GE-EXPECT-RC
   s" error[E-SEALED-PACKAGE]: `DEBUG` would change a sealed package" s" reopening package DEBUG names it sealed" GE-EXPECT-ERR-HAS
   s" PASS: the baked package DEBUG is sealed" type cr ;

\ SUBJECT is marked `keep-call`, as LEAF is, so it is no copy word: its
\ mentions call it and the trap at its entry fires.
: GDB-BREAKPOINT-NATIVE ( -- )
   GE-HB-RESET GE-SRC-RESET
   s" require src/habu/debug.f" GE-SRC-LINE
   s" package GDBNBP" GE-SRC-LINE
   s" : SUBJECT ( n -- n ) 3 + ; keep-call ' SUBJECT DEBUG:BP+ 4 SUBJECT . 5 SUBJECT . ;package" GE-SRC-LINE
   s" native breakpoint resumes" GE-HB-RUN-STDIN
   S\" 7\n8\n" s" native target resumes and runs again" GE-EXPECT-OUT
   s" habu-bp:" s" native breakpoint was hit" GE-EXPECT-ERR-HAS
   s" PASS: a native breakpoint resumes its target" type cr ;

\ Nine watch cells, holding $101 to $109, outgrow every table size up to
\ eight: the trap prints each cell's value.
: GDB-WATCH-GROWS ( -- )
   GE-HB-RESET GE-SRC-RESET
   s" require src/habu/debug.f" GE-SRC-LINE
   s" package GDBWG" GE-SRC-LINE
   s" 9 TYPED-BUFFER WS n" GE-SRC-LINE
   s" : WATCH-ALL ( -- ) 9 0 ?do 257 i + i WS ! i WS DEBUG:BPW+ loop ;" GE-SRC-LINE
   s" : SUBJECT ( n -- n ) 3 + ; keep-call WATCH-ALL ' SUBJECT DEBUG:BP+ 4 SUBJECT . ;package" GE-SRC-LINE
   s" nine watch cells" GE-HB-RUN-STDIN
   S\" 7\n" s" the watched word runs" GE-EXPECT-OUT
   9 0 ?do
      SB-RESET s" 000000000000010" SB-APPEND  [char] 1 i + SB-APPEND-C
      SB$ s" the trap prints every watched value" GE-EXPECT-ERR-HAS
   loop
   s" PASS: the watch table grows past eight cells" type cr ;

\ Whichever thread watches second, the task or the main thread, starts with no
\ table while the other thread's holds a watch.
: GDB-WATCH-TASK ( str -- ) {: order:str :}
   GE-HB-RESET GE-SRC-RESET
   s" require src/habu/debug.f" GE-SRC-LINE
   s" require src/lib/task.f" GE-SRC-LINE
   s" package GDBWT" GE-SRC-LINE
   s" 2 TYPED-BUFFER WS n" GE-SRC-LINE
   s" TASK:MIN-STACK TASK:TASK GDB-WORKER" GE-SRC-LINE
   S\" : MAIN-WATCH ( -- ) 0 WS DEBUG:BPW+ s\" main watch added\" type cr ;" GE-SRC-LINE
   S\" : TASK-WATCH ( -- ) 1 WS DEBUG:BPW+ s\" task watch added\" type cr 0 TASK:RETURN ;" GE-SRC-LINE
   S\" : GDB-JOIN ( -- ) GDB-WORKER TASK:JOIN MATCH result ok OF drop ENDOF err OF drop s\" task failed\" 78 die ENDOF ;MATCH ;" GE-SRC-LINE
   s" : TASK-RUN ( -- ) ['] TASK-WATCH GDB-WORKER TASK:ACTIVATE GDB-JOIN ;" GE-SRC-LINE
   order GE-SRC-LINE
   s" a task's watch" GE-HB-RUN-STDIN ;

: GDB-WATCH-TASKS ( -- )
   s" MAIN-WATCH TASK-RUN ;package" GDB-WATCH-TASK
   S\" main watch added\ntask watch added\n" s" main then task each add a watch" GE-EXPECT-OUT
   s" TASK-RUN MAIN-WATCH ;package" GDB-WATCH-TASK
   S\" task watch added\nmain watch added\n" s" task then main each add a watch" GE-EXPECT-OUT
   s" PASS: each thread's first watch takes its own table" type cr ;

: GDB-RUN ( -- )
   s" hb-gate-debug" GT-START
   GDB-PROFILER
   GDB-PROFILER-FOREIGN
   GDB-PROFILER-FFI-CHAIN
   GDB-PROFILER-TASK
   GDB-PROFILER-TASK-FINALLY
   GDB-PROFILER-OWNER
   GDB-PROFILER-CLOCK
   GDB-PROFILER-CLOCK-CALLER
   GDB-PROFILER-LIMIT1
   GDB-PROFILER-EXACT-ALL
   GDB-PROFILER-QUAL
   GDB-PROFILER-OFF
   GDB-PROFILER-JSON
   GDB-PROFILER-DEFER
   GDB-PROFILER-RATE
   GDB-PROFILER-SLOW
   GDB-PROFILER-RESETS
   GDB-PROFILER-RATE-REJECTED
   GDB-PROFILER-INCLUSIVE
   GDB-PROFILER-ROW
   GDB-PROFILER-JSON-ALL
   GDB-PROFILER-RETIRED
   GDB-CODE-DUMP
   GDB-BREAKPOINT-REJECTION
   GDB-DEBUG-NAMES
   GDB-DEBUG-SEALED
   GDB-BREAKPOINT-NATIVE
   GDB-WATCH-GROWS
   GDB-WATCH-TASKS
   GT-CLEANUP
   s" PASS: native profiler/debug tests" type cr ;

;using
