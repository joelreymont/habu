\ process-env-test.f - focused tests for src/lib/process-env.f.
\ Run: bin/hb --load src/lib/process-env-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/spawn.f
require src/lib/test/ending.f
require src/lib/test/guard-page.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process-env.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f
require src/lib/reason.f
require src/lib/time.f

$8000 constant PET-CAP
$20000 constant PET-EARLY-IN-CAP
$32 constant PET-SHORT-TIMEOUT-MS
$2 constant PET-ENOENT
$258 constant PET-BIG-N
$9 constant PET-BIG-PREFIX-U             \ "HABU_BIG_"
$C constant PET-BIG-NAME-U               \ prefix plus three digits

create PET-BIG-NAME PET-BIG-NAME-U allot
create PET-OUT PET-CAP allot
create PET-ERR PET-CAP allot
create PET-LONG-PATH PATH-CAP 5 + allot     \ an entry past PATH-CAP, then `bin`
create PET-PATH PATH-CAP allot
create PET-ROOT PATH-CAP allot
variable PET-ROOT-U
create PET-DIRS PATH-CAP 2 * 1+ allot     \ a PATH value of two directories
create PET-CMD PATH-CAP allot
create PET-EARLY-IN PET-EARLY-IN-CAP allot
variable PET-I
variable PET-START-NS

PTR-VARIABLE PET-HOME
variable PET-HOME-U
PTR-VARIABLE PET-GETENV-PATH-PTR
variable PET-GETENV-PATH-U
TASK:MIN-STACK TASK:TASK PET-ENV-READER-A
TASK:MIN-STACK TASK:TASK PET-ENV-READER-B
TASK:SEMAPHORE PET-ENV-START
100000 constant PET-ENV-ROUNDS

: PET-RESET ( -- )
   PROC-ARGV-RESET
   PROC-ENV-RESET
   PROC-ENV-DEFAULT-RESET ;

: PET-EARLY-IN! ( -- )
   0 PET-I !
   begin PET-I @ PET-EARLY-IN-CAP < while
      $61 PET-EARLY-IN PET-I @ + c!
      PET-I @ 1+ PET-I !
   repeat ;

: PET-U-TYPE ( n -- ) {: n:n :}
   n 0 < if E-STR-BOUNDS throw then
   n 10 >= if n 10 / RECURSE then
   n 10 mod STR:ZERO + emit ;

: PET-CAPTURE>N ( result<pcap:captured,pcap:failed> -- n n n )   \ outn errn code (0 on clean exit)
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE  {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

: PET-FIND>N ( option<n> -- n bool )
   MATCH option
     none OF 0 0 0= 0= ENDOF
     some OF 0 0= ENDOF
   ;MATCH ;

: PET-ENV+ ( str str -- )
   {: name:str val:str :}
   name val PROC-ENV+ ;

: PET-CAPTURE ( str ^u8 n ^u8 n n -- n n n )
   {: path:str out:^ outcap err:^ errcap timeout :}
   path out outcap >LEN err errcap >LEN timeout >MS RUN-ARGV-ENV-CAPTURE
   PET-CAPTURE>N ;

: PET-OUTCOME ( str ^u8 n ^u8 n n -- len len PROCESS:ending )
   {: path:str out:^ outcap err:^ errcap timeout :}
   path out outcap >LEN err errcap >LEN timeout >MS
   RUN-ARGV-ENV-CAPTURE-OUTCOME ;

: PET-STDIN-CAPTURE ( str str ^u8 n ^u8 n n -- n n n )
   {: path:str in:str out:^ outcap err:^ errcap timeout :}
   path in out outcap >LEN err errcap >LEN timeout >MS
   RUN-ARGV-ENV-STDIN-CAPTURE PET-CAPTURE>N ;

: PET-STDIN-OUTCOME ( str str ^u8 n ^u8 n n -- len len PROCESS:ending )
   {: path:str in:str out:^ outcap err:^ errcap timeout :}
   path in out outcap >LEN err errcap >LEN timeout >MS
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME ;

: PET-FIND-IN-PATH ( str str ^u8 -- n bool )
   {: cmd:str path:str dst:^ :}
   cmd path dst FIND-EXECUTABLE-IN-PATH
   PET-FIND>N ;

: PET-RESOLVE ( str ^u8 -- n )
   {: cmd:str dst:^ :}
   cmd dst RESOLVE-EXECUTABLE ;

: PET-SB-N ( n -- ) {: v:n :}
   v 0 < if E-STR-BOUNDS throw then
   v 10 >= if v 10 / RECURSE then
   v 10 mod STR:ZERO + SB-APPEND-C ;

\ HABU_BIG_001 .. HABU_BIG_600: fixed width, so the child can count them by
\ prefix and the parent never has to parse the name back.
: PET-BIG-NAME$ ( n -- str ) {: i:n :}
   s" HABU_BIG_" {: prefix:str :}
   prefix STR:DATA PET-BIG-NAME prefix STR:LEN BYTE-COPY
   i 100 / STR:ZERO + PET-BIG-NAME PET-BIG-PREFIX-U + c!
   i 100 mod 10 / STR:ZERO + PET-BIG-NAME PET-BIG-PREFIX-U 1 + + c!
   i 10 mod STR:ZERO + PET-BIG-NAME PET-BIG-PREFIX-U 2 + + c!
   PET-BIG-NAME PET-BIG-NAME-U >str ;

: PET-ENV-CMD$ ( -- str )
   s" /usr/bin/env" ;

: PET-ALPHA-LINE$ ( -- str )
   SB-RESET
   s" HABU_PROC_ENV_TEST=alpha" SB-APPEND
   $0A SB-APPEND-C
   SB$ ;

: PET-CASE ( str [ -- ] -- ) {: label:str q :}
   T-FAILURES {: before:n :}
   label T-LABEL
   mono-ns PET-START-NS !
   q execute
   T-FAILURES before = if s" PASS: " else s" FAIL: " then type label type
   s"  (" type mono-ns PET-START-NS @ - TIME:NS-PER-MS / PET-U-TYPE s" ms)" type cr ;

: PET-RUN-ENV-CHILD ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" alpha" PET-ENV+
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str PET-ALPHA-LINE$ T$=
   PROC-ARGV-N @ 0 T=
   PROC-ENV-N @ 0 T= ;

: PET-RUN-EMPTY-ENV-CHILD ( -- )
   PET-RESET
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= 0 T= ;

: PET-HAS-ENV-LINE-BODY
   ( str str str n ^u8 NUM:alloc-byte-len -- bool )
   drop
   {: out:str name:str val:str lineu:n expected:^ :}
   $0A expected c!
   name STR:DATA expected 1+ name STR:LEN BYTE-COPY
   $3D expected name STR:LEN 1+ + c!
   val STR:DATA expected name STR:LEN 2 + + val STR:LEN BYTE-COPY
   $0A expected lineu + c!
   out expected 1+ lineu >str STR:STARTS-WITH?
   out expected lineu 1+ >str STR:CONTAINS? or ;

: PET-HAS-ENV-LINE? ( str str str -- bool )
   {: out:str name:str val:str :}
   name STR:LEN val STR:LEN + 2 + {: lineu:n :}
   out name val lineu
   lineu 1+ MEM:BYTES-ALLOC-LEN [: PET-HAS-ENV-LINE-BODY ;] MEM:WITH-BYTES ;

: PET-EXPECT-INHERITED ( n str -- ) {: outu:n name:str :}
   name GETENV {: val:str :}
   val STR:LEN 0= if exit then
   PET-OUT outu >str name val PET-HAS-ENV-LINE? TTRUE ;

: PET-ENV-LINE-BOUNDARIES ( -- )
   S\" HOME=alpha\nPATH=beta\n" s" HOME" s" alpha" PET-HAS-ENV-LINE? TTRUE
   S\" X=1\nHOME=alpha\nY=2\n" s" HOME" s" alpha" PET-HAS-ENV-LINE? TTRUE
   S\" SOME_HOME=alpha\n" s" HOME" s" alpha" PET-HAS-ENV-LINE? TFALSE
   S\" OTHER=HOME=alpha\n" s" HOME" s" alpha" PET-HAS-ENV-LINE? TFALSE
   S\" HOME=prefix-alpha\n" s" HOME" s" alpha" PET-HAS-ENV-LINE? TFALSE ;

: PET-GETENV-CHECK ( str str -- n )
   {: name:str expected:str :}
   PET-ENV-ROUNDS 0 ?do
      name GETENV expected STR:= 0= if unloop 0 exit then
   loop
   1 ;

: PET-GETENV-HOME ( -- )
   PET-ENV-START TASK:WAIT-SEM
   s" HOME" PET-HOME @ PET-HOME-U @ >str PET-GETENV-CHECK TASK:RETURN ;

: PET-GETENV-PATH ( -- )
   PET-ENV-START TASK:WAIT-SEM
   s" PATH" PET-GETENV-PATH-PTR @ PET-GETENV-PATH-U @ >str PET-GETENV-CHECK TASK:RETURN ;

: PET-GETENV-JOIN ( result<n,n> -- )
   MATCH result
     ok OF 1 T= ENDOF
     err OF 0 T= ENDOF
   ;MATCH ;

: PET-GETENV-CONCURRENT ( -- )
   s" HOME" GETENV {: home:str :}
   home STR:LEN PET-HOME-U !  home STR:DATA PET-HOME !
   s" PATH" GETENV {: path:str :}
   path STR:LEN PET-GETENV-PATH-U !  path STR:DATA PET-GETENV-PATH-PTR !
   PET-HOME-U @ 0 > TTRUE
   PET-GETENV-PATH-U @ 0 > TTRUE
   0 PET-ENV-START TASK:SEMAPHORE-INIT
   ['] PET-GETENV-HOME PET-ENV-READER-A TASK:ACTIVATE
   ['] PET-GETENV-PATH PET-ENV-READER-B TASK:ACTIVATE
   PET-ENV-START TASK:SIGNAL-SEM PET-ENV-START TASK:SIGNAL-SEM
   PET-ENV-READER-A TASK:JOIN PET-GETENV-JOIN
   PET-ENV-READER-B TASK:JOIN PET-GETENV-JOIN
   PET-ENV-START TASK:SEMAPHORE-DESTROY ;

: PET-INHERIT-ENV-OUT ( n -- ) {: outu:n :}
   PET-OUT outu >str PET-ALPHA-LINE$ STR:CONTAINS? TTRUE
   outu s" HOME" PET-EXPECT-INHERITED
   outu s" PATH" PET-EXPECT-INHERITED ;

: PET-RUN-INHERIT-ENV-CHILD ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" alpha" PET-ENV+
   PROC-ENV-INHERIT-MISSING
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   outu PET-INHERIT-ENV-OUT ;

: PET-DEFAULT-ENV-CHILD ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" alpha" PROC-ENV-DEFAULT+
   PROC-ENV-INHERIT-MISSING
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   outu PET-INHERIT-ENV-OUT ;

: PET-DEFAULT-LOOKUP ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" alpha" PROC-ENV-DEFAULT+
   s" HABU_PROC_ENV_TEST" PROC-ENV-DEFAULT$? TTRUE
   s" alpha" T$=
   s" HABU_PROC_ENV_MISSING" PROC-ENV-DEFAULT$? TFALSE
   drop ;

: PET-EXPLICIT-BEATS-DEFAULT ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" wrong" PROC-ENV-DEFAULT+
   s" HABU_PROC_ENV_TEST" s" alpha" PET-ENV+
   PROC-ENV-INHERIT-MISSING
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str s" HABU_PROC_ENV_TEST=wrong" STR:CONTAINS? TFALSE
   outu PET-INHERIT-ENV-OUT ;

\ PROC-ENV-SET replaces an existing entry in place and appends an absent name;
\ PROC-ENV+ appends and never deduplicates.
: PET-SET-REPLACES ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" wrong" PET-ENV+
   PROC-ENV-N @ COUNT>N 1 T=
   s" HABU_PROC_ENV_TEST" s" alpha" PROC-ENV-SET
   PROC-ENV-N @ COUNT>N 1 T=
   PROC-ENV-INHERIT-MISSING
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str s" HABU_PROC_ENV_TEST=wrong" STR:CONTAINS? TFALSE
   outu PET-INHERIT-ENV-OUT ;

: PET-SET-APPENDS-NEW ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" alpha" PROC-ENV-SET
   PROC-ENV-N @ COUNT>N 1 T=
   PROC-ENV-INHERIT-MISSING
   PET-ENV-CMD$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   outu PET-INHERIT-ENV-OUT ;

: PET-APPEND-KEEPS-DUP ( -- )
   PET-RESET
   s" HABU_PROC_ENV_TEST" s" wrong" PET-ENV+
   s" HABU_PROC_ENV_TEST" s" alpha" PET-ENV+
   PROC-ENV-N @ COUNT>N 2 T= ;

: PET-RUN-ENV-OUTCOME-FALSE ( -- )
   PET-RESET
   s" /usr/bin/false" PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-OUTCOME
   {: outu:len erru:len oc :}
   s" /usr/bin/false" PET-OUT outu LEN>N >str PET-ERR erru LEN>N >str oc 1 T-ENDING-EXITED=
   erru LEN>N 0 T= outu LEN>N 0 T= ;

: PET-RUN-ARGV-ENV-CAPTURE-RESULT ( -- )
   PET-RESET
   s" /usr/bin/true" PET-OUT PET-CAP >LEN PET-ERR PET-CAP >LEN PROCESS:WAIT-FOREVER RUN-ARGV-ENV-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N 0 T=  e LEN>N 0 T= ENDOF
     err OF PCAP-FAILED:UNMAKE 2drop drop 1 0 T= ENDOF
   ;MATCH
   PET-RESET
   s" /usr/bin/false" PET-OUT PET-CAP >LEN PET-ERR PET-CAP >LEN PROCESS:WAIT-FOREVER RUN-ARGV-ENV-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE 2drop 1 0 T= ENDOF
     err OF PCAP-FAILED:UNMAKE {: o:len e:len c:rc :} o LEN>N 0 T=  e LEN>N 0 T=  c RC>N 1 T= ENDOF
   ;MATCH ;

: PET-STAGE-STALE ( -- )
   s" stale" PROC-ARGV+
   s" HABU_PROC_ENV_STALE" s" 1" PET-ENV+ ;

: PET-ECHO-FRESH ( -- )
   PROC-ENV-N @ COUNT>N 0 T=
   s" fresh" PROC-ARGV+
   s" /bin/echo" PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str s\" fresh\n" T$= ;

: PET-REJECTED-RESETS ( -- )
   PET-RESET PET-STAGE-STALE
   [: s" " -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-ENV-IO drop ;]
   E-PROC-OUTPUT TTHROWSQ
   PET-ECHO-FRESH
   PET-STAGE-STALE
   [: s" " PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
      drop drop drop ;]
   E-PROC-OUTPUT TTHROWSQ
   PET-ECHO-FRESH ;

: PET-RUN-ENV-OUTCOME-TIMEOUT ( -- )
   PET-RESET
   s" 5"  PROC-ARGV+
   s" /bin/sleep" PET-OUT PET-CAP PET-ERR PET-CAP PET-SHORT-TIMEOUT-MS PET-OUTCOME
   T-ENDING-TIMEOUT LEN>N 0 T= LEN>N 0 T= ;

: PET-RUN-ENV-STDIN-OUTCOME ( -- )
   PET-RESET
   s" /bin/cat" s" env-stdin" PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-STDIN-OUTCOME
   {: outu:len erru:len oc :}
   s" /bin/cat" PET-OUT outu LEN>N >str PET-ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   erru LEN>N 0 T= outu LEN>N 9 T=
   PET-OUT 9 >str s" env-stdin" T$= ;

: PET-RUN-ENV-STDIN-FALSE-LARGE ( -- )
   PET-RESET
   PET-EARLY-IN!
   s" /usr/bin/false" PET-EARLY-IN PET-EARLY-IN-CAP >str
   PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-STDIN-CAPTURE
   1 T= 0 T= 0 T= ;

: PET-RUN-ENV-STDIN-OUTCOME-FALSE-LARGE ( -- )
   PET-RESET
   PET-EARLY-IN!
   s" /usr/bin/false" PET-EARLY-IN PET-EARLY-IN-CAP >str
   PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-STDIN-OUTCOME
   {: outu:len erru:len oc :}
   s" /usr/bin/false" PET-OUT outu LEN>N >str PET-ERR erru LEN>N >str oc 1 T-ENDING-EXITED=
   erru LEN>N 0 T= outu LEN>N 0 T= ;

: PET-RUN-ENV-STDIN-OUTCOME-TIMEOUT ( -- )
   PET-RESET
   s" 5"  PROC-ARGV+
   s" /bin/sleep" s" " PET-OUT PET-CAP PET-ERR PET-CAP PET-SHORT-TIMEOUT-MS PET-STDIN-OUTCOME
   T-ENDING-TIMEOUT LEN>N 0 T= LEN>N 0 T= ;

package PET-GROW-BOTH

DYNAMIC-BUFFER OUT u8
DYNAMIC-BUFFER ERR u8

: OUT-ROOM ( n -- ^u8 )
   OUT-RESERVE 0 OUT ;

: ERR-ROOM ( n -- ^u8 )
   ERR-RESERVE 0 ERR ;

: SHELL ( str -- )
   PET-RESET
   s" -c" PROC-ARGV+
   PROC-ARGV+ ;

: CAPTURE ( str [ n -- ^u8 ] [ n -- ^u8 ] ms -- len len PROCESS:ending )
   {: in:str out err timeout :}
   s" /bin/sh" in out err timeout
   RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME ;

\ The deadline starts once both pipes hold bytes: a host may start sh late.
: CAPTURE-WRITTEN ( str [ n -- ^u8 ] [ n -- ^u8 ] ms -- len len PROCESS:ending )
   {: in:str out err timeout :}
   [: s" /bin/sh" PROC-ARGV-PREPARE PROC-ENV-PREPARE
      PROCESS:WAIT-FOREVER PROCESS:STDIN-CAPTURE-BEGIN
      PROC-SPAWN-ARGV-ENV-STDIN-CAPTURE ;]
   [: PROC-ARGV-ENV-RESET ;] finally
   PROCESS:OUT-R @ >FD -1 >MS PROCESS:POLL-IN COUNT>N 1 T=
   PROCESS:ERR-R @ >FD -1 >MS PROCESS:POLL-IN COUNT>N 1 T=
   timeout PROCESS:CAPTURE-DEADLINE!
   in out err PROCESS:RUN-STDIN-GROWING-BOTH-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING ;

\ Failures to distinguish: either pipe truncated or mixed with the other,
\ stdin stalled behind full output pipes, partial output lost on a deadline,
\ and a throwing sink leaving its child or descriptors alive. The tee child
\ copies 128 KiB stdin to both pipes, then gives each pipe a distinct tail and
\ exits nonzero, so complete output must survive unsuccessful children too.
: LARGE ( -- )
   PET-EARLY-IN!
   s" /usr/bin/tee /dev/stderr; printf out; printf err >&2; exit 7" SHELL
   PET-EARLY-IN PET-EARLY-IN-CAP >str [: OUT-ROOM ;] [: ERR-ROOM ;]
   PROCESS:WAIT-FOREVER CAPTURE {: outu:len erru:len oc :}
   oc PROCESS:ENDING>RC RC>N 7 T=
   outu LEN>N PET-EARLY-IN-CAP 3 + T=
   erru LEN>N PET-EARLY-IN-CAP 3 + T=
   0 OUT PET-EARLY-IN-CAP >str PET-EARLY-IN PET-EARLY-IN-CAP >str T$=
   0 ERR PET-EARLY-IN-CAP >str PET-EARLY-IN PET-EARLY-IN-CAP >str T$=
   PET-EARLY-IN-CAP OUT 3 >str s" out" T$=
   PET-EARLY-IN-CAP ERR 3 >str s" err" T$= ;

: TIMEOUT ( -- )
   s" printf before-out; printf before-err >&2; exec /bin/sleep 5" SHELL
   s" " [: OUT-ROOM ;] [: ERR-ROOM ;] 300 >MS CAPTURE-WRITTEN
   T-ENDING-TIMEOUT LEN>N 10 T= LEN>N 10 T=
   0 OUT 10 >str s" before-out" T$=
   0 ERR 10 >str s" before-err" T$= ;

\ The child closes its pipes and lives on, so the reap after EOF waits on a
\ running child with no deadline (PROCESS:REAP-CAPTURE-BOUNDED).
: NO-DEADLINE ( -- )
   s" printf out; printf err >&2; exec >&- 2>&-; exec /bin/sleep 0.2" SHELL
   s" " [: OUT-ROOM ;] [: ERR-ROOM ;] PROCESS:WAIT-FOREVER CAPTURE
   PROCESS:ENDING>RC RC>N 0 T= LEN>N 3 T= LEN>N 3 T= ;

\ Each sink yields while the child fills the other pipe. Readiness therefore
\ continues past the deadline: poll(0) alone cannot end this capture.
: BUSY-TIMEOUT ( -- )
   s" /usr/bin/yes before-out & exec /usr/bin/yes before-err >&2" SHELL
   s" "
   [: OUT-ROOM 10 >MS TASK:SLEEP ;]
   [: ERR-ROOM 10 >MS TASK:SLEEP ;] 300 >MS CAPTURE-WRITTEN
   {: outu:len erru:len oc :}
   oc T-ENDING-TIMEOUT
   outu LEN>N 10 > TTRUE erru LEN>N 10 > TTRUE
   0 OUT 10 >str s" before-out" T$=
   0 ERR 10 >str s" before-err" T$= ;

: REJECT ( n -- ^u8 )
   drop E-STR-CAPACITY throw ;

: SINK-FAILS ( [ n -- ^u8 ] [ n -- ^u8 ] -- )
   {: out err :}
   s" printf out; printf err >&2; exec /bin/sleep 5" SHELL
   s" " out err PROCESS:WAIT-FOREVER CAPTURE
   drop 2drop ;

: CLEANED ( -- )
   PROCESS:PID @ PROCESS:NO-PID T=
   PROCESS:CAPTURE-DONE? TTRUE
   PROCESS:IN-W @ PROCESS:NO-FD T= ;

public
: RUN ( -- )
   LARGE
   TIMEOUT
   NO-DEADLINE
   BUSY-TIMEOUT
   CLEANED
   [: [: REJECT ;] [: ERR-ROOM ;] SINK-FAILS ;] E-STR-CAPACITY TTHROWSQ
   CLEANED
   [: [: OUT-ROOM ;] [: REJECT ;] SINK-FAILS ;] E-STR-CAPACITY TTHROWSQ
   CLEANED
   OUT-RELEASE ERR-RELEASE ;

;package

: PET-SPAWN-MISSING-RUN ( -- )
   s" /no/such/habu-process-env-test" -1 >FD -1 >FD -1 >FD
   PROC-SPAWN-ARGV-ENV-IO drop ;

: PET-SPAWN-MISSING ( -- )
   PET-RESET
   [: PET-SPAWN-MISSING-RUN ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code E-PROC-SPAWN T=
   PROCESS:ERRNO PET-ENOENT T=
   t s" cannot start `/no/such/habu-process-env-test`" STR:STARTS-WITH? TTRUE ;

: PET-SPAWN-TRUE-ONE ( -- )
   PET-RESET
   s" /usr/bin/true" -1 >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-ENV-IO {: pid:pid :}
   pid PID>N 0 > TTRUE
   pid PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T= ;

: PET-SPAWN-TRUE ( -- )
   0 begin dup 16 < while
      PET-SPAWN-TRUE-ONE
      1+
   repeat drop ;

\ A 600-variable environment exceeds any fixed table: the table is sized from
\ the parent's own envp.
: PET-BIG-ENV-BUILD ( -- )
   PET-RESET
   0 PET-I !
   begin PET-I @ PET-BIG-N < while
      PET-I @ 1 + PET-BIG-NAME$ s" 1" PET-ENV+
      PET-I @ 1 + PET-I !
   repeat
   PROC-ENV-INHERIT-MISSING ;

: PET-BIG-EXPECT$ ( -- str )
   SB-RESET
   s" big-env-child " SB-APPEND
   PET-BIG-N PET-SB-N
   s"  " SB-APPEND
   PET-BIG-N PET-SB-N
   SB$ ;

: PET-BIG-INHERIT-CHILD ( -- )
   PET-BIG-ENV-BUILD
   PROC-ENV-N @ COUNT>N PET-BIG-N < TFALSE
   s" --load" PROC-ARGV+
   s" test/process-env-big-child.f" PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ PET-OUT PET-CAP PET-ERR PET-CAP PROCESS:WAIT-FOREVER MS>N PET-CAPTURE
   {: outu:n erru:n code:n :}
   code 0 T=
   PET-OUT outu >str PET-BIG-EXPECT$ STR:CONTAINS? TTRUE ;

: PET-BAD-ENV-NAME ( -- )
   PET-RESET
   s" BAD=NAME" s" x" PET-ENV+ ;

: PET-BAD-ENV-ENTRY ( -- )
   PET-RESET
   s" MISSING_EQUALS" PROC-ENV-ENTRY+ ;

: PET-BAD-ENV-EMPTY ( -- )
   PET-RESET
   s" " s" x" PET-ENV+ ;

: PET-PATH-FIND-HB ( -- )
   s" hb" s" bin" PET-PATH PET-FIND-IN-PATH TTRUE
   PET-PATH swap >str s" bin/hb" T$= ;

: PET-PATH-SKIPS-LONG ( -- )
   PATH-CAP 1+ {: lu :}
   lu 0 ?do [char] x PET-LONG-PATH i + c! loop
   PROC-PATH-SEP PET-LONG-PATH lu + c!
   s" bin" STR:DATA PET-LONG-PATH lu 1+ + 3 BYTE-COPY
   s" hb" PET-LONG-PATH lu 4 + >str PET-PATH PET-FIND-IN-PATH TTRUE
   PET-PATH swap >str s" bin/hb" T$= ;

: PET-PATH-DIRECT-HB ( -- )
   s" bin/hb" s" nowhere" PET-PATH PET-FIND-IN-PATH TTRUE
   PET-PATH swap >str s" bin/hb" T$= ;

: PET-ROOT$ ( -- str )
   PET-ROOT PET-ROOT-U @ >str ;

\ A directory named like the command in the first PATH entry is skipped for
\ the executable file in the second.
: PET-PATH-SKIPS-DIR ( -- )
   FS:CLEANUP-RESET
   s" habu-process-env" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA PET-ROOT made STR:LEN BYTE-COPY
   made STR:LEN PET-ROOT-U !
   PET-ROOT$ FS:CLEANUP-TREE+
   PET-ROOT$ s" a" PET-DIRS FS:JOIN-PATH {: au :}
   PROC-PATH-SEP PET-DIRS au + c!
   PET-ROOT$ s" b" PET-DIRS au 1+ + FS:JOIN-PATH {: bu :}
   PET-DIRS au >str {: a:str :}
   PET-DIRS au 1+ + bu >str {: b:str :}
   a FS:MAKE-DIR
   b FS:MAKE-DIR
   PET-CMD a s" habu-pet-cmd" PET-CMD FS:JOIN-PATH >str FS:MAKE-DIR
   PET-CMD b s" habu-pet-cmd" PET-CMD FS:JOIN-PATH >str {: cmd:str :}
   cmd s" " FS:WRITE-ALL
   cmd FS:CHMOD-X
   s" a PATH lookup skips a directory named like the command" T-LABEL
   s" habu-pet-cmd" PET-DIRS au 1+ bu + >str PET-PATH PET-FIND-IN-PATH TTRUE
   PET-PATH swap >str cmd T$=
   FS:CLEANUP-RUN ;

: PET-PATH-MISSING ( -- )
   s" no-habu-process-env-test" s" bin" PET-PATH PET-FIND-IN-PATH TFALSE
   drop ;

: PET-RESOLVE-MISSING ( -- )
   s" no-habu-process-env-test" PET-PATH PET-RESOLVE drop ;

: PET-RESOLVE-NO-FILE ( -- )
   s" /no/such/habu-process-env-test" PET-PATH PET-RESOLVE drop ;

\ The code a quotation throws and the text it states.
: PET-STATED ( [ -- ] -- n str )
   catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   code t ;

: PET-BAD-ENV-NAME-THROWS ( -- )
   [: PET-BAD-ENV-NAME ;] E-PROC-ENV TTHROWSQ ;

: PET-BAD-ENV-ENTRY-THROWS ( -- )
   [: PET-BAD-ENV-ENTRY ;] E-PROC-ENV TTHROWSQ ;

: PET-BAD-ENV-EMPTY-THROWS ( -- )
   [: PET-BAD-ENV-EMPTY ;] E-PROC-ENV TTHROWSQ ;

\ Windows keeps hidden entries such as `=C:=C:\x` in every environment.
: PET-EQ-ENTRY ( -- )
   s" an entry named from a leading `=` to its next `=` passes" T-LABEL
   s" =C:=C:\x" {: entry:str :}
   [: entry PROC-ENV-CHECK-ENTRY ;] 0 TTHROWSQ
   entry STR:DATA entry PROC-ENV-NAME-LEN >str s" =C:" T$=
   s" and one with no `=` after byte 0 is rejected" T-LABEL
   [: s" =" PROC-ENV-CHECK-ENTRY ;] E-PROC-ENV TTHROWSQ
   [: s" =x" PROC-ENV-CHECK-ENTRY ;] E-PROC-ENV TTHROWSQ ;

\ The child prints each entry it inherits that starts with `=`, then its value
\ of the empty name in brackets.
: PET-EQ-CHILD$ ( -- str )
   SB-RESET
   S\" require src/lib/process-env.f\n" SB-APPEND
   S\" : ENTRY ( ^u8 -- ) dup c@ 61 <> if drop exit then\n" SB-APPEND
   S\"    dup ZLEN >str type cr ;\n" SB-APPEND
   S\" : ENTRIES ( -- ) PROC-ENV-N @ COUNT>N 0 ?do\n" SB-APPEND
   S\"    i >IDX PROC-ENV-SLOT @ ENTRY loop ;\n" SB-APPEND
   S\" : MAIN ( -- ) PROC-ENV-RESET PROC-ENV-INHERIT-MISSING ENTRIES\n" SB-APPEND
   S\"    [char] [ emit s\" \" GETENV type [char] ] emit cr ;\n" SB-APPEND
   S\" MAIN\n" SB-APPEND
   SB$ ;

\ Entries `=C:` and `=D:` are two names, so the child keeps both; a lookup of
\ the empty name matches neither.
: PET-EQ-CHILD ( -- )
   PET-RESET
   s" =C:=C:\x" PROC-ENV-ENTRY+
   s" =D:=b" PROC-ENV-ENTRY+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ PET-EQ-CHILD$ PET-OUT PET-CAP PET-ERR PET-CAP
   PROCESS:WAIT-FOREVER MS>N PET-STDIN-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str {: out:str :}
   out S\" =C:=C:\\x\n=D:=b\n" STR:STARTS-WITH? TTRUE
   out S\" \n[]" STR:CONTAINS? TTRUE ;

: PET-RESOLVE-MISSING-THROWS ( -- )
   [: PET-RESOLVE-MISSING ;] PET-STATED
   s" no executable `no-habu-process-env-test` on PATH" T$=
   E-PROC-PATH T=
   [: PET-RESOLVE-NO-FILE ;] PET-STATED
   s" `/no/such/habu-process-env-test` names no executable" T$=
   E-PROC-PATH T= ;

\ RESOLVE-EXECUTABLE+ appends what RESOLVE-EXECUTABLE answers, and a missing
\ command leaves the vector as it was.
: PET-RESOLVE-APPEND ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" x" v VEC:APPEND
   s" RESOLVE-EXECUTABLE+ appends RESOLVE-EXECUTABLE's path" T-LABEL
   s" sh" v RESOLVE-EXECUTABLE+
   s" sh" PET-PATH PET-RESOLVE {: n:n :}
   v VEC:BYTES {: b:str :}
   b STR:LEN n 1+ T=
   b STR:DATA 1+ n >str PET-PATH n >str T$=
   s" and a missing command throws, the vector as it was" T-LABEL
   [: s" no-habu-process-env-test" v RESOLVE-EXECUTABLE+ ;] PET-STATED
   s" no executable `no-habu-process-env-test` on PATH" T$=
   E-PROC-PATH T=
   v VEC:COUNT n 1+ T=
   v VEC:DELETE ;

\ The child, its PATH empty, prints what RESOLVE-EXECUTABLE+ answers for
\ `/bin/sh`: a name with a path is found without PATH.
: PET-PATH-EMPTY-CHILD$ ( -- str )
   SB-RESET
   S\" require src/lib/process-env.f\n" SB-APPEND
   S\" : MAIN ( -- ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}\n" SB-APPEND
   S\"    s\" /bin/sh\" v RESOLVE-EXECUTABLE+ v VEC:BYTES type cr\n" SB-APPEND
   S\"    v VEC:DELETE ;\n" SB-APPEND
   S\" MAIN\n" SB-APPEND
   SB$ ;

: PET-RESOLVE-PATH-EMPTY ( -- )
   PET-RESET
   s" PATH" s" " PET-ENV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ PET-PATH-EMPTY-CHILD$ PET-OUT PET-CAP PET-ERR PET-CAP
   PROCESS:WAIT-FOREVER MS>N PET-STDIN-CAPTURE
   0 T= 0 T= {: outu:n :}
   PET-OUT outu >str S\" /bin/sh\n" T$= ;

\ A length is checked before a byte of the caller's text is read. The text holds
\ no `=` and ends at an inaccessible page, so a scan that runs first reads past
\ it; a negative length, or one whose entry would not fit a cell, is rejected unread.
7 constant PET-READABLE                  \ bytes of `x` before the inaccessible page

: PET-UNREAD ( -- ^u8 )
   PET-READABLE [char] x GUARD-PAGE:TAIL ;

: PET-ENTRY-UNREAD ( n -- ) {: u:n :}
   PET-RESET PET-UNREAD u >str PROC-ENV-ENTRY+ ;

: PET-APPEND-UNREAD ( n -- ) {: nameu:n :}
   PET-RESET PET-UNREAD nameu >str s" " PROC-ENV+ ;

: PET-SET-UNREAD ( n -- ) {: nameu:n :}
   PET-RESET PET-UNREAD nameu >str s" " PROC-ENV-SET ;

: PET-DEF-UNREAD ( n -- ) {: nameu:n :}
   PET-RESET PET-UNREAD nameu >str s" " PROC-ENV-DEFAULT+ ;

\ The same rejections for a value after the readable name AB.
: PET-VAL-APPEND-UNREAD ( n -- ) {: valu:n :}
   PET-RESET s" AB" PET-UNREAD valu >str PROC-ENV+ ;

: PET-VAL-SET-UNREAD ( n -- ) {: valu:n :}
   PET-RESET s" AB" PET-UNREAD valu >str PROC-ENV-SET ;

: PET-VAL-DEF-UNREAD ( n -- ) {: valu:n :}
   PET-RESET s" AB" PET-UNREAD valu >str PROC-ENV-DEFAULT+ ;

\ A rejected entry leaves nothing staged in either table.
: PET-NONE-STAGED ( -- )
   PROC-ENV-N @ COUNT>N 0 T=
   PROC-ENV-DEF-N @ COUNT>N 0 T= ;

: PET-NUL-ENV-VALUE ( -- )
   PET-RESET s" AB" s\" a\zb" PROC-ENV+ ;

: PET-NUL-ENV-ENTRY ( -- )
   PET-RESET s\" AB=a\zb" PROC-ENV-ENTRY+ ;

: PET-NUL-ENV-THROWS ( -- )
   [: PET-NUL-ENV-VALUE ;] E-FFI-NUL TTHROWSQ PET-NONE-STAGED
   [: PET-NUL-ENV-ENTRY ;] E-FFI-NUL TTHROWSQ PET-NONE-STAGED
   PET-RESET ;

: PET-ENV-BOUND-BEFORE-SCAN ( -- )
   s" an entry's length is checked before it is read" T-LABEL
   [: MEM-MAX-N PET-ENTRY-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: -1 PET-ENTRY-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: STR:MIN-I64 PET-ENTRY-UNREAD ;] E-PROC-ENV TTHROWSQ
   s" and so is an entry's name, appended, set or defaulted" T-LABEL
   [: MEM-MAX-N PET-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: -1 PET-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: STR:MIN-I64 PET-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: MEM-MAX-N PET-SET-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: -1 PET-SET-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: STR:MIN-I64 PET-SET-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: MEM-MAX-N PET-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: -1 PET-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ
   [: STR:MIN-I64 PET-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ
   s" and so is an entry's value, appended, set or defaulted" T-LABEL
   [: -1 PET-VAL-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: MEM-MAX-N PET-VAL-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: STR:MIN-I64 PET-VAL-APPEND-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: -1 PET-VAL-SET-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: MEM-MAX-N PET-VAL-SET-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: STR:MIN-I64 PET-VAL-SET-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: -1 PET-VAL-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: MEM-MAX-N PET-VAL-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   [: STR:MIN-I64 PET-VAL-DEF-UNREAD ;] E-PROC-ENV TTHROWSQ PET-NONE-STAGED
   PET-RESET ;

\ More entries and bytes than a fixed table holds reach /usr/bin/env whole and in
\ order: $1000 entries of 135 bytes prepared directly, far past a table of $400
\ entries plus the parent's and still under macOS's 1 MiB spawn size, or $44C
\ inherited as defaults.
\ Each entry's digits name it, so a lost, repeated, reordered or overwritten entry
\ is a mismatch at its own place.
package PET-MANY
private

$1000 constant ENV-N
$44C constant DEF-N
4 constant DIGITS
9 constant PREFIX-U                      \ HABU_ENV_ or HABU_DEF_
PREFIX-U DIGITS + constant NAME-U
DIGITS $1E * constant VAL-U              \ the entry's digits, 30 times
NAME-U 1 + VAL-U + 1 + constant LINE-U   \ name=value and the newline env prints
create LINE LINE-U allot
DYNAMIC-BUFFER OUT u8

: DIGITS! ( n ^u8 -- ) {: k:n dst:^ :}
   k 1000 / STR:ZERO + dst c!
   k 1000 mod 100 / STR:ZERO + dst 1 + c!
   k 100 mod 10 / STR:ZERO + dst 2 + c!
   k 10 mod STR:ZERO + dst 3 + c! ;

: LINE! ( n ^u8 -- ) {: k:n prefix:^ :}
   prefix LINE PREFIX-U BYTE-COPY
   k LINE PREFIX-U + DIGITS!
   PROC-ENV-EQUAL LINE NAME-U + c!
   VAL-U DIGITS / 0 ?do k LINE NAME-U 1 + + i DIGITS * + DIGITS! loop
   $0A LINE LINE-U 1 - + c! ;

: ADD ( n ^u8 [ str str -- ] -- ) {: entries:n prefix:^ q :}
   entries 0 ?do
      i prefix LINE!
      LINE NAME-U >str LINE NAME-U 1 + + VAL-U >str q execute
   loop ;

: OUT-ROOM ( n -- ^u8 )
   OUT-RESERVE 0 OUT ;

: RUN ( -- n )
   PET-ENV-CMD$ s" " [: OUT-ROOM ;] PET-ERR PET-CAP >LEN
   PROCESS:WAIT-FOREVER RUN-ARGV-ENV-STDIN-GROWING-CAPTURE-OUTCOME
   {: outu:len erru:len oc :}
   oc PROCESS:ENDING>RC RC>N 0 T=
   outu LEN>N ;

: MISMATCHES ( n n ^u8 -- n ) {: entries:n outu:n prefix:^ :}
   0 entries 0 ?do
      i prefix LINE!
      i 1+ LINE-U * outu > if
         1+
      else
         i LINE-U * OUT LINE-U >str LINE LINE-U >str STR:= 0= if 1+ then
      then
   loop ;

public

: ENV-ENTRIES ( -- )
   PET-RESET
   ENV-N s" HABU_ENV_" STR:DATA [: PROC-ENV+ ;] ADD
   RUN {: outu:n :}
   outu ENV-N LINE-U * T=
   ENV-N outu s" HABU_ENV_" STR:DATA MISMATCHES 0 T=
   PET-RESET OUT-RELEASE ;

\ Defaults come first in an inheriting child's environment, ahead of the
\ parent's own entries.
: DEFAULT-ENTRIES ( -- )
   PET-RESET
   DEF-N s" HABU_DEF_" STR:DATA [: PROC-ENV-DEFAULT+ ;] ADD
   PROC-ENV-INHERIT-MISSING
   DEF-N RUN s" HABU_DEF_" STR:DATA MISMATCHES 0 T=
   PET-RESET OUT-RELEASE ;

;package

HB-TARGET-WINDOWS? 0= [if]
: PET-POSIX-CASES ( -- )
   s" env-child" [: PET-RUN-ENV-CHILD ;] PET-CASE
   s" empty-env-child" [: PET-RUN-EMPTY-ENV-CHILD ;] PET-CASE
   s" env-line-boundaries" [: PET-ENV-LINE-BOUNDARIES ;] PET-CASE
   s" getenv-concurrent" [: PET-GETENV-CONCURRENT ;] PET-CASE
   s" inherit-env-child" [: PET-RUN-INHERIT-ENV-CHILD ;] PET-CASE
   s" default-env-child" [: PET-DEFAULT-ENV-CHILD ;] PET-CASE
   s" default-lookup" [: PET-DEFAULT-LOOKUP ;] PET-CASE
   s" explicit-beats-default" [: PET-EXPLICIT-BEATS-DEFAULT ;] PET-CASE
   s" set-replaces" [: PET-SET-REPLACES ;] PET-CASE
   s" set-appends-new" [: PET-SET-APPENDS-NEW ;] PET-CASE
   s" append-keeps-dup" [: PET-APPEND-KEEPS-DUP ;] PET-CASE
   s" big-inherit-child" [: PET-BIG-INHERIT-CHILD ;] PET-CASE
   s" env-many-entries" [: PET-MANY:ENV-ENTRIES ;] PET-CASE
   s" default-many-entries" [: PET-MANY:DEFAULT-ENTRIES ;] PET-CASE
   s" argv-env-capture-result" [: PET-RUN-ARGV-ENV-CAPTURE-RESULT ;] PET-CASE
   s" rejected-resets" [: PET-REJECTED-RESETS ;] PET-CASE
   s" env-outcome-false" [: PET-RUN-ENV-OUTCOME-FALSE ;] PET-CASE
   s" env-outcome-timeout" [: PET-RUN-ENV-OUTCOME-TIMEOUT ;] PET-CASE
   s" env-stdin-outcome" [: PET-RUN-ENV-STDIN-OUTCOME ;] PET-CASE
   s" env-stdin-false-large" [: PET-RUN-ENV-STDIN-FALSE-LARGE ;] PET-CASE
   s" env-stdin-outcome-false-large" [: PET-RUN-ENV-STDIN-OUTCOME-FALSE-LARGE ;] PET-CASE
   s" env-stdin-outcome-timeout" [: PET-RUN-ENV-STDIN-OUTCOME-TIMEOUT ;] PET-CASE
   s" env-stdin-growing-both" [: PET-GROW-BOTH:RUN ;] PET-CASE
   s" spawn-missing" [: PET-SPAWN-MISSING ;] PET-CASE
   s" spawn-true" [: PET-SPAWN-TRUE ;] PET-CASE
   s" bad-env-name" [: PET-BAD-ENV-NAME-THROWS ;] PET-CASE
   s" bad-env-entry" [: PET-BAD-ENV-ENTRY-THROWS ;] PET-CASE
   s" bad-env-empty" [: PET-BAD-ENV-EMPTY-THROWS ;] PET-CASE
   s" nul-env" [: PET-NUL-ENV-THROWS ;] PET-CASE
   s" env-bound-before-scan" [: PET-ENV-BOUND-BEFORE-SCAN ;] PET-CASE
   s" path-find-hb" [: PET-PATH-FIND-HB ;] PET-CASE
   s" path-skips-long" [: PET-PATH-SKIPS-LONG ;] PET-CASE
   s" path-direct-hb" [: PET-PATH-DIRECT-HB ;] PET-CASE
   s" path-skips-dir" [: PET-PATH-SKIPS-DIR ;] PET-CASE
   s" path-missing" [: PET-PATH-MISSING ;] PET-CASE
   s" resolve-missing" [: PET-RESOLVE-MISSING-THROWS ;] PET-CASE
   s" resolve-append" [: PET-RESOLVE-APPEND ;] PET-CASE
   s" resolve-path-empty" [: PET-RESOLVE-PATH-EMPTY ;] PET-CASE ;
[then]

\ The other cases run programs under /usr/bin and /bin.
HB-TARGET-WINDOWS? [if]
: PET-POSIX-CASES ( -- ) ;
[then]

: PROCESS-ENV-TEST-MAIN ( -- )
   T-RESET
   s" eq-entry" [: PET-EQ-ENTRY ;] PET-CASE
   s" eq-child" [: PET-EQ-CHILD ;] PET-CASE
   PET-POSIX-CASES
   T-REPORT
   s" process-env-test: ok" type cr ;

PROCESS-ENV-TEST-MAIN
