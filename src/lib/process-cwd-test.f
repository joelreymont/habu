\ process-cwd-test.f - focused tests for src/lib/process-cwd.f.
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/fs.f src/lib/fs-mutate.f src/lib/process.f src/lib/process-argv.f src/lib/process-env.f src/lib/process-cwd.f src/lib/process-cwd-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require src/lib/test/ending.f
require src/lib/adt/result.f
require src/lib/engine-candidate.f

package PROCESS-CWD-TEST

4096 constant PCT-CAP
6 constant PCT-OK-U
PROCESS:PATHZ-CAP 1 + constant PCT-LONG-U

create PCT-ROOT PATH-CAP allot
create PCT-REL PATH-CAP allot
create PCT-OUT PCT-CAP allot
create PCT-ERR PCT-CAP allot
create PCT-LONG PCT-LONG-U allot
create PCT-OK 99 c, 119 c, 100 c, 45 c, 111 c, 107 c,

variable PCT-ROOT-U
variable PCT-REL-U
variable PCT-I

: PCT-LONG! ( -- )
   0 PCT-I !
   begin PCT-I @ PCT-LONG-U < while
      97 PCT-LONG PCT-I @ + c!
      PCT-I @ 1+ PCT-I !
   repeat ;

\ Each child program's path, its leading arguments staged: rel.txt printed,
\ stdin copied, exit 0, exit 1 and the arguments after it echoed. Windows
\ runs cmd.exe builtins and more.com, whose echo and copy end with CRLF.
HB-TARGET-WINDOWS? 0= [if]
: PCT-TYPE-REL ( -- str ) s" rel.txt" PROC-ARGV+ s" /bin/cat" ;
: PCT-COPY ( -- str ) s" /bin/cat" ;
: PCT-TRUE ( -- str ) s" /usr/bin/true" ;
: PCT-FALSE ( -- str ) s" /usr/bin/false" ;
: PCT-ECHO ( -- str ) s" /bin/echo" ;
: PCT-FRESH$ ( -- str ) s\" fresh\n" ;
: PCT-COPY-EOL$ ( -- str ) s" " ;
[then]
HB-TARGET-WINDOWS? [if]
create PCT-CMD PATH-CAP allot
variable PCT-CMD-U

: PCT-CMD+ ( str -- ) {: s:str :}
   s STR:DATA PCT-CMD PCT-CMD-U @ + s STR:LEN BYTE-COPY
   s STR:LEN PCT-CMD-U +! ;

\ The path of the named program in System32.
: PCT-SYS$ ( str -- str ) {: name:str :}
   0 PCT-CMD-U !
   s" SystemRoot" GETENV PCT-CMD+  s" \System32\" PCT-CMD+  name PCT-CMD+
   PCT-CMD PCT-CMD-U @ >str ;

\ cmd.exe's path, `/c`, the builtin and its argument, if any, staged.
: PCT-CMD$ ( str str -- str ) {: word:str arg:str :}
   s" /c" PROC-ARGV+  word PROC-ARGV+
   arg STR:LEN 0 > if arg PROC-ARGV+ then
   s" cmd.exe" PCT-SYS$ ;

: PCT-TYPE-REL ( -- str ) s" type" s" rel.txt" PCT-CMD$ ;
: PCT-COPY ( -- str ) s" more.com" PCT-SYS$ ;
: PCT-TRUE ( -- str ) s" exit" s" 0" PCT-CMD$ ;
: PCT-FALSE ( -- str ) s" exit" s" 1" PCT-CMD$ ;
: PCT-ECHO ( -- str ) s" echo" s" " PCT-CMD$ ;
: PCT-FRESH$ ( -- str ) s\" fresh\r\n" ;
: PCT-COPY-EOL$ ( -- str ) s\" \r\n" ;
[then]

: PCT-RESET ( -- )
   PROC-ARGV-RESET
   PROC-ENV-RESET ;

: PCT-CAPTURE>N ( result<pcap:captured,pcap:failed> -- n n n )   \ outn errn code (0 on clean exit)
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N e LEN>N 0 ENDOF
     err OF PCAP-FAILED:UNMAKE  {: o:len e:len c:rc :} o LEN>N e LEN>N c RC>N ENDOF
   ;MATCH ;

: PCT-CAPTURE ( str str ^u8 n ^u8 n n -- n n n )
   {: path:str cwd:str out:^ outcap err:^ errcap timeout :}
   path cwd out outcap >LEN err errcap >LEN timeout >MS PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE
   PCT-CAPTURE>N ;

: PCT-STDIN-CAPTURE ( str str str ^u8 n ^u8 n n -- n n n )
   {: path:str cwd:str in:str out:^ outcap err:^ errcap timeout :}
   path cwd in out outcap >LEN err errcap >LEN timeout >MS
   PROC-CWD:RUN-ARGV-ENV-CWD-STDIN-CAPTURE
   PCT-CAPTURE>N ;

: PCT-SETUP-ROOT ( -- )
   FS:CLEANUP-RESET
   s" hb-process-cwd" FS:MKTEMP-DIR {: root:str :}
   root STR:DATA PCT-ROOT root STR:LEN BYTE-COPY
   root STR:LEN PCT-ROOT-U !
   PCT-ROOT PCT-ROOT-U @ >str FS:CLEANUP-TREE+
   PCT-ROOT PCT-ROOT-U @ >str s" rel.txt" PCT-REL FS:JOIN-PATH PCT-REL-U !
   PCT-REL PCT-REL-U @ >str PCT-OK PCT-OK-U >str FS:WRITE-ALL ;

: PCT-RUN-CAT-CWD ( -- )
   PCT-SETUP-ROOT
   PCT-RESET
   PCT-TYPE-REL PCT-ROOT PCT-ROOT-U @ >str PCT-OUT PCT-CAP PCT-ERR PCT-CAP
   PROCESS:WAIT-FOREVER MS>N PCT-CAPTURE
   0 T= 0 T= PCT-OK-U T=
   PCT-OUT PCT-OK-U >str PCT-OK PCT-OK-U >str T$=
   s" README.md" FS:FILE? TTRUE
   s" rel.txt" FS:FILE? TFALSE
   PROC-ARGV-N @ 0 T=
   PROC-ENV-N @ 0 T=
   FS:CLEANUP-RUN ;

: PCT-RUN-STDIN-CAPTURE ( -- )
   PCT-SETUP-ROOT
   PCT-RESET
   PCT-COPY PCT-ROOT PCT-ROOT-U @ >str PCT-OK PCT-OK-U >str
   PCT-OUT PCT-CAP PCT-ERR PCT-CAP
   PROCESS:WAIT-FOREVER MS>N PCT-STDIN-CAPTURE
   0 T= 0 T= PCT-OK-U PCT-COPY-EOL$ STR:LEN + T=
   PCT-OUT PCT-OK-U >str PCT-OK PCT-OK-U >str T$=
   PROC-ARGV-N @ 0 T=
   PROC-ENV-N @ 0 T=
   FS:CLEANUP-RUN ;

: PCT-MISSING-CWD ( -- )
   PCT-RESET
   PCT-TYPE-REL s" /no/such/habu-process-cwd-test" -1 >FD -1 >FD -1 >FD
   PROC-CWD:SPAWN-ARGV-ENV-CWD-IO drop ;

: PCT-EARLY-EOF$ ( -- str )   \ writes ok, closes 1 and 2, spins 60 s, so only its deadline ends it
   s" 111 emit 107 emit 1 close 2 close : PCT-WAIT ( -- ) mono-ns 60000000000 + begin dup mono-ns > while repeat drop ; PCT-WAIT" ;

: PCT-SELF-EOF$ ( -- str )   \ writes ok, closes 1 and 2, spins 50 ms, then ends
   s" 111 emit 107 emit 1 close 2 close : PCT-WAIT ( -- ) mono-ns 50000000 + begin dup mono-ns > while repeat drop ; PCT-WAIT" ;

: PCT-OUT-CLEAR ( -- )   \ so no assertion passes on an earlier capture's bytes
   0 PCT-OUT c!
   0 PCT-OUT 1 + c! ;

\ stdout of a deadline capture: a prefix of ok, as the deadline may fall before
\ the child's first emit or between its two.
: PCT-OUT-OK? ( n -- )
   {: n :}
   n 0 >= n 2 <= and TTRUE
   PCT-OUT n 2 min >str s" ok" STR:DATA n 2 min >str T$= ;

: PCT-CLEARED ( -- )
   PROCESS:PID @ PROCESS:NO-PID T= PROCESS:IN-W @ PROCESS:NO-FD T= ;

: PCT-EARLY-EOF ( -- )
   PCT-RESET
   PCT-OUT-CLEAR
   ENGINE-CANDIDATE:PATH$ s" ." PCT-EARLY-EOF$ PCT-OUT PCT-CAP PCT-ERR PCT-CAP 300
   PCT-STDIN-CAPTURE drop 2drop ;

: PCT-OUTCOME ( str ms -- len len PROCESS:ending )
   {: src:str deadline:ms :}
   PCT-RESET
   PCT-OUT-CLEAR
   ENGINE-CANDIDATE:PATH$ s" ." src
   PCT-OUT PCT-CAP >LEN PCT-ERR PCT-CAP >LEN deadline
   PROC-CWD:RUN-ARGV-ENV-CWD-STDIN-CAPTURE-OUTCOME ;

\ The 300 ms captures also cover the child's start, so they claim only what a
\ deadline promises: a timeout, pid and stdin cleared, stdout a prefix of ok.
\ The third child ends by itself under no deadline, so it alone claims a
\ clean exit with exactly ok read across its early end of output.
: PCT-RUN-EARLY-EOF ( -- )
   [: PCT-EARLY-EOF ;] E-PROC-TIMEOUT TTHROWSQ
   PCT-CLEARED
   PROCESS:OUT-LEN @ PCT-OUT-OK?
   PCT-EARLY-EOF$ 300 >MS PCT-OUTCOME
   T-ENDING-TIMEOUT LEN>N 0 T= LEN>N PCT-OUT-OK?
   PCT-CLEARED
   PCT-SELF-EOF$ PROCESS:WAIT-FOREVER PCT-OUTCOME {: outu:len erru:len oc :}
   PCT-SELF-EOF$ PCT-OUT outu LEN>N >str PCT-ERR erru LEN>N >str oc 0 T-ENDING-EXITED=
   erru LEN>N 0 T= outu LEN>N 2 T=
   PCT-OUT 2 >str s" ok" T$=
   PCT-CLEARED ;

: PCT-RUN-MISSING-CWD ( -- )
   [: PCT-MISSING-CWD ;] E-PROC-SPAWN TTHROWSQ
   PROC-ARGV-N @ 0 T=
   PROC-ENV-N @ 0 T= ;

: PCT-CWD-TOO-LONG ( -- )
   PCT-LONG!
   PCT-LONG PCT-LONG-U >str PROC-CWD:CWDZ drop ;

: PCT-NUL-CWD ( -- )
   PCT-RESET
   PCT-TRUE s\" /tmp\zx" PCT-OUT PCT-CAP PCT-ERR PCT-CAP 1000
   PCT-CAPTURE drop drop drop ;

: PCT-RUN-ARGV-ENV-CWD-CAPTURE-RESULT ( -- )
   PCT-RESET
   PCT-TRUE s" ." PCT-OUT PCT-CAP >LEN PCT-ERR PCT-CAP >LEN
   PROCESS:WAIT-FOREVER PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE {: o:len e:len :} o LEN>N 0 T=  e LEN>N 0 T= ENDOF
     err OF PCAP-FAILED:UNMAKE 2drop drop 1 0 T= ENDOF
   ;MATCH
   PCT-RESET
   PCT-FALSE s" ." PCT-OUT PCT-CAP >LEN PCT-ERR PCT-CAP >LEN
   PROCESS:WAIT-FOREVER PROC-CWD:RUN-ARGV-ENV-CWD-CAPTURE
   MATCH result
     ok  OF PCAP-CAPTURED:UNMAKE 2drop 1 0 T= ENDOF
     err OF PCAP-FAILED:UNMAKE {: o:len e:len c:rc :} o LEN>N 0 T=  e LEN>N 0 T=  c RC>N 1 T= ENDOF
   ;MATCH ;

: PCT-STAGE-STALE ( -- )
   s" stale" PROC-ARGV+ ;

: PCT-ECHO-FRESH ( -- )
   PCT-ECHO {: echo:str :}
   s" fresh" PROC-ARGV+
   echo s" /" PCT-OUT PCT-CAP PCT-ERR PCT-CAP
   PROCESS:WAIT-FOREVER MS>N PCT-CAPTURE
   0 T= 0 T= {: outu:n :}
   PCT-OUT outu >str PCT-FRESH$ T$= ;

: PCT-REJECTED-RESETS ( -- )
   s" a rejected cwd spawn leaves no staged argument" T-LABEL
   PCT-RESET PCT-STAGE-STALE
   [: PCT-ECHO s" " -1 >FD -1 >FD -1 >FD
      PROC-CWD:SPAWN-ARGV-ENV-CWD-IO drop ;]
   E-PROC-OUTPUT TTHROWSQ
   PCT-ECHO-FRESH
   PCT-STAGE-STALE
   [: PCT-ECHO s" " PCT-OUT PCT-CAP PCT-ERR PCT-CAP 1000 PCT-CAPTURE
      drop drop drop ;]
   E-PROC-OUTPUT TTHROWSQ
   PCT-ECHO-FRESH ;

: PROCESS-CWD-TEST-MAIN ( -- )
   T-RESET
   PCT-RUN-CAT-CWD
   PCT-RUN-ARGV-ENV-CWD-CAPTURE-RESULT
   PCT-RUN-STDIN-CAPTURE
   PCT-RUN-EARLY-EOF
   PCT-RUN-MISSING-CWD
   [: PCT-CWD-TOO-LONG ;] E-PROC-OUTPUT TTHROWSQ
   PCT-REJECTED-RESETS
   [: PCT-NUL-CWD ;] E-FFI-NUL TTHROWSQ
   T-REPORT
   s" process-cwd-test: ok" type cr ;

PROCESS-CWD-TEST-MAIN

;package
