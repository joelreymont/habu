\ sparql-profile.f - what SPARQL:PARSE and SPARQL:COMPILE spend on a corpus
\ of queries over test/sparql/host.sql, one line per case, and the
\ comparison of two such reports.
\
\     setarch -R bin/hb --load test/db/pg-cluster.f \
\         -- tools/sparql-profile.f > REPORT
\     bin/hb --load tools/sparql-profile.f -- BASE NEW
\
\ Measure runs under setarch -R because the allocator's path, and so a
\ compile's instructions, follows the address each mapping is given.
\ Measure, under pg-cluster, which passes the conninfo of its own database
\ on the host's server as the one argument, loads src/lib/sparql/runtime.sql
\ and test/sparql/host.sql, which drop schemas sparql and sparql_test, so it
\ runs only in a database of its own. It
\ reads the store and keys text once, then prints for each case
\     NAME parse-instr=N parse-cpu=N parse-peak=N instr=N cpu=N peak=N
\         bytes=N sql=H
\ parse-instr counts the instructions this thread retires in user mode in
\ SPARQL:PARSE alone, from its call to the start of its body, and instr
\ in SPARQL:COMPILE alone, from its call to its return; parse-cpu and cpu
\ are the thread's CPU nanoseconds over the same windows, the clock read
\ outside the counter's reads so the counts leave it out; parse-peak and
\ peak are SPARQL:PEAK at the start of PARSE's body and after COMPILE;
\ bytes is the statement's length and H the first 16 hex digits of the
\ SHA-256 of the statement and of each parameter's type OID and text. An
\ instruction field is `-` where the kernel denies the counter or measure
\ runs without setarch -R's fixed-address personality; a CPU field is
\ printed either way.
\ Compare prints `NAME FIELD BASE NEW` for each field of a case that
\ differs: an instruction field (one whose name ends in `instr`) only
\ past 1 part in 10,000 of BASE's, a CPU field (one ending in `cpu`) only
\ past 1 part in 20, since CPU time varies between runs of the same
\ instructions; an absent field as `absent`; and `NAME
\ only in BASE` or `NAME only in NEW` for a case one report lacks;
\ nothing when they agree. A line whose second token holds no `=` is the
\ harness's, not a case's, and is not compared.
\ A compile's instructions follow its hash tables' probes, which follow
\ their SipHash keys: measure seeds MAP's keys with KEY-SEED before the
\ store is read and again before each case's PARSE, so a case's counts
\ repeat and depend on the case alone, not on the cases before it. Under
\ other keys a compile's cost can differ.
\ The counter is perf_event_open(2)'s PERF_COUNT_HW_INSTRUCTIONS on one
\ CPU PMU, the first directory under /sys/bus/event_source/devices holding
\ `cpus` or named `cpu`, with the thread pinned to the CPUs its `cpus`
\ lists: where there are two core types a PMU counts only while the thread
\ runs on its cores, so pinned, the one counter counts every instruction
\ and no window depends on where the thread ran.

HB-TARGET-LINUX? ?TARGET
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/crypto/sha256.f
require src/lib/pg.f
require src/lib/pg-parameter.f
require src/lib/sparql.f
require src/lib/sparql/store.f
require src/lib/map.f
require src/lib/time-cpu.f

package SPARQL-PROFILE
private

: FAIL ( str n -- )
   {: why:str status:n :}
   s" sparql-profile: " type why type cr  s" " status die ;

: UNREAD ( str -- )
   s" sparql-profile: cannot read " type type cr
   s" " EXIT-STATUS:NOINPUT die ;

\ ---- the instruction counter

PROCESS-SYMBOLS
FUNCTION: PERF-OPEN syscall ( n ^u8 n n n n -- n ) 1 VARIADIC ;FUNCTION
FUNCTION: READ-CALL read ( n ^u8 n -- n ) ;FUNCTION
FUNCTION: SETAFFINITY-CALL sched_setaffinity ( n n ^u8 -- i32 ) ;FUNCTION

64 constant ATTR-BYTES          \ PERF_ATTR_SIZE_VER0: perf_event_attr to config1
1 constant HW-INSTRUCTIONS      \ PERF_COUNT_HW_INSTRUCTIONS, of type 0
32 constant PMU-SHIFT           \ PERF_PMU_TYPE_SHIFT: the PMU's type in config
$60 constant USER-ONLY          \ exclude_kernel and exclude_hv
8 constant FLAG-CLOEXEC         \ PERF_FLAG_FD_CLOEXEC
1 constant EPERM
13 constant EACCES
8 constant COUNT-BYTES          \ a count read with read_format 0

ATTR-BYTES BUFFER: ATTR
COUNT-BYTES BUFFER: COUNTED
16 constant TYPE-BYTES          \ a PMU's type file: a u32 in decimal and LF
TYPE-BYTES BUFFER: TYPE-TEXT
4096 constant CPUS-BYTES        \ a sysfs file's page: a PMU's `cpus` list
CPUS-BYTES BUFFER: CPUS-TEXT

TYPED-VARIABLE COUNTER n        \ the counter's fd, below 0 until one opens
$40000 constant ADDR-NO-RANDOMIZE  \ personality(2): fixed mapping addresses
16 constant PERSONALITY-BYTES   \ /proc/self/personality: 8 hex digits and LF
PERSONALITY-BYTES BUFFER: PERSONALITY-TEXT

TYPED-VARIABLE UNCOUNTED bool

: NR-PERF-OPEN ( -- n ) HB-TARGET-X86-64? if 298 else 241 then ;
: DEVICES$ ( -- str ) s" /sys/bus/event_source/devices/" ;

: ATTR! ( n -- )
   {: pmu:n :}
   0 ATTR LE:U32!
   ATTR-BYTES ATTR 4 + LE:U32!
   pmu PMU-SHIFT lshift HW-INSTRUCTIONS or ATTR 8 + LE:U64!
   USER-ONLY ATTR 40 + LE:U64! ;

: OPEN-FAIL ( n -- )
   {: errno:n :}
   errno EACCES = errno EPERM = or if true UNCOUNTED ! exit then
   s" perf_event_open: " type errno FS:ERRNO$ type cr
   s" no counter" EXIT-STATUS:SYSTEM FAIL ;

\ Opens this thread's user-mode instructions event on the PMU of the type.
: OPEN-PMU ( n -- )
   ATTR!
   NR-PERF-OPEN ATTR 0 -1 -1 FLAG-CLOEXEC PERF-OPEN {: fd:n :}
   fd 0 < if FFI:ERRNO OPEN-FAIL exit then
   fd COUNTER ! ;

\ The path of the device's file.
: DEVICE ( str str ^ARENA:arena -- str )
   {: name:str leaf:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   DEVICES$ out VEC:APPEND name out VEC:APPEND
   leaf out VEC:APPEND out VEC:BYTES ;

: PMU-TYPE ( str ^ARENA:arena -- n )
   {: name:str a:^ :}
   name s" /type" a DEVICE TYPE-TEXT TYPE-BYTES FS:READ-ALL {: len:n :}
   TYPE-TEXT len >str STR:TRIM STR:>NUMBER? MATCH option
      none OF s" no PMU type" EXIT-STATUS:SYSTEM FAIL ENDOF
      some OF ENDOF
   ;MATCH ;

: CPU-NUMBER ( str -- n )
   STR:PARSE-POS MATCH option
      none OF s" no CPU list" EXIT-STATUS:SYSTEM FAIL ENDOF
      some OF ENDOF
   ;MATCH ;

\ Sets the CPU's bit in the mask, a cpu_set_t grown to hold it.
: CPU-BIT! ( n ^VEC:vector<u8> -- )
   {: cpu:n mask:^ :}
   cpu 3 rshift {: at:n :}
   begin mask VEC:COUNT at <= while 0 mask VEC:PUSH c! repeat
   mask at VEC:AT dup c@ 1 cpu 7 and lshift or swap c! ;

\ Sets the bits of a `cpus` entry, `N` or `N-M`, in the mask.
: RANGE! ( str ^VEC:vector<u8> -- )
   {: entry:str mask:^ :}
   entry [char] - STR:CUT {: lo:str hi:str dash:bool :}
   lo CPU-NUMBER {: first:n :}
   dash if hi CPU-NUMBER else first then
   1+ first ?do i mask CPU-BIT! loop ;

\ The mask of the CPUs a PMU's `cpus` lists, as `0-4,10-14`.
: CPU-MASK ( str ^ARENA:arena -- ^VEC:vector<u8> )
   {: path:str a:^ :}
   path CPUS-TEXT CPUS-BYTES FS:READ-ALL {: len:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: mask:^ :}
   CPUS-TEXT len >str STR:TRIM [char] , [: mask RANGE! ;] STR:EACH-SPLIT
   mask ;

\ Pins this thread (pid 0) to the mask's CPUs.
: PIN ( ^VEC:vector<u8> -- )
   {: mask:^ :}
   0 mask VEC:COUNT mask VEC:BYTES STR:DATA SETAFFINITY-CALL FFI:ERRNO
   {: got err:n :}
   got 0= if exit then
   s" sched_setaffinity: " type err FS:ERRNO$ type cr
   s" no pin" EXIT-STATUS:SYSTEM FAIL ;

: VISIT ( str ^ARENA:arena -- )
   {: name:str a:^ :}
   UNCOUNTED @ COUNTER @ 0 >= or if exit then
   name s" /cpus" a DEVICE {: cpus:str :}
   cpus FS:EXISTS? {: listed:bool :}
   listed name s" cpu" STR:= or 0= if exit then
   listed if cpus a CPU-MASK PIN then
   name a PMU-TYPE OPEN-PMU ;

\ Whether the personality turns off address randomization, as setarch -R
\ does; false where randomize_va_space 0 alone keeps addresses fixed.
: FIXED-ADDRESSES? ( -- bool )
   s" /proc/self/personality" PERSONALITY-TEXT PERSONALITY-BYTES FS:READ-ALL
   {: len:n :}
   PERSONALITY-TEXT len >str STR:TRIM STR:HEX>NUMBER? MATCH option
      none OF s" no personality" EXIT-STATUS:SYSTEM FAIL ENDOF
      some OF ADDR-NO-RANDOMIZE and 0<> ENDOF
   ;MATCH ;

: COUNTER-OPEN ( -- )
   -1 COUNTER !
   FIXED-ADDRESSES? 0= if true UNCOUNTED ! exit then
   DEVICES$ [: [: VISIT ;] ARENA:WITH ;] FS-LIST:EACH
   UNCOUNTED @ if exit then
   COUNTER @ 0 < if s" no CPU PMU" EXIT-STATUS:SYSTEM FAIL then ;

: READ-FD ( n -- n )
   COUNTED COUNT-BYTES READ-CALL COUNT-BYTES <> if
      s" a counter read failed" EXIT-STATUS:SYSTEM FAIL
   then
   COUNTED LE:U64@ ;

\ The instructions counted so far, 0 where nothing is counted.
: COUNTED@ ( -- n )
   UNCOUNTED @ if 0 exit then
   COUNTER @ READ-FD ;

\ ---- the server

TYPED-VARIABLE CONN PG:connection

: CONNECT ( -- )
   0 SCRIPT-ARGV$ s" " PG:CONNECT MATCH PG:connect-result
      connected OF ENDOF
      rejected OF type cr PG:E-CONNECT throw ENDOF
   ;MATCH CONN ! ;

: SQL-FAILED ( str str -- )
   type cr type cr s" a statement failed" EXIT-STATUS:FAILURE FAIL ;

: SCRIPT-OK ( PG:result -- PG:result )
   PG:OUTCOME MATCH PG:outcome
      ok OF ENDOF
      rows OF ENDOF
      failed OF SQL-FAILED ENDOF
   ;MATCH ;

: SCRIPT ( ^ARENA:arena str -- )
   {: a:^ path:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   path text FS:READ-FILE+ 0= if path UNREAD then
   CONN @ text VEC:BYTES [: SCRIPT-OK ;] PG:WITH-SCRIPT ;

: TEXT-OF ( ^VEC:vector<u8> PG:result -- ^VEC:vector<u8> PG:result )
   >r {: out:^ :} r>
   PG:OUTCOME MATCH PG:outcome
      rows OF 0 PG:>ROW 0 PG:>COL PG:TEXT$ out VEC:APPEND ENDOF
      ok OF s" a select answered no row" EXIT-STATUS:FAILURE FAIL ENDOF
      failed OF SQL-FAILED ENDOF
   ;MATCH out swap ;

\ The select's one text.
: SELECTED ( str ^ARENA:arena -- str )
   {: sql:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   CONN @ PG:PARAMS
   out CONN @ sql [: TEXT-OF ;] PG:WITH-RESULT VEC:BYTES ;

\ ---- a case

\ The store, read once, and the keys text every compile reads.
STRUCTURE setup DERIVE addr
   FIELD store ^SPARQL:store
   FIELD keys str
;STRUCTURE

TYPED-VARIABLE THE-SETUP ^setup

1 constant KEY-SEED             \ MAP:SEED's seed for every case and the store

\ The counter and the thread's CPU nanoseconds at PARSE's call, its body's
\ start, COMPILE's call and its return; SPARQL:PEAK at the second and last.
STRUCTURE window DERIVE addr
   FIELD start n
   FIELD parsed n
   FIELD compiling n
   FIELD done n
   FIELD start-cpu n
   FIELD parsed-cpu n
   FIELD compiling-cpu n
   FIELD done-cpu n
   FIELD parse-peak n
   FIELD peak n
   FIELD ok bool
;STRUCTURE

: MEASURED ( ^SPARQL:query ^window ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> -- )
   {: q:^ w:^ sql:^ params:^ :}
   THE-SETUP @ {: st:^ :}
   COUNTED@ w WINDOW-PARSED !  TIME:THREAD-CPU-NS w WINDOW-PARSED-CPU !
   q SPARQL:PEAK w WINDOW-PARSE-PEAK !
   q st SETUP-STORE @ st SETUP-KEYS @ sql params
   TIME:THREAD-CPU-NS w WINDOW-COMPILING-CPU !
   COUNTED@ w WINDOW-COMPILING !  SPARQL:COMPILE
   COUNTED@ w WINDOW-DONE !  TIME:THREAD-CPU-NS w WINDOW-DONE-CPU !
   q SPARQL:PEAK w WINDOW-PEAK !
   w WINDOW-OK ! ;

: COMPILED ( str ^window ^VEC:vector<u8> ^VEC:vector<PG:parameter> -- )
   {: query:str w:^ sql:^ params:^ :}
   KEY-SEED MAP:SEED
   TIME:THREAD-CPU-NS w WINDOW-START-CPU !  COUNTED@ w WINDOW-START !
   query sql [: drop ;] [: w sql params MEASURED ;] SPARQL:PARSE
   0= if false w WINDOW-OK ! then ;

: FIELD+ ( str str ^VEC:vector<u8> -- )
   {: key:str value:str out:^ :}
   s"  " out VEC:APPEND key out VEC:APPEND
   s" =" out VEC:APPEND value out VEC:APPEND ;

: COUNT+ ( str n ^VEC:vector<u8> -- )
   {: key:str value:n out:^ :}
   key value FMT:INT$ out FIELD+ ;

: INSTR+ ( str n ^VEC:vector<u8> -- )
   {: key:str value:n out:^ :}
   UNCOUNTED @ if key s" -" out FIELD+ exit then
   key value out COUNT+ ;

: NUL+ ( ^VEC:vector<u8> -- ) {: out:^ :} s\" \x00" out VEC:APPEND ;

\ The parameter's OID, its text's length (`-` for NULL) and its text,
\ each after a NUL, which no statement or parameter text holds.
: PARAM+ ( ^PG:parameter ^VEC:vector<u8> -- )
   {: p:^ out:^ :}
   p @ PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
   out NUL+ oid FMT:INT$ out VEC:APPEND out NUL+
   value MATCH option
      none OF s" -" out VEC:APPEND ENDOF
      some OF
         {: t:str :}
         t STR:LEN FMT:INT$ out VEC:APPEND out NUL+ t out VEC:APPEND
      ENDOF
   ;MATCH ;

16 constant DIGEST-DIGITS

: DIGEST+ ( ^VEC:vector<u8> ^VEC:vector<PG:parameter> ^VEC:vector<u8>
      -- )
   {: sql:^ params:^ out:^ :}
   out VEC:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   sql VEC:BYTES text VEC:APPEND
   params VEC:COUNT 0 ?do params i VEC:AT text PARAM+ loop
   out VEC:ALLOCATOR VEC:NEW-BYTES {: hex:^ :}
   text VEC:BYTES hex SHA256:HEX+
   s" sql" hex VEC:BYTES STR:DATA DIGEST-DIGITS >str out FIELD+ ;

: REPORT-LINE ( str ^window ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      ^ARENA:arena -- )
   {: name:str w:^ sql:^ params:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   name out VEC:APPEND
   s" parse-instr" w WINDOW-PARSED @ w WINDOW-START @ - out INSTR+
   s" parse-cpu" w WINDOW-PARSED-CPU @ w WINDOW-START-CPU @ - out COUNT+
   s" parse-peak" w WINDOW-PARSE-PEAK @ out COUNT+
   s" instr" w WINDOW-DONE @ w WINDOW-COMPILING @ - out INSTR+
   s" cpu" w WINDOW-DONE-CPU @ w WINDOW-COMPILING-CPU @ - out COUNT+
   s" peak" w WINDOW-PEAK @ out COUNT+
   s" bytes" sql VEC:COUNT out COUNT+
   sql params out DIGEST+
   out VEC:BYTES type cr ;

: REJECTED ( str ^VEC:vector<u8> -- )
   {: name:str sql:^ :}
   name type s"  is rejected:" type cr  sql VEC:BYTES type cr
   s" a case is rejected" EXIT-STATUS:FAILURE FAIL ;

: RUN-CASE ( str str ^ARENA:arena -- )
   {: name:str query:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: sql:^ :}
   a ARENA:ALLOCATOR 0 [type] PG:parameter VEC:NEW {: params:^ :}
   a ARENA:ALLOCATOR [type] window ALLOC:NEW {: w:^ :}
   query w sql params COMPILED
   w WINDOW-OK @ 0= if name sql REJECTED then
   name w sql params a REPORT-LINE ;

: PREFIXED ( ^ARENA:arena -- ^VEC:vector<u8> )
   ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#> "
   out VEC:APPEND
   s" PREFIX t: <urn:test:> " out VEC:APPEND out ;

: FIXED-RUN ( ^ARENA:arena str str -- )
   {: a:^ name:str body:str :}
   a PREFIXED {: q:^ :}
   body q VEC:APPEND  name q VEC:BYTES a RUN-CASE ;

\ The case of the query, written after the prefixes rdfs: and t:.
: FIXED ( str str -- )
   {: name:str body:str :}
   [: name body FIXED-RUN ;] ARENA:WITH ;

: SIZED-RUN ( ^ARENA:arena str n [ n ^VEC:vector<u8> -- ] -- )
   {: a:^ base:str size:n gen :}
   a PREFIXED {: q:^ :}
   size q gen execute
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: name:^ :}
   base name VEC:APPEND  size FMT:INT$ name VEC:APPEND
   name VEC:BYTES q VEC:BYTES a RUN-CASE ;

\ The case, named the name and then the size, of the query the generator
\ writes for the size after the prefixes.
: SIZED ( str n [ n ^VEC:vector<u8> -- ] -- )
   {: base:str size:n gen :}
   [: base size gen SIZED-RUN ;] ARENA:WITH ;

\ ---- the corpus

: N+ ( n ^VEC:vector<u8> -- ) {: v:n out:^ :} v FMT:INT$ out VEC:APPEND ;

\ The predicates a node of host.sql's default graph may have, in turn.
: PREDICATE ( n -- str )
   11 mod {: k:n :}
   k 0 = if s" rdfs:label" exit then
   k 1 = if s" a" exit then
   k 2 = if s" t:20" exit then
   k 3 = if s" t:21" exit then
   k 4 = if s" t:22" exit then
   k 5 = if s" t:30" exit then
   k 6 = if s" t:31" exit then
   k 7 = if s" t:70" exit then
   k 8 = if s" t:71" exit then
   k 9 = if s" t:80" exit then
   s" t:85" ;

\ ?s with n triples, their predicates PREDICATE's in turn.
: STAR ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   s" SELECT * WHERE {" out VEC:APPEND
   size 0 ?do
      s"  ?s " out VEC:APPEND  i PREDICATE out VEC:APPEND
      s"  ?o" out VEC:APPEND  i out N+  s"  ." out VEC:APPEND
   loop s"  }" out VEC:APPEND ;

\ ?x0 t:20 ?x1 . ?x1 t:20 ?x2 ... ?xn.
: CHAIN ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   s" SELECT * WHERE {" out VEC:APPEND
   size 0 ?do
      s"  ?x" out VEC:APPEND  i out N+  s"  t:20 ?x" out VEC:APPEND
      i 1+ out N+  s"  ." out VEC:APPEND
   loop s"  }" out VEC:APPEND ;

: WEIGHED ( ^VEC:vector<u8> -- )
   {: out:^ :} s" SELECT * WHERE { ?m t:30 ?w" out VEC:APPEND ;

\ ?m t:30 ?w and n FILTERs.
: FILTERS ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   out WEIGHED
   size 0 ?do
      s"  FILTER(?w!=" out VEC:APPEND  i 1000 + out N+
      s" )" out VEC:APPEND
   loop s"  }" out VEC:APPEND ;

\ A UNION of n arms { ?m t:30 K }.
: UNIONS ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   s" SELECT ?m WHERE {" out VEC:APPEND
   size 0 ?do
      i 0 > if s"  UNION" out VEC:APPEND then
      s"  { ?m t:30 " out VEC:APPEND  i 1000 + out N+
      s"  }" out VEC:APPEND
   loop s"  }" out VEC:APPEND ;

\ ?m t:30 ?w and n BIND(?w + K AS ?bK).
: BINDS ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   out WEIGHED
   size 0 ?do
      s"  BIND(?w + " out VEC:APPEND  i out N+
      s"  AS ?b" out VEC:APPEND  i out N+  s" )" out VEC:APPEND
   loop s"  }" out VEC:APPEND ;

\ ?m t:30 ?w and VALUES ?w of n integers.
: VALUES-OF ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   out WEIGHED  s"  VALUES ?w {" out VEC:APPEND
   size 0 ?do s"  " out VEC:APPEND  i 1000 + out N+ loop
   s"  } }" out VEC:APPEND ;

\ ?m t:30 ?w joined with a UNION of n arms { BIND(K AS ?w) }.
: BOUND-UNIONS ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :}
   out WEIGHED  s"  {" out VEC:APPEND
   size 0 ?do
      i 0 > if s"  UNION" out VEC:APPEND then
      s"  { BIND(" out VEC:APPEND  i 1000 + out N+
      s"  AS ?w) }" out VEC:APPEND
   loop s"  } }" out VEC:APPEND ;

\ The variable of the stem and the number.
: VAR+ ( str n ^VEC:vector<u8> -- )
   {: stem:str k:n out:^ :}
   s"  ?" out VEC:APPEND  stem out VEC:APPEND  k out N+ ;

\ The first variable of class t:11 and n property-path walks, each from
\ the end of the one before, the variables named the stem and a number.
: WALK-CHAIN ( n str ^VEC:vector<u8> -- )
   {: size:n stem:str out:^ :}
   s" SELECT * WHERE {" out VEC:APPEND  stem 0 out VAR+
   s"  a t:11" out VEC:APPEND
   size 0 ?do
      s"  ." out VEC:APPEND  stem i out VAR+  s"  " out VEC:APPEND
      i 2 + PREDICATE out VEC:APPEND  s" *" out VEC:APPEND
      stem i 1+ out VAR+
   loop s"  }" out VEC:APPEND ;

: WALKS ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :} size s" x" out WALK-CHAIN ;

\ Each walk writes three CTEs, and each variable's long name is an
\ identifier the compile reads.
: CTES ( n ^VEC:vector<u8> -- )
   {: size:n out:^ :} size s" reached_by_walk_" out WALK-CHAIN ;

: SHAPES ( -- )
   s" weight" s" SELECT ?w WHERE { t:1 t:30 ?w }" FIXED
   s" z" s" SELECT * WHERE { t:1 ?p ?o }" FIXED
   s" zf" s" SELECT * WHERE { t:40 ?p ?o }" FIXED
   s" gp"
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p" FIXED
   s" spo" s" SELECT * WHERE { ?s ?p ?o } LIMIT 10" FIXED
   s" star" 60 [: STAR ;] SIZED
   s" chain" 150 [: CHAIN ;] SIZED
   s" filt" 890 [: FILTERS ;] SIZED
   s" uni" 240 [: UNIONS ;] SIZED
   s" bind" 240 [: BINDS ;] SIZED
   s" values" 3183 [: VALUES-OF ;] SIZED
   s" bindc" 505 [: BOUND-UNIONS ;] SIZED ;

\ CONCAT over an IF whose test is EXISTS, and its twin whose test is a
\ comparison, which is written as native text.
: IFS ( -- )
   s" if-exists"
   s\" SELECT ?s (CONCAT(?l, IF(EXISTS { ?s t:21 ?n }, ?l, \"\")) AS ?c) WHERE { ?s rdfs:label ?l }"
   FIXED
   s" if-native"
   s\" SELECT ?s (CONCAT(?l, IF(?l = \"Mill\", ?l, \"\")) AS ?c) WHERE { ?s rdfs:label ?l }"
   FIXED ;

: CORPUS ( -- )
   SHAPES IFS
   s" walk" 1 [: WALKS ;] SIZED
   s" walk" 4 [: WALKS ;] SIZED
   s" ctes" 30 [: CTES ;] SIZED ;

\ ---- measure

: SETUP ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR [type] setup ALLOC:NEW {: st:^ :}
   s" select sparql_test.store()::text" a SELECTED
   KEY-SEED MAP:SEED  a SPARQL:READ-STORE st SETUP-STORE !
   s" select sparql_test.keys()::text" a SELECTED st SETUP-KEYS !
   st THE-SETUP ! ;

: MEASURE ( -- )
   CONNECT
   [: s" src/lib/sparql/runtime.sql" SCRIPT ;] ARENA:WITH
   [: s" test/sparql/host.sql" SCRIPT ;] ARENA:WITH
   COUNTER-OPEN
   [: SETUP CORPUS ;] ARENA:WITH
   CONN @ PG:CLOSE ;

\ ---- compare

10 constant NEWLINE
32 constant BLANK

\ The text's first token, and the text after it.
: HEAD ( str -- str ) BLANK STR:CUT drop drop ;
: REST ( str -- str ) BLANK STR:CUT drop nip ;

\ The token's key and value: the whole token and an empty value when it
\ holds no `=`.
: KEY-VALUE ( str -- str str ) [char] = STR:CUT drop ;

: CASE-LINE? ( str -- bool ) REST HEAD [char] = STR:CUT nip nip ;

\ The case line of the report named the name, and whether there is one.
: LINE-OF ( str str -- str bool )
   {: text:str name:str :}
   0 begin text NEWLINE rot STR:SPLIT-NEXT while
      >r dup CASE-LINE? over HEAD name STR:= and if
         r> drop true exit
      then drop r>
   repeat 2drop s" " false ;

\ The value of the line's field of the key, and whether it has one.
: VALUE-OF ( str str -- str bool )
   {: line:str key:str :}
   line REST {: fields:str :}
   0 begin fields BLANK rot STR:SPLIT-NEXT while
      >r KEY-VALUE swap key STR:= if r> drop true exit then
      drop r>
   repeat 2drop s" " false ;

: VALUE$ ( str bool -- str ) 0= if drop s" absent" then ;

\ N where the key's field differs only past 1 part in N of BASE's, 0
\ where it differs at any change.
: PARTS ( str -- n )
   {: key:str :}
   key s" instr" STR:ENDS-WITH? if 10000 exit then
   key s" cpu" STR:ENDS-WITH? if 20 exit then
   0 ;

\ Whether the counts differ past 1 part in N of the first, N the third.
: APART? ( n n n -- bool )
   {: base:n new:n parts:n :}
   new base - dup 0 < if negate then parts *
   base dup 0 < if negate then > ;

: DIFFERS? ( str str str -- bool )
   {: key:str base:str new:str :}
   base new STR:= if false exit then
   key PARTS {: parts:n :}
   parts 0= if true exit then
   base STR:>NUMBER? new STR:>NUMBER? {: b n :}
   b MATCH option
      none OF true ENDOF
      some OF n MATCH option
         none OF drop true ENDOF
         some OF parts APART? ENDOF
      ;MATCH ENDOF
   ;MATCH ;

: SHOW ( str str str str -- )
   {: name:str key:str base:str new:str :}
   name type space key type space base type space new type cr ;

\ The base field, if the new line's differs.
: FIELD-DIFF ( str str str -- )
   {: token:str name:str new:str :}
   token KEY-VALUE {: key:str base:str :}
   new key VALUE-OF VALUE$ {: now:str :}
   key base now DIFFERS? if name key base now SHOW then ;

\ The new field, if the base line lacks it.
: FIELD-ADDED ( str str str -- )
   {: token:str name:str base:str :}
   token KEY-VALUE {: key:str value:str :}
   base key VALUE-OF {: had:str found:bool :}
   found 0= if name key s" absent" value SHOW then ;

: BASE-LINE ( str str -- )
   {: line:str new:str :}
   line CASE-LINE? 0= if exit then
   line HEAD {: name:str :}
   new name LINE-OF {: other:str found:bool :}
   found 0= if name type s"  only in BASE" type cr exit then
   line REST BLANK [: name other FIELD-DIFF ;] STR:EACH-SPLIT
   other REST BLANK [: name line FIELD-ADDED ;] STR:EACH-SPLIT ;

: NEW-LINE ( str str -- )
   {: line:str base:str :}
   line CASE-LINE? 0= if exit then
   line HEAD {: name:str :}
   base name LINE-OF {: had:str found:bool :}
   found 0= if name type s"  only in NEW" type cr then ;

: REPORT ( str ^ARENA:arena -- str )
   {: path:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   path text FS:READ-FILE+ 0= if path UNREAD then
   text VEC:BYTES ;

: COMPARE ( ^ARENA:arena -- )
   {: a:^ :}
   0 SCRIPT-ARGV$ a REPORT {: base:str :}
   1 SCRIPT-ARGV$ a REPORT {: new:str :}
   base NEWLINE [: new BASE-LINE ;] STR:EACH-SPLIT
   new NEWLINE [: base NEW-LINE ;] STR:EACH-SPLIT ;

public

: MAIN ( -- )
   SCRIPT-ARGC 1 = if MEASURE exit then
   SCRIPT-ARGC 2 = if [: COMPARE ;] ARENA:WITH exit then
   s" usage: setarch -R bin/hb --load test/db/pg-cluster.f -- tools/sparql-profile.f, or bin/hb --load tools/sparql-profile.f -- BASE NEW"
   EXIT-STATUS:USAGE die ;

;package

SPARQL-PROFILE:MAIN
