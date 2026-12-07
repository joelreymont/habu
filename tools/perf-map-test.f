\ perf-map-test.f - PERF-MAP and engine-size against a map or profile of another
\ image. The lines are perf 6.17's on aarch64, with this hb's build id and path,
\ and the addresses this run ticks, put in: a recorded address belongs to the
\ binary recorded.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/engine-id.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-command.f
require test/pcap-result.f
require src/core/sha256.f
require src/os/linux/elf.f
require tools/image-names.f
require tools/perf-map-core.f
require src/lib/time.f

package PERF-MAP-TEST
private

\ Compiled by this process, as a profiled program's words are: it stays hex.
: MARKER ( n -- n ) 1+ ;

CAST: COUNT>N ( [ str str -- n ] -- n )
CAST: MARKER>N ( [ n -- n ] -- n )
' STR:COUNT-SUB COUNT>N constant COUNT-SUB-AT
' MARKER MARKER>N constant MARKER-AT

create HEXBUF 32 allot
variable HV
variable HN

: HEX-CHAR ( n -- u8 ) {: d:n :}
   d 10 < if [char] 0 d + >U8 exit then
   [char] a d 10 - + >U8 ;

: HEX+ ( n -- )
   HV !
   0 HN !
   HV @ 0= if [char] 0 SB-APPEND-C exit then
   begin HV @ 0 > while
      HV @ 16 mod HEX-CHAR  HEXBUF HN @ + c!
      HN @ 1+ HN !
      HV @ 16 / HV !
   repeat
   begin HN @ 0 > while
      HN @ 1- HN !
      HEXBUF HN @ + c@ SB-APPEND-C
   repeat ;

\ ---- the recorded lines --------------------------------------------------------
179931 constant FIRST-PID
179932 constant SECOND-PID
179933 constant THIRD-PID
179934 constant CHILD-PID

40 BUFFER: OWN-ID

: OWN-ID$ ( -- str ) OWN-ID 40 >str ;

: OTHER-ID$ ( -- str ) s" 5d0c1f6e8a7b49320f1e2d3c4b5a69788796a5b4" ;

: OWN-ID! ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: file:^ :}
   ENGINE-ID:OWN-PATH file FS:READ-FILE+ drop
   file VEC:BYTES ELF:OPEN  ELF:BUILD-ID$ {: id:str :}
   id STR:LEN 0 ?do id STR:DATA i + c@  OWN-ID i 2 * +  BYTE>HEX loop
   file VEC:DELETE ;

: LIBC-MAPPING$ ( -- str )
   s"               hb  179931/179931  12382.472281: PERF_RECORD_MMAP2 179931/179931: [0xffff1c390000(0x1cc000) @ 0 <d04ac300b73a24e0e38fb7ff1dd34e91c77b16ed>]: r-xp /usr/lib/libc.so.6" ;

: IDS+ ( n -- )
   {: pid:n :}
   pid FMT:INT$ SB-APPEND  s" /" SB-APPEND  pid FMT:INT$ SB-APPEND ;

: HEADER-OF$ ( n str -- str )
   {: pid:n command:str :}
   SB-RESET  command SB-APPEND  s"   " SB-APPEND  pid IDS+
   s"   12382.474113:     250000 cpu-clock:u: " SB-APPEND  SB$ ;

: HEADER$ ( n -- str ) s" hb" HEADER-OF$ ;

: RECORD+ ( n str str -- )
   {: pid:n id:str path:str :}
   s"  12382.472210: PERF_RECORD_MMAP2 " SB-APPEND  pid IDS+
   s" : [0x400000(0x478000) @ 0 <" SB-APPEND  id SB-APPEND
   s" >]: r-xp " SB-APPEND  path SB-APPEND ;

: MAPPING$ ( n str str -- str )
   {: pid:n id:str path:str :}
   SB-RESET  s"               hb  " SB-APPEND  pid IDS+  s"  " SB-APPEND
   pid id path RECORD+  SB$ ;

: START$ ( -- str )
   s" perf-exec       0/0           0.000000: PERF_RECORD_COMM: perf-exec:179931/179931" ;

: TASK+ ( n -- )
   {: pid:n :}
   s" (" SB-APPEND  pid FMT:INT$ SB-APPEND
   s" :" SB-APPEND  pid FMT:INT$ SB-APPEND  s" )" SB-APPEND ;

: FORK$ ( n n -- str )
   {: child:n parent:n :}
   SB-RESET  s"             bash  " SB-APPEND  parent IDS+
   s"  12382.473832: PERF_RECORD_FORK" SB-APPEND
   child TASK+  s" :" SB-APPEND  parent TASK+  SB$ ;

: THREAD$ ( -- str )
   s"               hb  179931/179931  12382.473832: PERF_RECORD_FORK(179931:179940):(179931:179931)" ;

: THREAD-END$ ( -- str )
   s"               hb  179931/179940  12382.473901: PERF_RECORD_EXIT(179931:179940):(179931:179931)" ;

: END$ ( n -- str )
   {: pid:n :}
   SB-RESET  s"               hb  " SB-APPEND  pid IDS+
   s"  12382.532722: PERF_RECORD_EXIT" SB-APPEND
   pid TASK+  s" :" SB-APPEND  FIRST-PID TASK+  SB$ ;

: EXEC$ ( n -- str )
   {: pid:n :}
   SB-RESET  s"               cc  " SB-APPEND  pid IDS+
   s"  12382.474033: PERF_RECORD_COMM exec: cc:" SB-APPEND  pid IDS+  SB$ ;

\ As printed without `-F +pid`.
: NO-PID-START$ ( -- str )
   s" perf-exec       0     0.000000: PERF_RECORD_COMM: perf-exec:179931/179931" ;

: NO-PID-MAPPING$ ( str str -- str )
   {: id:str path:str :}
   SB-RESET  s"               hb  179931" SB-APPEND
   FIRST-PID id path RECORD+  SB$ ;

: NO-PID-HEADER$ ( -- str )
   s" job 1/2  179931 12382.474113:     250000 cpu-clock:u: " ;

: NO-ID-MAPPING$ ( str -- str )
   {: path:str :}
   SB-RESET
   s"               hb  180505/180505  12413.695063: PERF_RECORD_MMAP2 180505/180505: [0x400000(0x478000) @ 0 00:3c 1124 2316632162]: r-xp " SB-APPEND
   path SB-APPEND  SB$ ;

: FRAME$ ( n str -- str )
   {: at:n path:str :}
   SB-RESET  S\" \t          " SB-APPEND  at HEX+
   s"  [unknown] (" SB-APPEND  path SB-APPEND  s" )" SB-APPEND  SB$ ;

: NAMED$ ( str str -- str )
   {: name:str path:str :}
   SB-RESET  S\" \t          " SB-APPEND  name SB-APPEND
   s"  [unknown] (" SB-APPEND  path SB-APPEND  s" )" SB-APPEND  SB$ ;

\ ---- one line at a time ---------------------------------------------------------
: HB$ ( -- str ) ENGINE-ID:OWN-PATH ;

: SAME ( str -- )
   {: s:str :}
   s PERF-MAP:LINE$ s T$= ;

: MAPPED ( n str str -- ) MAPPING$ SAME ;

: KEPT ( n str -- ) FRAME$ SAME ;

: NAMED ( -- )
   COUNT-SUB-AT HB$ FRAME$ PERF-MAP:LINE$
   s" STR:COUNT-SUB" HB$ NAMED$ T$= ;

\ A sample of process pid in this hb's path, named or kept.
: NAMED-IN ( n -- ) HEADER$ SAME  NAMED ;

: KEPT-IN ( n -- ) HEADER$ SAME  COUNT-SUB-AT HB$ KEPT ;

: T-ENGINE-WORD ( -- )
   FIRST-PID OWN-ID$ HB$ MAPPED
   FIRST-PID HEADER$ SAME
   s" a frame in this build names the word and the distance into it" T-LABEL
   COUNT-SUB-AT 8 + HB$ FRAME$ PERF-MAP:LINE$
   s" STR:COUNT-SUB+8" HB$ NAMED$ T$=
   s" a word the program compiled stays hex" T-LABEL
   MARKER-AT HB$ KEPT ;

: T-TWO-BUILDS ( -- )
   s" beside another build only this one's frames are named" T-LABEL
   FIRST-PID OTHER-ID$ s" /opt/other/hb" MAPPED
   FIRST-PID HEADER$ SAME
   COUNT-SUB-AT s" /opt/other/hb" KEPT
   NAMED ;

: T-REPLACED ( -- )
   s" two builds at one path are told apart by process" T-LABEL
   SECOND-PID OTHER-ID$ HB$ MAPPED
   FIRST-PID NAMED-IN  SECOND-PID KEPT-IN  FIRST-PID NAMED-IN
   s" another build run by the same process ends its names" T-LABEL
   THIRD-PID OWN-ID$ HB$ MAPPED  THIRD-PID NAMED-IN
   THIRD-PID OTHER-ID$ HB$ MAPPED
   THIRD-PID KEPT-IN  FIRST-PID NAMED-IN
   s" and only at the path it maps" T-LABEL
   THIRD-PID OWN-ID$ HB$ MAPPED  THIRD-PID OWN-ID$ s" /opt/hb" MAPPED
   THIRD-PID NAMED-IN  THIRD-PID OTHER-ID$ HB$ MAPPED  THIRD-PID KEPT-IN
   COUNT-SUB-AT s" /opt/hb" FRAME$ PERF-MAP:LINE$
   s" STR:COUNT-SUB" s" /opt/hb" NAMED$ T$=  FIRST-PID NAMED-IN ;

: T-TASKS ( -- )
   s" a thread's start and end keep its process's names" T-LABEL
   THREAD$ SAME  FIRST-PID NAMED-IN  THREAD-END$ SAME  FIRST-PID NAMED-IN
   s" a forked child of this build is named before it maps anything" T-LABEL
   CHILD-PID FIRST-PID FORK$ SAME  CHILD-PID NAMED-IN
   s" a process whose main thread ended before another keeps its names" T-LABEL
   CHILD-PID END$ SAME  CHILD-PID NAMED-IN
   s" a pid used again by another build's forked child gets no names" T-LABEL
   CHILD-PID SECOND-PID FORK$ SAME  CHILD-PID KEPT-IN
   s" a forked child that runs another program loses its names" T-LABEL
   CHILD-PID FIRST-PID FORK$ SAME  CHILD-PID EXEC$ SAME
   CHILD-PID KEPT-IN  FIRST-PID NAMED-IN ;

: T-COMMAND-NAME ( -- )
   s" a command name that looks like the pid column is not it" T-LABEL
   SECOND-PID s" 179931/9 1.5:" HEADER-OF$ SAME
   COUNT-SUB-AT HB$ KEPT
   s" the CPU may stand between the pid and the time" T-LABEL
   s" a 179932/179932  179931/179931  [003] 12382.474113:     250000 cpu-clock:u: " SAME
   NAMED ;

\ ---- whole streams -------------------------------------------------------------
\ Each runs tools/perf-map.f in a child: its exit status and stderr are the point.
TYPED-VARIABLE STREAM ^VEC:vector<u8>

: LINE+ ( str -- )
   STREAM @ VEC:APPEND  S\" \n" STREAM @ VEC:APPEND ;

: STREAM! ( str -- )                    \ a stream that starts with this line
   STREAM @ 0 VEC:RESIZE  LINE+ ;

: PROFILE-RUN ( CMD:command -- CMD:command n )
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/perf-map.f" CMD:ARG+
   STREAM @ VEC:BYTES CMD:IN!
   HB$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The stream came back as it went in, and the tool said why.
: UNNAMED ( CMD:command str -- CMD:command )
   {: why:str :}
   PROFILE-RUN EXIT-STATUS:NOINPUT T=
   CMD:OUT$ STREAM @ VEC:BYTES T$=
   CMD:ERR$ why STR:CONTAINS? TTRUE ;

: T-OWN-PROFILE ( CMD:command -- CMD:command )
   START$ STREAM!
   FIRST-PID OWN-ID$ HB$ MAPPING$ LINE+  LIBC-MAPPING$ LINE+
   FIRST-PID HEADER$ LINE+
   COUNT-SUB-AT HB$ FRAME$ LINE+
   s" a profile of this build is named and exits 0" T-LABEL
   PROFILE-RUN 0 T=
   CMD:ERR$ s" " T$=
   START$ STREAM!
   FIRST-PID OWN-ID$ HB$ MAPPING$ LINE+  LIBC-MAPPING$ LINE+
   FIRST-PID HEADER$ LINE+
   s" STR:COUNT-SUB" HB$ NAMED$ LINE+
   CMD:OUT$ STREAM @ VEC:BYTES T$= ;

: T-OTHER-PROFILE ( CMD:command -- CMD:command )
   START$ STREAM!
   FIRST-PID OTHER-ID$ HB$ MAPPING$ LINE+  LIBC-MAPPING$ LINE+
   FIRST-PID HEADER$ LINE+
   COUNT-SUB-AT HB$ FRAME$ LINE+
   s" a profile of another build gets no names, and both ids are said" T-LABEL
   SB-RESET  OWN-ID$ SB-APPEND  s" , but of build id " SB-APPEND
   OTHER-ID$ SB-APPEND  SB$ UNNAMED ;

: T-NO-ID-PROFILE ( CMD:command -- CMD:command )
   START$ STREAM!
   HB$ NO-ID-MAPPING$ LINE+  LIBC-MAPPING$ LINE+  FIRST-PID HEADER$ LINE+
   COUNT-SUB-AT HB$ FRAME$ LINE+
   s" a profile with no build id for hb gets no names, and how to record is said" T-LABEL
   s" `perf record --buildid-mmap`" UNNAMED ;

: MISPRINTED ( CMD:command -- CMD:command )
   s" print it with `perf script -F +pid --show-mmap-events --show-task-events`"
   UNNAMED ;

: T-NO-TASK-PROFILE ( CMD:command -- CMD:command )
   FIRST-PID OWN-ID$ HB$ MAPPING$ STREAM!  FIRST-PID HEADER$ LINE+
   COUNT-SUB-AT HB$ FRAME$ LINE+
   s" a profile printed without the task lines gets no names" T-LABEL
   MISPRINTED ;

: T-NO-PID-PROFILE ( CMD:command -- CMD:command )
   NO-PID-START$ STREAM!
   OWN-ID$ HB$ NO-PID-MAPPING$ LINE+  NO-PID-HEADER$ LINE+
   COUNT-SUB-AT HB$ FRAME$ LINE+
   s" a profile printed without the pid gets no names" T-LABEL
   MISPRINTED ;

: PROFILES ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES STREAM !
   [: T-OWN-PROFILE T-OTHER-PROFILE T-NO-ID-PROFILE
      T-NO-TASK-PROFILE T-NO-PID-PROFILE ;] CMD:WITH-COMMAND
   STREAM @ VEC:DELETE ;

\ ---- a map of another image ----------------------------------------------------
\ The stop exits the process, so a copy of this hb runs beside a copy of its map
\ whose image line names another hash.
$4000 constant IO-CAP
19 constant HASH-AT                     \ past `habu-names 1\nimage `
create OUT IO-CAP allot
create ERR IO-CAP allot
create COPY PATH-CAP allot
variable COPY-U

: COPY$ ( -- str ) COPY COPY-U @ >str ;

: HASH-ZERO ( ^VEC:vector<u8> -- )
   VEC:BYTES STR:DATA HASH-AT + {: at:^ :}
   IMAGE-NAMES:IMAGE-HASH$ STR:LEN 0 ?do [char] 0 at i + c! loop ;

: OWN-MAP ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: map:^ :}
   ENGINE-ID:OWN-PATH IMAGE-NAMES:MAP$ drop map FS:READ-FILE+ drop
   map ;

: ENGINE-COPY ( -- )
   s" perf-map-stale" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" hb" COPY FS:JOIN-PATH COPY-U !
   ENGINE-ID:OWN-PATH COPY$ FS:COPY-FILE-STREAM  COPY$ FS:CHMOD-X ;

: STALE-COPY ( -- )
   ENGINE-COPY
   OWN-MAP {: map:^ :}
   map HASH-ZERO
   COPY$ IMAGE-NAMES:MAP$ drop map VEC:BYTES FS:WRITE-ALL
   map VEC:DELETE ;

: T-OTHER-IMAGE-STOPS ( -- )
   STALE-COPY
   PROC-ARGV-RESET  s" --load" PROC-ARGV+  s" tools/perf-map.f" PROC-ARGV+
   COPY$ OUT IO-CAP >LEN ERR IO-CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE PCAP-RESULT:>N {: outu:n erru:n rc:n :}
   s" a map of another image stops perf-map" T-LABEL
   rc EXIT-STATUS:NOINPUT T=
   ERR erru >str s" perf-map: cannot read " STR:CONTAINS? TTRUE ;

\ ---- engine-size and a map of another image -----------------------------------
\ A map with no rows names another hash: CONTAINER rejects it first unless
\ the image check comes before measuring.
: AFTER-LINE ( str -- str )
   STR:LF STR:CUT {: line:str rest:str ok:bool :} rest ;

\ The bytes of text before its suffix tail.
: BEFORE ( str str -- str )
   {: text:str tail:str :}
   text 0 text STR:LEN tail STR:LEN - STR:SLICE ;

\ The engine's map cut after its columns line, with its hash zeroed.
: ROWLESS-MAP ( -- )
   OWN-MAP {: map:^ :}
   map HASH-ZERO
   map VEC:BYTES {: text:str :}
   COPY$ IMAGE-NAMES:MAP$ drop
   text  text AFTER-LINE AFTER-LINE AFTER-LINE  BEFORE FS:WRITE-ALL
   map VEC:DELETE ;

: NO-IMAGE-MAP ( -- )
   OWN-MAP {: map:^ :}
   map VEC:BYTES {: text:str :}
   text AFTER-LINE {: rest:str :}
   COPY$ IMAGE-NAMES:MAP$ drop {: path:str :}
   path  text rest BEFORE FS:WRITE-ALL
   path  rest AFTER-LINE FS:APPEND-FILE
   map VEC:DELETE ;

: SIZE-RUN ( CMD:command str -- CMD:command n )
   {: img:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/engine-size.f" CMD:ARG+
   s" --" CMD:ARG+  img CMD:ARG+
   ENGINE-ID:OWN-PATH TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: SAID-OTHER? ( CMD:command -- CMD:command bool )
   CMD:ERR$
   s" does not name this image: rebuild the image to write its map"
   STR:CONTAINS? ;

: T-SIZE-HASH-DIGITS ( CMD:command -- CMD:command )
   STALE-COPY
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a map naming another image's hash" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-OTHER-MAP ( CMD:command -- CMD:command )
   ENGINE-COPY  ROWLESS-MAP
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a rowless map of another image" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-NO-IMAGE ( CMD:command -- CMD:command )
   ENGINE-COPY  NO-IMAGE-MAP
   COPY$ SIZE-RUN {: rc:n :}
   s" engine-size rejects a map that names no image" T-LABEL
   rc EXIT-STATUS:DATAERR T=  SAID-OTHER? TTRUE ;

: T-SIZE-OWN-MAP ( CMD:command -- CMD:command )
   ENGINE-ID:OWN-PATH SIZE-RUN {: rc:n :}
   s" engine-size measures the engine with its own map" T-LABEL
   rc 0 T=  CMD:ERR$ STR:LEN 0 T=
   CMD:OUT$ s\" \ntotal\t" STR:CONTAINS? TTRUE ;

: SIZE-CASES ( -- )
   [: T-SIZE-HASH-DIGITS T-SIZE-OTHER-MAP T-SIZE-NO-IMAGE T-SIZE-OWN-MAP ;]
   CMD:WITH-COMMAND ;

: PERF-CASES ( -- )
   OWN-ID!
   PERF-MAP:ARM  START$ SAME
   T-ENGINE-WORD
   T-TWO-BUILDS
   T-REPLACED
   T-TASKS
   T-COMMAND-NAME
   PROFILES
   T-OTHER-IMAGE-STOPS ;

: RUN ( -- )
   FS:CLEANUP-RESET
   HB-TARGET-LINUX? if PERF-CASES then
   SIZE-CASES
   FS:CLEANUP-RUN
   T-REPORT ;

public
: MAIN ( -- ) RUN ;
;package

PERF-MAP-TEST:MAIN
