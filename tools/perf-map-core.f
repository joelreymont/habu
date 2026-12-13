\ perf-map-core.f - rewrite the addresses in `perf script` output as Habu words,
\ which perf prints as [unknown]: hb carries no symbol table.
\   perf record --buildid-mmap -g --user-callchains -e cycles:u <engine> --load prog.f
\   perf script -F +pid --show-mmap-events --show-task-events |
\     <engine> --load tools/perf-map.f
\ An address resolves through the running engine's <engine>.map, which its
\ build wrote beside it and which names only its own words.
\
\ Another build's addresses would take wrong names, so a frame is named only in
\ a file that its own process has mapped with this engine's GNU build id. A
\ process's last mapping of a path decides. A forked child starts with its
\ parent's mappings, and a process that runs another program with none: perf
\ itself still places an address in the old program's files.
\
\ A frame starts with a tab and ends in its file's path as the mapping line
\ spells it. Its process is in the sample header above it,
\   <command> <pid>/<tid> [<cpu>] <time>: <period> <event>:
\ with the CPU only where it was recorded. The command may hold spaces, slashes
\ and digits, so the column is found from the time after it, and the last such
\ pair on the line is taken: the command comes first.
\
\ Every other line is printed as it came. A stream that never maps this engine's
\ id, or was printed another way, ends in EXIT-STATUS:NOINPUT and a message.
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/engine-id.f
require src/lib/heap.f
require src/lib/vector.f
require src/core/exit-status.f
require src/core/sha256.f
require src/os/linux/elf.f
require tools/image-names.f

package PERF-MAP
private

$10000 constant IN-CAP           \ one read chunk
40 constant ID-LEN               \ a build id's hex digits

create IN-BUF IN-CAP allot
create OWN-ID ID-LEN allot

variable IN-U      variable IN-I
variable BASE      \ the address the map's offsets count from
TYPED-VARIABLE LINE ^VEC:vector<u8>
TYPED-VARIABLE OUT ^VEC:vector<u8>

\ A path mapped with this hb's id, as the ` (<path>)` its frames end in.
STRUCTURE file DERIVE addr
   FIELD tail ^VEC:vector<u8>
;STRUCTURE
STRUCTURE process DERIVE addr
   FIELD files nullable<VEC:vector<file>>
;STRUCTURE
\ By pid. A pid's files stay until it is used again, not until its exit line: the
\ main thread can end before the process's other threads.
TYPED-VARIABLE PROCESSES ^VEC:vector<process>

variable PID       \ the current sample's process, -1 for none

\ Whether the stream was printed as the header says: perf starts every one so
\ printed with a PERF_RECORD_COMM line, which holds the pid column.
TYPED-VARIABLE PRINTED bool

TYPED-VARIABLE MAPPED bool       \ whether any process mapped this hb's id

\ For the message: the id of the last file named as this hb is that holds another
\ build's, empty for none.
TYPED-VARIABLE OTHER-ID ^VEC:vector<u8>

: OWN-ID$ ( -- str ) OWN-ID ID-LEN >str ;

: TEXT! ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   v 0 VEC:RESIZE  s v VEC:APPEND ;

: PAST ( str n -- str )                 \ the text after the first byte n
   STR:CUT drop nip ;

: PID-OF ( str n -- n )                 \ the pid before the first byte n, or -1
   STR:CUT {: pid:str rest:str found:bool :}
   found 0= if -1 exit then
   pid STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ ---- sample headers ------------------------------------------------------------
: TOKEN ( str -- str str )              \ the first token and the text after it
   STR:LTRIM STR:SPACE STR:CUT drop ;

: TIME? ( str -- bool )
   [char] . STR:CUT drop {: secs:str frac:str :}
   secs STR:DIGITS?  frac s" :" STR:ENDS-WITH? and ;

: CPU? ( str -- bool ) s" [" STR:STARTS-WITH? ;

: TIMED? ( str -- bool )
   TOKEN {: first:str rest:str :}
   first CPU? if rest TOKEN drop else first then
   TIME? ;

\ Without the pid the token before the time is the thread's id alone.
: HEADER ( str -- )
   -1 PID !
   begin dup STR:LEN 0<> while
      TOKEN {: ids:str rest:str :}
      ids CPU? 0=  rest TIMED? and if
         ids [char] / PID-OF PID !
      then
      rest
   repeat drop ;

\ ---- mapping lines -------------------------------------------------------------
: FILES ( n -- ^VEC:vector<file> )
   {: pid:n :}
   pid PROCESSES @ VEC:COUNT >= if PROCESSES @ pid 1+ VEC:RESIZE-N then
   PROCESSES @ pid VEC:AT PROCESS-FILES {: at:^ :}
   at @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] file VEC:NEW dup NULLABLE:SOME at ! ENDOF
      some OF ENDOF
   ;MATCH ;

: TAIL$ ( ^VEC:vector<file> n -- str ) VEC:AT FILE-TAIL @ VEC:BYTES ;

: PATH$ ( ^VEC:vector<file> n -- str )
   TAIL$ {: tail:str :}
   tail 2 tail STR:LEN 3 - STR:SLICE ;

: FILE+ ( n str -- )
   {: pid:n path:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: tail:^ :}
   s"  (" tail VEC:APPEND  path tail VEC:APPEND  s" )" tail VEC:APPEND
   tail  pid FILES VEC:PUSH FILE-TAIL ! ;

: UNMAP-PATH ( n str -- )
   {: pid:n path:str :}
   pid FILES {: files:^ :}
   files VEC:COUNT 0 ?do
      files i PATH$ path STR:= if
         files i VEC:AT FILE-TAIL {: at:^ :}
         at @ VEC:DELETE
         files VEC:COUNT 1- {: last:n :}
         files last VEC:AT FILE-TAIL @ at !
         files last VEC:RESIZE-N
         unloop exit
      then
   loop ;

: OTHER! ( str str -- )
   {: id:str path:str :}
   path FS:BASENAME ENGINE-ID:OWN-PATH FS:BASENAME STR:=  id STR:LEN 0<> and if
      id OTHER-ID @ TEXT!
   then ;

: ID$ ( str -- str )                    \ empty when it holds no `<id>`
   [char] < PAST  [char] > STR:CUT drop drop ;

\ PERF_RECORD_MMAP2 <pid>/<tid>: [<start>(<len>) @ <offset> <id>]: <prot> <path>
\ The id is in angle brackets; without one the file's device and inode stand there.
: MAPPING ( str -- )
   [char] ] STR:CUT drop {: range:str rest:str :}
   rest STR:SPACE PAST STR:SPACE PAST {: path:str :}
   range STR:SPACE PAST [char] / PID-OF {: pid:n :}
   pid 0 < if exit then
   range ID$ {: id:str :}
   pid path UNMAP-PATH
   id OWN-ID$ STR:= if  pid path FILE+  true MAPPED !
   else id path OTHER! then ;

\ ---- task lines ----------------------------------------------------------------
: UNMAP ( n -- )
   FILES {: files:^ :}
   files VEC:COUNT 0 ?do files i VEC:AT FILE-TAIL @ VEC:DELETE loop
   files 0 VEC:RESIZE ;

: INHERIT ( n n -- )
   {: child:n parent:n :}
   parent FILES {: files:^ :}
   files VEC:COUNT 0 ?do child files i PATH$ FILE+ loop ;

\ PERF_RECORD_FORK(<pid>:<tid>):(<parent pid>:<parent tid>)
\ A new thread's line has its process's pid in both places.
: FORKED ( str -- )
   [char] ( PAST {: ids:str :}
   ids [char] : PID-OF  ids [char] ( PAST [char] : PID-OF
   {: child:n parent:n :}
   child parent =  child parent min 0 < or if exit then
   child UNMAP  child parent INHERIT ;

\ The line's text before the record's name, and from the name on:
\ PERF_RECORD_COMM[ exec]: <command>:<pid>/<tid>, with ` exec` for a program run.
: COMMAND ( str str -- )
   {: head:str record:str :}
   head HEADER
   PID @ 0 >= if true PRINTED ! then
   record s" PERF_RECORD_COMM exec:" STR:STARTS-WITH?
   PID @ 0 >= and if PID @ UNMAP then ;

\ ---- frames --------------------------------------------------------------------
: OUT+ ( str -- ) OUT @ VEC:APPEND ;

: OURS? ( str -- bool )
   {: s:str :}
   PRINTED @ 0=  PID @ 0 < or if false exit then
   PID @ FILES {: files:^ :}
   files VEC:COUNT 0 ?do
      s files i TAIL$ STR:ENDS-WITH? if true unloop exit then
   loop false ;

\ The frame with its address, the bytes from at to end, as the word it lies in.
: RENAMED ( str n n n -- str )
   {: s:str at:n end:n addr:n :}
   addr BASE @ - IMAGE-NAMES:WORD-AT
   {: pkg:str name:str off:n found:bool :}
   found 0= if s exit then
   s 0 at STR:SLICE OUT @ TEXT!
   pkg STR:LEN 0<> if pkg OUT+ s" :" OUT+ then
   name OUT+
   off 0 > if s" +" OUT+ off FMT:INT$ OUT+ then
   s end s STR:LEN end - STR:SLICE OUT+
   OUT @ VEC:BYTES ;

\ A frame's address is its first token.
: FRAME$ ( str -- str )
   {: s:str :}
   s STR:LTRIM {: rest:str :}
   rest STR:SPACE STR:CUT drop drop {: hex:str :}
   s STR:LEN rest STR:LEN - {: at:n :}
   hex STR:HEX>NUMBER? MATCH option
      none OF s ENDOF
      some OF {: addr:n :} s at at hex STR:LEN + addr RENAMED ENDOF
   ;MATCH ;

\ The text before the first name and from it on; without one, all and none.
: CUT-AT ( str str -- str str bool )
   {: s:str name:str :}
   s name STR:FIND-SUB MATCH option
      none OF s s" " false ENDOF
      some OF
         IDX>N {: at:n :}
         s 0 at STR:SLICE  s at s STR:LEN at - STR:SLICE  true
      ENDOF
   ;MATCH ;

\ A command name, 15 bytes at most, cannot hold a record's name, but a path can,
\ so a mapping line is looked for first.
: EVENT ( str -- )
   s" PERF_RECORD_MMAP" CUT-AT if MAPPING drop exit then drop
   s" PERF_RECORD_FORK" CUT-AT if FORKED drop exit then drop
   s" PERF_RECORD_COMM" CUT-AT if COMMAND exit then drop
   HEADER ;

public
\ The line to print for one line of the stream, until the next call.
: LINE$ ( str -- str )
   {: s:str :}
   s s\" \t" STR:STARTS-WITH? if
      s OURS? if s FRAME$ else s then exit
   then
   s EVENT s ;
private

: LINE. ( -- )
   LINE @ VEC:BYTES LINE$ type cr  LINE @ 0 VEC:RESIZE ;

\ ---- streaming stdin ----------------------------------------------------------
: REFILL ( -- bool )
   0 IN-BUF IN-CAP SPAN:MAKE read {: got:n :}
   got 0 < if s" perf-map: cannot read stdin" EXIT-STATUS:IOERR die then
   got IN-U !  0 IN-I !
   got 0 > ;

: NEXT-BYTE ( -- n )                    \ -1 at end of input
   IN-I @ IN-U @ >= if
      REFILL 0= if -1 exit then
   then
   IN-BUF IN-I @ + c@  IN-I @ 1+ IN-I ! ;

CAST: XT>N ( xt -- n )

: MAP-STOP ( str -- ) {: map:str :}
   2 s" perf-map: cannot read " write drop
   map EXIT-STATUS:NOINPUT die ;

\ On Linux the engine is position-dependent, so an address from another run
\ of it is where this run put the word: `+`'s entry less its map row's start
\ is where the map's offsets count from.
: BASE! ( str -- ) {: map:str :}
   s" +" IMAGE-NAMES:WORD-START {: at:n :}
   at 0 < if map MAP-STOP then
   ['] + XT>N at - BASE ! ;

: OWN-ID! ( str -- )
   ELF:OPEN  ELF:BUILD-ID$ {: id:str :}
   id STR:LEN 0 ?do id STR:DATA i + c@  OWN-ID i 2 * +  BYTE>HEX loop ;

: STATE-NEW ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES LINE !
   HEAP:ALLOCATOR VEC:NEW-BYTES OUT !
   HEAP:ALLOCATOR VEC:NEW-BYTES OTHER-ID !
   HEAP:ALLOCATOR 0 [type] process VEC:NEW PROCESSES !
   -1 PID !  false PRINTED !  false MAPPED ! ;

: HOW-PRINTED ( -- )
   s" print it with `perf script -F +pid --show-mmap-events " SB-APPEND
   s" --show-task-events`" SB-APPEND ;

: MISPRINTED ( -- )
   SB-RESET  s" perf-map: the profile lacks its processes' ids or events: " SB-APPEND
   HOW-PRINTED
   SB$ EXIT-STATUS:NOINPUT die ;

: NO-IDS ( -- )
   SB-RESET  s" perf-map: the profile shows no build id for " SB-APPEND
   ENGINE-ID:OWN-PATH FS:BASENAME SB-APPEND
   s" : record it with `perf record --buildid-mmap` and " SB-APPEND
   HOW-PRINTED
   SB$ EXIT-STATUS:NOINPUT die ;

: OTHER-BUILD ( -- )
   SB-RESET  s" perf-map: the profile is not of this hb, build id " SB-APPEND
   OWN-ID$ SB-APPEND
   s" , but of build id " SB-APPEND  OTHER-ID @ VEC:BYTES SB-APPEND
   SB$ EXIT-STATUS:NOINPUT die ;

: CHECK-MAPPED ( -- )
   PRINTED @ 0= if MISPRINTED then
   MAPPED @ 0= if
      OTHER-ID @ VEC:COUNT 0<> if OTHER-BUILD else NO-IDS then
   then ;

public
\ Reads the map once; a missing or unreadable one, or one of another image,
\ stops the tool: another build's map can agree at `+` and differ after it.
: ARM ( -- )
   STATE-NEW
   ENGINE-ID:OWN-PATH {: hb:str :}
   hb IMAGE-NAMES:MAP$ drop {: map:str :}
   hb [: IMAGE-NAMES:LOAD ;] catch 0<> if map MAP-STOP then
   HEAP:ALLOCATOR VEC:NEW-BYTES {: file:^ :}
   hb file FS:READ-FILE+ drop
   file VEC:BYTES OWN-ID!
   file VEC:BYTES IMAGE-NAMES:MAP-OF? 0= if map MAP-STOP then
   file VEC:DELETE
   map BASE! ;

: RUN ( -- )
   ARM
   begin NEXT-BYTE dup 0 >= while
      dup STR:LF = if drop LINE. else >U8 LINE @ VEC:PUSH c! then
   repeat
   drop
   LINE @ VEC:COUNT 0 > if LINE. then
   CHECK-MAPPED ;

: MAIN ( -- )
   HB-TARGET-LINUX? 0= if
      s" perf-map: perf runs on Linux only" EXIT-STATUS:UNAVAILABLE die
   then
   RUN ;
;package
