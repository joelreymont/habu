\ spawn.f - a child-process request, built word by word and spawned once:
\ PROCESS:NEW starts one for a program path, the builders add to it, PROCESS:SPAWN
\ spawns it through OS-PROCESS:SPAWN (src/habu/spawn-abi.f lays out what it
\ reads) without FD-LOCK (src/lib/fd-lock.f says why), takes whether its exec
\ worked from OS-PROCESS:STARTED, and answers its pid; a spawn the OS
\ rejects throws E-PROC-SPAWN stating the program, the directory, the host's
\ reason and what must hold (REASON:TEXT$). The child runs in a process group of
\ its own unless PROCESS:WITH-CALLER or PROCESS:DETACHED places it elsewhere.
\ PROCESS:PASS-FD answers the child fd one past the map's end on POSIX, and on
\ Windows the value of an inheritable duplicate the request holds until it is
\ freed.
\ STORAGE CLASS. CALLER-OWNED: each request maps its own record, string chunks,
\ vectors and Windows duplicates, shared with no process-wide staging.
\ PROCESS:ERRNO is a TASK:+USER slot.

require src/lib/error.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/fs.f
require src/core/compile-reads.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/ffi-abi.f
require src/lib/string.f
require src/lib/task.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/os-file.f
require src/lib/process-chunks.f
require src/habu/spawn-abi.f
require src/lib/os-process.f
require src/lib/os-limit.f

package PROCESS
public

DEFLINEAR PROCESS:request

private

TASK:+USER ERRNO-CELL n

LINEAR: MINT ( ^n -- PROCESS:request )
LINEAR: ERASE ( PROCESS:request -- ^n )

\ The byte that ends an environment entry's name.
$3D constant EQUAL-BYTE

STRUCTURE vectors DERIVE addr
   FIELD args ^VEC:vector<^u8>
   FIELD envs ^VEC:vector<^u8>
   FIELD map ^VEC:vector<n>
   FIELD passed nullable<VEC:vector<n>>
;STRUCTURE

CAST: >VECTORS ( ^n -- ^vectors )

\ The SPAWN-ABI cells come first: PATH, CWD, PGROUP, BLOCKED, PLACE, DATA-LIMIT
\ and OPEN-FILES written as given, REPORT by the spawn, the rest just before it.
SPAWN-ABI:BYTES 1 cells / constant ABI-CELLS
\ The owned string chunks.
ABI-CELLS constant CHUNKS-AT
CHUNKS-AT PROC-CHUNKS:OWNED-CELLS + constant ARGS-AT
\ The mask of stdio slots an FD set.
ARGS-AT VECTORS-CELLS + constant SET-AT
\ The HERMETIC flag, 0 for a request that inherits.
SET-AT 1+ constant HERM-AT
\ The SOCKET-ACTIVATED flag, 0 for a request without.
HERM-AT 1+ constant ACT-AT
ACT-AT 1+ constant RECORD-CELLS

: PATH-CELL ( ^n -- ^^u8 ) SPAWN-ABI:PATH 1 cells / ptr-field ;
: ARGV-CELL ( ^n -- ^^a ) SPAWN-ABI:ARGV 1 cells / ptr-field ;
: ENVP-CELL ( ^n -- ^^a ) SPAWN-ABI:ENVP 1 cells / ptr-field ;
\ The directory to start in, none for this process's.
CAST: >CWD-CELL ( ^n -- ^nullable<u8> )
: CWD-CELL ( ^n -- ^nullable<u8> ) SPAWN-ABI:CWD + >CWD-CELL ;
: FDS-CELL ( ^n -- ^^a ) SPAWN-ABI:FDS 1 cells / ptr-field ;
: NFDS-CELL ( ^n -- ^n ) SPAWN-ABI:NFDS + ;
: PGROUP-CELL ( ^n -- ^n ) SPAWN-ABI:PGROUP + ;
: BLOCKED-CELL ( ^n -- ^n ) SPAWN-ABI:BLOCKED + ;
: PLACE-CELL ( ^n -- ^n ) SPAWN-ABI:PLACE + ;
: DATA-LIMIT-CELL ( ^n -- ^n ) SPAWN-ABI:DATA-LIMIT + ;
: OPEN-FILES-CELL ( ^n -- ^n ) SPAWN-ABI:OPEN-FILES + ;
: LISTEN-PID-CELL ( ^n -- ^^u8 ) SPAWN-ABI:LISTEN-PID 1 cells / ptr-field ;
: CHUNKS ( ^n -- ^n ) CHUNKS-AT cells + ;
: ARGS ( ^n -- ^^VEC:vector<^u8> )
   ARGS-AT cells + >VECTORS VECTORS-ARGS ;
: ENVS ( ^n -- ^^VEC:vector<^u8> )
   ARGS-AT cells + >VECTORS VECTORS-ENVS ;
: MAP ( ^n -- ^^VEC:vector<n> )
   ARGS-AT cells + >VECTORS VECTORS-MAP ;
\ The Windows duplicates PASS-FD made, none until it makes one.
: PASSED ( ^n -- ^nullable<VEC:vector<n>> )
   ARGS-AT cells + >VECTORS VECTORS-PASSED ;
: SET ( ^n -- ^n ) SET-AT cells + ;
: HERM ( ^n -- ^n ) HERM-AT cells + ;
: ACT ( ^n -- ^n ) ACT-AT cells + ;

: MAP-LEN ( ^n -- n ) MAP @ VEC:COUNT ;
: MAP! ( n ^n n -- ) swap MAP @ swap VEC:AT ! ;


\ Closes the duplicates and frees their vector.
: CLOSE-PASSED ( ^VEC:vector<n> -- )
   {: v:^ :}
   v VEC:COUNT 0 ?do v i VEC:AT @ OS-FILE:CLOSE loop
   v VEC:DELETE ;


\ A vector START never made is zero in its cell, which VEC:DELETE ignores.
: RELEASE ( ^n -- )
   {: h:^ :}
   h PASSED @ MATCH nullable
      none OF ENDOF
      some OF CLOSE-PASSED ENDOF
   ;MATCH
   h CHUNKS PROC-CHUNKS:OWNED-FREE
   h ARGS @ VEC:DELETE
   h ENVS @ VEC:DELETE
   h MAP @ VEC:DELETE
   h RECORD-CELLS MEM:CELLS-ALLOC-COUNT MEM:RELEASE-CELLS ;


\ The end of a builder's catch: a throw frees the request and goes on.
: SETTLE ( n ^n -- )
   {: rc h:^ :}
   rc 0= if exit then
   h RELEASE
   rc throw ;


\ A C-string copy of the bytes in the request's own chunks. This and ADD-ENV's
\ FFI:CSTR! reject a path, argument, entry or directory holding a 0 byte:
\ E-FFI-NUL.
: CHUNK-ZCOPY ( str ^n -- ^u8 )
   {: src:str h:^ :}
   src STR:LEN FFI:CSTR-ROOM {: need :}
   src need h CHUNKS PROC-CHUNKS:OWNED-ROOM need SPAN:MAKE FFI:CSTR ;


\ Pushes a copy of every string before the array's NULL.
: STRINGS+ ( ^^u8 ^n ^VEC:vector<^u8> -- )
   {: arr:^ h:^ vec:^ :}
   0 begin arr over cells + @ dup NULL-PTR <> while
      dup ZLEN >str h CHUNK-ZCOPY vec VEC:PUSH !
      1+
   repeat 2drop ;


: START ( ^n str -- ^n str )
   {: h:^ path:str :}
   HEAP:ALLOCATOR 0 [type] ^u8 VEC:NEW h ARGS !
   HEAP:ALLOCATOR 0 [type] ^u8 VEC:NEW h ENVS !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h MAP !
   0 h MAP @ VEC:PUSH !
   1 h MAP @ VEC:PUSH !
   2 h MAP @ VEC:PUSH !
   path h CHUNK-ZCOPY h PATH-CELL !
   OS-LIMIT:ORIGINAL-OPEN-FILES h OPEN-FILES-CELL !
   h path ;


\ argv[0] is the path unless the first arguments came from ARGV.
: ADD-ARG ( ^n str -- ^n str )
   {: h:^ s:str :}
   s STR:LEN 0 < if E-PROC-OUTPUT throw then
   h ARGS @ VEC:COUNT 0= if h PATH-CELL @ h ARGS @ VEC:PUSH ! then
   s h CHUNK-ZCOPY h ARGS @ VEC:PUSH !
   h s ;


\ process-env.f mirrors this check.
: CHECK-NAME ( str -- )
   {: s:str :}
   s STR:LEN 0= if E-PROC-ENV throw then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ EQUAL-BYTE = if E-PROC-ENV throw then
      1+
   repeat drop ;


\ A C-string name=value copy in the request's own chunks.
: ADD-ENV ( ^n str str -- ^n str str )
   {: h:^ name:str val:str :}
   name STR:LEN 0 < val STR:LEN 0 < or if E-PROC-ENV throw then
   name CHECK-NAME
   name STR:LEN 1+ val STR:LEN + {: rowlen :}
   rowlen FFI:CSTR-ROOM {: need :}
   need h CHUNKS PROC-CHUNKS:OWNED-ROOM need SPAN:MAKE {: room :}
   name room SPAN:COPY
   EQUAL-BYTE room name STR:LEN SPAN:U8!
   val room name STR:LEN 1+ SPAN:SKIP SPAN:COPY
   rowlen room FFI:CSTR! h ENVS @ VEC:PUSH !
   h name val ;


: ADD-ARGV ( ^n ^^u8 -- ^n ^^u8 )
   2dup swap dup ARGS @ STRINGS+ ;

: ADD-ENVP ( ^n ^^u8 -- ^n ^^u8 )
   2dup swap dup ENVS @ STRINGS+ ;


: SET-CWD ( ^n str -- ^n str )
   {: h:^ dir:str :}
   dir STR:LEN 0 <= if
      REASON:OPEN  s" the child's working directory path is empty" REASON:APPEND
      E-PROC-PATH REASON:STOP
   then
   dir h CHUNK-ZCOPY NULLABLE:SOME h CWD-CELL !
   h dir ;


\ Opens a text for a step before the spawn the host rejected: "cannot ", the
\ step, ": " and the errno's reason; the errno is kept in ERRNO.
: CANNOT ( str n -- )
   {: step:str errno:n :}
   errno ERRNO-CELL !
   errno FS:ERRNO$ {: why:str :}
   REASON:OPEN
   s" cannot " REASON:APPEND  step REASON:APPEND
   s" : " REASON:APPEND  why REASON:APPEND ;

: STEP-STOP ( str n -- ) CANNOT E-PROC-SPAWN REASON:STOP ;


HB-TARGET-WINDOWS? 0= [if]
: CHECK-CHILD ( n -- ) drop ;
[then]

HB-TARGET-WINDOWS? [if]
\ Only PASS-FD gives a Windows child a slot past 2.
: CHECK-CHILD ( n -- )
   {: child:n :}
   child 2 <= if exit then
   s" place a descriptor in the child" OS-FILE:EINVAL CANNOT
   REASON:FIX  s" a Windows child's fd must be 0, 1 or 2, not " REASON:APPEND
   child FMT:INT$ REASON:APPEND
   s" , and PROCESS:PASS-FD passes any other" REASON:APPEND
   E-PROC-SPAWN REASON:STOP ;
[then]


: SET-FD ( ^n fd fd -- ^n fd fd )
   {: h:^ child parent :}
   child FD>N 0 < parent FD>N 0 < or if E-PROC-OUTPUT throw then
   child FD>N CHECK-CHILD
   begin h MAP-LEN child FD>N <= while -1 h MAP @ VEC:PUSH ! repeat
   parent FD>N h child FD>N MAP!
   child FD>N 3 < if h SET @ 1 child FD>N lshift or h SET ! then
   h child parent ;


HB-TARGET-WINDOWS? 0= [if]
: ADD-PASS ( ^n fd n -- ^n fd n )
   drop {: h:^ fd :}
   fd FD>N 0 < if E-PROC-OUTPUT throw then
   h MAP-LEN {: slot :}
   fd FD>N h MAP @ VEC:PUSH !
   h fd slot ;
[then]

HB-TARGET-WINDOWS? [if]
\ The duplicates' vector, made at the first PASS-FD.
: PASSED-VEC ( ^n -- ^VEC:vector<n> )
   {: h:^ :}
   h PASSED @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] n VEC:NEW dup NULLABLE:SOME h PASSED !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Both vectors have room before the duplicate is made, so no push after it
\ can throw and leave it unrecorded.
: ADD-PASS ( ^n fd n -- ^n fd n )
   drop {: h:^ fd :}
   fd FD>N 0 < if E-PROC-OUTPUT throw then
   h PASSED-VEC {: passed:^ :}
   passed  passed VEC:COUNT 1+  VEC:RESERVE-N
   h MAP @  h MAP-LEN 1+  VEC:RESERVE-N
   fd FD>N OS-PROCESS:INHERITABLE {: d :}
   d 0 < if s" pass a descriptor to the child" d negate STEP-STOP then
   d passed VEC:PUSH !
   d h MAP @ VEC:PUSH !
   h fd d ;
[then]


: SET-CLOSED ( ^n fd -- ^n fd )
   {: h:^ fd :}
   fd FD>N 0 < if E-PROC-OUTPUT throw then
   fd FD>N h MAP-LEN < if -1 h fd FD>N MAP! then
   h fd ;


: SET-GROUP ( ^n pid -- ^n pid )
   {: h:^ pid:pid :}
   pid PID>N 1 <= if E-PROC-OUTPUT throw then
   pid PID>N h PGROUP-CELL !
   h pid ;


\ A stdio slot no FD set keeps the parent's fd only while that fd is open, so a
\ parent running with a closed stdio fd still spawns; an FD naming a closed
\ parent fd fails the spawn with EBADF.
: INHERIT-SLOT ( ^n n -- )
   {: h:^ slot :}
   h SET @ 1 slot lshift and 0<> if exit then
   h MAP @ slot VEC:AT @ {: parent :}
   parent 0 < if exit then
   parent OS-FILE:OPEN? if exit then
   -1 h slot MAP! ;


\ The length of a NUL-terminated entry's name: the bytes before its first `=`
\ after byte 0, or the whole entry.
: NAME-LEN ( ^u8 -- n )
   {: z:^ :}
   z c@ 0= if 0 exit then
   1 begin dup z + c@ dup 0<> swap EQUAL-BYTE <> and while 1+ repeat ;

\ s's bytes before its first `=` after byte 0, or all of them.
: NAME$ ( str -- str ) {: s:str :}
   1 s STR:LEN min begin dup s STR:LEN < while
      dup s STR:DATA + c@ EQUAL-BYTE = if s STR:DATA swap >str exit then
      1+
   repeat s STR:DATA swap >str ;

public

HB-TARGET-WINDOWS? [if]
\ Whether s, a name or an entry, names the variable of the NUL-terminated
\ entry z, NAME=value, as GetEnvironmentVariableW finds one: ordinal, ignoring
\ case by Windows' uppercase table, never a locale's. The table changes no
\ ASCII unit but a to z, so two ASCII names compare by STR:=CI; any other pair
\ goes to env-match, which decodes both from WTF-8 and calls
\ CompareStringOrdinal ignoring case (src/os/windows-x86-64/rows.f) and maps a
\ scratch area per call. A name that is not WTF-8 matches none; no child
\ receives it, as OS-PROCESS rejects its block.
: SAME-NAME? ( str ^u8 -- bool ) {: s:str z:^ :}
   s NAME$ {: name:str :}
   z z NAME-LEN >str {: other:str :}
   name STR:ASCII? other STR:ASCII? and if name other STR:=CI exit then
   z name env-match 0 >= ;
[then]
HB-TARGET-WINDOWS? 0= [if]
\ Whether s, a name or an entry, names the variable of the NUL-terminated
\ entry z, NAME=value: the same bytes.
: SAME-NAME? ( str ^u8 -- bool ) {: s:str z:^ :}
   s NAME$ {: name:str :}
   z NAME-LEN {: len :}
   name STR:LEN len <> if false exit then
   name z len >str STR:= ;
[then]

private

\ A request entry names the variable of z. The vector is re-read each turn, as
\ PUSH may move it. It holds the entries already inherited too, so an inherited
\ name that the parent holds twice reaches the child once, as its first entry.
: HAS-NAME? ( ^n ^u8 -- bool )
   {: h:^ z:^ :}
   z z ZLEN >str {: s:str :}
   h ENVS @ VEC:COUNT 0 ?do
      s h ENVS @ i VEC:AT @ SAME-NAME? if true unloop exit then
   loop false ;


\ Inheritance appends the address of this process's own entry, which never moves,
\ and skips an entry whose name a request entry already gives.
: INHERIT-ENTRY ( ^n ^u8 -- )
   {: h:^ z:^ :}
   h z HAS-NAME? if exit then
   z h ENVS @ VEC:PUSH ! ;

\ A SOCKET-ACTIVATED child gets none of this process's sockets, so none of
\ their names: sd_listen_fds(3) reads LISTEN_FDNAMES with LISTEN_FDS.
: FDNAMES? ( ^n ^u8 -- bool )
   {: h:^ z:^ :}
   h ACT @ 0= if false exit then
   s" LISTEN_FDNAMES" z SAME-NAME? ;

: INHERIT-PARENT ( ^n -- )
   {: h:^ :}
   0 begin dup ENVP NULL-PTR <> while
      h over ENVP FDNAMES? 0= if h over ENVP INHERIT-ENTRY then
      1+
   repeat drop ;

HB-TARGET-WINDOWS? [if]
: ROOT? ( ^u8 -- bool ) dup NAME-LEN >str s" SystemRoot" STR:=CI ;

\ Windows' system libraries find their files through SystemRoot: a child without
\ it cannot bind a socket (errno 5). So a HERMETIC child keeps this process's
\ entry unless a request entry names it.
: KEEP-ROOT ( ^n -- )
   {: h:^ :}
   0 begin dup ENVP NULL-PTR <> while
      dup ENVP ROOT? if h over ENVP INHERIT-ENTRY then
      1+
   repeat drop ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: KEEP-ROOT ( ^n -- ) drop ;
[then]

HB-TARGET-LINUX? [if]
\ Drops the request's entries that name s, keeping the others in order.
: DROP-NAMED ( ^n str -- )
   {: h:^ s:str :}
   h ENVS @ {: v:^ :}
   0 v VEC:COUNT 0 ?do
      s v i VEC:AT @ SAME-NAME? 0= if
         v i VEC:AT @ over v swap VEC:AT ! 1+
      then
   loop v swap VEC:RESIZE-N ;

\ LISTEN_PID's value: room for a pid_t's most decimal digits, which the child
\ writes over.
: PID-ROOM ( -- str ) s" 0000000000" ;

: GAP-STOP ( n -- )
   {: slot:n :}
   s" pass sockets to the child" OS-FILE:EINVAL CANNOT
   REASON:FIX  s" a SOCKET-ACTIVATED child's descriptors run from 3" REASON:APPEND
   s"  without a gap, but slot " REASON:APPEND  slot FMT:INT$ REASON:APPEND
   s"  is closed" REASON:APPEND
   E-PROC-SPAWN REASON:STOP ;

\ Rejects a closed slot from 3 to the map's end: E-PROC-SPAWN, EINVAL in ERRNO.
: CHECK-GAPS ( ^n -- )
   {: h:^ :}
   h MAP-LEN 3 ?do
      h MAP @ i VEC:AT @ 0 < if i GAP-STOP then
   loop ;

\ A SOCKET-ACTIVATED request's LISTEN_FDS and LISTEN_PID entries take the
\ place of any it holds, before INHERIT-PARENT skips the names, and
\ LISTEN-PID names the room after LISTEN_PID's `=`.
: ACTIVATE ( ^n -- )
   {: h:^ :}
   h ACT @ 0= if exit then
   h CHECK-GAPS
   h s" LISTEN_FDS" DROP-NAMED
   h s" LISTEN_PID" DROP-NAMED
   h s" LISTEN_FDS" h MAP-LEN 3 - FMT:INT$ ADD-ENV drop drop drop
   h s" LISTEN_PID" PID-ROOM ADD-ENV drop drop drop
   h ENVS @ dup VEC:COUNT 1- VEC:AT @ {: z:^ :}
   s" LISTEN_PID" STR:LEN 1+ z + h LISTEN-PID-CELL ! ;
[then]
HB-TARGET-LINUX? 0= [if]
: ACTIVATE ( ^n -- ) drop ;
[then]


: LAUNCH ( ^n -- n )
   {: h:^ :}
   h ARGS @ VEC:COUNT 0= if h PATH-CELL @ h ARGS @ VEC:PUSH ! then
   NULL-PTR h ARGS @ VEC:PUSH !
   h ACTIVATE
   h HERM @ 0= if h INHERIT-PARENT else h KEEP-ROOT then
   NULL-PTR h ENVS @ VEC:PUSH !
   3 0 do h i INHERIT-SLOT loop
   h ARGS @ 0 VEC:AT h ARGV-CELL !
   h ENVS @ 0 VEC:AT h ENVP-CELL !
   h MAP @ 0 VEC:AT h FDS-CELL !
   h MAP-LEN h NFDS-CELL !
   h h OS-PROCESS:SPAWN OS-PROCESS:STARTED ;

\ Appends a C string's bytes in backticks, whole.
: QUOTE-Z ( ^u8 -- ) dup ZLEN >str false REASON:QUOTE ;

\ Whether the request names a directory to start in.
: DIR-SET? ( ^n -- bool )
   CWD-CELL @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

HB-TARGET-WINDOWS? 0= [if]
: MISSING-PATH ( -- )
   s" the path, and the interpreter its `#!` line names," REASON:APPEND
   s"  must be existing files" REASON:APPEND ;
[then]
HB-TARGET-WINDOWS? [if]
: MISSING-PATH ( -- ) s" the path must name an existing file" REASON:APPEND ;
[then]

\ Neither execve nor CreateProcessW given an application name searches PATH.
: MISSING-FIX ( ^n -- ) {: h:^ :}
   REASON:FIX  MISSING-PATH
   h DIR-SET? if
      s"  and the directory an existing directory" REASON:APPEND
   then
   s" , and a bare name is not searched on PATH" REASON:APPEND ;

\ What must hold for a spawn the errno stopped.
: SPAWN-FIX ( ^n n -- ) {: h:^ errno:n :}
   errno OS-FILE:ENOENT = if h MISSING-FIX exit then
   errno OS-FILE:EACCES <> if exit then
   REASON:FIX  s" the path must name an executable file" REASON:APPEND
   s"  this user may run" REASON:APPEND
   h DIR-SET? if
      s" , and the directory must be one this user may enter" REASON:APPEND
   then ;

\ Throws E-PROC-SPAWN with the errno kept in ERRNO; the text is composed
\ here, while the request still holds both paths.
: SPAWN-STOP ( ^n n -- ) {: h:^ errno:n :}
   errno ERRNO-CELL !
   errno FS:ERRNO$ {: why:str :}
   REASON:OPEN
   s" cannot start " REASON:APPEND  h PATH-CELL @ QUOTE-Z
   h CWD-CELL @ MATCH nullable
      none OF ENDOF
      some OF s"  in directory " REASON:APPEND  QUOTE-Z ENDOF
   ;MATCH
   s" : " REASON:APPEND  why REASON:APPEND
   h errno SPAWN-FIX
   E-PROC-SPAWN REASON:STOP ;

\ The request's child; a negative answer stops through SPAWN-STOP.
: SPAWNED ( ^n -- pid ) {: h:^ :}
   h LAUNCH {: result :}
   result 0 < if h result negate SPAWN-STOP then
   0 ERRNO-CELL !
   result >PID ;

public

\ Positive errno of this task's last failed spawn, or of the failed step that
\ kept one from starting; 0 after a spawn that succeeded.
: ERRNO ( -- n ) ERRNO-CELL @ ;


\ A request for path: map [0 1 2], no argument, this process's environment and
\ directory, on Linux its first open-file limit.
: NEW ( str -- PROCESS:request )
   {: path:str :}
   RECORD-CELLS MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS {: h:^ :}
   h path [: START ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ The child gets only the entries the request adds and, on Windows, SystemRoot.
: HERMETIC ( PROCESS:request -- PROCESS:request )
   ERASE {: h:^ :}
   1 h HERM !
   h MINT ;


\ The child shares this process's group, so a Ctrl-C at the terminal reaches it
\ and it may read the terminal.
: WITH-CALLER ( PROCESS:request -- PROCESS:request )
   ERASE {: h:^ :}
   SPAWN-ABI:CALLER-GROUP h PLACE-CELL !
   h MINT ;


\ The child's RLIMIT_DATA in bytes, soft and hard: it bounds the child and every
\ process the child starts, never this one. 0 sets none; only Linux sets one.
: DATA-LIMIT ( PROCESS:request n -- PROCESS:request )
   swap ERASE {: n h:^ :}
   n h DATA-LIMIT-CELL !
   h MINT ;

\ The soft open-file limit the child starts at, at most its hard one, which it
\ keeps. 0 leaves it this program's current one. Only Linux sets one.
: OPEN-FILES-LIMIT ( PROCESS:request n -- PROCESS:request )
   swap ERASE {: n h:^ :}
   n h OPEN-FILES-CELL !
   h MINT ;


\ On POSIX the child leads a session of its own with no controlling terminal,
\ but joining a reaper's group keeps it in this one. On Windows it has no
\ console and no job of its own, leaves this process's jobs unless one forbids
\ it, and KILL-TREE ends it alone.
: DETACHED ( PROCESS:request -- PROCESS:request )
   ERASE {: h:^ :}
   SPAWN-ABI:DETACHED h PLACE-CELL !
   h MINT ;


HB-TARGET-LINUX? [if]
\ The child gets LISTEN_PID, its own pid, and LISTEN_FDS, its descriptors from 3
\ up, each open, as sd_listen_fds(3) reads them, in place of any given; this
\ process's LISTEN_FDNAMES does not reach it. Linux only: elsewhere E-UNDEFINED.
: SOCKET-ACTIVATED ( PROCESS:request -- PROCESS:request )
   ERASE {: h:^ :}
   1 h ACT !
   h MINT ;
[then]


\ Appends a copy of one argument; the first is argv[1], and a request with none
\ spawns argv {path}. A negative length: E-PROC-OUTPUT.
: ARG ( PROCESS:request str -- PROCESS:request )
   swap ERASE {: s:str h:^ :}
   h s [: ADD-ARG ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ Appends a copy of the entry name=value. The child gets the request's entries in
\ order, then, unless HERMETIC, this process's entries read at SPAWN, skipping a name
\ a request entry gives. A negative length, an empty name or one holding `=`:
\ E-PROC-ENV.
: ENV ( PROCESS:request str str -- PROCESS:request )
   {: name:str val:str :}
   ERASE {: h:^ :}
   h name val [: ADD-ENV ;] catch {: rc :} drop drop drop
   rc h SETTLE
   h MINT ;


\ The child's directory; a later call replaces it. An empty one: E-PROC-PATH.
: CWD ( PROCESS:request str -- PROCESS:request )
   swap ERASE {: dir:str h:^ :}
   h dir [: SET-CWD ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ The child's fd child is the parent's fd parent; the map starts [0 1 2], and a
\ child fd past it grows it with closed slots. Every child fd at or past the map's
\ end is closed. Either negative: E-PROC-OUTPUT.
\ On Windows a child fd past 2: E-PROC-SPAWN, EINVAL in ERRNO.
: FD ( PROCESS:request fd fd -- PROCESS:request )
   rot ERASE {: child parent h:^ :}
   h child parent [: SET-FD ;] catch {: rc :} drop drop drop
   rc h SETTLE
   h MINT ;


\ The child inherits fd and knows it by n, as `n >FD`; on Windows the duplicate
\ is made now. A negative fd: E-PROC-OUTPUT; a duplicate Windows will not make:
\ E-PROC-SPAWN, the positive errno in ERRNO.
: PASS-FD ( PROCESS:request fd -- PROCESS:request n )
   swap ERASE {: fd h:^ :}
   h fd 0 [: ADD-PASS ;] catch {: rc :}
   rc 0<> if drop drop drop h RELEASE rc throw then
   nip nip {: n :}
   h MINT n ;


\ The child's fd starts closed; past the map's end this does nothing. A negative
\ fd: E-PROC-OUTPUT.
: CLOSED ( PROCESS:request fd -- PROCESS:request )
   swap ERASE {: fd h:^ :}
   h fd [: SET-CLOSED ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ Appends a copy of each string of a NULL-terminated array to argv, argv[0]
\ included, so a request whose first arguments come from one takes its argv[0] from
\ it. A RAW-family bridge.
: ARGV ( PROCESS:request ^^u8 -- PROCESS:request )
   swap ERASE {: argv:^ h:^ :}
   h argv [: ADD-ARGV ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ Appends a copy of each entry of a NULL-terminated array to the environment,
\ unchecked. A RAW-family bridge.
: ENVP ( PROCESS:request ^^u8 -- PROCESS:request )
   swap ERASE {: envp:^ h:^ :}
   h envp [: ADD-ENVP ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT ;


\ Rejects a closed parent fd as SPAWN rejects an FD naming one: E-PROC-SPAWN,
\ EBADF in ERRNO, for a caller that checks before it opens descriptors that
\ could take the closed number. An open fd passes and leaves ERRNO as it was.
: CHECK-FD ( fd -- )
   FD>N OS-FILE:OPEN? if exit then
   s" give the child a closed descriptor" OS-FILE:EBADF STEP-STOP ;


\ Spawns the request and frees it whatever the outcome; a spawn that
\ succeeds sets ERRNO 0.
: SPAWN ( PROCESS:request -- pid )
   COMPILE-READS:MISS
   ERASE {: h:^ :}
   [: h SPAWNED ;] [: h RELEASE ;] finally ;


\ Frees a request that will not be spawned and everything it holds; a caller
\ DISCARDs on its throw paths too.
: DISCARD ( PROCESS:request -- ) ERASE RELEASE ;

;package
