\ process-command.f - scoped child-process commands under a linear token.
\ CMD:WITH-COMMAND allocates one command context, hands the body a linear
\ CMD:command naming it and releases the context with everything it grew when
\ the body returns or throws. Every member grows; no caller-visible ceiling.
\ No word writes the process-wide argv/env staging: a run spawns from the
\ context's own vectors. In a run, a rejected path or closed placed fd throws
\ before CAPTURE-RESET forgets the last run; from the reset on, RUN-DONE keeps
\ every throw. CHECK-PLACED also runs before CAPTURE opens the capture pipes,
\ which could take a closed placed fd's number and hand the child a capture
\ pipe in its place. RUNNING is cleared on every path out of a run, so no task
\ entry keeps a context's address past it.
\ STORAGE CLASS. TASK-LOCAL.
require src/lib/error.f
require src/lib/memory.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/ffi-abi.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/map.f
require src/lib/process.f
require src/lib/process-reaper.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/process-cwd.f
require src/lib/spawn.f
require src/lib/reason.f
require src/lib/fmt.f
require src/lib/map-core.f
require src/lib/adt/result.f
require src/lib/adt/nullable.f

\ Scoped commands: -9580..-9589, minted here beside the package its codes belong
\ to (docs/forth-card.md § 6).
-9580 constant E-CMD-FIRST
-9589 constant E-CMD-LAST

package CMD

public

-9580 s" a WITH-COMMAND body handed back a token other than the one it was given" ERROR:CODE E-HANDLE

DEFLINEAR CMD:command

private

\ A task's open contexts form a chain through each context's OUTER cell, headed
\ by the task's INNER cell; RUNNING names the context whose run is in progress,
\ so the capture sinks (quotations, which carry no data) find it. Scopes nest,
\ and tasks never share a context. A halted task unwinds through each scope's
\ `finally` as a throw does.
TASK:+USER INNER ^n
TASK:+USER RUNNING nullable<n>

STRUCTURE vectors DERIVE addr
   FIELD arg-bytes ^VEC:vector<u8>
   FIELD env-bytes ^VEC:vector<u8>
   FIELD in-bytes ^VEC:vector<u8>
   FIELD unset-bytes ^VEC:vector<u8>
   FIELD argv ^VEC:vector<^u8>
   FIELD envp ^VEC:vector<^u8>
   FIELD arg-off ^VEC:vector<n>
   FIELD env-off ^VEC:vector<n>
   FIELD placed ^VEC:vector<n>
   FIELD unset-off ^VEC:vector<n>
   FIELD env-names ^VEC:vector<n>
;STRUCTURE

CAST: >VECTORS ( ^n -- ^vectors )

\ Header cells, then the PATHZ and CWDZ byte regions. A
\ pointer kept in a cell that declares none is rejected.
: OUTER ( ^n -- ^^n ) 0 ptr-field ;
: INHERIT ( ^n -- ^n ) 1 cells + ;
: CWD-LEN ( ^n -- ^n ) 2 cells + ;       \ 0: the child inherits this process's directory
: EXITED ( ^n -- ^n ) 3 cells + ;        \ 1: completed by exit (vs signal) when not timed out
: TIMED-OUT ( ^n -- ^n ) 4 cells + ;     \ 1: capture deadline hit
: CODE ( ^n -- ^n ) 5 cells + ;          \ exit code or signal number; 0 for timeout
: CANCEL-FD ( ^n -- ^n ) 6 cells + ;
: FAILED ( ^n -- ^n ) 7 cells + ;        \ the last run's throw code; 0: it completed
: OUT-LEN ( ^n -- ^n ) 8 cells + ;
: ERR-LEN ( ^n -- ^n ) 9 cells + ;
: OUT-BASE ( ^n -- ^^u8 ) 10 ptr-field ;
: OUT-CAP ( ^n -- ^n ) 11 cells + ;
: ERR-BASE ( ^n -- ^^u8 ) 12 ptr-field ;
: ERR-CAP ( ^n -- ^n ) 13 cells + ;
: CPU ( ^n -- ^n ) 14 cells + ;
: PEAK ( ^n -- ^n ) 15 cells + ;
: REAPS ( ^n -- ^n ) 16 cells + ;        \ 1: each run starts a reaper (REAPED)
17 constant SCALARS
: VECS ( ^n -- ^vectors ) SCALARS cells + >VECTORS ;
\ NUL-terminated arguments, back to back
: ARG-BYTES ( ^n -- ^^VEC:vector<u8> )
   VECS VECTORS-ARG-BYTES ;
\ NUL-terminated caller entries, back to back
: ENV-BYTES ( ^n -- ^^VEC:vector<u8> )
   VECS VECTORS-ENV-BYTES ;
: IN-BYTES ( ^n -- ^^VEC:vector<u8> )
   VECS VECTORS-IN-BYTES ;
\ UNSETENV's NUL-terminated names, back to back
: UNSET-BYTES ( ^n -- ^^VEC:vector<u8> )
   VECS VECTORS-UNSET-BYTES ;
\ the child's argv, built by PREPARE
: ARGV-VEC ( ^n -- ^^VEC:vector<^u8> )
   VECS VECTORS-ARGV ;
\ the child's envp, built by PREPARE
: ENVP-VEC ( ^n -- ^^VEC:vector<^u8> )
   VECS VECTORS-ENVP ;
\ each argument's offset in ARG-BYTES
: ARG-OFF ( ^n -- ^^VEC:vector<n> )
   VECS VECTORS-ARG-OFF ;
\ each caller entry's offset in ENV-BYTES
: ENV-OFF ( ^n -- ^^VEC:vector<n> )
   VECS VECTORS-ENV-OFF ;
\ FD+'s child/parent pairs, back to back
: PLACED ( ^n -- ^^VEC:vector<n> )
   VECS VECTORS-PLACED ;
\ each unset name's offset in UNSET-BYTES
: UNSET-OFF ( ^n -- ^^VEC:vector<n> )
   VECS VECTORS-UNSET-OFF ;
\ a MAP indexing envp entries by name during PREPARE, unused on Windows
: ENV-NAMES ( ^n -- ^^VEC:vector<n> )
   VECS VECTORS-ENV-NAMES ;
SCALARS VECTORS-CELLS + constant HEAD-CELLS

PROCESS:PATHZ-CAP constant PATHZ-CAP
HEAD-CELLS PATHZ-CAP 2 * 7 + 8 / + constant CTX-CELLS

: PATHZ ( ^n -- ^u8 ) BYTE-VIEW HEAD-CELLS cells + ;
: CWDZ ( ^n -- ^u8 ) PATHZ PATHZ-CAP + ;

: VEC-BASE ( ^VEC:vector<u8> -- ^u8 ) VEC:BYTES STR:DATA ;

\ n more zero bytes at the end, answered as a span; the block may move.
: GROW ( ^VEC:vector<u8> n -- SPAN:span<u8> )
   {: v:^ u:n :}
   v VEC:COUNT {: at:n :}
   v at u + VEC:ENSURE-N
   v VEC:SPAN at SPAN:SKIP ;

LINEAR: MINT ( ^n -- CMD:command )
LINEAR: ERASE ( CMD:command -- ^n )

: CTX ( CMD:command -- CMD:command ^n )
   ERASE dup MINT swap ;

: CAPTURE-RESET ( ^n -- ) {: h:^ :}
   0 h OUT-LEN !
   0 h ERR-LEN !
   0 h FAILED !
   1 h EXITED !
   0 h TIMED-OUT !
   0 h CODE !
   0 h CPU !
   0 h PEAK ! ;

: CLEAR-BUILD ( ^n -- )
   {: h:^ :}
   h ARG-BYTES @ 0 VEC:RESIZE
   h ENV-BYTES @ 0 VEC:RESIZE
   h IN-BYTES @ 0 VEC:RESIZE
   h ARG-OFF @ 0 VEC:RESIZE
   h ENV-OFF @ 0 VEC:RESIZE
   h PLACED @ 0 VEC:RESIZE
   h UNSET-BYTES @ 0 VEC:RESIZE
   h UNSET-OFF @ 0 VEC:RESIZE
   0 h CWD-LEN !
   1 h INHERIT !
   0 h REAPS !
   PROCESS:NO-FD h CANCEL-FD !
   h CAPTURE-RESET ;

: INIT-MEMBERS ( ^n -- )
   {: h:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW h ARG-BYTES !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW h ENV-BYTES !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW h IN-BYTES !
   HEAP:ALLOCATOR 0 [type] ^u8 VEC:NEW h ARGV-VEC !
   HEAP:ALLOCATOR 0 [type] ^u8 VEC:NEW h ENVP-VEC !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h ENV-NAMES !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h ARG-OFF !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h ENV-OFF !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h PLACED !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW h UNSET-BYTES !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW h UNSET-OFF !
   h CLEAR-BUILD ;

: RELEASE-REGION ( ^u8 n -- ) {: base:^ cap:n :}
   cap 0= if exit then
   base cap MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ Pop the context first, so a failing disposer cannot leave a freed context on
\ the chain; a member never initialised is a zero vector cell, which DELETE
\ ignores.
: CLOSE ( -- )
   INNER @ {: h:^ :}
   h OUTER @ INNER !
   h ARG-BYTES @ VEC:DELETE
   h ENV-BYTES @ VEC:DELETE
   h IN-BYTES @ VEC:DELETE
   h ARGV-VEC @ VEC:DELETE
   h ENVP-VEC @ VEC:DELETE
   h ENV-NAMES @ VEC:DELETE
   h ARG-OFF @ VEC:DELETE
   h ENV-OFF @ VEC:DELETE
   h PLACED @ VEC:DELETE
   h UNSET-BYTES @ VEC:DELETE
   h UNSET-OFF @ VEC:DELETE
   h OUT-BASE @ h OUT-CAP @ RELEASE-REGION
   h ERR-BASE @ h ERR-CAP @ RELEASE-REGION
   h CTX-CELLS MEM:CELLS-ALLOC-COUNT MEM:RELEASE-CELLS ;

\ Everything that can throw runs here, inside the region CLOSE protects.
: RUN-BODY ( R [ R CMD:command -- S CMD:command ] -- S )
   INNER @ INIT-MEMBERS
   >r INNER @ MINT r> execute ERASE INNER @ <> if E-HANDLE throw then ;

\ Allocation and linking only, so nothing between them can throw.
: OPEN ( -- )
   CTX-CELLS MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS {: h:^ :}
   INNER @ h OUTER !
   h INNER ! ;

public

\ The body hands back the token it was given; any other, such as an outer
\ scope's token swapped in, is rejected with CMD:E-HANDLE, and the scope still
\ frees exactly the context it opened. A throw out of the body loses the token
\ with the stack and the cleanup frees by pointer, so `catch` belongs outside.
: WITH-COMMAND ( R [ R CMD:command -- S CMD:command ] -- S )
   OPEN
   [: RUN-BODY ;] [: CLOSE ;] finally ;

\ Forget the arguments, entries, unset names, stdin, directory, placements, lent
\ descriptor, ENV-HERMETIC, REAPED and last outcome; the storage stays for reuse.
: RESET ( CMD:command -- CMD:command )
   CTX CLEAR-BUILD ;

\ Lend a pipe's read end until the next run returns or throws. Another task
\ writes or closes its writer; it never mutates a running command. PROCESS:NO-FD
\ disconnects. The owner must keep the read end open through run completion.
\ A byte or a closed writer cancels the run: it kills the child's tree, reaps
\ the child, closes its captures and throws E-PROC-CANCELLED. A completion
\ already collected wins, and PROCESS:STOP is answered first. The descriptor is
\ never read or closed, so a byte left from one request cancels the next run:
\ drain or replace the pipe before lending it again.
: CANCEL-FD! ( CMD:command fd -- CMD:command ) {: fd:fd :}
   CTX {: h:^ :}
   fd FD>N h CANCEL-FD ! ;

private

: CSTR+ ( str ^VEC:vector<u8> -- )
   {: s:str buf:^ :}
   s  buf s STR:LEN FFI:CSTR-ROOM GROW  FFI:CSTR drop ;

\ Offsets, not addresses: the buffer moves as it grows until PREPARE. A
\ rejected entry leaves no bytes and no offset.
: ENTRY ( ^VEC:vector<u8> ^VEC:vector<n> [ -- ] -- )
   {: buf:^ offs:^ w :}
   buf VEC:COUNT {: at:n :}
   [: w execute  at offs VEC:PUSH ! ;] catch {: code:n :}
   code 0= if exit then
   buf at VEC:RESIZE-N  code throw ;

public

: ARG+ ( CMD:command str -- CMD:command ) {: s:str :}
   CTX {: h:^ :}
   s STR:LEN 0 < if E-PROC-OUTPUT throw then
   h ARG-BYTES @ h ARG-OFF @ [: s h ARG-BYTES @ CSTR+ ;] ENTRY ;

: ENV-ENTRY+ ( CMD:command str -- CMD:command ) {: s:str :}
   CTX {: h:^ :}
   s STR:LEN 0 < if E-PROC-ENV throw then
   s PROC-ENV-CHECK-ENTRY
   h ENV-BYTES @ h ENV-OFF @ [: s h ENV-BYTES @ CSTR+ ;] ENTRY ;

: ENV+ ( CMD:command str str -- CMD:command )
   {: name:str val:str :}
   CTX {: h:^ :}
   h ENV-BYTES @ h ENV-OFF @
   [: name val
      [: h ENV-BYTES @ swap GROW SPAN:$ STR:DATA ;] PROC-ENV-ENTRY drop ;]
   ENTRY ;

\ A run inherits this process's environment and the PROC-ENV defaults unless
\ ENV-HERMETIC turns that off; on Windows KEEP-ROOT (src/lib/spawn.f) still
\ gives the child this process's SystemRoot unless a caller entry names it.
: ENV-HERMETIC ( CMD:command -- CMD:command )
   CTX 0 swap INHERIT ! ;

\ Until RESET a run spawns its child in a new reaper's group, SIGHUP blocked;
\ at the run's end or this program's, SIGKILL too, the reaper kills each member
\ with its tree, a leaver only via a parent in it. The child leads no group, so
\ it can setsid, and then outlives this program. Windows: a kill-on-close job.
\ A child this program forks without exec holds the reaper's pipe, so while it
\ lives this program's death goes unseen.
: REAPED ( CMD:command -- CMD:command )
   CTX 1 swap REAPS ! ;


\ The next runs' child inherits no variable of this name, neither from this
\ process's environment nor from the PROC-ENV defaults, until RESET; on Windows
\ KEEP-ROOT (src/lib/spawn.f) still gives the child this process's SystemRoot
\ unless a caller entry names it. A caller entry with the same name (ENV+,
\ ENV-ENTRY+) still reaches the child: explicit beats unset. Under
\ ENV-HERMETIC nothing is inherited, so UNSETENV changes nothing.
\ An empty name, a name holding `=` or NUL, or a negative length: E-PROC-ENV.
: UNSETENV ( CMD:command str -- CMD:command )
   {: s:str :}
   CTX {: h:^ :}
   s PROC-ENV-CHECK-NAME
   h UNSET-BYTES @ h UNSET-OFF @ [: s h UNSET-BYTES @ CSTR+ ;] ENTRY ;

private

: CWD-CHECK ( str -- )
   {: s:str :}
   s STR:LEN 0 <= if
      REASON:OPEN  s" the working directory path is empty" REASON:APPEND
      E-PROC-PATH REASON:STOP
   then
   s STR:LEN PATHZ-CAP 1 - > if
      REASON:OPEN  s" the working directory path " REASON:APPEND
      s REASON:SHOWN REASON:QUOTE  s"  is longer than " REASON:APPEND
      PATHZ-CAP 1 - FMT:INT$ REASON:APPEND  s"  bytes" REASON:APPEND
      E-PROC-PATH REASON:STOP
   then
   s FS:DIR? 0= if
      REASON:OPEN  s" the working directory " REASON:APPEND
      s REASON:SHOWN REASON:QUOTE  s"  is not a directory" REASON:APPEND
      E-PROC-PATH REASON:STOP
   then ;

public

\ Run the child from this directory instead of the loader's. A missing path or a
\ non-directory is rejected here, before anything is spawned; RESET clears it.
: CWD! ( CMD:command str -- CMD:command ) {: s:str :}
   CTX {: h:^ :}
   s CWD-CHECK
   s h CWDZ PATHZ-CAP >LEN PROCESS:ZCOPY drop
   s STR:LEN h CWD-LEN ! ;

: IN! ( CMD:command str -- CMD:command ) {: s:str :}
   CTX {: h:^ :}
   s STR:LEN 0 < if E-PROC-OUTPUT throw then
   h IN-BYTES @ 0 VEC:RESIZE
   s h IN-BYTES @ VEC:APPEND ;


\ The child's fd child is the parent's fd parent in every run until RESET or the
\ scope's end, applied after the stdio slots as PROCESS:FD applies it
\ (src/lib/spawn.f). Each scope holds its own placements. CMD never closes a
\ placed fd: a run rejects a closed one (PROCESS:CHECK-FD: E-PROC-SPAWN, EBADF in
\ PROCESS:ERRNO) and no child runs. Either negative: E-PROC-OUTPUT.
: FD+ ( CMD:command fd fd -- CMD:command )
   {: child:fd parent:fd :}
   CTX {: h:^ :}
   child FD>N 0 < parent FD>N 0 < or if E-PROC-OUTPUT throw then
   child FD>N h PLACED @ VEC:PUSH !
   parent FD>N h PLACED @ VEC:PUSH ! ;

private

: UNSET-NAME ( ^n n -- str )
   {: h:^ i:n :}
   h UNSET-BYTES @ VEC-BASE h UNSET-OFF @ i VEC:AT @ + dup ZLEN >str ;


: UNSET? ( ^n ^u8 -- bool )
   {: h:^ z:^ :}
   0 begin dup h UNSET-OFF @ VEC:COUNT < while
      h over UNSET-NAME z z ZLEN >str PROC-ENV-SAME-NAME? if drop PROC-ENV-TRUE exit then
      1+
   repeat drop PROC-ENV-FALSE ;


HB-TARGET-WINDOWS? [if]
\ The envp index of an entry pushed under z's name. Windows matches names
\ ignoring case (PROC-ENV-SAME-NAME?), which a map keyed by the names' bytes
\ cannot index, so each entry is compared with every one pushed before it:
\ n(n-1)/2 comparisons for n names, which OS-PROCESS's insertion sort of the
\ block makes only for a block in reverse order.
: PUSHED ( ^n ^u8 -- option<n> ) {: h:^ z:^ :}
   z z ZLEN >str {: s:str :}
   h ENVP-VEC @ VEC:COUNT 0 ?do
      s h ENVP-VEC @ i VEC:AT @ dup ZLEN >str PROC-ENV-SAME-NAME? if
         i OPTION:SOME unloop exit
      then
   loop OPTION:NONE ;

: PUSHED? ( ^n ^u8 -- bool )
   PUSHED MATCH option
      none OF PROC-ENV-FALSE ENDOF
      some OF drop PROC-ENV-TRUE ENDOF
   ;MATCH ;

: NAMED-PUSH ( ^n ^u8 -- ) {: h:^ z:^ :}
   z h ENVP-VEC @ VEC:PUSH ! ;

: NAMES-INIT ( ^n -- ) drop ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: NAMES ( ^n -- ^n ) ENV-NAMES @ 0 VEC:AT ;

: ENTRY-NAME ( ^u8 -- str ) {: z:^ :}
   z  z z ZLEN >str PROC-ENV-NAME-LEN >str ;

\ The envp index of an entry pushed under z's name.
: PUSHED ( ^n ^u8 -- option<n> ) {: h:^ z:^ :}
   h NAMES z ENTRY-NAME MAP:GET ;

: PUSHED? ( ^n ^u8 -- bool ) {: h:^ z:^ :}
   h NAMES z ENTRY-NAME MAP:HAS? ;

: NAMED-PUSH ( ^n ^u8 -- ) {: h:^ z:^ :}
   h ENVP-VEC @ VEC:COUNT h NAMES z ENTRY-NAME MAP:SET
   z h ENVP-VEC @ VEC:PUSH ! ;

: ENV-COUNT ( ^n -- n ) {: h:^ :}
   h ENV-OFF @ VEC:COUNT
   h INHERIT @ 0= if exit then
   PROC-ENV-DEF-N @ COUNT>N +
   0 begin dup ENVP 0= 0= while 1 + repeat + ;

\ Twice the entries keeps the table at most half full. Keys point at the entries
\ themselves; ENV-BYTES does not grow in PREPARE and inherited entries never move.
: NAMES-INIT ( ^n -- ) {: h:^ :}
   h ENV-COUNT 2 * >COUNT {: cap :}
   h ENV-NAMES @ cap MAP:CELL-COUNT COUNT>N VEC:ENSURE-N
   h ENV-NAMES @ 0 VEC:AT cap MAP:INIT ;
[then]

\ Pushes the entry's address, never a copy: a default is read where
\ PROC-ENV-DEFAULT+ wrote it and a parent entry in this process's environment.
: INHERIT-Z ( ^n ^u8 -- )
   {: h:^ z:^ :}
   h z PUSHED? if exit then
   h z UNSET? if exit then
   h z NAMED-PUSH ;


: INHERIT-DEFAULTS ( ^n -- ) {: h:^ :}
   0 begin dup PROC-ENV-DEF-N @ COUNT>N < while
      h over >IDX PROC-ENV-DEF-SLOT @ INHERIT-Z
      1 +
   repeat drop ;

: INHERIT-PARENT ( ^n -- ) {: h:^ :}
   0 begin dup ENVP 0= 0= while
      h over ENVP INHERIT-Z
      1 +
   repeat drop ;


\ argv: the path, each argument, the NULL. envp: the caller's entries, one per name
\ with its last value, then the inherited ones, the NULL; both rebuilt every run.
: PREPARE ( ^n str -- )
   {: h:^ path:str :}
   path h PATHZ PATHZ-CAP >LEN PROCESS:ZCOPY {: z:^ :}
   h ARGV-VEC @ 0 VEC:RESIZE
   z h ARGV-VEC @ VEC:PUSH !
   h ARG-OFF @ VEC:COUNT 0 ?do
      h ARG-BYTES @ VEC-BASE  h ARG-OFF @ i VEC:AT @ +  h ARGV-VEC @ VEC:PUSH !
   loop
   NULL-PTR h ARGV-VEC @ VEC:PUSH !
   h NAMES-INIT
   h ENVP-VEC @ 0 VEC:RESIZE
   h ENV-OFF @ VEC:COUNT 0 ?do
      h ENV-BYTES @ VEC-BASE  h ENV-OFF @ i VEC:AT @ +  {: z:^ :}
      h z PUSHED MATCH option
         none OF h z NAMED-PUSH ENDOF
         some OF z swap h ENVP-VEC @ swap VEC:AT ! ENDOF
      ;MATCH
   loop
   h INHERIT @ 0<> if h INHERIT-DEFAULTS h INHERIT-PARENT then
   NULL-PTR h ENVP-VEC @ VEC:PUSH ! ;


: PAIRS ( ^n -- n ) PLACED @ VEC:COUNT 2 / ;


\ The pair at idx of PLACED: the child's fd and the parent's.
: PAIR ( ^n n -- fd fd )
   {: h:^ k:n :}
   h PLACED @ 2 k * VEC:AT @ >FD
   h PLACED @ 2 k * 1 + VEC:AT @ >FD ;


: CHECK-PLACED ( ^n -- )
   dup PAIRS 0 ?do dup i PAIR nip PROCESS:CHECK-FD loop drop ;


\ The capture pipes at the child's 0, 1 and 2.
: STDIO ( PROCESS:request -- PROCESS:request )
   0 >FD PROCESS:IN-R @ >FD PROCESS:FD
   1 >FD PROCESS:OUT-W @ >FD PROCESS:FD
   2 >FD PROCESS:ERR-W @ >FD PROCESS:FD ;


: PLACE ( PROCESS:request ^n -- PROCESS:request )
   {: h:^ :}
   h PAIRS 0 ?do h i PAIR PROCESS:FD loop ;


\ The run's request from the context's own storage; FD+'s placements apply after
\ the stdio slots, then join: nothing, or PROCESS:REAPED with the run's reaper.
: REQUEST ( ^n [ PROCESS:request -- PROCESS:request ] -- PROCESS:request )
   {: h:^ join :}
   h PATHZ dup ZLEN >str PROCESS:NEW PROCESS:HERMETIC
   h ARGV-VEC @ 0 VEC:AT PROCESS:ARGV
   h ENVP-VEC @ 0 VEC:AT PROCESS:ENVP
   h CWD-LEN @ 0 > if h CWDZ h CWD-LEN @ >str PROCESS:CWD then
   STDIO
   h PLACE
   join execute ;


: SPAWN ( ^n [ PROCESS:request -- PROCESS:request ] -- ) {: h:^ join :}
   [: h join REQUEST PROCESS:SPAWN ;] PROCESS:CAPTURE-ADOPT-SPAWN ;


\ process.f's growing loop asks for room for `need` bytes and keeps the length
\ itself; the bytes already captured are carried into the larger region.
: GROWN ( n n -- n ) {: need:n cap:n :}
   cap 2 * need max ;

: ROOM ( n ^^u8 ^n n -- ^u8 ) {: need:n base:^ cap:^ len:n :}
   need cap @ <= if base @ exit then
   need cap @ GROWN {: size:n :}
   size MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: fresh:^ :}
   base @ fresh len BYTE-COPY
   base @ cap @ RELEASE-REGION
   fresh base !
   size cap !
   fresh ;

: RUNNING-CONTEXT ( -- ^n )
   RUNNING @ MATCH nullable
      none OF s" process-command.f: a capture sink ran outside a run" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;
: OUT-ROOM ( n -- ^u8 ) RUNNING-CONTEXT {: h:^ :} h OUT-BASE h OUT-CAP PROCESS:OUT-LEN @ ROOM ;
: ERR-ROOM ( n -- ^u8 ) RUNNING-CONTEXT {: h:^ :} h ERR-BASE h ERR-CAP PROCESS:ERR-LEN @ ROOM ;

\ Decompose the ending sum into exited/timed-out flags plus the code cell
\ (all one cell, lossless): exit codes >= 128 stay distinct from signal deaths.
: STORE-OUTCOME ( PROCESS:ending ^n -- )
   {: h:^ :}
   MATCH PROCESS:ending
     exited OF h CODE ! 1 h EXITED ! 0 h TIMED-OUT ! ENDOF
     signaled OF h CODE ! 0 h EXITED ! 0 h TIMED-OUT ! ENDOF
     timeout OF 0 h CODE ! 0 h EXITED ! 1 h TIMED-OUT ! ENDOF
   ;MATCH ;

\ Keeps the run's code, which OUTCOME@ and RC@ throw again with no text.
: RUN-DONE ( n ^n -- )
   {: code:n h:^ :}
   code h FAILED ! ;

\ On every path out of a run, a halt's included: the task's capture keeps
\ neither the context nor its borrowed cancel fd.
: RUN-LEFT ( -- )
   NULLABLE:NONE RUNNING !
   PROCESS:NO-FD PROCESS:CANCEL-FD ! ;

: START-CANCEL ( fd -- )
   FD>N PROCESS:CANCEL-FD !
   PROCESS:STOP-ASK ;

: CAPTURE-JOINED ( ^n fd ms [ PROCESS:request -- PROCESS:request ] -- )
   {: h:^ cancel:fd timeout:ms join :}
   timeout PROCESS:STDIN-CAPTURE-BEGIN
   cancel START-CANCEL
   h join SPAWN
   h IN-BYTES @ VEC:BYTES
   [: OUT-ROOM ;] [: ERR-ROOM ;] PROCESS:RUN-STDIN-GROWING-BOTH-CAPTURE-ENDING-LOOP ;

\ Constant text only, so the capture's stated text stays.
: STOP ( PROCESS:reaper -- )
   {: rp :}
   [: rp PROCESS:REAPER-STOP ;] catch {: code:n :}
   code 0= if exit then
   2 s\" process-command: a run's reaper did not stop\n" write drop
   code throw ;

\ The reaper starts before the capture opens anything and stops on every way
\ out of it, a halt included; `finally` keeps the capture's code over the stop's.
: REAPED-CAPTURE ( ^n fd ms -- )
   {: h:^ cancel:fd timeout:ms :}
   PROCESS:REAPER-START {: rp :}
   [: h cancel timeout [: rp PROCESS:REAPED ;] CAPTURE-JOINED ;]
   [: rp STOP ;] finally ;

: CAPTURE ( ^n fd ms -- ^n fd ms )
   {: h:^ cancel:fd timeout:ms :}
   h REAPS @ 0<> if
      h cancel timeout REAPED-CAPTURE
   else
      h cancel timeout [: ;] CAPTURE-JOINED
   then
   h cancel timeout ;

: OUTCOME-OF ( ^n -- PROCESS:ending ) {: h:^ :}
   h FAILED @ dup 0<> if throw then drop
   h TIMED-OUT @ 0<> if PROCESS-ENDING:TIMEOUT exit then
   h EXITED @ 0<> if h CODE @ PROCESS-ENDING:EXITED exit then
   h CODE @ PROCESS-ENDING:SIGNALED ;

\ A caught code is thrown here, in the body that caught it, so it keeps its
\ stated text.
: RUN-CAPTURE ( ^n str ms -- )
   {: h:^ path:str timeout:ms :}
   h CANCEL-FD @ >FD {: cancel:fd :}
   PROCESS:NO-FD h CANCEL-FD !
   path PROC-ARGV-CHECK-PATH
   h CHECK-PLACED
   h path PREPARE
   h CAPTURE-RESET
   h NULLABLE:SOME RUNNING !
   h cancel timeout [: [: CAPTURE ;] [: RUN-LEFT ;] finally ;] catch
   {: code:n :} drop 2drop
   PROCESS:OUT-LEN @ h OUT-LEN !
   PROCESS:ERR-LEN @ h ERR-LEN !
   PROCESS:CPU @ h CPU !
   PROCESS:PEAK @ h PEAK !
   code h RUN-DONE
   code 0<> if code throw then
   PROCESS:CAPTURE-FINISH-ENDING h STORE-OUTCOME 2drop ;

public

: OUTCOME@ ( CMD:command -- CMD:command PROCESS:ending )
   CTX OUTCOME-OF ;

\ Run the prepared command at path, feed it the stdin and capture both streams
\ whole; ms bounds the child from its start, so the wait to spawn it is not
\ counted, and a deadline-killed run answers PROCESS-ENDING:TIMEOUT. A spawn failure, a
\ rejected path or placed fd and cancellation throw their own codes; a path or
\ closed placed fd rejected before the run leaves the previous outcome in place.
: RUN-OUTCOME ( CMD:command str ms -- CMD:command PROCESS:ending )
   {: path:str timeout:ms :}
   CTX {: h:^ :}
   h path timeout RUN-CAPTURE
   h OUTCOME-OF ;

\ The stored outcome's completion rc as a result<n,n>: ok = clean exit (0), err =
\ the nonzero completion code (a nonzero exit code, or 128+signal). A run its
\ deadline killed has no completion code: RC@ and RUN-RC throw E-PROC-TIMEOUT for
\ it (PROCESS:ENDING>RC), and only a caller that acts on the deadline reads it as
\ data through OUTCOME@ or RUN-OUTCOME.
: RC@ ( CMD:command -- CMD:command result<n,n> )
   OUTCOME@ PROCESS:ENDING>RC PROCESS:RC>RESULT ;

: RUN-RC ( CMD:command str ms -- CMD:command result<n,n> )
   RUN-OUTCOME drop RC@ ;

\ The last run's child's user plus system CPU time, as its reap measured it, a
\ deadline-killed child's included; 0 when no child was reaped.
: CPU-NS@ ( CMD:command -- CMD:command ns )
   CTX CPU @ >NS ;

\ The last run's child's peak resident memory, in bytes, as its reap measured
\ it, a deadline-killed child's included; 0 when no child was reaped. On Linux
\ it is the larger of the program's own peak and the highest resident size
\ this process has ever reached, so it shows a program's memory only above
\ this process's own high-water mark; on Windows, and by its documentation on
\ macOS, it is the program's own peak. OS-PROCESS:USAGE-PEAK says why.
: PEAK-MEM@ ( CMD:command -- CMD:command n )
   CTX PEAK @ ;

\ OUT$ and ERR$ are borrowed until the next run, RESET or the end of the scope.
: OUT$ ( CMD:command -- CMD:command str )
   CTX {: h:^ :}
   h OUT-BASE @ h OUT-LEN @ >str ;

: ERR$ ( CMD:command -- CMD:command str )
   CTX {: h:^ :}
   h ERR-BASE @ h ERR-LEN @ >str ;

\ RUN-OUTCOME, then: a clean exit returns; any other completion writes ERR$ to
\ this process's stderr and throws code, which must be nonzero; a deadline-killed
\ run throws E-PROC-TIMEOUT (PROCESS:ENDING>RC).
: RUN ( CMD:command str ms n -- CMD:command )
   {: path:str timeout:ms code:n :}
   path timeout RUN-OUTCOME PROCESS:ENDING>RC RC>N 0= if exit then
   ERR$ {: err:str :}
   FD:STDERR err FD:WRITE-FULL code throw ;

;package
