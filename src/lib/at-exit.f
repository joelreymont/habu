\ at-exit.f - the actions a process runs when it exits. This file owns the
\ engine's process-exit vector: the engine clears it and calls it once just
\ before the exit_group of a normal top-level exit, a `die`, an uncaught throw
\ or a stripped program's return from MAIN, and the vector runs the actions.
\ A forked child keeps the actions and starts with no exit owner, so when it
\ exits it runs the actions not yet taken, even when it forked while another
\ thread ran them. A build's space loads a second copy, whose RUN goes to the
\ space's own vector cell, which only the linker calls.
\ STORAGE CLASS. PROCESS-WIDE: one list of actions.

require src/lib/prelude.f
require src/lib/error.f
require src/core/rejection.f
require src/lib/arena.f

package AT-EXIT
private
EXPORT BOOT:EXIT-VECTOR
EXPORT BOOT:xt!

\ An action's entry: the address of the entry added before it, 0 for none, its
\ number, and the action.
STRUCTURE entry DERIVE addr
   FIELD older n
   FIELD num n
   FIELD run [ -- ]
;STRUCTURE
ARENA ENTRIES entry

CAST: >ENTRY ( n -- ^entry )
CAST: ENTRY>N ( ^entry -- n )
CAST: >ARENA ( n -- ^ARENA:arena )
CAST: ARENA>N ( ^ARENA:arena -- n )

\ The entries' arena, 0 until an ADD makes one, never released: its growth only
\ maps, so nothing under the lock can die, and no entry moves under a TAKE.
SCRATCH-VARIABLE POOL

\ NEWEST is the newest entry not yet taken, 0 for none; ADDED, the number
\ APPEND gave the newest entry, 0 for none. All three are scratch numbers, so a
\ built program starts with no actions: a typed address cell is never scratch.
SCRATCH-VARIABLE NEWEST
SCRATCH-VARIABLE ADDED
variable MUTEX

: LOCK ( -- )
   begin 0 1 MUTEX atomic-cas 0= until ;

: UNLOCK ( -- ) 0 MUTEX atomic! ;

\ The vector is an engine DATA cell holding a code pointer; only a private CAST:
\ gives an address a quotation pointee.
CAST: >VECTOR ( n -- ^[ -- ] )
CAST: XT>N ( [ -- ] -- n )

: VECTOR ( -- ^[ -- ] )
   EXIT-VECTOR NULL-PTR - >VECTOR ;

\ The newest entry not yet taken when its number is above mark, else 0.
: AFTER ( n -- n ) {: mark:n :}
   NEWEST @ dup 0= if exit then
   dup >ENTRY ENTRY-NUM @ mark > 0= if drop 0 then ;

\ The newest action whose number is above mark, taken off the list, or false
\ when none is left.
: TAKE ( n -- [ -- ] bool )
   LOCK
   AFTER {: at:n :}
   at 0= if UNLOCK [: ;] false exit then
   at >ENTRY {: r:^ :}
   r ENTRY-OLDER @ NEWEST !
   r ENTRY-RUN @
   UNLOCK true ;

\ RUNNER holds RUN, which the vector calls: a typed cell, so the native
\ compiler knows the call's convention, and never empty once this file loads.
TYPED-VARIABLE RUNNER [ -- ]

: ARM ( -- )
   VECTOR @ XT>N 0= if RUNNER @ VECTOR ! then ;

\ Runs the actions numbered above mark, newest first. The engine clears the
\ vector before it calls RUN, and RUN-SINCE arms it again before each action,
\ which runs as a process root: an action that calls `die` or throws re-enters
\ RUN, the actions left still run, and the process ends with that action's code.
: RUN-SINCE ( n -- ) {: mark:n :}
   begin mark TAKE while
      ARM
      ERROR:TOP-LEVEL
   repeat
   drop ;

: RUN ( -- ) 0 RUN-SINCE ;

: RUNNER-INIT ( -- )
   [: RUN ;] RUNNER ! ;
RUNNER-INIT

: VECTOR-INIT ( -- )
   RUNNER @ VECTOR xt! ;
VECTOR-INIT

\ The entry is written before NEWEST admits it with a store-release, so a child
\ forked mid-ADD has the whole action or none of it.
: APPEND ( [ -- ] -- ) {: q :}
   NEWEST @ begin dup 0<> while
      >ENTRY dup ENTRY-RUN @ XT>N q XT>N = if drop exit then
      ENTRY-OLDER @
   repeat drop
   POOL @ 0= if ARENA:NEW ARENA>N POOL ! then
   POOL @ >ARENA ENTRIES-NEW {: r:^ :}
   q r ENTRY-RUN !
   ADDED @ 1 + dup ADDED !  r ENTRY-NUM !
   NEWEST @ r ENTRY-OLDER !
   r ENTRY>N NEWEST atomic! ;

public

\ Adds an action the process runs once when any thread exits or RUN-NOW runs,
\ after every action added later; an action already added is not added again.
\ An action must not wait on another thread: one that exits while an exit runs
\ the actions blocks until the process ends.
: ADD ( [ -- ] -- )
   LOCK [: APPEND ;] [: UNLOCK ;] finally
   ARM ;

\ The lock, and POOL: a child forked mid-allocation has the arena half changed,
\ so its next ADD makes its own.
: CHILD-RESET ( -- ) 0 POOL ! UNLOCK ;

private

\ The number of the newest action added, taken or not: the actions added after
\ it are those numbered above it.
: EXIT-MARK ( -- n ) ADDED @ ;

\ Drops every action added after mark, none of them run.
: DROP-SINCE ( n -- ) {: mark:n :}
   LOCK
   begin mark AFTER dup 0<> while >ENTRY ENTRY-OLDER @ NEWEST ! repeat drop
   UNLOCK ;

\ The newest action added after mark and not yet taken, as a number, and true;
\ false when none waits.
: ACTION-SINCE ( n -- n bool )
   LOCK AFTER UNLOCK
   dup 0= if false exit then
   >ENTRY ENTRY-RUN @ XT>N true ;

\ The process's exit runs q in place of RUN; q calls RUN after its own work.
: RUN-BY ( [ -- ] -- ) {: q :}
   q RUNNER !  q VECTOR xt! ;

: REPORT ( n -- )
   {: code:n :}
   code 0= if exit then
   REJECTION:RELEASE
   code ERROR:UNCAUGHT ;

public

\ As RUN, for a process about to end some other way: a throw is reported on fd 2
\ and the rest still run; a thread that exits meanwhile ends the process itself.
: RUN-NOW ( -- )
   begin 0 TAKE while
      ARM
      catch REPORT
   repeat
   drop ;

;package
