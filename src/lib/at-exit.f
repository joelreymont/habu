\ at-exit.f - the actions a process runs when it exits. This file owns the
\ engine's process-exit vector: the engine clears it and calls it once just
\ before the exit_group of a normal top-level exit, a `die`, an uncaught throw
\ or a stripped program's return from MAIN, and the vector runs the actions.
\ A forked child keeps the actions and starts with no exit owner, so when it
\ exits it runs the actions not yet taken, even when it forked while another
\ thread ran them. A build's space loads a second copy, whose RUN-ACTIONS goes to the
\ space's own vector cell, which only the linker calls.
\ STORAGE CLASS. PROCESS-WIDE: one list of actions.

require src/lib/prelude.f
require src/lib/error.f
require src/core/rejection.f
require src/lib/arena.f

package AT-EXIT
private
EXPORT BOOT:EXIT-VECTOR
EXPORT BOOT:MAIN-REGION
EXPORT BOOT:xt!

\ An action's entry: the address of the entry added before it, 0 for none, and
\ the action.
STRUCTURE entry DERIVE addr
   FIELD older n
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

\ NEWEST is the newest entry not yet taken, 0 for none. POOL and NEWEST are
\ scratch numbers, so a built program starts with no actions: a typed address
\ cell is never scratch.
SCRATCH-VARIABLE NEWEST
\ The newest entry not yet taken of those HOLD found, 0 for none.
SCRATCH-VARIABLE KEPT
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

\ HOLD's test: false until HOLD runs.
TYPED-VARIABLE HELD [ -- bool ]

\ The newest action, taken off; false when none is left. While HELD answers true
\ those added since HOLD are dropped first.
: TAKE ( -- [ -- ] bool )
   LOCK
   HELD @ execute if KEPT @ NEWEST ! then
   NEWEST @ {: at:n :}
   at 0= if UNLOCK [: ;] false exit then
   at >ENTRY {: r:^ :}
   at KEPT @ = if r ENTRY-OLDER @ KEPT ! then
   r ENTRY-OLDER @ NEWEST !
   r ENTRY-RUN @
   UNLOCK true ;

\ What the vector calls, RUN-ACTIONS unless RUN-BY: typed, so the native
\ compiler knows the call's convention; never empty once this file loads.
TYPED-VARIABLE RUNNER [ -- ]

: ARM ( -- )
   VECTOR @ XT>N 0= if RUNNER @ VECTOR ! then ;

\ Arms the cleared vector before each action, so an action's `die` or throw
\ re-enters RUNNER; the process ends with the last `die`'s or throw's code.
: RUN-ACTIONS ( -- )
   begin TAKE while
      ARM
      ERROR:TOP-LEVEL
   repeat
   drop ;

: RUNNER-INIT ( -- )
   [: RUN-ACTIONS ;] RUNNER !  [: false ;] HELD ! ;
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

\ Drops every action added since HOLD, none of them run.
: DROP-ADDED ( -- )
   LOCK KEPT @ NEWEST ! UNLOCK ;

\ No action added from now on runs while q answers true; those there now do.
: HOLD ( [ -- bool ] -- ) {: q :}
   LOCK  NEWEST @ KEPT !  q HELD !  UNLOCK ;

\ The process's exit runs q in place of RUN-ACTIONS, which q calls after its own
\ work.
: RUN-BY ( [ -- ] -- ) {: q :}
   q RUNNER !  q VECTOR xt! ;

: REPORT ( n -- )
   {: code:n :}
   code 0= if exit then
   REJECTION:RELEASE
   code ERROR:UNCAUGHT ;

public

\ The status the process is exiting with, as an action the exit runs reads it:
\ 0 for a normal end, else its `die`'s or uncaught throw's; an action's own
\ `die` or throw changes it for the actions after it. It holds only while the
\ exit runs the actions: before that, and in an action RUN-NOW runs, it is no
\ exit's status.
: EXIT-CODE ( -- n ) MAIN-REGION EXIT-CODE-CELL + cell-view @ ;

\ As RUN-ACTIONS, for a process about to end some other way: a throw is reported on fd 2
\ and the rest still run; a thread that exits meanwhile ends the process itself.
: RUN-NOW ( -- )
   begin TAKE while
      ARM
      catch REPORT
   repeat
   drop ;

;package
