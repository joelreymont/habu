\ fork-child.f - the resets a process forked through PROC-FORK:RAW runs first:
\ fork copies only the calling thread, so process-wide state another task was
\ part way through (a lock it held, a setup it had begun) would wait for ever in
\ the child. RAW runs every reset in the child alone, before it returns there:
\ a reset frees for the child, never under the parent's holder, in stores and
\ async-signal-safe calls that never throw or block; it takes no lock but one
\ RAW holds across the fork, which the child has freed by then. It resets only
\ state a task may be stopped half way through: a lock whose holder leaves its
\ table whole at every instruction, a setup the child can start over.
\ STORAGE CLASS. PROCESS-WIDE: one list of entries, each in the data of the file
\ that registered it, so a built program keeps its build's resets.

package FORK-CHILD
private
EXPORT BOOT:ptr-cell-mark
EXPORT BOOT:xt!

PERSISTED-PTR-VARIABLE HEAD

\ An entry is the next entry's address, null for none, then the reset.
CAST: >RESET ( ^n -- ^[ -- ] )

: ENTRY-LINK ( ^n -- ^^n ) 0 ptr-field ;
: ENTRY-NEXT ( ^n -- ^n ) ENTRY-LINK @ ;
: ENTRY-RESET ( ^n -- ^[ -- ] ) cell+ >RESET ;

public

\ Registers a reset, from the top level of the file that owns it; the head is
\ published with a store-release, so a child forked mid-way runs the reset or not.
: REGISTER ( [ -- ] -- ) {: q :}
   datum here CELL-VIEW {: entry:^ :}
   here 0 , ptr-cell-mark
   0 ,
   q entry ENTRY-RESET xt!
   HEAD @ entry ENTRY-LINK !
   entry HEAD atomic! ;

\ Runs every registered reset; outside a just-forked child it would free locks
\ live tasks hold.
: RESET ( -- )
   HEAD @ begin dup NULL-PTR <> while  dup ENTRY-RESET @ execute  ENTRY-NEXT  repeat drop ;

;package
