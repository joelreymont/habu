\ check-run.f - the machine of `hb --check`: a load in which a word that acts
\ outside the process does not run. The interpreter asks it at each top-level
\ step, a word or a tick, and tells it where each source it reads starts and
\ ends. Its state is a verdict and a place:
\
\   OFF       every load and build: the interpreter reads STATE and nothing else
\   EXACT     everything so far ran as the load runs it
\   LOOSE     some word did not run, so memory may differ from the load's
\   ENDED     the program's end was reached, or a stop was recorded
\
\   READ      the interpreter reads source
\   RUN       a step's word runs
\   OWN       a word the program loaded runs, or a step inside one
\   OWN-READ  the interpreter reads a source inside OWN
\
\ Every move between states is GO's. In LOOSE at RUN or OWN, and only there,
\ standard error is the null device and nothing recorded is the check's: GO
\ mutes it entering such a state and, leaving it, puts it back and drops from
\ the count what was recorded since. At OWN and OWN-READ the multi-error flag
\ is off, so a rejection throws and a word that catches it owns it, as in the
\ load. The definitions rejected, REJECTED, are the count; at OWN and OWN-READ
\ the count as the outermost OWN began, OWN-AT.
\
\   state           input                        next            count, status
\   OFF             START                        EXACT READ
\   EXACT, LOOSE    a step that may run:
\     READ            a word the program loaded  OWN             OWN-AT := count
\     READ            another word               RUN
\     OWN-READ        any word                   OWN
\   EXACT, LOOSE    the step's run returns       the place it    the count as the
\                                                left            run began, for OWN
\   EXACT           the step's run throws        the place it    the load's
\                                                left
\   LOOSE           the step's run throws        as a step that may not run
\   LOOSE           the step's run at RUN        as a throw
\                   records a rejection and
\                   returns
\   EXACT, LOOSE    a step that may not run, and LOOSE
\                   its type tells what it does
\   EXACT, LOOSE    a step that may not run, and ENDED           the stop record;
\                   only its run tells                           70 if REJECTED,
\                                                                else 1
\   EXACT, LOOSE    a source starts:
\     RUN, READ                                  READ
\     OWN, OWN-READ                              OWN-READ
\   EXACT, LOOSE    the source ends or throws    the place it
\                                                left
\   EXACT           `die`                        ENDED           70 if REJECTED,
\                                                                else the die's
\   LOOSE           `die`; a rejection's end at  ENDED           as a step only
\                   RUN or OWN                                   whose run tells
\   EXACT, LOOSE    a rejection's end elsewhere  ENDED           the load's
\   EXACT, LOOSE    the program's end            ENDED READ      70 if REJECTED
\
\ A step may run when its word does not act, was not rejected in this load and
\ takes no unknown cell. A skipped step's cells are dropped and as many zeros as
\ it leaves are pushed, each marked unknown. A mark is kept by its cell's
\ address, so an evaluated text sees its caller's; no mark lies at or above the
\ top of the stack between steps.

require src/core/exit-status.f
require src/lib/prelude.f
require src/core/rejection.f
require src/habu/layout.f
require src/core/top-row.f
require src/lib/error.f
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/fd.f

package CHECK-RUN
private

EXPORT BOOT:data-base
EXPORT CHECK:TOP-ASKED
EXPORT CHECK:ACTS-FROM
EXPORT CHECK:CK-CLOSED-SYM
EXPORT CHECK:MULTI-ERR
EXPORT CHECK:MULTI-ERR-BASE
EXPORT CHECK:MULTI-ERR-BEGIN
EXPORT CHECK:MULTI-ERR-END
EXPORT CHECK:STEP-SYM
EXPORT CHECK:STEP-FACTS
EXPORT CHECK:STEP-TAKEN
EXPORT CHECK:STEP-LEFT
EXPORT CHECK:STEP-LOST
EXPORT CHECK:CTL-ACTS
EXPORT CHECK:CTL-DEAD
EXPORT CHECK:CTL-PARSES
EXPORT CHECK:CTL-READS-MORE
EXPORT CHECK:CTL-ROOTS
EXPORT CHECK:CTL-FLAGS-SYM
EXPORT CHECK:RECOVERY-LIVE
EXPORT CHECK:PDECL-FIND
EXPORT CHECK:SYM-PKG$
EXPORT CHECK:PACKAGE-NAME$
EXPORT CHECK:SYM-SPELLING$
EXPORT CHECK:SYM-ENTRY
EXPORT CHECK:SYM.VIS
EXPORT FD:ERRNO-FAIL

0 constant OFF
1 constant EXACT
2 constant LOOSE
3 constant ENDED
variable STATE
OFF STATE !

: ON? ( -- bool ) STATE @ OFF <> ;
: LOOSE? ( -- bool ) STATE @ LOOSE = ;

\ ---- why a word acts -----------------------------------------------------------
\ Per definition of this load that acts, its symbol and the first word it names
\ that acts; per constant of an unknown cell, the word that left it unknown.
DYNAMIC-BUFFER FROM-WORD n
DYNAMIC-BUFFER FROM-CAUSE n
variable FROM-N
variable FROM-CAP

: FROM+ ( n n -- ) {: sym:n cause:n :}
   FROM-N @ FROM-CAP @ = if
      FROM-CAP @ 0= if 256 else FROM-CAP @ 2 * then
      dup FROM-WORD-RESERVE  dup FROM-CAUSE-RESERVE  FROM-CAP !
   then
   sym FROM-N @ FROM-WORD !  cause FROM-N @ FROM-CAUSE !
   FROM-N @ 1 + FROM-N ! ;

\ Another package's private word is no word the definition's source can name.
: NAMEABLE? ( n n -- bool ) {: sym:n cause:n :}
   cause SYM-ENTRY SYM.VIS @ SYM-PRIVATE <> if true exit then
   sym SYM-PKG$ cause SYM-PKG$ STR:=CI ;

\ The definition that just closed.
: CLOSED ( -- )
   CK-CLOSED-SYM @ ACTS-FROM @ {: sym:n cause:n :}
   sym 0=  cause 0=  or if exit then
   sym cause NAMEABLE? if sym cause FROM+ then ;

\ The word that acts which sym reaches: a word only names older ones, so each
\ pair is sought below the last.
: CAUSE-OF ( n -- n ) {: sym:n :}
   sym FROM-N @ begin dup 0 > while
      1 -
      2dup FROM-WORD @ = if nip dup FROM-CAUSE @ swap then
   repeat drop ;

\ ---- unknown cells -------------------------------------------------------------
DYNAMIC-BUFFER MARK-AT n       \ the cell's address
DYNAMIC-BUFFER MARK-SYM n      \ the word that left it unknown
variable MARKS-N
variable MARKS-CAP

: CELL-AT ( n -- n ) cells  data-base STACK-ABI:BASE-CELL + @ + ;

: MARK+ ( n n -- ) {: at:n sym:n :}
   MARKS-N @ MARKS-CAP @ = if
      MARKS-CAP @ 0= if 64 else MARKS-CAP @ 2 * then
      dup MARK-AT-RESERVE  dup MARK-SYM-RESERVE  MARKS-CAP !
   then
   at MARKS-N @ MARK-AT !  sym MARKS-N @ MARK-SYM !
   MARKS-N @ 1 + MARKS-N ! ;

\ Marks the u stack cells from position p.
: MARK ( n n n -- ) {: p:n u:n sym:n :}
   u 0 ?do p i + CELL-AT sym MARK+ loop ;

\ Clears the marks of the cells at addresses [lo, hi).
: UNMARK ( n n -- ) {: lo:n hi:n :}
   0 MARKS-N @ 0 ?do
      i MARK-AT @ {: at:n :}
      at lo >=  at hi <  and 0= if
         at over MARK-AT !  i MARK-SYM @ over MARK-SYM !  1 +
      then
   loop MARKS-N ! ;

\ Clears the marks of the u cells a step that ran left at position p, then of
\ every cell from the top of the stack, position t, on.
: RAN ( n n n -- ) {: p:n u:n t:n :}
   MARKS-N @ 0= if exit then
   p CELL-AT  p u + CELL-AT UNMARK
   t CELL-AT  data-base STACK-ABI:CAP-CELL + @ CELL / CELL-AT UNMARK ;

\ The word that left one of the u cells from position p unknown, false for none.
: MARKED ( n n -- n bool ) {: p:n u:n :}
   MARKS-N @ 0 ?do
      i MARK-AT @ {: at:n :}
      at p CELL-AT >=  at p u + CELL-AT <  and if i MARK-SYM @ true unloop exit then
   loop
   0 false ;

\ ---- the answer for the step the checker just typed ----------------------------
0 constant MAY-RUN
1 constant ITSELF        \ the word acts, was rejected or threw
2 constant UNKNOWN       \ it takes an unknown cell
3 constant EARLIER       \ a word before it did not run
4 constant REJECTS       \ its run recorded a rejection and returned

\ For the step that began with had cells, why it may not run and the word that
\ caused it.
: VERDICT ( n -- n n ) {: had:n :}
   STEP-SYM @ {: sym:n :}
   STEP-LOST @ 0<> if sym ITSELF exit then
   STEP-FACTS @ CTL-ACTS and 0<> if sym CAUSE-OF ITSELF exit then
   had STEP-TAKEN @ - STEP-TAKEN @ MARKED if UNKNOWN exit then
   drop 0 MAY-RUN ;

\ The tokens the word reads from the source, false when only its run tells.
: READS ( -- n bool )
   STEP-SYM @ PDECL-FIND {: cnt:n ends:str kept:bool :}
   kept  ends STR:LEN 0=  and if cnt true exit then
   0  STEP-FACTS @ CTL-PARSES CTL-READS-MORE or and 0= ;

: FACT? ( n -- bool ) STEP-FACTS @ and 0<> ;

\ What only the word's run tells; empty when its type tells all a skip needs.
: UNTOLD$ ( -- str )
   CTL-RENDERS FACT? if s" may define words or load source" exit then
   CTL-CREATES CTL-NOMINAL or FACT? if s" may define a name" exit then
   CTL-ROOTS FACT? if s" may move the source root" exit then
   READS nip 0= if s" reads source text whose length only its run tells" exit then
   CTL-DEAD FACT? if s" does not return" exit then
   STEP-LEFT @ 0 < if s" leaves cells its effect does not count" exit then
   s" " ;

\ ---- the place and standard error ----------------------------------------------
0 constant READ
1 constant RUN
2 constant OWN
3 constant OWN-READ
variable WHERE
READ WHERE !
variable KEPT-ERR        \ a copy of standard error START makes
variable NULL-ERR        \ the null device, opened by START
variable MUTE-AT         \ REJECTION:TALLY as standard error went to NULL-ERR
variable OWN-AT          \ the count as the outermost OWN began
variable LOOSE-SYM       \ the word whose skip left EXACT
variable DROPPED         \ the records GO dropped in the running step's run, a
                         \ nested step's aside

: ALONE? ( n -- bool ) {: w:n :} w OWN =  w OWN-READ =  or ;

: MUTED? ( -- bool ) LOOSE?  WHERE @ RUN =  WHERE @ OWN =  or  and ;

\ The rejections that are the check's so far, while the multi-error flag is on.
: COUNTED ( -- n ) REJECTION:TALLY MULTI-ERR-BASE @ - ;

\ Moves the machine to verdict s at place w.
: GO ( n n -- ) {: s:n w:n :}
   MUTED? {: was:bool :}
   s STATE !  w WHERE !
   w ALONE? if 0 else -1 then MULTI-ERR !
   MUTED? {: now:bool :}
   now  was 0=  and if  NULL-ERR @ >FD FD:STDERR!  REJECTION:TALLY MUTE-AT !  exit then
   was  now 0=  and if
      KEPT-ERR @ >FD FD:STDERR!
      REJECTION:TALLY MUTE-AT @ -
      dup MULTI-ERR-BASE @ +  MULTI-ERR-BASE !  DROPPED @ +  DROPPED !
   then ;

: LOOSEN ( n -- ) {: sym:n :}
   STATE @ EXACT <> if exit then
   sym LOOSE-SYM !  LOOSE WHERE @ GO ;

\ The definitions the load rejected.
: REJECTED ( -- n )
   WHERE @ ALONE? if OWN-AT @ else COUNTED then ;

\ ---- the stop ------------------------------------------------------------------
: SAY ( str -- ) REJECTION:EMIT-STR ;
: TICKS ( str -- ) 96 REJECTION:EMIT1  SAY  96 REJECTION:EMIT1 ;

: SAY-WORD ( n -- ) {: sym:n :}
   96 REJECTION:EMIT1
   sym SYM-PKG$ STR:LEN 0<> if sym SYM-PKG$ PACKAGE-NAME$ SAY  s" :" SAY then
   sym SYM-SPELLING$ SAY
   96 REJECTION:EMIT1 ;

: BECAUSE ( n n -- ) {: sym:n why:n :}
   s" because" REJECTION:NOTE
   why UNKNOWN = if s" it takes a value that is not known: " SAY then
   why EARLIER = if s" a word before it did not run: " SAY then
   sym SAY-WORD
   why REJECTS = if s"  was rejected after a word that did not run" SAY exit then
   sym RECOVERY-LIVE 0<> if s"  was rejected" SAY exit then
   sym CTL-FLAGS-SYM CTL-ACTS and 0<> if s"  acts outside the process" SAY exit then
   s"  threw after a word that did not run" SAY ;

\ Ends the check at the token t, whose word does what the text says.
: STOPPED ( str n n str -- ) {: t:str sym:n why:n what:str :}
   ENDED WHERE @ GO
   REJECTED 0<> if EXIT-STATUS:REJECTED else EXIT-STATUS:FAILURE then {: rc:n :}
   s" E-CHECK-STOPPED" REJECTION:OPEN
   s" the check ends at " SAY  t TICKS  s" , which " SAY  what SAY
   t REJECTION:AT  s" not run; nothing after it is checked" SAY
   sym why BECAUSE
   REJECTION:HELP
   \ after where the step ended: a run that read source moved past t
   s" put the code after " SAY  SRCLOC:TOKEN$ >str TICKS
   s"  in a file of its own and check that, or load the program to run it" SAY
   rc REJECTION:END ;

\ Stops at the token t when the skipped word's type does not tell what it would
\ do.
: STOP-UNTOLD ( str n n -- ) {: t:str sym:n why:n :}
   UNTOLD$ {: what:str :}
   what STR:LEN 0<> if t sym why what STOPPED then ;

\ ---- a step's run and a source's reading ----------------------------------------
\ Runs q, the step's word, and answers its throw and why it counts as not run:
\ MAY-RUN when it returned, else ITSELF; own tells a word the program loaded. A
\ run at RUN that recorded a rejection there, which the multi-error flag keeps
\ and returns from, answers the throw it would be without the flag and REJECTS.
: RUN-STEP ( [ -- ] bool -- n n ) {: q own:bool :}
   WHERE @ COUNTED DROPPED @ {: back:n start:n outer:n :}
   back ALONE? own or if OWN else RUN then {: at:n :}
   back ALONE? 0=  own and if start OWN-AT ! then
   0 DROPPED !
   STATE @ at GO
   q catch {: rc:n :}
   STATE @ back GO
   own rc 0= and if REJECTION:TALLY start - MULTI-ERR-BASE ! then
   DROPPED @ {: kept:n :}
   outer DROPPED !
   rc 0=  at RUN =  and  kept 0<> and if EXIT-STATUS:REJECTED REJECTS exit then
   rc  rc 0= if MAY-RUN else ITSELF then ;

\ Runs q, the interpreter reading a source.
: READING ( [ -- ] -- ) {: q :}
   ON? 0= if q execute exit then
   WHERE @ {: back:n :}
   STATE @  back ALONE? if OWN-READ else READ then  GO
   q catch {: rc:n :}
   STATE @ back GO
   rc 0<> if rc throw then ;

\ ---- the check's start and ends ------------------------------------------------
: START ( -- )
   OS-FILE:CLOSE-INHERITED
   FD:STDERR FD:DUPLICATE FD>N KEPT-ERR !
   OS-FILE:NULL-PATH STR:DATA FS:O-WRONLY 0 OS-FILE:OPEN {: n:n :}
   n 0 < if E-FS-OPEN ERRNO-FAIL then
   n >FD FD:FD-CLOEXEC!  n NULL-ERR !
   MULTI-ERR-BEGIN  -1 TOP-ASKED !  EXACT READ GO ;

\ The program's end, reached or thrown past: whether a definition was rejected.
: FINISH ( -- bool )
   ENDED READ GO  REJECTED 0<>  MULTI-ERR-END drop ;

\ As the process exits: before FINISH, only a `die` the program ran reaches it,
\ or a rejection that ends the process.
: EXITING ( -- )
   REJECTION:ENDED?  MUTED? 0=  and if exit then
   STATE @ case
      LOOSE of
         SRCLOC:TOKEN$ >str LOOSE-SYM @ EARLIER s" ends the process" STOPPED
      endof
      EXACT of
         REJECTED 0<> if  ENDED WHERE @ GO  s" " EXIT-STATUS:REJECTED die  then
      endof
   endcase ;

;package
