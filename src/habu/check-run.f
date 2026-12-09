\ check-run.f - the machine of `hb --check`: a load in which a word that acts
\ outside the process does not run. The interpreter asks it at each top-level
\ step, a word or a tick.
\
\   OFF     every load and build: the interpreter reads STATE and nothing else
\   EXACT   everything so far ran as the load runs it
\   LOOSE   some word did not run, so memory may differ from the load's
\   ENDED   the program's end was reached, or a stop was recorded
\
\   state         input                              action               next
\   OFF           START                                                   EXACT
\   EXACT, LOOSE  a step that may run                it runs              same
\   EXACT         a throw, a `die`, a fault          the load's           ENDED
\   LOOSE         a throw                            as one that may not  LOOSE
\                                                    run
\   LOOSE         `die`, a rejection's end           the stop record      ENDED
\   EXACT, LOOSE  a step that may not run, and       it is skipped        LOOSE
\                 its type tells what it would do
\   EXACT, LOOSE  a step that may not run, and       the stop record      ENDED
\                 only its run tells
\   EXACT, LOOSE  the program's end                                       ENDED
\
\ A step may run when its word does not act, was not rejected in this load and
\ takes no unknown cell. A skipped step's cells are dropped and as many zeros as
\ it leaves are pushed, each marked unknown. A mark is kept by its cell's
\ address, so an evaluated text sees its caller's; no mark lies at or above the
\ top of the stack between steps.
\
\ A word the program loaded runs with the multi-error flag off: a rejection it
\ catches is its own, as in the load. From where a run is in LOOSE, its standard
\ error is the null device and no rejection it records is the check's. The
\ checker's rejections at `;` and the interpreter's outside a run stay the load's.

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
EXPORT CHECK:MULTI-ERR?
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

\ ---- standard error during a run in LOOSE --------------------------------------
variable KEPT-ERR        \ a copy of standard error START makes
variable NULL-ERR        \ the null device, opened by START
variable MUTED           \ nonzero while standard error is NULL-ERR's

: MUTE ( -- ) NULL-ERR @ >FD FD:STDERR!  -1 MUTED ! ;

: UNMUTE ( -- )
   MUTED @ 0= if exit then
   KEPT-ERR @ >FD FD:STDERR!  0 MUTED ! ;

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
   sym RECOVERY-LIVE 0<> if s"  was rejected" SAY exit then
   sym CTL-FLAGS-SYM CTL-ACTS and 0<> if s"  acts outside the process" SAY exit then
   s"  threw after a word that did not run" SAY ;

\ Ends the check at the running word, which does what the text says.
: STOPPED ( n n str -- ) {: sym:n why:n what:str :}
   UNMUTE  ENDED STATE !
   SRCLOC:TOKEN$ >str {: t:str :}
   s" E-CHECK-STOPPED" REJECTION:OPEN
   s" the check ends at " SAY  t TICKS  s" , which " SAY  what SAY
   t REJECTION:AT  s" not run; nothing after it is checked" SAY
   sym why BECAUSE
   REJECTION:HELP
   s" put the code after " SAY  t TICKS
   s"  in a file of its own and check that, or load the program to run it" SAY
   EXIT-STATUS:FAILURE REJECTION:END ;

\ Stops when the skipped word's type does not tell what it would do.
: STOP-UNTOLD ( n n -- ) {: sym:n why:n :}
   UNTOLD$ {: what:str :}
   what STR:LEN 0<> if sym why what STOPPED then ;

\ ---- a step's run --------------------------------------------------------------
variable LOOSE-SYM       \ the word whose skip left EXACT
variable LOOSE-AT        \ the COUNTED a run that went LOOSE drops back to
variable IN-RUN          \ nonzero while a step runs
variable ALONE-AT        \ COUNTED where the flag went off

\ The rejections that are the check's so far, while the multi-error flag is on.
: COUNTED ( -- n ) REJECTION:TALLY MULTI-ERR-BASE @ - ;

: LOOSEN ( n -- ) {: sym:n :}
   STATE @ EXACT <> if exit then
   sym LOOSE-SYM !  LOOSE STATE !
   IN-RUN @ 0<> if  MUTE  COUNTED LOOSE-AT !  then ;

\ Runs q, the step's word, and answers its throw; own tells a word the program
\ loaded. Not the check's: what it recorded from where it is in LOOSE, and all
\ it recorded if it is own and returned or went LOOSE. Only the outermost run
\ unmutes, and a run inside a run puts back the flag it found.
: RUN-STEP ( [ -- ] bool -- n ) {: q own:bool :}
   COUNTED  IN-RUN @ 0<>  MULTI-ERR?  LOOSE?  {: start:n outer:bool multi:bool loose:bool :}
   loose  MUTED @ 0=  and if MUTE then
   -1 IN-RUN !
   own multi and if  start ALONE-AT !  0 MULTI-ERR !  then
   q catch {: rc:n :}
   own multi and if -1 MULTI-ERR ! then
   outer 0= if  0 IN-RUN !  UNMUTE  then
   own rc 0= and  LOOSE?  or if
      own loose or if start else LOOSE-AT @ then {: from:n :}
      REJECTION:TALLY from - MULTI-ERR-BASE !
      loose 0=  LOOSE?  and if from LOOSE-AT ! then
   then
   rc ;

\ The definitions the load rejected.
: REJECTED ( -- n )
   MULTI-ERR? if COUNTED else ALONE-AT @ then ;

\ ---- the check's start and ends ------------------------------------------------
: START ( -- )
   FD:STDERR FD:DUPLICATE FD>N KEPT-ERR !
   OS-FILE:NULL-PATH STR:DATA FS:O-WRONLY 0 OS-FILE:OPEN {: n:n :}
   n 0 < if E-FS-OPEN ERRNO-FAIL then
   n >FD FD:FD-CLOEXEC!  n NULL-ERR !
   MULTI-ERR-BEGIN  -1 TOP-ASKED !  EXACT STATE ! ;

\ The program's end, reached or thrown past: whether a definition was rejected.
: FINISH ( -- bool )
   ENDED STATE !  REJECTED 0<>  MULTI-ERR-END drop ;

\ As the process exits: before FINISH, only a `die` the program ran reaches it, or a
\ rejection that ends the process, with its own status unless a run in LOOSE made it.
: EXITING ( -- )
   REJECTION:ENDED?  MUTED @ 0=  and if exit then
   STATE @ case
      LOOSE of
         LOOSE-SYM @ EARLIER s" ends the process" STOPPED
      endof
      EXACT of
         REJECTED 0<> if ENDED STATE !  s" " EXIT-STATUS:REJECTED die then
      endof
   endcase ;

;package
