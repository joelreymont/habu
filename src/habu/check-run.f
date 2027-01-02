\ check-run.f - the machine of `hb --check`: a load in which a word that acts
\ outside the process does not run. The interpreter asks it at each top-level
\ step, a word or a tick, and tells it where each source it reads starts and
\ ends. Its state is a verdict and a place:
\
\   OFF       every load and build: the interpreter reads STATE and nothing else
\   EXACT     everything so far ran as the load runs it
\   LOOSE     some word did not run, so memory may differ from the load's
\   ENDED     the program's end was reached, or a stop was recorded
\   EXITS     the process's exit actions run
\
\   READ      the interpreter reads source
\   RUN       a step's word runs
\   OWN       a word the program loaded runs, or `catch` or a word whose type
\             states it defines nothing runs as a step, or a step inside one
\   OWN-READ  the interpreter reads a source inside OWN
\
\ Every move between states is GO's. In LOOSE at RUN, and only there, standard
\ error and the JSON lines of `--json` go to the null device and nothing
\ recorded is the check's: GO mutes both entering that state and, leaving it,
\ puts them back and drops from the count what was recorded since. Under
\ `--json` a record written at READ, at RUN in EXACT or in ENDED is the
\ check's, JSON on its descriptor whatever the program set: GO sets a capture
\ the program left on aside there, and puts it back where a word of the
\ program's runs, whose records the capture takes. At OWN and OWN-READ the
\ multi-error flag is off, so a rejection throws and a word that catches it
\ owns it, as in the load. The flag is on only at READ and RUN, and no routine
\ the program loaded and no checker probe a program calls runs there: in a
\ check each begins by reading the flag and, finding it on, runs itself through
\ OWN-RUN. The count, REJECTED, is the rejections recorded at READ and RUN that
\ no mute dropped: a definition's, a top-level token's or a source's. At OWN
\ and OWN-READ it is the count as the outermost OWN began, OWN-AT.
\
\ No quiet scope of the program's drops a record of the check's. Under `--json`
\ none drops one at OWN or OWN-READ either, and an error there waits until the
\ outermost OWN ends. A run that returns, or in which the process exits with 0,
\ drops those it made; one that ends any other way writes them all in order, and
\ E-CHECK-REJECTED at its step for those it made as prose, released or not. A
\ stop in a run drops them: whether the program catches them is not known.
\
\ The exit actions run from EXITS at READ, so one the program added runs at OWN as
\ every routine of its own does, one after the other.
\
\   state           input                        next            count, status
\   OFF             START                        EXACT READ
\   EXACT           a step that may run:
\     READ            a word the program loaded, OWN             OWN-AT := count
\                     `catch`, or a word that
\                     declares nothing and whose
\                     type states no `renders`,
\                     `creates` or `nominal`
\     READ            another word               RUN
\     OWN-READ        any word                   OWN
\   LOOSE           a step that may run          RUN
\   EXACT, LOOSE    the step's run returns or    the place it    the count as the
\                   throws                       left            run began, for OWN
\   EXACT, LOOSE    the step's run returns in    as above; each cell it left is
\                   LOOSE                        unknown
\   LOOSE           a routine the program        unchanged       it throws in place
\                   loaded, or a checker probe,                  of running
\                   is entered
\   EXACT           such a routine is entered    OWN             OWN-AT := count
\                   at READ or RUN
\   EXACT           that routine returns or      the place it    the count as it
\                   throws                       left            was entered; what
\                                                                it recorded is no
\                                                                REJECTS cause of
\                                                                the step it ran in
\   not OFF         an immediate runs inside a   unchanged       its run is a step
\                   definition                                   that is never the
\                                                                program's last
\   EXACT           the step's run throws        the place it    the load's
\                                                left
\   EXACT           a declaration's run at RUN   the place it    the count as the
\                   recorded a rejection         left            run left it
\   EXACT, LOOSE    a declaration's run at RUN   the place it    the same
\                   throws for a type whose      left
\                   own was rejected
\   EXACT, LOOSE    such a declaration left      ENDED           as the end of a
\                   text that may be its own                     rejection
\   EXACT           a step at READ throws a      unchanged       W-CHECK-ENDED at the
\                   status that is no rejection                  step, then the load's
\                   of the check's, text of the
\                   program left to run or
\                   reject
\   LOOSE           the step's run throws        as a step that may not run
\   LOOSE           the step's run at RUN        as a throw
\                   records a rejection and
\                   returns
\   EXACT, LOOSE    an immediate inside a        ENDED           as a step only
\                   definition does not run,                     whose run tells
\                   and its type says it never
\                   returns or the policy may
\                   change
\   EXACT, LOOSE    a step that may not run, and LOOSE
\                   its type tells what it does
\   EXACT, LOOSE    a step that may not run, and ENDED           the stop record;
\                   only its run tells                           70 if REJECTED,
\                                                                else 1
\   EXACT           a step that may not run      ENDED           as a step only
\                   inside a run that reaches,                   whose run tells
\                   or while a loader hook
\                   holds, a word the program
\                   loaded whose type does not
\                   tell what it does, or a
\                   quotation
\   EXACT           a step that may not run, in  ENDED           as a step only
\                   text not the program's own                   whose run tells
\   LOOSE           a source starts              ENDED           as a step only
\                                                                whose run tells
\   EXACT           a source starts:
\     RUN, READ                                  READ
\     OWN, OWN-READ                              OWN-READ
\   EXACT           the source ends or throws    the place it
\                                                left
\   LOOSE           the source ends or throws    the place it
\                   into the program's own text  left
\   LOOSE           the source ends or throws    ENDED           as a step only
\                   into other text                              whose run tells
\   EXACT           a run enters a word that     ENDED           the stop record
\                   acts, no definition                          and 1, or 0 with
\                   rejected                                     nothing left to
\                                                                run or reject and
\                                                                no error the run
\                                                                may end on
\   EXACT           a run enters a word that     ENDED           the stop record;
\                   acts, after a rejected                       70
\                   definition
\   EXITS           a run enters a word that     unchanged       the status the
\                   acts                                         process exits
\                                                                with
\   EXITS           as above, with an error the  ENDED           the stop record
\                   run may end on                               and 1
\   EXACT           `die`, text of the program   ENDED           W-CHECK-ENDED at the
\                   left to run or reject                        step, then as below
\   EXACT           `die`, nothing left          ENDED           70 if REJECTED,
\                                                                with its count,
\                                                                else the die's
\   any             an end with a status other   ENDED           E-CHECK-REJECTED at
\                   than 0 of a run that made                    the step, the load's
\                   an error as prose, under
\                   `--json`
\   EXACT           a rejection's end            -               the load's
\   LOOSE           `die`; a rejection's end at  ENDED           as a step only
\                   RUN                                          whose run tells
\   LOOSE           a rejection's end elsewhere  -               the load's
\   EXACT, LOOSE    the program's end            ENDED READ      70 if REJECTED,
\                                                                with its count
\   ENDED           the process exits            EXITS READ      the status it
\                                                                exits with
\   EXITS           an exit action throws or     ENDED           the action's, then
\                   `die`s                                       as above
\
\ Once a definition was rejected or a word skipped, no exit action the program
\ added runs: START holds them, so the process's exit and RUN-NOW drop them. One
\ could read what the skipped word did not write, and a rejection's status is 70.
\
\ A rejection a step's run in LOOSE recorded or threw may rest on what the skip
\ left unknown, so it is not the check's; a stop at that step notes its code and
\ place.
\
\ The check reads on past a step that does not run, which it takes to return as
\ its type says: text after a word that ends the process is checked though the
\ load never reads it. A run it is inside cannot go on without the code it
\ entered, so entering acting code ends the check: with 0 when the step reads no
\ text, nothing is left to run, the rest of every input being blanks, comments
\ and `;package`, and the run made no error the load may end on, else with the
\ stop. Such an error is a rejection, caught or not, and a throw some `finally`
\ holds while its cleanup runs; a throw without a record that was caught is none.
\
\ In LOOSE memory is unknown, and nothing the program loaded runs: a step of its
\ own is skipped, or stops the check when its type does not tell what it does,
\ and a routine an engine word enters throws, so that step did not run either.
\ An immediate of its own writes nothing into the body it runs in, so the body
\ is judged the same. No run of a word the program loaded goes on after a skip:
\ a skip inside one stops the check first, as the text it reads is not the
\ program's own, or its run loads source, so its type does not tell what it
\ does, or a loader hook (the unit runner, the file interpreter, the source
\ reader's canon or read) holds it. A program that writes memory it does not
\ own, the reader's included, may change what the check relies on, so the check
\ claims nothing for it.
\
\ A word that may change which names or files the source may use, which the
\ checker lists (POLICY-SYM?), is one whose type does not tell what it does;
\ once a token or a quotation that runs one is kept as a value, any word may run
\ it, so every skip after that stops the check.
\
\ A skipped step whose word is a definer that only reads the name of what it makes
\ (MAKES) has the interpreter read that name and declare it, a word the check knows
\ and does not run. A rejected definition has the facts its walk read or, where that
\ was cut short or never began, of the words its source names, so what a skip of it
\ leaves untold is theirs.
\
\ A step may run when its word does not act, was not rejected in this load and
\ takes no unknown cell, and, in LOOSE, is not the program's. A skipped step's
\ cells are dropped and as many zeros as it leaves are pushed, each marked
\ unknown. In LOOSE every cell a step's run leaves is marked unknown too, since
\ the check cannot tell which runs read memory a skipped word would have
\ written. A mark is kept by its cell's address, so an evaluated text sees its
\ caller's; no mark lies at or above the top of the stack between steps.
\
\ How many cells a word of a rejected type or storage declaration takes and leaves is not
\ known, so the skip of one drops the whole stack; a later step that takes a cell from below
\ those left since is skipped the same way, and one that takes none is judged as ever.
\
\ Every routine the check compiles whose facts say it acts begins with a call
\ of ENTERED, so a run that reaches acting code, through a cell or a hook,
\ ends there.
\
\ The program's own text is a file the interpreter reads or the root stream;
\ text a run hands the interpreter, as `evaluate` does, is not. In LOOSE no
\ source starts, and only the program's own text is read on.

require src/core/exit-status.f
require src/lib/prelude.f
require src/core/rejection.f
require src/habu/layout.f
require src/core/top-row.f
require src/lib/error.f
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/fd.f
require src/habu/xref.f
require src/core/include.f
require src/lib/at-exit.f
require src/lib/reason.f
require src/habu/t0.f
require src/habu/check-facts.f

package CHECK-RUN
private

EXPORT BOOT:data-base
EXPORT CHECK:TOP-ASKED
EXPORT CHECK:ACTS-FROM
EXPORT CHECK:UNKNOWN-USED
EXPORT CHECK:POLICY-SYM+
EXPORT CHECK:POLICY-SYM?
EXPORT CHECK:POLICY-KEPT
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
EXPORT CHECK:STEP-RUNS
EXPORT CHECK:CTL-ACTS
EXPORT CHECK:CTL-DEAD
EXPORT CHECK:CTL-PARSES
EXPORT CHECK:CTL-READS-MORE
EXPORT CHECK:CTL-ROOTS
EXPORT CHECK:CTL-FLAGS-SYM
EXPORT CHECK:RECOVERY-LIVE
EXPORT CHECK:EFFECT-UNKNOWN?
EXPORT CHECK:BELOW-LOST
EXPORT CHECK:BELOW-TAKEN
EXPORT CHECK:HOST-DECLARATION-SYM?
EXPORT CHECK:NAMES-NO-TYPE?
EXPORT CHECK:PDECL-FIND
EXPORT CHECK:NORET-CREATES@
EXPORT CHECK:NORET-READS@
EXPORT CHECK:CHECKER-RECORD-SYM?
EXPORT CHECK:HEAD-EXITS
EXPORT CHECK:SYM-PKG$
EXPORT CHECK:PACKAGE-NAME$
EXPORT CHECK:SYM-SPELLING$
EXPORT CHECK:LOST-MARK?
EXPORT CHECK:SYM-ENTRY
EXPORT CHECK:CHECKER-FIND-ACTIVE-SYM
EXPORT CHECK:SYM.VIS
EXPORT REJECTION:BUF-ON
EXPORT REJECTION:GENERATED?
EXPORT REJECTION:LINES-TO
EXPORT REJECTION:LOADER
EXPORT REJECTION:LINK@
EXPORT REJECTION:FRAME-BYTES$
EXPORT REJECTION:FRAME-FILE$
EXPORT REJECTION:CODE-A
EXPORT REJECTION:CODE-U
EXPORT REJECTION:LAST-U
EXPORT REJECTION:HELD-PROSE
EXPORT REJECTION:HUSH
EXPORT REJECTION:LOUD
EXPORT REJECTION:WAIT-U
EXPORT REJECTION:WAIT-SEND
EXPORT REJECTION:PLACE-FILE$
EXPORT REJECTION:AT-LINE
EXPORT REJECTION:AT-COLUMN
EXPORT CHECK:REC-HOME-SYM
EXPORT XREF:SEAL-NDICT@
EXPORT SOURCE-ROOT:INTERPRET-XT
EXPORT SOURCE-INPUT:CANON-XT
EXPORT SOURCE-INPUT:READ-XT
EXPORT AT-EXIT:DROP-ADDED
EXPORT AT-EXIT:HOLD
EXPORT AT-EXIT:RUN-BY
EXPORT AT-EXIT:RUN-ACTIONS
EXPORT COMP:STOP-XT
EXPORT CHECK:OWN-XT
EXPORT CHECK-FACTS:FACTS-TO
EXPORT CHECK-FACTS:FLUSH
EXPORT CHECK-FACTS:SOURCE-IN
EXPORT CHECK-FACTS:SOURCE-OUT
EXPORT CHECK-FACTS:STEP-IN
EXPORT CHECK-FACTS:STEP-OUT
EXPORT REASON:READER-RUN
EXPORT REASON:FAULT-TOLD
EXPORT REASON-ABI:HOLDS-CELL

0 constant OFF
1 constant EXACT
2 constant LOOSE
3 constant ENDED
4 constant EXITS
variable STATE
OFF STATE !

: ON? ( -- bool ) STATE @ OFF <> ;
: LOOSE? ( -- bool ) STATE @ LOOSE = ;

\ ---- why a word acts -----------------------------------------------------------
\ Per definition of this load that acts, its symbol and the first word it names
\ that acts; per constant of an unknown cell, the word that left it unknown; per
\ word a skipped definer makes, the word the skip is for; per definition dropped
\ for its use of a rejected name alone, that name.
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

\ The definition s was dropped: the word or type not known that it uses, if any, is why.
: WITHHELD ( str -- ) {: s:str :}
   UNKNOWN-USED @ {: cause:n :}
   cause 0<> if  s CHECKER-RECORD-SYM?  cause FROM+ then ;

\ The word that acts which sym reaches: a word only names older ones, so each
\ pair is sought below the last.
: CAUSE-OF ( n -- n ) {: sym:n :}
   sym FROM-N @ begin dup 0 > while
      1 -
      2dup FROM-WORD @ = if nip dup FROM-CAUSE @ swap then
   repeat drop ;

\ ---- what the program's definers make ---------------------------------------------
\ Per `create ... does>` definer of this load, its created effect and its symbol,
\ or 0 for the symbol when its part before `does>` may end there, which leaves the
\ word it makes without that effect.
DYNAMIC-BUFFER MAKER-EFFECT n
DYNAMIC-BUFFER MAKER-SYM n
variable MAKERS-N
variable MAKERS-CAP

: MAKER+ ( n n -- ) {: effect:n sym:n :}
   MAKERS-N @ MAKERS-CAP @ = if
      MAKERS-CAP @ 0= if 64 else MAKERS-CAP @ 2 * then
      dup MAKER-EFFECT-RESERVE  dup MAKER-SYM-RESERVE  MAKERS-CAP !
   then
   effect MAKERS-N @ MAKER-EFFECT !  sym MAKERS-N @ MAKER-SYM !
   MAKERS-N @ 1 + MAKERS-N ! ;

\ The definer s just ended, its source read.
: MAKER-END ( str -- ) CHECKER-RECORD-SYM? {: sym:n :}
   sym NORET-CREATES@ {: effect:n :}
   effect 0= if exit then
   effect  HEAD-EXITS @ 0= if sym else 0 then  MAKER+ ;

\ Whether sym is the definer its created effect came from: a word that calls
\ one shares its effect, and an effect's place may be taken again.
: MAKER? ( n -- bool ) {: sym:n :}
   sym NORET-CREATES@ {: effect:n :}
   effect 0= if false exit then
   MAKERS-N @ begin dup 0 > while
      1 -
      dup MAKER-EFFECT @ effect = if MAKER-SYM @ sym = exit then
   repeat drop false ;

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
1 constant ITSELF        \ the word acts or was rejected
2 constant UNKNOWN       \ it takes an unknown cell
3 constant EARLIER       \ a word before it did not run
4 constant REJECTS       \ its run recorded a rejection and returned
5 constant ENTERS        \ its run entered the word, which acts (ENTERED)
6 constant THREW         \ its run threw
7 constant REJECTED-DECL \ it declares, and a record rejected the declaration

\ Whether the run of word sym with facts reads no text: false when only its run
\ tells, as for a word declared `parses:`, whose count its body need not keep.
: READS-NOTHING? ( n n -- bool ) {: sym:n facts:n :}
   sym PDECL-FIND {: cnt:n ends:str kept:bool :}
   kept if false exit then
   facts CTL-PARSES CTL-READS-MORE or and 0= ;

\ The facts of a word that may define words, a name or a nominal type.
CTL-RENDERS CTL-CREATES or CTL-NOMINAL or constant DEFINES

\ Whether word sym with facts may read text after its token: a `parses:` or
\ `parses-through:` declaration, or a read its facts carry.
: PARSES? ( n n -- bool ) {: sym:n facts:n :}
   sym PDECL-FIND {: cnt:n ends:str kept:bool :}
   kept  facts CTL-PARSES CTL-CREATES or CTL-READS-MORE or and 0<>  or ;

\ What a skip of word sym leaves untold of the policy, empty for nothing.
: POLICY-OF ( n -- str )
   POLICY-SYM?  POLICY-KEPT @ 0<> or if s" may change which names the source may use" else s" " then ;

\ What only the run of word sym, with facts and leaving left cells (-1: its
\ effect does not count them), tells; empty when its type tells all a skip needs.
: UNTOLD-OF ( n n n -- str ) {: sym:n facts:n left:n :}
   sym EFFECT-UNKNOWN? if s" has a stack effect the check does not know" exit then
   facts CTL-RENDERS and 0<> if s" may define words or load source" exit then
   facts CTL-CREATES CTL-NOMINAL or and 0<> if s" may define a name" exit then
   facts CTL-ROOTS and 0<> if s" may move the source root" exit then
   sym facts READS-NOTHING? 0= if
      s" reads source text whose length only its run tells" exit
   then
   facts CTL-DEAD and 0<> if s" does not return" exit then
   left 0 < if s" leaves cells its effect does not count" exit then
   sym POLICY-OF ;

: UNTOLD$ ( -- str ) STEP-SYM @ STEP-FACTS @ STEP-LEFT @ UNTOLD-OF ;

\ The created effect of the step's word when it is a definer whose one read is the
\ name it makes, and its type tells all else a skip needs; else 0.
: MAKES ( -- n )
   STEP-SYM @ STEP-FACTS @ {: sym:n facts:n :}
   facts CTL-CREATES and 0=  sym NORET-READS@ 1 <>  or if 0 exit then
   sym  facts CTL-CREATES invert and  STEP-LEFT @  UNTOLD-OF STR:LEN 0<> if 0 exit then
   sym MAKER? if sym NORET-CREATES@ else 0 then ;

\ ---- the program's words in loader hooks ---------------------------------------
\ The hooks' types state no fact beyond these.
CAST: XT>N ( [ R -- S renders nominal roots ] -- n )

-1 constant UNNAMED     \ HOOK-SYM's answer for code no named record enters at

\ The word the program loaded that enters at xt; UNNAMED for a quotation, 0
\ for none. An alias the program made of an engine word is the engine's.
: LOADED-SYM ( n -- n ) {: xt:n :}
   xt XREF:ENTRY-REC {: ix:n :}
   ix 0 < if UNNAMED exit then
   ix SEAL-NDICT@ < if 0 exit then
   ix XREF-REC REC-HOME-SYM ;

\ LOADED-SYM's answer when the word's type does not tell what it does, or
\ UNNAMED, as no quotation's type states its effect; else 0.
: HOOK-SYM ( n -- n ) {: xt:n :}
   xt LOADED-SYM {: sym:n :}
   sym 0=  sym UNNAMED =  or if sym exit then
   sym  sym CTL-FLAGS-SYM  0 UNTOLD-OF STR:LEN 0= if 0 exit then
   sym ;

: HOOK-UNTOLD$ ( n -- str ) {: sym:n :} sym  sym CTL-FLAGS-SYM  0 UNTOLD-OF ;

\ What a run may do while a loader hook holds hook, a word or UNNAMED.
: HOOK-WHAT$ ( n -- str )
   UNNAMED = if s" may run a loader hook's quotation, whose effect only its run tells" exit then
   s" may run a loader hook's word" ;

\ The first word HOOK-SYM answers among those the loader runs from its hooks:
\ the unit runner, the file interpreter, and the source reader's canon and read.
: HOOKED ( -- n )
   SOURCE-UNIT:CURRENT XT>N HOOK-SYM {: unit:n :}
   unit 0<> if unit exit then
   INTERPRET-XT @ XT>N HOOK-SYM {: interp:n :}
   interp 0<> if interp exit then
   CANON-XT @ XT>N HOOK-SYM {: canon:n :}
   canon 0<> if canon exit then
   READ-XT @ XT>N HOOK-SYM ;

variable LOOSE-SYM       \ the word whose skip left EXACT

\ Why the step begun with had cells may not run, and its cause; own: its word is
\ the program's, or runs a quotation adding facts.
: VERDICT ( n bool -- n n ) {: had:n own:bool :}
   STEP-SYM @ {: sym:n :}
   STEP-LOST @ 0<> if sym CAUSE-OF ITSELF exit then
   STEP-FACTS @ CTL-ACTS and 0<> if sym CAUSE-OF ITSELF exit then
   BELOW-TAKEN @ 0<> if LOOSE-SYM @ UNKNOWN exit then
   had STEP-TAKEN @ - STEP-TAKEN @ MARKED if UNKNOWN exit then
   drop
   own LOOSE? and if LOOSE-SYM @ EARLIER exit then
   0 MAY-RUN ;

\ In LOOSE, marks unknown the cells a step's run left, from position p to the
\ top of the stack, position t.
: LEFT-UNKNOWN ( n n -- ) {: p:n t:n :}
   LOOSE? 0= if exit then
   p  t p - 0 max  LOOSE-SYM @ MARK ;

\ ---- the place and standard error ----------------------------------------------
0 constant READ
1 constant RUN
2 constant OWN
3 constant OWN-READ
variable WHERE
READ WHERE !
variable KEPT-ERR        \ a copy of standard error START makes
variable LINES-FD        \ `--json`'s copy of standard output, which the lines
                         \ go to; 0 without `--json`
variable ASIDE           \ REJECTION:BUF-ON as GO set the program's capture aside
variable NULL-ERR        \ the null device, opened by START
variable MUTE-AT         \ REJECTION:TALLY as standard error went to NULL-ERR
variable OWN-AT
variable HOLDS-AT        \ REASON-ABI:HOLDS-CELL as the process began to exit, whose
                         \ frames no cleanup leaves; 0 before
TYPED-VARIABLE RUN-TOKEN str   \ the token of the innermost run of a step of the
                               \ program's text, empty outside one
TYPED-VARIABLE RUN-UNTOLD str  \ of the runs that may reach a word the program
                               \ loaded, what the innermost whose type does not
                               \ tell all leaves untold; empty for none
TYPED-VARIABLE UNTOLD-TOKEN str  \ that run's token
TYPED-VARIABLE RUN-PARSES bool \ whether RUN-TOKEN's word may read text after it
TYPED-VARIABLE RUN-LAST bool   \ whether no step of the program follows RUN-TOKEN
1 constant REST-COMMENT        \ a `(` comment never closed
2 constant STRAY-PACKAGE       \ a `;package` closing no package open in its input
TYPED-VARIABLE RUN-REST n      \ what the reader rejects in the inputs' rest after
                               \ RUN-TOKEN: 0, REST-COMMENT or STRAY-PACKAGE
TYPED-VARIABLE RUN-HELD bool   \ whether an input open at RUN-TOKEN would end with
                               \ cells, or the step's effect does not count them
TYPED-VARIABLE RUN-OUTER bool  \ RUN-HELD's part from the inputs on other stacks
variable RUN-BASE              \ the stack RUN-TOKEN's input runs on, its base cell
TYPED-VARIABLE OWN-TEXT bool   \ whether the source being read is the program's own
true OWN-TEXT !
variable DROPPED         \ the records GO dropped in the running step's run, a
                         \ nested step's aside

: ALONE? ( n -- bool ) {: w:n :} w OWN =  w OWN-READ =  or ;

: MUTED? ( -- bool ) LOOSE?  WHERE @ RUN =  and ;

\ Whether a word of the program's runs, or what it reads is read.
: THEIRS? ( -- bool ) WHERE @ ALONE?  STATE @ ENDED <>  and ;

\ Whether a record written now is the check's, not one a word of the program's
\ may take.
: OURS? ( -- bool ) THEIRS? MUTED? or 0= ;

\ The JSON lines go to descriptor n, under `--json`.
: LINES-GO ( n -- ) LINES-FD @ 0<> if LINES-TO else drop then ;

\ Sets the program's capture aside as its place, was, turns the check's, and
\ puts it back as that ends.
: CAPTURE-GO ( bool -- ) {: was:bool :}
   LINES-FD @ 0= if exit then
   OURS? {: now:bool :}
   was  now 0=  and if ASIDE @ BUF-ON ! then
   now  was 0=  and if BUF-ON @ ASIDE !  0 BUF-ON ! then ;

\ Sets what becomes of a record at the place; no scope drops the end's.
: RECORDS-GO ( -- )
   THEIRS? 0= if 1 else  LINES-FD @ 0<> if 2 else 0 then  then LOUD !
   STATE @ ENDED = if 0 HUSH ! then ;

\ The rejections that are the check's so far, while the multi-error flag is on.
: COUNTED ( -- n ) REJECTION:TALLY MULTI-ERR-BASE @ - ;

\ Moves the machine to verdict s at place w.
: GO ( n n -- ) {: s:n w:n :}
   MUTED? OURS? {: was:bool ours:bool :}
   s STATE !  w WHERE !
   ours CAPTURE-GO  RECORDS-GO
   w ALONE? if 0 else -1 then MULTI-ERR !
   MUTED? {: now:bool :}
   now  was 0=  and if
      NULL-ERR @ >FD FD:STDERR!  NULL-ERR @ LINES-GO
      REJECTION:TALLY MUTE-AT !  exit
   then
   was  now 0=  and if
      KEPT-ERR @ >FD FD:STDERR!  LINES-FD @ LINES-GO
      REJECTION:TALLY MUTE-AT @ -
      dup MULTI-ERR-BASE @ +  MULTI-ERR-BASE !  DROPPED @ +  DROPPED !
   then ;

: REJECTED ( -- n )
   WHERE @ ALONE? if OWN-AT @ else COUNTED then ;

\ What the program's runs have told: the bytes waiting, whether an error was made
\ in prose and the fault last recorded.
: TOLD ( -- n n n ) WAIT-U @ HELD-PROSE @ FAULT-TOLD @ ;

\ Drops what a run told since TOLD answered these.
: CUT ( n n n -- ) FAULT-TOLD !  HELD-PROSE !  WAIT-U ! ;

\ ---- the stop ------------------------------------------------------------------
: SAY ( str -- ) REJECTION:EMIT-STR ;
: TICKS ( str -- ) 96 REJECTION:EMIT1  SAY  96 REJECTION:EMIT1 ;

: SAY-WORD ( n -- ) {: sym:n :}
   96 REJECTION:EMIT1
   sym SYM-PKG$ STR:LEN 0<>  sym LOST-MARK? 0=  and if
      sym SYM-PKG$ PACKAGE-NAME$ SAY  s" :" SAY
   then
   sym SYM-SPELLING$ SAY
   96 REJECTION:EMIT1 ;

\ A sym of 0 is a quotation or `does>` clause ENTERED stopped at.
: BECAUSE ( n n -- ) {: sym:n why:n :}
   s" because" REJECTION:NOTE
   why UNKNOWN = if s" it takes a value that is not known: " SAY then
   why EARLIER = if s" a word before it did not run: " SAY then
   why ENTERS = if s" its run enters " SAY then
   sym 0= if s" a quotation or `does>` clause, which acts outside the process" SAY exit then
   sym SAY-WORD
   why ENTERS = if s" , which acts outside the process" SAY exit then
   why REJECTS = if s"  was rejected after a word that did not run" SAY exit then
   sym RECOVERY-LIVE 0<> if s"  was rejected" SAY exit then
   sym CTL-FLAGS-SYM CTL-ACTS and 0<> if s"  acts outside the process" SAY exit then
   s"  did not finish after a word that did not run" SAY ;

\ The innermost open file and its bytes, empty until read, when t is
\ GENERATED?; both empty otherwise.
: STARTING$ ( str -- str str ) {: t:str :}
   t GENERATED? 0= if s" " s" " exit then
   LOADER @ MATCH nullable
      none OF s" " s" " ENDOF
      some OF SRCLOC:REC-TOP LINK@ MATCH nullable
            none OF s" " s" " ENDOF
            some OF {: fr:^ :} fr FRAME-FILE$  fr FRAME-BYTES$ ENDOF
         ;MATCH ENDOF
   ;MATCH ;

\ The rejection the run of the step a check stops at for why recorded or threw:
\ its code, empty for none, then its file, empty for no place, line and column.
: RUN-REJECTION ( n -- str str n n ) {: why:n :}
   why REJECTS =  why THREW =  or 0= if s" " s" " 0 0 exit then
   CODE-A @ CODE-U @ >str
   LAST-U @ 0= if s" " else PLACE-FILE$ then
   AT-LINE @ AT-COLUMN @ ;

: NOTE-REJECTION ( str str n n -- ) {: code:str file:str line:n col:n :}
   code STR:LEN 0= if exit then
   s" rejection" REJECTION:NOTE  code SAY
   file STR:LEN 0= if exit then
   s"  at " SAY  file SAY
   s" :" SAY  line REJECTION:EMIT-U  s" :" SAY  col REJECTION:EMIT-U ;

\ Opens the stop's record: the status it ends with.
: STOP-OPEN ( -- n )
   ENDED WHERE @ GO
   0 0 0 CUT
   REJECTED 0<> if EXIT-STATUS:REJECTED else EXIT-STATUS:FAILURE then
   s" E-CHECK-STOPPED" REJECTION:OPEN
   s" the check ends at " SAY ;

\ Ends the stop's record and the process with status rc.
: STOP-END ( n -- ) {: rc:n :}
   \ The program's exit actions would run on memory a skipped word did not write.
   DROP-ADDED
   rc REJECTION:END ;

\ Ends the check at t, whose word does what the text says, adding hook's when
\ nonzero; a nonempty file is named for t and placed at bytes; help names after.
: STOPPED ( str n n str str str str n -- )
   {: t:str sym:n why:n what:str after:str file:str bytes:str hook:n :}
   why RUN-REJECTION {: code:str at:str line:n col:n :}
   STOP-OPEN {: rc:n :}
   file STR:LEN 0<> {: stream:bool :}
   stream if file else t then TICKS
   s" , which " SAY  what SAY
   hook 0<>  hook UNNAMED <>  and if
      s"  " SAY  hook SAY-WORD  s" , which " SAY  hook HOOK-UNTOLD$ SAY
   then
   stream 0=  bytes STR:LEN 0<>  or if
      stream if bytes STR:DATA 0 >str else t then REJECTION:AT
      s" not run; nothing after it is checked" SAY
   then
   sym why BECAUSE
   code at line col NOTE-REJECTION
   REJECTION:HELP
   stream if
      s" check " SAY  file TICKS  s"  on its own, or load the program to run it" SAY
   else
      s" put the code after " SAY  after TICKS
      s"  in a file of its own and check that, or load the program to run it" SAY
   then
   rc STOP-END ;

\ Stops at t when the skipped word's type does not tell what it would do; the
\ help names where the step ended, past t when its run read source.
: STOP-UNTOLD ( str n n -- ) {: t:str sym:n why:n :}
   UNTOLD$ {: what:str :}
   what STR:LEN 0<> if t sym why what SRCLOC:TOKEN$ >str s" " s" " 0 STOPPED then ;

\ Stops at the immediate t in a definition, which does not run because of sym
\ for why, when its type says it never returns or the policy may change.
: STOP-BODY ( str n n -- ) {: t:str sym:n why:n :}
   t CHECKER-FIND-ACTIVE-SYM {: imm:n :}
   imm CTL-FLAGS-SYM CTL-DEAD and 0<> if s" does not return" else imm POLICY-OF then {: what:str :}
   what STR:LEN 0<> if t sym why what t s" " s" " 0 STOPPED then ;

\ The running step's token, or with no run open the token being read.
: STEP-TOKEN$ ( -- str )
   RUN-TOKEN @ STR:LEN 0<> if RUN-TOKEN @ else SRCLOC:TOKEN$ >str then ;

\ Stops at the running step, whose source a skipped word may have written; the
\ help names the token after, which lies in the step's text.
: UNREAD ( str str str -- ) {: after:str file:str bytes:str :}
   STEP-TOKEN$ LOOSE-SYM @ EARLIER
   s" reads source a word that did not run may have written"
   after file bytes 0 STOPPED ;

\ Leaves EXACT at the skip of a step, which sym causes for why.
: LOOSEN ( n n -- ) {: sym:n why:n :}
   STATE @ EXACT <> if exit then
   sym LOOSE-SYM !  LOOSE WHERE @ GO
   OWN-TEXT @ 0= if STEP-TOKEN$ s" " s" " UNREAD then
   why ENTERS = if ENTERS else EARLIER then {: cause:n :}
   RUN-UNTOLD @ {: what:str :}
   what STR:LEN 0<> if
      UNTOLD-TOKEN @ sym cause what UNTOLD-TOKEN @ s" " s" " 0 STOPPED
   then
   RUN-TOKEN @ STR:LEN 0<> if HOOKED else 0 then {: hook:n :}
   hook 0<> if
      RUN-TOKEN @ sym cause hook HOOK-WHAT$ RUN-TOKEN @ s" " s" "
      hook STOPPED
   then ;

\ ---- the end of the program before its text's ------------------------------------
\ Whether the load would read, run or reject anything after the running step.
: LEFT-AFTER? ( -- bool )
   RUN-PARSES @  RUN-LAST @ 0=  or  RUN-HELD @ or  RUN-REST @ 0<>  or ;

\ The process ends with status rc at the step t, which leaves text no check reads.
: ENDED-SHORT ( str n -- ) {: t:str rc:n :}
   s" W-CHECK-ENDED" REJECTION:WARN
   s" the program ends itself here with status " SAY  rc REJECTION:EMIT-N
   s" , so nothing after it is checked" SAY
   t REJECTION:AT  s" the process ends in this word's run" SAY
   REJECTION:KEEP ;

variable SHORT-SAID      \ whether a throw that ends the program was said

\ The step t, begun with start rejections counted, throws rc out of READ; after:
\ text of the program follows it. A rejection of the check's has its own record.
: THREW-OUT ( str n n bool -- ) {: t:str rc:n start:n after:bool :}
   after 0=  STATE @ EXACT <> or  WHERE @ READ <> or  rc 1 <  or  rc 255 >  or if exit then
   COUNTED start >  SHORT-SAID @ 0<>  or if exit then
   true SHORT-SAID !  t rc ENDED-SHORT ;

\ The program ends, in the run of the step t. When that run made an error in
\ prose, which is no line, the check's own record of it.
: PROSE-END ( str -- ) {: t:str :}
   HELD-PROSE @  0 HELD-PROSE !
   0=  LINES-FD @ 0=  or if exit then
   s" E-CHECK-REJECTED" REJECTION:OPEN
   s" the program ends after a rejection it made as prose" SAY
   t REJECTION:AT  s" the process ends in this word's run" SAY
   REJECTION:KEEP ;

\ Ends the capture set aside and sends what it holds, as the load does once a
\ throw leaves the program.
: UNHELD ( -- )
   ASIDE @ 0= if exit then
   ASIDE @ BUF-ON !  0 ASIDE !  REJECTION:RELEASE ;

\ ---- a step's run and a source's reading ----------------------------------------
\ The program's own run in the step t, begun with start rejections counted and m,
\ prose and fault TOLD, ends with the throw rc. Of the rejections it recorded it
\ counts for the last, when its throw left the run.
: LEFT-OWN ( str n n n n n -- ) {: t:str start:n m:n prose:n fault:n rc:n :}
   rc EXIT-STATUS:REJECTED =  COUNTED start > and if 1 else 0 then {: thrown:n :}
   rc 0= if m prose fault CUT then
   OURS? if WAIT-SEND  rc 0<> if UNHELD  t PROSE-END then then
   REJECTION:TALLY start - thrown - MULTI-ERR-BASE ! ;

\ Whether the step's word is a declaration that leaves no cell: the engine's, or a definer
\ whose type states no read past the name it makes.
: DECLARES? ( -- bool )
   STEP-LEFT @ 0<> if false exit then
   STEP-SYM @ {: sym:n :}
   sym HOST-DECLARATION-SYM? if true exit then
   STEP-FACTS @ CTL-CREATES CTL-RENDERS or CTL-READS-MORE or and CTL-CREATES =
   sym NORET-READS@ 2 <  and ;

\ Runs q, the step's word; own: the program loaded it; last: no step follows; rest:
\ what the reader rejects after it, as RUN-REST. Answers its throw and verdict.
: RUN-STEP ( [ -- ] bool bool n -- n n ) {: q own:bool last:bool rest:n :}
   WHERE @ COUNTED DROPPED @ TOLD
   {: back:n start:n outer:n m:n prose:n fault:n :}
   RUN-TOKEN @ RUN-UNTOLD @ UNTOLD-TOKEN @ {: token:str untold:str at-untold:str :}
   RUN-PARSES @ RUN-LAST @ RUN-REST @ RUN-HELD @ RUN-OUTER @ RUN-BASE @
   {: parses:bool was-last:bool was-rest:n held:bool was-outer:bool was-base:n :}
   data-base STACK-ABI:BASE-CELL + @ {: base:n :}
   base was-base = if was-outer else held then {: around:bool :}
   SRCLOC:TOKEN$ >str {: step:str :}
   \ A step of a stream the command line generated reads the program, as a
   \ check's top level does: it is no run of the program's.
   step GENERATED? 0= {: counts:bool :}
   counts if
      step RUN-TOKEN !  STEP-SYM @ STEP-FACTS @ PARSES? RUN-PARSES !  last RUN-LAST !
      rest RUN-REST !
      \ depth counts the stack the input runs on (the callers hold theirs in
      \ locals); a file or closed text has one of its own, an evaluated text not.
      depth STEP-TAKEN @ - STEP-LEFT @ + 0<>  STEP-LEFT @ 0 < or  around or  RUN-HELD !
      around RUN-OUTER !  base RUN-BASE !
   then
   counts  own STEP-RUNS @ 0<> or  and  UNTOLD$ STR:LEN 0<> and if
      UNTOLD$ RUN-UNTOLD !  step UNTOLD-TOKEN !
   then
   DECLARES? {: declares:bool :}
   own  STEP-FACTS @ DEFINES and 0=  declares 0=  and  or  LOOSE? 0=  and {: mine:bool :}
   back ALONE? mine or if OWN else RUN then {: at:n :}
   back ALONE? 0=  mine and if start OWN-AT ! then
   0 DROPPED !
   step STEP-IN {: said:str :}
   STATE @ at GO
   q READER-RUN {: rc:n :}
   said STEP-OUT
   LEFT-AFTER? {: after:bool :}
   token RUN-TOKEN !  untold RUN-UNTOLD !  at-untold UNTOLD-TOKEN !
   parses RUN-PARSES !  was-last RUN-LAST !  was-rest RUN-REST !  held RUN-HELD !
   was-outer RUN-OUTER !  was-base RUN-BASE !
   STATE @ back GO
   mine if step start m prose fault rc LEFT-OWN
   else at RUN = if prose HELD-PROSE ! then then
   counts if step rc start after THREW-OUT then
   DROPPED @ {: kept:n :}
   outer DROPPED !
   kept 0=  REJECTION:CARRIED? 0=  and if 0 CODE-U ! then
   rc 0=  at RUN =  and  kept 0<> and if EXIT-STATUS:REJECTED REJECTS exit then
   rc 0=  rc EXIT-STATUS:REJECTED =  or  LOOSE? 0=  and  COUNTED start >  and {: told:bool :}
   at RUN =  declares and  told rc NAMES-NO-TYPE? or  and if rc REJECTED-DECL exit then
   rc  rc 0= if MAY-RUN else THREW then ;

\ Runs q, the immediate the token t names inside a definition, as the running
\ step: the definition's end, or an input end the load rejects, follows it, so
\ it is never the program's last step. One that throws in LOOSE did not run.
: RUN-IMMEDIATE ( [ -- ] str -- ) {: q t:str :}
   RUN-TOKEN @ RUN-LAST @ COUNTED {: token:str last:bool start:n :}
   t RUN-TOKEN !  false RUN-LAST !
   q READER-RUN {: rc:n :}
   token RUN-TOKEN !  last RUN-LAST !
   rc 0= if exit then
   t rc start true THREW-OUT
   LOOSE? 0= if rc throw then
   t LOOSE-SYM @ EARLIER STOP-BODY ;

\ Runs q, the interpreter reading a source; own: the program's own text.
: READING ( bool [ -- ] -- ) {: own:bool q :}
   ON? 0= if q execute exit then
   \ the step's run parsed past its token
   LOOSE? if SRCLOC:TOKEN$ >str STEP-TOKEN$ STARTING$ UNREAD then
   WHERE @ OWN-TEXT @ {: back:n outer:bool :}
   own OWN-TEXT !
   STATE @  back ALONE? if OWN-READ else READ then  GO
   own SOURCE-IN {: files:n floor:n said:str :}
   q catch {: rc:n :}
   \ No source starts on a stack not known, and its end gives the loader's back.
   0 BELOW-LOST !
   files floor said own SOURCE-OUT
   outer OWN-TEXT !
   STATE @ back GO
   LOOSE?  outer 0=  and if STEP-TOKEN$ s" " s" " UNREAD then
   rc 0<> if rc throw then ;

\ ---- an entry into the program's code ---------------------------------------
CAST: >ROUTINE ( n -- [ -- ] )

\ Runs the program's routine or the probe at address n at OWN; leaving, it
\ restores the place and the count. In LOOSE it throws in place of running it.
: OWN-RUN ( n -- ) {: n:n :}
   LOOSE? if EXIT-STATUS:FAILURE throw then
   WHERE @ COUNTED TOLD {: back:n start:n m:n prose:n fault:n :}
   start OWN-AT !
   STATE @ OWN GO
   n >ROUTINE READER-RUN {: rc:n :}
   STATE @ back GO
   STEP-TOKEN$ start m prose fault rc LEFT-OWN
   rc 0<> if rc throw then ;

\ ---- an entry into acting code --------------------------------------------------
\ Stops at the running step t, whose run entered sym, which acts.
: STOP-ENTERED ( str n str -- ) {: t:str sym:n what:str :}
   t sym ENTERS what t s" " s" " 0 STOPPED ;

\ Whether the program may end on an error its run made before it entered acting
\ code: a rejection, in a line that waits or in prose, or a throw on its way out.
: FAILING? ( -- bool )
   COUNTED REJECTED >  WAIT-U @ 0<> or  HELD-PROSE @ 0<> or
   data-base HOLDS-CELL + @ HOLDS-AT @ >  or ;

\ Ends the check in an exit action, which runs at no step: its run entered sym.
: STOP-EXIT ( n -- ) {: sym:n :}
   STOP-OPEN {: rc:n :}
   s" an exit action, which a check does not run, and whose errors may end the program" SAY
   sym ENTERS BECAUSE
   REJECTION:HELP  s" load the program to run it" SAY
   rc STOP-END ;

\ The stop of a routine that acts: sym is its word, 0 for a quotation or
\ `does>` clause. The running step is skipped as it runs; it never returns.
: ENTERED ( n -- ) {: sym:n :}
   STEP-TOKEN$ {: t:str :}
   \ An exit action's run is skipped here, so none left after it runs either.
   STATE @ EXITS = if
      FAILING? if sym STOP-EXIT then
      DROP-ADDED  s" " AT-EXIT:EXIT-CODE die
   then
   REJECTED 0<> {: after:bool :}
   after 0= if sym ENTERS LOOSEN then
   after  RUN-PARSES @ or  RUN-LAST @ 0= or if
      t sym s" a check does not run" STOP-ENTERED
   then
   \ The load would reject an input that ends with cells left on it or inside a
   \ comment it never closes, or a `;package` after the step that closes no
   \ package open in its input; the run may end otherwise than its type says,
   \ so the check stops there.
   RUN-HELD @ if
      t sym s" a check does not run, and whose input would end with cells on the stack"
      STOP-ENTERED
   then
   RUN-REST @ REST-COMMENT = if
      t sym s" a check does not run, and whose input would end inside a comment"
      STOP-ENTERED
   then
   RUN-REST @ STRAY-PACKAGE = if
      t sym s" a check does not run, and after which a `;package` closes no package open in its input"
      STOP-ENTERED
   then
   FAILING? if
      t sym s" a check does not run, and whose errors may end the program" STOP-ENTERED
   then
   DROP-ADDED  ENDED WHERE @ GO  s" " EXIT-STATUS:SUCCESS die ;

\ ---- the check's start and ends ------------------------------------------------
\ Ends the process, status 70, with a record of how many rejections it counted.
: REJECTED-END ( -- )
   REJECTED {: n:n :}
   s" E-CHECK-REJECTED" REJECTION:OPEN
   s" the check ends after " SAY  n REJECTION:EMIT-U
   n 1 = if s"  rejection" else s"  rejections" then SAY
   EXIT-STATUS:REJECTED REJECTION:END ;

\ Decides the status as the process exits; before FINISH only a `die` (the
\ program's) or a rejection that ends the process calls it, and after it an exit
\ action's. The program's exit actions run next, each as its own words do.
: EXITING ( -- )
   \ No reader goes on, so the crash handler writes what faults next.
   0 data-base READER-CATCH-CELL + !
   FLUSH
   \ The exit ends any run of the program's it is in.
   AT-EXIT:EXIT-CODE 0= if 0 0 0 CUT then
   WAIT-SEND
   data-base HOLDS-CELL + @ HOLDS-AT !
   LOOSE?  REJECTION:ENDED? 0= MUTED? or  and if
      SRCLOC:TOKEN$ >str LOOSE-SYM @ EARLIER s" ends the process"
      SRCLOC:TOKEN$ >str s" " s" " 0 STOPPED
   then
   STATE @ EXACT =  REJECTION:ENDED? 0=  and {: dies:bool :}
   ENDED WHERE @ GO
   REJECTED {: rejected:n :}
   STEP-TOKEN$ PROSE-END
   dies if
      RUN-TOKEN @ STR:LEN 0<>  LEFT-AFTER?  and if
         STEP-TOKEN$ AT-EXIT:EXIT-CODE ENDED-SHORT
      then
      rejected 0<> if REJECTED-END then
   then
   \ What the run that ended told is no rejection of the check's.
   REJECTION:TALLY rejected - MULTI-ERR-BASE !
   EXITS READ GO ;

\ Lists the engine's word s.
: POLICY-WORD ( str -- ) CHECKER-FIND-ACTIVE-SYM POLICY-SYM+ ;

\ Every engine word whose call may change which names or files the source may
\ use. LINKER:WITH puts back what it found.
: POLICY-WORDS ( -- )
   s" policy-admit" POLICY-WORD  s" policy-seal" POLICY-WORD  s" provided" POLICY-WORD
   s" XREF-RETIRE-WL" POLICY-WORD  s" XREF-RETIRE-INDEX" POLICY-WORD
   s" SOURCE-ROOT:POLICY-ROOT" POLICY-WORD  s" SOURCE-ROOT:POLICY-ROOT!" POLICY-WORD
   s" SOURCE-ROOT:POLICY-WITH-ROOT" POLICY-WORD  s" SOURCE-ROOT:PUSHPATH" POLICY-WORD
   s" SOURCE-ROOT:REQUIRE-HELD" POLICY-WORD  s" SOURCE-ROOT:REQUIRE-STORED" POLICY-WORD
   s" SOURCE-INPUT:USE" POLICY-WORD  s" SOURCE-INPUT:RESET" POLICY-WORD
   s" REQUIRES:POLICY-ROOT!" POLICY-WORD  s" REQUIRES:CWD!" POLICY-WORD
   s" REQUIRES:ENGINE!" POLICY-WORD  s" REQUIRES:CURRENT!" POLICY-WORD
   s" REQUIRES:MINT" POLICY-WORD  s" REQUIRES:EDGE" POLICY-WORD  s" REQUIRES:SPAN" POLICY-WORD
   s" REQUIRES:PERSIST" POLICY-WORD  s" REQUIRE-REG:APPEND" POLICY-WORD
   s" REQUIRE-REG:APPEND-FILE" POLICY-WORD  s" REQUIRE-REG:REWIND" POLICY-WORD
   s" REQUIRE-REG:TRUNCATE" POLICY-WORD  s" REQUIRE-REG:REMOVE" POLICY-WORD
   s" REQUIRE-REG:PERSIST" POLICY-WORD  s" REQUIRE-REG:MINT" POLICY-WORD
   s" REQUIRE-REG:SNAPSHOT" POLICY-WORD  s" REQUIRE-REG:RESTORE" POLICY-WORD
   s" XREF:RETIRE" POLICY-WORD  s" XREF:RETIRE-ABOVE" POLICY-WORD
   s" XREF:UNDEFINE-NAME" POLICY-WORD  s" XREF:SEAL" POLICY-WORD  s" XREF:MARK-COPY" POLICY-WORD
   s" XREF:CLEAR-COPY" POLICY-WORD  s" XREF:MARK-UNITS" POLICY-WORD
   s" INTERPRETER:PACKAGE-RECORD" POLICY-WORD  s" INTERPRETER:PACKAGE-PRIVATE" POLICY-WORD
   s" INTERPRETER:DEF-RECORD" POLICY-WORD  s" CHECKER-OVERLAY:NS-ENSURE" POLICY-WORD
   s" CHECK:DEFINITION" POLICY-WORD  s" LBUF:TYPED-VARIABLE-NODE" POLICY-WORD
   s" NDEFINITION:CHECK-SOURCE" POLICY-WORD  s" NDEFINITION:CHECK-DOES-HEAD" POLICY-WORD
   s" NDEFINITION:DECLARE-SIG" POLICY-WORD  s" NPUB:PUBLISH-PENDING" POLICY-WORD
   s" NPUB:PUBLISH-RAW" POLICY-WORD  s" NPUB:PUBLISH-RAW-COPY" POLICY-WORD
   s" NPUB:PUBLISH-PENDING-DEFER" POLICY-WORD  s" NPUB:PUBLISH-PENDING-COPY" POLICY-WORD
   s" NPUB:PUBLISH-PENDING-DOES" POLICY-WORD  s" NPUB:IMPORT-PENDING" POLICY-WORD
   s" NPUB:IMPORT-PENDING-DOES" POLICY-WORD  s" NPUB:IMPORT-PENDING-DEFER" POLICY-WORD
   s" NPUB:IMPORT-PENDING-COPY" POLICY-WORD  s" NPUB:IMPORT-ENTRY" POLICY-WORD
   s" NPUB:UNCOPY" POLICY-WORD ;

: START ( -- )
   \ Each failure's cause is in the task's errno cell, where its call left it.
   FD:STDERR FD:DUPLICATE FD>N KEPT-ERR !
   REJECTION:JSON@ if
      FD:STDOUT FD:DUPLICATE FD>N {: fd:n :}
      fd LINES-FD !  fd LINES-TO  fd FACTS-TO
   then
   OS-FILE:NULL-PATH STR:DATA FS:O-WRONLY 0 OS-FILE:OPEN {: n:n :}
   n 0 < if E-FS-OPEN throw then
   n >FD FD:FD-CLOEXEC!  n NULL-ERR !
   [: REJECTED 0<>  LOOSE-SYM @ 0<>  or ;] HOLD
   [: EXITING RUN-ACTIONS ;] RUN-BY
   ['] ENTERED XT>N STOP-XT !
   ['] OWN-RUN XT>N OWN-XT !
   POLICY-WORDS
   MULTI-ERR-BEGIN  -1 TOP-ASKED !  EXACT READ GO ;

\ The program's end, reached or thrown past: whether a definition was rejected.
: FINISH ( -- bool )
   ENDED READ GO  REJECTED 0<>  MULTI-ERR-END drop ;

;package
