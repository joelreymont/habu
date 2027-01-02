\ interpreter.f - the interpreter written in Habu: the dictionary search
\ and the token readers, the package keywords, the definition heads and
\ body capture, then the loop, which reads a buffer token by token.
\ INTERPRETER:EVAL-FRAMED and EVAL-FRAMED-RANGE run the loop under the engine's
\ evaluate frame, and INTERPRETER:INSTALL-EVALUATE stores them, the range one
\ as EVAL-OWN-RANGE, in the engine's evaluate cells.
\
\ While a check reads on past rejections (CHECK:MULTI-ERR?), the source that
\ opens a definition has two states. Reading: HEAD and CAPTURE take its tokens.
\ A record that rejects one of them moves the source to skipping, SKIP-BODY's
\ loop, which starts at the rejected token and runs and captures nothing. The
\ definition's `;` or the input's end drops the definition and moves it back to
\ reading. A definer with no `;` stays in reading: a record that rejects its name
\ drops the definition, and reading goes on after the name and the signature or
\ the cell the definer takes. Until a record or code follows it, a dropped
\ definition is the one `immediate` and `keep-call` stand after, and they mark
\ nothing. Any other throw leaves the source.
\
\ A backslash or `(` opens a comment only as a whole one-byte token. The comment
\ runs past the next newline or `)`. A backslash comment may also run to the end
\ of the input; a `(` comment the input ends inside is rejected at the `(`.
\
\ Inside a build a declaration in the target's text runs hb's word of that
\ spelling (HOST-WORD?): the target's copy records into a checker that checks
\ nothing. A declaration is known by its binding's id, from parses: through the
\ declaration's own; a top-only word acts on the program's state, so the
\ target's copy runs. `intrinsic`, `nominal-provider`, `root-mover` and
\ `undefine` act on the checker that checks the build, so hb's run by their
\ spelling, as do the file loaders (LOADER?). hb's word is the one where the
\ target's binding comes from, looked up in hb's own wordlists: a build points
\ BOOT:GLOBAL-WL and BOOT:NAMESPACE-WL at the target's.

require src/core/exit-status.f
require src/lib/prelude.f
require src/core/bytes.f
require src/lib/le.f
require src/habu/boot-cells.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/xref.f
require src/compiler/native/dict.f
require src/compiler/native/publish.f
require src/compiler/native/shadow.f
require src/compiler/native/definition.f
require src/habu/t0.f
require src/habu/escape.f
require src/core/top-row.f
require src/core/numeral.f
require src/habu/check-run.f
require src/habu/check-facts.f
require src/lib/reason.f

package INTERPRETER
private

: BETWEEN? ( n n n -- bool ) {: c:n lo:n hi:n :}
   c lo >= c hi <= and ;

;package

\ FIND answers the record the engine's lookup binds a token to whatever its flags:
\ the interpreter must see an internal record in order to reject it.

package INTERPRETER

private

\ Not the lookup: the record one wordlist holds under a name, whatever its flags.
: WL-PROBE ( str n -- nullable<n> ) CHECKER-RESOLVE:WL-PROBE ;

: COLON-AT ( str n -- n )
   {: s:str from:n :}
   s STR:LEN from ?do
      s STR:DATA i + c@ $3A = if i unloop exit then
   loop
   -1 ;

EXPORT BOOT:data-base
EXPORT BOOT:xt!
EXPORT REASON:READER-RUN
EXPORT CHECKER-RESOLVE:USED-ONLY?
EXPORT CHECKER-RESOLVE:bare-scope-find

\ The scope's answer (open package, enclosing package, global, NAME:tail), never
\ a used public's.
: FIND-SCOPE ( str -- nullable<n> )
   bare-scope-find drop drop {: rec:nullable<n> used:nullable<n> :}
   rec used USED-ONLY? if NULLABLE:NONE exit then
   rec ;

public

: FIND ( str -- nullable<n> )
   NDICT:SCOPE-REC ;

;package

\ The loop reads the engine's input cells, so a parsing word reads its buffer.

package INTERPRETER

private

EXPORT TYPE-DECL:COMMENT-END
EXPORT CHECK:BODY-KEYWORD?
EXPORT CHECK:NAME-KEYWORD?
EXPORT CHECK:DEF-NAME-REJECT?
EXPORT CHECK:BODY-ONLY-RECORD
EXPORT CHECK:CHECKER-USING$
EXPORT CHECK:CHECKER-USING-N
EXPORT CHECK:CLAUSE-NAME
EXPORT CHECK:TYPE-ARG
EXPORT CHECK:EFFECT?
EXPORT CHECK:TYPE-DENSE
EXPORT CHECK:EFFECT-DENSE
EXPORT CHECK:EFFECT-TEXT
EXPORT CHECK:TOP-LEVEL
EXPORT CHECK:MULTI-ERR?
EXPORT CHECK:TOP-TAKE
EXPORT CHECK:TOP-CONSTANT
EXPORT CHECK:TOP-MOVE
EXPORT CHECK:TOP-REJECTED
EXPORT CHECK:EFFECT-UNKNOWN?
EXPORT CHECK:TOP-CONSTANT-ACTS
EXPORT CHECK:NAME-ACTS
EXPORT CHECK:POLICY-TICK
EXPORT CHECK:STEP-SYM
EXPORT CHECK:HOST-DECLARATION-SYM?
EXPORT CHECK:LOST-CONVERTERS
EXPORT CHECK:LOST-TYPE
EXPORT CHECK:LOST-WORDS
EXPORT CHECK:LOST-NAME
EXPORT CHECK:LOST-STORAGE
EXPORT CHECK:LOST-READS
EXPORT CHECK:LOST-WORD
EXPORT CHECK:UNKNOWN-USED
EXPORT CHECK:SIG-LOST
EXPORT CHECK:EFFECT-LOST?
EXPORT CHECK:BELOW-TAKEN
EXPORT CHECK:NAMES-NO-TYPE?
EXPORT TYPE-DECL:DECL-FAMILY-NAME
EXPORT CHECK:STEP-FACTS
EXPORT CHECK:STEP-TAKEN
EXPORT CHECK:STEP-LEFT
EXPORT CHECK:STEP-LOST
EXPORT CHECK:STEP-RUNS
EXPORT CHECK:CTL-ACTS
EXPORT CHECK-RUN:ON?
EXPORT CHECK-RUN:LOOSE?
EXPORT CHECK-RUN:LOOSEN
EXPORT CHECK-RUN:CLOSED
EXPORT CHECK-RUN:FROM+
EXPORT CHECK-RUN:CAUSE-OF
EXPORT CHECK-RUN:MARK
EXPORT CHECK-RUN:MARKED
EXPORT CHECK-RUN:RAN
EXPORT CHECK-RUN:LEFT-UNKNOWN
EXPORT CHECK-RUN:VERDICT
EXPORT CHECK-RUN:MAY-RUN
EXPORT CHECK-RUN:REJECTED-DECL
EXPORT CHECK-RUN:WITHHELD
EXPORT CHECK-RUN:ITSELF
EXPORT CHECK-RUN:STOP-UNTOLD
EXPORT CHECK-RUN:MAKES
EXPORT CHECK-RUN:STOP-BODY
EXPORT CHECK-RUN:RUN-STEP
EXPORT CHECK-RUN:RUN-IMMEDIATE
EXPORT CHECK-RUN:REST-COMMENT
EXPORT CHECK-RUN:STRAY-PACKAGE
EXPORT CHECK-RUN:READING
EXPORT CHECK-RUN:LOADED-SYM
EXPORT CHECK-FACTS:STEP-AT
EXPORT CHECK-FACTS:STEP-USED
EXPORT CHECK-FACTS:EXPORTS
EXPORT CHECK-FACTS:DECLARED
EXPORT CHECK-FACTS:CHILD-MADE
EXPORT CHECK-FACTS:SIGNED
EXPORT CHECK-FACTS:EXPORTED
EXPORT CHECK-FACTS:WITHDRAWN
EXPORT CHECK:WFP@
EXPORT CHECK:USING-AMBIGUOUS-REJECT
EXPORT CHECK:USING-SHADOW-REJECT
EXPORT CHECK:CHECKER-VERIFY-TOP-BINDING
EXPORT CHECK:CHECKER-SYM-SOURCE
EXPORT CHECK:SYM-PKG$
EXPORT CHECK:SYM-NAME$
EXPORT CHECK:SYM-ENTRY
EXPORT CHECK:SYM.VIS
EXPORT CHECK:UNDEFINED-RECORD
EXPORT CHECK:KEYWORD-RECORD
EXPORT CHECKER-TAPE:COUNTED-MAX
EXPORT XREF:RETIRE-ABOVE
EXPORT XREF:RETIRE-IF-TASKS
EXPORT REQUIRES:STAMP-SYNC
EXPORT XREF:XREF-ADDR>INDEX
EXPORT XREF:XREF-ADDR>REC
EXPORT XREF:XREF-REC-ADDR
EXPORT XREF:XREF-PKG-PRIVATE
EXPORT XREF:SEAL-NDICT@
EXPORT CHECK:BUILDING?
EXPORT CHECK:EXPORT-SOURCE!
EXPORT CHECK:DROP-FACTS
EXPORT CHECK:HELD-RESTORE
EXPORT SRCLOC:CURSOR
EXPORT SRCLOC:INPUT-END

32 constant BLANK                \ every byte at or below it separates tokens
$0A constant NEWLINE
$28 constant OPEN-COMMENT        \ (
$29 constant CLOSE-COMMENT       \ )
$22 constant QUOTE               \ a double quote closes a string literal
$20 constant CASE-BIT            \ ORed into A-Z it gives a-z

create NL NEWLINE c,

: CELL@ ( n -- n )
   data-base + @ ;

: CELL! ( n n -- )
   data-base + ! ;

\ The token and buffer cells, a frame's saved input cells and the frame links
\ hold byte addresses. ADDR@, ADDR!, FR-ADDR@ and FR-ADDR! are the file's
\ crossings between such a cell and a byte pointer.
: ADDR@ ( n -- ^u8 ) data-base + 0 ptr-field @ ;
: ADDR! ( ^u8 n -- ) data-base + 0 ptr-field ! ;

\ A cell of a frame the engine holds.
: FR! ( n ^u8 n -- )
   + CELL-VIEW ! ;

: FR@ ( ^u8 n -- n )
   + CELL-VIEW @ ;

: FR-ADDR@ ( ^u8 n -- ^u8 )
   + 0 ptr-field @ ;

: FR-ADDR! ( ^u8 ^u8 n -- )
   + 0 ptr-field ! ;

: TOKEN$ ( -- str )
   TKA-CELL ADDR@ TKL-CELL CELL@ >str ;

: FOLD ( n -- n ) {: c:n :}
   c [char] A [char] Z BETWEEN? if c CASE-BIT or exit then
   c ;

\ Whether s spells kw, which is lowercase. Only s's A-Z are folded.
: FOLDED= ( str str -- bool ) {: s:str kw:str :}
   s STR:LEN kw STR:LEN <> if false exit then
   s STR:LEN 0 ?do
      s STR:DATA i + c@ FOLD  kw STR:DATA i + c@ <> if false unloop exit then
   loop
   true ;

: TOKEN-IS? ( str -- bool )
   TOKEN$ swap FOLDED= ;

: BLANKS-END ( ^u8 ^u8 -- ^u8 ) {: p:^ e:^ :}
   p begin dup e < if dup c@ BLANK <= else false then while 1 + repeat ;

: WORD-END ( ^u8 ^u8 -- ^u8 ) {: p:^ e:^ :}
   p begin dup e < if dup c@ BLANK > else false then while 1 + repeat ;

\ With no token left INP is the end and the token cells keep the last token.
: TOKEN ( -- bool )
   CURSOR @ INPUT-END @ {: p:^ e:^ :}
   p e BLANKS-END {: s:^ :}
   s e WORD-END {: t:^ :}
   t CURSOR !
   s t = if false exit then
   s TKA-CELL ADDR!
   t s - TKL-CELL CELL!
   TOKENS-CELL CELL@ 1 + TOKENS-CELL CELL!
   true ;

: SAY ( str -- ) REJECTION:EMIT-STR ;

\ Code in a rejection's text sits in backticks.
: TICKS ( str -- ) {: s:str :}
   96 REJECTION:EMIT1  s SAY  96 REJECTION:EMIT1 ;


\ The capture's first token, the definition's name, which a head seeds.
: DEF-CAPTURED-NAME ( -- str )
   BODY-TEXT:BASE-CELL ADDR@ BODYLEN-CELL CELL@ {: b:^ len:n :}
   0 begin
      dup len < if b over + c@ dup BLANK <> swap 0<> and else false then
   while 1+ repeat
   {: u:n :}
   b u >str ;

\ The name of the definition the engine holds open, empty when none is.
: OPEN-NAME ( -- str )
   PEND-CELL CELL@ 0= if s" " exit then
   DEF-CAPTURED-NAME ;

\ Placed at the name's own line when its bytes lie in the open file: a definer
\ may call a name it read earlier.
: UNDEFINED-NAME ( str -- ) {: s:str :}
   s OPEN-NAME UNDEFINED-RECORD
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: UNDERFLOW ( -- )
   s" E-UNDERFLOW" REJECTION:OPEN
   s" the stack ran out at " SAY  TOKEN$ TICKS
   TOKEN$ REJECTION:AT  s" stack underflow" SAY
   REJECTION:HELP  s" push the values the code at " SAY  TOKEN$ TICKS
   s"  takes before it" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: UNDEFINED ( -- )
   TOKEN$ BODY-KEYWORD? if
      TOKEN$ KEYWORD-RECORD  EXIT-STATUS:REJECTED REJECTION:STOP
   else
      TOKEN$ UNDEFINED-NAME
   then ;

\ The token reads as a number out of range.
: NUMBER-RANGE ( -- )
   TOKEN$ REJECTION:LITERAL-RANGE  EXIT-STATUS:REJECTED REJECTION:STOP ;

: USED-WID ( n -- n )
   cells USE-WIDS-OFF + CELL@ ;

\ Whether using slot s exports the name and no earlier slot uses its
\ package.
: ANSWERS? ( str n -- bool ) {: name:str s:n :}
   name s USED-WID WL-PROBE MATCH nullable
      none OF false exit ENDOF
      some OF drop ENDOF
   ;MATCH
   s 0 ?do
      i USED-WID s USED-WID = if false unloop exit then
   loop
   true ;

\ xt runs on each using slot that exports the name, in using order.
: ANSWERING ( [ n -- ] str -- ) {: xt name:str :}
   CHECKER-USING-N 0 ?do
      name i ANSWERS? if i xt execute then
   loop ;

variable ANSWERERS   \ bit i set when using slot i exports the ambiguous name

: AMBIGUOUS ( str -- ) {: s:str :}
   0 ANSWERERS !
   [: 1 swap lshift ANSWERERS @ or ANSWERERS ! ;] s ANSWERING
   s ANSWERERS @ USING-AMBIGUOUS-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

variable ANSWERED

\ The first using slot that exports the name.
: ANSWER ( str -- n ) {: s:str :}
   -1 ANSWERED !
   [: ANSWERED @ 0< if ANSWERED ! else drop then ;] s ANSWERING
   ANSWERED @ ;

: SHADOWED ( str -- ) {: s:str :}
   s  s ANSWER CHECKER-USING$ USING-SHADOW-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A load or a build ends the process; a check throws, to read on.
: SEALED-FAIL ( str str -- )
   REJECTION:SEALED
   MULTI-ERR? if EXIT-STATUS:REJECTED REJECTION:STOP then
   EXIT-STATUS:REJECTED REJECTION:END ;

\ While a checker overlay is open a definer head, a new package record or private
\ wid, or an export throws by name: the overlay's close would drop what it
\ wrote.
: OVERLAY-GUARD ( -- )
   REPLAY-SCOPE:LATCH CELL@ 0= if exit then
   s" E-OVERLAY-OPEN" REJECTION:OPEN
   s" a word is defined at " SAY  TOKEN$ TICKS
   s"  while a checker replay is open" SAY
   TOKEN$ REJECTION:AT  s" replay still open" SAY
   REJECTION:HELP  s" close the checker replay before this definition" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The byte after the first c from p, else e, and whether c was found.
: BYTE-PAST ( ^u8 ^u8 n -- ^u8 bool ) {: p:^ e:^ c:n :}
   p begin dup e < if dup c@ c <> else false then while 1 + repeat
   dup e < {: found:bool :}
   found if 1 + then
   found ;

\ Whether c was found: INP stops past it, else at the end of the input.
: SKIP-PAST ( n -- bool ) {: c:n :}
   CURSOR @ INPUT-END @ c BYTE-PAST {: at:^ found:bool :}
   at CURSOR !
   found ;

\ The cursor goes back to the `(`, so the input's line is the comment's.
: UNCLOSED ( -- )
   TKA-CELL ADDR@ CURSOR !
   TOKEN$ REJECTION:UNCLOSED-COMMENT  EXIT-STATUS:REJECTED REJECTION:STOP ;

: COMMENT? ( -- bool )
   TOKEN$ COMMENT-END {: c:n :}
   c 0= if false exit then
   TOKENS-CELL CELL@ 1 - TOKENS-CELL CELL!
   c SKIP-PAST if true exit then
   c CLOSE-COMMENT = if UNCLOSED then
   true ;

\ The `;package`s an input may close: none when its package was opened outside
\ it, else the package open and the part open in it.
: CLOSABLE ( n n n -- n ) {: pub:n enc:n outside:n :}
   pub 0=  outside 0<> or if 0 exit then
   enc 0<> if 2 else 1 then ;

\ CLOSABLE of the input frame f interrupted, from its state as f began. A
\ package f's input leaves open is the interrupted input's from then on; f
\ began outside every package when it opened one, so the two counts add.
: FRAME-CLOSABLE ( ^u8 -- n ) {: f:^ :}
   f EVAL-PKG + PKGSNAP-PUB FR@
   f EVAL-FRAME:ENCLOSING ENCLOSING:REC ENCLOSING:PUB - + FR@
   f EVAL-FRAME:PKG-OUTSIDE FR@  CLOSABLE ;

\ Whether nothing is left to run after the token t: the rest of its input and
\ of every input an evaluate interrupted is blanks, comments and `;package`;
\ and then the first thing there the reader rejects: 0, REST-COMMENT or
\ STRAY-PACKAGE.
: REST-AFTER ( str -- bool n ) {: t:str :}
   t STR:DATA t STR:LEN +  INPUT-END @
   EVAL-TOP-CELL ADDR@  EVAL-TOP-CELL CELL@ 0<>  0
   PKG-PUB-CELL CELL@  ENCLOSING:REC CELL@  PKG-OUTSIDE-CELL CELL@  CLOSABLE
   begin {: p:^ e:^ f:^ more:bool rest:n open:n :}
      p e BLANKS-END {: s:^ :}
      s e < if
         s e WORD-END {: z:^ :}
         s  z s -  >str {: w:str :}
         w s" ;package" FOLDED= if
            z  open 0=  rest 0=  and if STRAY-PACKAGE else rest then  open 1- 0 max
         else
            w COMMENT-END {: c:n :}
            c 0= if false 0 exit then
            z e c BYTE-PAST {: q:^ found:bool :}
            q  found 0=  c CLOSE-COMMENT =  and  rest 0=  and if REST-COMMENT else rest then
            open
         then {: past:^ seen:n left:n :}
         past e f more seen left
      else
         more 0= if true rest exit then
         f EVAL-INP FR-ADDR@  f EVAL-INE FR-ADDR@
         f EVAL-PREV FR-ADDR@  f EVAL-PREV FR@ 0<>  rest  open f FRAME-CLOSABLE +
      then
   again ;

\ A word or the hook runs through execute-floor, which answers whether it left
\ the stack below its base and then resets the stack to the base.
: FLOORED ( bool -- )
   if UNDERFLOW then ;

\ TOP-LEVEL judges each number after its push and each word MOVE-WORD? does not
\ name before it runs; a check that leaves the stack below its base is rejected.
CAST: HOOK-CALL ( [ -- nominal ] -- n )

\ The call runs under the floor, so it pushes the event itself: a quotation
\ reads no local, and the class waits in this cell.
variable EVENT-CLASS

: HOOK ( n -- )
   EVENT-CLASS !
   [: TOKEN$ EVENT-CLASS @ TOP-LEVEL ;]
   HOOK-CALL execute-floor FLOORED ;

variable VALUE

: NUMERAL? ( -- bool )
   TOKEN$ NUMERAL:READ {: v:n flt:bool num:bool range:bool :}
   range if NUMBER-RANGE then
   v VALUE !
   num ;

\ EVAL-FRAMED-RANGE restores it as the buffer ends, since a stripped image
\ would hold a record that outlived its buffer as an undeclared dictionary
\ pointer.
TYPED-VARIABLE REC nullable<n>

\ A sealed source may name a record it defined after the seal or a callable
\ public record in an admitted wordlist.
: POLICY-REJECT ( str str -- ) {: s:str t:str :}
   s" E-POLICY" REJECTION:OPEN
   s TICKS  s"  is not in the vocabulary this source may use" SAY
   t REJECTION:AT  s" not admitted" SAY
   REJECTION:HELP
   s" call only public words of the packages admitted before the seal" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ An admitted wordlist and the one admitted before it. A linked node never
\ changes and its BLOCK-HEAP block is never freed: a build puts back a saved
\ copy of the header, whose list must still be whole.
STRUCTURE admission DERIVE addr
   FIELD wid n
   FIELD before nullable<admission>
;STRUCTURE

HEAP ADMISSIONS admission

CAST: >NEWEST ( ^u8 -- ^nullable<admission> )

: NEWEST-ADMISSION ( -- ^nullable<admission> )
   data-base BYTE-VIEW POLICY-ADMITTED-CELL + >NEWEST ;

: ADMITTED? ( n -- bool ) {: wid:n :}
   NEWEST-ADMISSION @
   begin
      MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH
      dup ADMISSION-WID @ wid <> while
      ADMISSION-BEFORE @
   repeat
   drop true ;

: POLICY-CHECK-REC ( str nullable<n> -- ) {: s:str found:nullable<n> :}
   POLICY-NDICT-CELL CELL@ {: seal:n :}
   seal 0= if exit then
   found MATCH nullable
      none OF s s POLICY-REJECT ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec PTR>N seal XREF-REC-ADDR < if
      rec XREF-WORDLIST ADMITTED? 0= if s s POLICY-REJECT then
   then
   rec XREF-START 0= if s s POLICY-REJECT then ;

\ The require check of the record the token s binds; none binds no record.
\ The checker judges every other token the load binds, but not a top-level tick.
: REQUIRE-CHECK ( str nullable<n> -- ) {: s:str found:nullable<n> :}
   found MATCH nullable
      none OF ENDOF
      some OF PTR>N XREF-ADDR>INDEX s swap REQUIRES:CHECK ENDOF
   ;MATCH ;

\ At top level the ordinary `require`'s global record, spelled so, is in the
\ vocabulary as well. A body never admits it.
: POLICY-REQUIRE? ( str nullable<n> -- bool ) {: s:str found:nullable<n> :}
   POLICY-REQUIRE-CELL CELL@ {: req:n :}
   req 0= if false exit then
   found MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec XREF-START req <> if false exit then
   rec XREF-WORDLIST WL:GLOBAL? 0= if false exit then
   s s" require" FOLDED= ;

\ The record, rejected, naming it, where a bare name meets two used publics
\ that export it, or a global and a used public that do.
: USING-CHECK ( str nullable<n> nullable<n> n -- nullable<n> )
   {: s:str rec:nullable<n> used:nullable<n> flags:n :}
   flags SCOPE-FIND-AMBIGUOUS and 0<> {: amb:bool :}
   rec MATCH nullable
      none OF amb if s AMBIGUOUS then rec exit ENDOF
      some OF XREF-WORDLIST WL:GLOBAL? 0= if rec exit then ENDOF
   ;MATCH
   amb if s AMBIGUOUS then
   used MATCH nullable
      none OF ENDOF
      some OF drop s SHADOWED ENDOF
   ;MATCH
   rec ;

\ The record the name binds, rejected, naming it, where a sealed source may
\ not call it, then where USING-CHECK rejects it.
: LOOKUP-NAME ( str -- nullable<n> ) {: s:str :}
   s scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   s rec POLICY-CHECK-REC
   s rec used flags USING-CHECK ;

\ LOOKUP-NAME for the top-level token, whose policy also admits the exempt
\ require.
: SEARCH ( -- )
   TOKEN$ bare-scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   TOKEN$ rec POLICY-REQUIRE? 0= if TOKEN$ rec POLICY-CHECK-REC then
   TOKEN$ rec REQUIRE-CHECK
   TOKEN$ rec used flags USING-CHECK REC ! ;

\ The record the top-level token binds; none is rejected.
: LOOKUP ( -- ^n )
   SEARCH
   REC @ MATCH nullable
      none OF UNDEFINED ENDOF
      some OF ENDOF
   ;MATCH ;

: INTERNAL ( -- )
   s" E-UNSAFE" REJECTION:OPEN
   TOKEN$ TICKS  s"  is an internal engine word" SAY
   TOKEN$ REJECTION:AT  s" internal to the engine" SAY
   REJECTION:HELP
   s" call a public word instead: an internal word serves the engine alone"
   SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The gate before a record's xt leaves the loop: an internal word. A wide
\ effect passes: the interpret row carries each multi-cell value as one item
\ of its type, and the checker rejects an engine primitive that would move
\ part of one (src/core/check-walk.f TOP-XPORT-GUARD).
: XT-GATE ( ^n -- )
   XREF-FLAGS {: f:n :}
   f DNAME-INT and 0<> if INTERNAL then ;

\ Name dispatch and tick reject an exact native code entry, including an alias,
\ when it carries a scope kind. Arbitrary untyped xref xt execution is outside
\ these paths.
: SCOPE-ENTRY-GUARD ( ^n -- )
   XREF-START CHECK:SCOPE-CODE-KIND 0= if exit then
   s" E-UNSAFE" REJECTION:OPEN
   TOKEN$ TICKS
   s"  is a scoped entry, which only a checked definition may call" SAY
   TOKEN$ REJECTION:AT  s" scoped entry" SAY
   REJECTION:HELP  s" call " SAY  TOKEN$ TICKS
   s"  inside a definition, where the checker proves its scope" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: GATE ( ^n -- )
   dup XT-GATE
   SCOPE-ENTRY-GUARD ;

\ The dictionary record index of each word run since LOG-BUILD, in order.
DYNAMIC-BUFFER RUNS n
variable RUNS-N
variable RUNS-CAP
TYPED-VARIABLE LOGGING bool

: RUN+ ( n -- ) {: idx:n :}
   LOGGING @ 0= if exit then
   RUNS-N @ RUNS-CAP @ = if
      RUNS-CAP @ 0= if 1024 else RUNS-CAP @ 2 * then
      dup RUNS-RESERVE RUNS-CAP !
   then
   idx RUNS-N @ RUNS !
   RUNS-N @ 1 + RUNS-N ! ;

\ Each record declared since LOG-BUILD: its index and its declaration's token in
\ an open file, empty ones too: a reused index's newest entry is then its own.
DYNAMIC-BUFFER DECL-IDX n
DYNAMIC-BUFFER DECL-A ^u8
DYNAMIC-BUFFER DECL-U n
variable DECLS-N
variable DECLS-CAP

: DECL+ ( n str -- ) {: idx:n t:str :}
   LOGGING @ 0= if exit then
   DECLS-N @ DECLS-CAP @ = if
      DECLS-CAP @ 0= if 1024 else DECLS-CAP @ 2 * then
      dup DECL-IDX-RESERVE  dup DECL-A-RESERVE  dup DECL-U-RESERVE  DECLS-CAP !
   then
   t REJECTION:FILE-TOKEN$ {: f:str :}
   idx DECLS-N @ DECL-IDX !
   f STR:DATA DECLS-N @ DECL-A !
   f STR:LEN DECLS-N @ DECL-U !
   DECLS-N @ 1 + DECLS-N ! ;


\ A literal a program keeps is program code: the quotation that pushes it runs
\ under the floor as a word does. The cells it leaves are the program's, so
\ these views state its effect only to project it to the number execute-floor
\ takes.
CAST: STR-LITERAL ( [ -- str ] -- n )
CAST: CSTR-LITERAL ( [ -- ^u8 ] -- n )
CAST: CELL-LITERAL ( [ -- n ] -- n )
\ A cell taken from the program.
CAST: CELL-TAKE ( [ n -- ] -- n )

: RUN-LITERAL ( n -- )
   execute-floor FLOORED ;

\ The engine's `drop`, `@` or `!` in any case: a user's global word of that
\ name takes the hook.
: MOVE-WORD? ( n -- bool ) {: xt:n :}
   xt ['] drop COMP:XT>N =  xt ['] @ COMP:XT>N = or  xt ['] ! COMP:XT>N = or ;

\ Counts a run of the found word.
: RUN-COUNTED ( ^n -- )
   PTR>N XREF-ADDR>INDEX RUN+ ;

\ The address of the next cell `@` or `!` moves: a quotation reads no local.
variable MOVE-AT

: PUSH-MOVE-AT ( -- )
   [: MOVE-AT @ ;] CELL-LITERAL RUN-LITERAL ;

\ The engine's fetch and store of a sub-cell place, run as the program's words.
CAST: BYTES-FETCH ( [ ^u8 -- n ] -- n )
CAST: BYTES-STORE ( [ n ^u8 -- ] -- n )

: BOOL-BYTE@ ( ^u8 -- n ) c@ 0<> bool>n ;
: BOOL-BYTE! ( n ^u8 -- ) swap 0<> bool>n >U8 swap c! ;

\ The engine's move of bytes for `@` or `!`: a fetch zero-extends, and a
\ bool's fetch answers its flag and its store writes its truth.
: NARROW-XT ( n n bool -- n ) {: xt:n bytes:n flag:bool :}
   xt ['] @ COMP:XT>N = if
      flag if ['] BOOL-BYTE@ BYTES-FETCH exit then
      bytes 1 = if ['] c@ COMP:XT>N exit then
      bytes 2 = if ['] LE:u16@ BYTES-FETCH exit then
      ['] LE:u32@ BYTES-FETCH exit
   then
   flag if ['] BOOL-BYTE! BYTES-STORE exit then
   bytes 1 = if ['] c! COMP:XT>N exit then
   bytes 2 = if ['] LE:u16! BYTES-STORE exit then
   ['] LE:u32! BYTES-STORE ;

\ Cell i's byte offset, byte width and bool flag in the value's storage: its
\ place in the places column, or with none the whole cell i cells on.
: MOVE-PLACE ( n n -- n n bool ) {: places:n i:n :}
   places 0= if i cells  1 cells  false exit then
   places 1 - i + WFP@ {: r:^ :}
   r @  r 1 cells + @  r 2 cells + @ 0<> ;

\ The engine `@` or `!` over cell i at its place from the base address, a
\ sub-cell place through the move of its bytes.
: MOVE-CELL ( n n n n -- ) {: xt:n base:n places:n i:n :}
   places i MOVE-PLACE {: off:n bytes:n flag:bool :}
   base off + MOVE-AT !
   PUSH-MOVE-AT
   bytes 1 cells = if xt else xt bytes flag NARROW-XT then execute-floor FLOORED ;

\ The engine `@` over a value of w cells fetches each cell from its place,
\ cell 0 deepest, as a body's fetch leaves them.
: FETCH-CELLS ( n n -- ) {: w:n places:n :}
   [: MOVE-AT ! ;] CELL-TAKE RUN-LITERAL
   MOVE-AT @ {: base:n :}
   w 0 ?do ['] @ COMP:XT>N base places i MOVE-CELL loop ;

\ The engine `!` over a value of w cells stores each cell at its place, where a
\ body's store puts it, taking the top cell first.
: STORE-CELLS ( n n -- ) {: w:n places:n :}
   [: MOVE-AT ! ;] CELL-TAKE RUN-LITERAL
   MOVE-AT @ {: base:n :}
   w 0 ?do ['] ! COMP:XT>N base places w 1 - i - MOVE-CELL loop ;

\ `drop` runs once per cell; `@` and `!` move a sub-cell pointee at its bytes
\ and a placed record's cells each at its place.
: MOVE-CELLS ( n n n -- ) {: xt:n w:n places:n :}
   w 1 =  places 0=  and  xt ['] drop COMP:XT>N =  or if
      w 0 ?do xt execute-floor FLOORED loop exit
   then
   xt ['] @ COMP:XT>N = if w places FETCH-CELLS else w places STORE-CELLS then ;

: RUN-MOVE ( ^n n -- ) {: rec:^ xt:n :}
   TOP-MOVE {: w:n places:n :}
   rec RUN-COUNTED
   xt w places MOVE-CELLS ;

\ ---- a step of a check (src/habu/check-run.f) ----------------------------------

\ Drops the cells the step takes and pushes the zeros it would leave.
: STAND-IN ( -- )
   STEP-TAKEN @ 0 ?do ['] drop COMP:XT>N execute-floor FLOORED loop
   STEP-LEFT @ 0 ?do [: 0 ;] CELL-LITERAL RUN-LITERAL loop ;

\ Takes the step as not run because of cause, for why.
: STEP-SKIPPED ( n n -- ) {: cause:n why:n :}
   STAND-IN
   depth STEP-LEFT @ - {: p:n :}
   p 0 p RAN
   p STEP-LEFT @ cause MARK
   cause why LOOSEN ;

\ Skips the step whose word is the token t, which reads no text after it, so
\ the input resumes at from, past t.
: SKIP-STEP ( ^u8 str n n -- ) {: from:^ t:str cause:n why:n :}
   t cause why STOP-UNTOLD
   from CURSOR !
   cause why STEP-SKIPPED ;

\ Reads the name after a skipped definer as its run would, and declares it with
\ the created effect effect; cause is the word the skip is for.
defer MAKE-NAME ( n n -- )

\ Skips a step that did not begin, as SKIP-STEP does, or a definer and the name
\ it reads.
: SKIP-UNRUN ( str n n -- ) {: t:str cause:n why:n :}
   MAKES {: effect:n :}
   effect 0= if CURSOR @ t cause why SKIP-STEP exit then
   cause why STEP-SKIPPED
   effect cause MAKE-NAME ;

\ ---- a rejected declaration ---------------------------------------------------

: SKIP-COMMENT? ( -- bool )
   TOKEN$ COMMENT-END {: c:n :}
   c 0= if false exit then
   c SKIP-PAST drop true ;

\ The next token, no bytes at the input's end.
: NEXT-NAME ( -- str ) TOKEN if TOKEN$ else s" " then ;

\ The same past the comments before it.
: NEXT-CODE ( -- str )
   begin NEXT-NAME dup STR:LEN 0<> if SKIP-COMMENT? else false then while drop repeat ;

\ Whether blanks alone part the cursor from p.
: REACHED? ( ^u8 -- bool ) {: p:^ :} CURSOR @ INPUT-END @ BLANKS-END p < 0= ;

: LINE-END ( -- ^u8 ) CURSOR @ INPUT-END @ NEWLINE BYTE-PAST drop ;

\ Whether the cursor's line holds no more token.
: LINE-DONE? ( -- bool ) LINE-END REACHED? ;

\ Whether s is one of the words that declare a family, and words named after it.
: NAMES-WORDS? ( str -- bool ) {: kw:str :}
   kw s" structure" STR:=CI  kw s" enum" STR:=CI or  kw s" sumtype" STR:=CI or ;

\ Whether the clauses of a STRUCTURE after its name hold OPAQUE.
: OPAQUE-NEXT? ( -- bool )
   begin
      NEXT-CODE {: s:str :}
      s s" opaque" STR:=CI if true exit then
      s s" policy" STR:=CI  s s" derive" STR:=CI or if NEXT-CODE drop true else false then
   while repeat false ;

\ The type s and the words a rejected declaration would have named after it.
: FAMILY+ ( str bool -- ) {: s:str opaque:bool :}
   s LOST-TYPE  s opaque LOST-WORDS ;

\ Whether a STRUCTURE of the MUTUAL whose text starts at from declares s OPAQUE.
: MEMBER-OPAQUE? ( ^u8 str -- bool ) {: from:^ s:str :}
   CURSOR @ {: back:^ :}
   from CURSOR !
   false begin
      NEXT-CODE {: t:str :}
      t s" structure" STR:=CI if
         NEXT-NAME DECL-FAMILY-NAME s STR:=CI if drop OPAQUE-NEXT? false else true then
      else t STR:LEN 0<>  t s" ;mutual" STR:=CI 0=  and then
   while repeat
   back CURSOR ! ;

\ The types a rejected MUTUAL lists.
: MEMBERS-LOST ( -- )
   CURSOR @ {: from:^ :}
   begin
      NEXT-CODE {: s:str :}
      s STR:LEN 0=  s s" structure" STR:=CI or  s s" ;mutual" STR:=CI or if exit then
      s DECL-FAMILY-NAME {: name:str :}
      name  from name MEMBER-OPAQUE?  FAMILY+
   again ;

\ The base a DEFTYPE's line gives after its name; `n` when it gives none.
: BASE-NAME ( -- str )
   LINE-DONE? if s" n" exit then
   NEXT-NAME COMMENT-END 0<> if s" n" else TOKEN$ then ;

\ The type a rejected declaration of word kw reads next, and the words it would have made.
: FAMILY-LOST ( str -- ) {: kw:str :}
   kw s" mutual" STR:=CI if MEMBERS-LOST exit then
   NEXT-NAME DECL-FAMILY-NAME {: s:str :}
   kw NAMES-WORDS? if
      s  kw s" structure" STR:=CI if OPAQUE-NEXT? else false then  FAMILY+ exit
   then
   s LOST-TYPE
   kw s" deftype" STR:=CI if s BASE-NAME LOST-CONVERTERS then ;

\ Tells the checker what the rejected declaration whose text starts at the cursor would have
\ made. kw is its word's name, empty for no word of the engine.
: DECLARED-LOST ( str n -- ) {: kw:str facts:n :}
   facts CTL-NOMINAL and 0<> if kw FAMILY-LOST exit then
   kw s" parses:" STR:=CI  kw s" parses-through:" STR:=CI or if NEXT-NAME LOST-READS exit then
   kw s" generates:" STR:=CI  kw s" names:" STR:=CI or if exit then
   NEXT-NAME {: s:str :}
   kw STR:LEN 0<> if kw s LOST-STORAGE else s LOST-NAME then ;

\ Whether a name follows the word kw on its line, or after only comments; MUTUAL alone reads
\ past one.
: NAMED? ( str -- bool ) {: kw:str :}
   LINE-DONE? if false exit then
   NEXT-NAME COMMENT-END 0=  kw s" mutual" STR:=CI or ;

\ Whether the rejected declaration of word kw, whose text starts at from and which read to the
\ cursor, left no text that may be its own and took none that may not: it has a name, blanks and
\ comments alone end the line of the last token it read, and that is the name's line unless it
\ declares a type, whose closer ends it: a mark with no count reads the next line's token.
: READ-WHOLE? ( ^u8 str n -- bool ) {: from:^ kw:str facts:n :}
   CURSOR @ {: at:^ :}
   from CURSOR !
   kw NAMED? 0= if false exit then
   facts CTL-NOMINAL and 0=  LINE-END at <  and if false exit then
   from CURSOR !
   begin at REACHED? 0= while TOKEN drop SKIP-COMMENT? drop repeat
   \ A cursor past at left it in a comment.
   at CURSOR @ < if false exit then
   LINE-END {: end:^ :}
   begin end REACHED? 0= while
      TOKEN drop  SKIP-COMMENT? 0= if false exit then
   repeat true ;

\ Reads on past the rejected declaration of word sym, whose text starts at from: the checker is
\ told what it would have made. One not read whole ends the check. The token stays.
: DECLARED-DROPPED ( ^u8 n n -- ) {: from:^ sym:n facts:n :}
   CURSOR @ TKA-CELL ADDR@ TKL-CELL CELL@ TOKENS-CELL CELL@ {: at:^ a:^ u:n read:n :}
   sym HOST-DECLARATION-SYM? if sym SYM-NAME$ else s" " then {: kw:str :}
   from kw facts READ-WHOLE? 0= if EXIT-STATUS:REJECTED throw then
   from CURSOR !
   kw facts DECLARED-LOST
   at CURSOR !
   a TKA-CELL ADDR!  u TKL-CELL CELL!  read TOKENS-CELL CELL! ;

\ Runs q, the step's word, and answers why it counts as not run, MAY-RUN when it
\ does not: it threw or was rejected in LOOSE. last: no step follows its token;
\ rest: what the reader rejects after it, as REST-AFTER answers.
: FELL ( [ -- ] bool bool n -- n ) {: q own:bool last:bool rest:n :}
   q own last rest RUN-STEP {: rc:n why:n :}
   why MAY-RUN = if MAY-RUN exit then
   why REJECTED-DECL =  LOOSE?  or if why exit then
   rc throw ;

\ Runs or skips the step whose word q runs, begun with had cells, input at from;
\ its token is taken first, since a run that reads source moves the last token.
: JUDGED ( [ -- ] ^u8 n bool -- ) {: q from:^ had:n own:bool :}
   TOKEN$ {: t:str :}
   had  own STEP-RUNS @ 0<> or  VERDICT {: cause:n why:n :}
   why MAY-RUN <> if t cause why SKIP-UNRUN exit then
   STEP-SYM @ STEP-FACTS @ {: sym:n facts:n :}
   STEP-TAKEN @ STEP-LEFT @ {: took:n left:n :}
   q own t REST-AFTER FELL {: fell:n :}
   fell REJECTED-DECL = if
      begin depth had took - > while ['] drop COMP:XT>N execute-floor FLOORED repeat
      from sym facts DECLARED-DROPPED
      depth {: kept:n :}
      kept 0 kept RAN exit
   then
   fell MAY-RUN <> if
      sym STEP-SYM !  facts STEP-FACTS !  took STEP-TAKEN !  left STEP-LEFT !
      from t sym fell SKIP-STEP exit
   then
   depth {: top:n :}
   had took -  left 0 max  top RAN
   had took -  top LEFT-UNKNOWN ;

\ What the quotations below run: they read no local.
variable STEP-XT
variable MOVE-W
variable MOVE-PLACES

\ The step of a word, or of a tick of it, is at the token that names it.
: STEP-BEGINS ( -- ) STEP-AT  TOKEN$ STEP-USED ;

\ `drop` of an unknown cell runs.
: CHECK-MOVE ( n -- ) {: xt:n :}
   STEP-BEGINS
   CURSOR @ {: from:^ :}
   depth {: had:n :}
   TOP-MOVE {: w:n places:n :}
   xt ['] drop COMP:XT>N =  BELOW-TAKEN @ 0=  and if
      xt w places MOVE-CELLS
      depth {: top:n :}
      top 0 top RAN exit
   then
   xt STEP-XT !  w MOVE-W !  places MOVE-PLACES !
   [: STEP-XT @ MOVE-W @ MOVE-PLACES @ MOVE-CELLS ;] from had false JUDGED ;

: CHECK-WORD ( n bool -- ) {: xt:n own:bool :}
   STEP-BEGINS
   CURSOR @ {: from:^ :}
   depth {: had:n :}
   TOP-EV-WORD HOOK
   xt STEP-XT !
   [: STEP-XT @ execute-floor FLOORED ;] from had own JUDGED ;

\ `catch` run as a step is the program's: its text catches what the run throws.
: CHECK-REC ( ^n n -- ) {: rec:^ xt:n :}
   rec RUN-COUNTED
   xt MOVE-WORD? if xt CHECK-MOVE exit then
   xt  rec PTR>N XREF-ADDR>INDEX SEAL-NDICT@ >=
   xt ['] catch COMP:XT>N = or  CHECK-WORD ;

\ Whether the token names a definition this check rejected, which has no record.
: LOST? ( -- bool )
   REC @ NULLABLE:SOME? if false exit then
   TOKEN$ TOP-REJECTED 0<> ;

\ The xt is read before the hooks run. The engine `drop`, `@` and `!` move a
\ multi-cell value whole, as in a body; any other word runs once outside a
\ loop, so it has every loop frame.
: RUN-REC ( ^n -- ) {: rec:^ :}
   rec GATE
   rec XREF-START {: xt:n :}
   ON? if rec xt CHECK-REC exit then
   xt MOVE-WORD? if rec xt RUN-MOVE exit then
   TOP-EV-WORD HOOK rec RUN-COUNTED
   xt execute-floor FLOORED ;

\ Runs the record the token bound; none is rejected.
: RUN-FOUND ( -- )
   REC @ MATCH nullable
      none OF
         TOKEN$ BODY-KEYWORD? if
            TOKEN$ BODY-ONLY-RECORD  EXIT-STATUS:REJECTED REJECTION:STOP
         else
            LOST? if 0 false CHECK-WORD else UNDEFINED then
         then
      ENDOF
      some OF RUN-REC ENDOF
   ;MATCH ;

: RUN-WORD ( -- )
   SEARCH
   RUN-FOUND ;

\ A keyword is matched before the token is read as a number or a word, and it
\ reads the input after it itself. Each keyword table is a word that runs the
\ token when it is one of its keywords and answers whether it was.

\ The input ended after keyword kw: the token cells still hold the keyword, and
\ the text names kw lowercase whatever the token's case.
: NAME-MISSING ( str -- ) {: kw:str :}
   kw TOKEN$ s" no name follows" REJECTION:MISSING-NAME
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: OPERAND ( str -- ) {: kw:str :}
   TOKEN if exit then
   kw NAME-MISSING ;

\ A literal's text starts one byte past the keyword, past the blank that ended
\ it, and runs to a closing quote that INP then passes. A literal's rejections
\ name its keyword. A literal a program keeps is copied into data space it
\ allots first, after its own rejections, so allot's rejections come before any
\ of it is written.

public
\ Writes the record of the string literal its opener t opens, which has no
\ closing quote or holds a bad escape, through its help and leaves it open: the
\ caller ends it.
: LITERAL-REJECT ( str -- ) {: t:str :}
   s" E-UNTERMINATED-STRING" REJECTION:OPEN
   s" the string " SAY  t TICKS
   s"  opens has no closing quote or holds a bad escape" SAY
   t REJECTION:AT  s" the string opens here" SAY
   REJECTION:HELP  s" end the string with " SAY  S\" \"" TICKS
   s" , and follow each backslash with an escape letter, or with " SAY
   s" x" TICKS  s"  and two hex digits" SAY ;
private

: BAD-LITERAL ( -- )
   TOKEN$ LITERAL-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ;

: TOO-LONG ( -- )
   TOKEN$ COUNTED-MAX REJECTION:COUNTED-RANGE
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: PAST ( ^u8 -- )
   1 + CURSOR ! ;

: ROOM ( n -- ^u8 )
   here swap allot ;

: TEXT ( -- str )
   CURSOR @ 1 + INPUT-END @ {: s:^ e:^ :}
   s begin dup e < if dup c@ QUOTE <> else false then while 1 + repeat
   {: q:^ :}
   q e >= if BAD-LITERAL then
   q PAST
   s q s - >str ;

: COPY-HERE ( str -- str ) {: s:str :}
   s STR:LEN ROOM {: d:^ :}
   s STR:DATA d s STR:LEN BYTE-COPY
   d s STR:LEN >str ;

: KEEP ( -- str )
   TEXT {: t:str :}
   t COPY-HERE {: d:str :}
   d t SRCLOC:LITERAL!
   d ;

\ c": a count byte, then the text.
: COUNTED ( -- ^u8 )
   TEXT {: t:str :}
   t STR:LEN COUNTED-MAX > if TOO-LONG then
   t STR:LEN 1 + ROOM {: d:^ :}
   t STR:LEN >U8 d c!
   t STR:DATA d 1 + t STR:LEN BYTE-COPY
   d ;

\ An escaped literal's start, its closing quote and the count of bytes it
\ decodes to. A bad escape rejects as a missing quote does, INP unmoved.
: ESC-SCAN ( -- ^u8 ^u8 n )
   CURSOR @ 1 + {: s:^ :}
   s INPUT-END @ ESCAPE:SPAN {: q:^ u:n ok:bool :}
   ok 0= if BAD-LITERAL then
   s q u ;

\ An escaped literal's copy, then its bytes between the quotes as written.
: ESC-COPY ( -- str str )
   ESC-SCAN {: s:^ q:^ u:n :}
   q PAST
   u ROOM {: d:^ :}
   s q d ESCAPE:COPY
   d u >str  s q s - >str ;

: ESC-KEEP ( -- str )
   ESC-COPY {: d:str t:str :}
   d t SRCLOC:LITERAL!
   d ;

: ESC-COUNTED ( -- ^u8 )
   ESC-SCAN {: s:^ q:^ u:n :}
   u COUNTED-MAX > if TOO-LONG then
   q PAST
   u 1 + ROOM {: d:^ :}
   u >U8 d c!
   s q d 1 + ESCAPE:COPY
   d ;

: PUSH-STR ( -- )
   [: KEEP TOP-EV-STR HOOK ;] STR-LITERAL RUN-LITERAL ;

: PUSH-CSTR ( -- )
   [: COUNTED TOP-EV-CSTR HOOK ;] CSTR-LITERAL RUN-LITERAL ;

: TYPE-STR ( -- )
   TEXT type ;

: PUSH-ESC-STR ( -- )
   [: ESC-KEEP TOP-EV-STR HOOK ;] STR-LITERAL RUN-LITERAL ;

: PUSH-ESC-CSTR ( -- )
   [: ESC-COUNTED TOP-EV-CSTR HOOK ;] CSTR-LITERAL RUN-LITERAL ;

: TYPE-ESC-STR ( -- )
   ESC-COPY drop type ;

: OPEN-PKG-NAME ( -- str )
   PKG-REC-CELL CELL@ {: rec:n :}
   rec 0= if 0 ROOM 0 >str exit then
   rec XREF-ADDR>REC XREF-NAME$ {: name:str :}
   name STR:LEN ROOM {: d:^ :}
   name STR:LEN 0 ?do
      name STR:DATA i + c@ STR:ASCII-LOWER >U8 d i + c!
   loop
   d name STR:LEN >str ;

: PUSH-PKG ( -- )
   [: OPEN-PKG-NAME TOP-EV-STR HOOK ;] STR-LITERAL RUN-LITERAL ;

\ The operand's one byte; a longer operand is rejected. No definition is open at
\ top level, so no body text captures the operand.
: FIRST-BYTE ( -- n )
   s" char" OPERAND
   TOKEN$ STR:LEN 1 > if
      TOKEN$ REJECTION:CHAR-TOO-LONG  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   TOKEN$ STR:DATA c@ ;

\ The hook sees the operand as the token.
: PUSH-CHAR ( -- )
   [: FIRST-BYTE TOP-EV-CHAR HOOK ;] CELL-LITERAL RUN-LITERAL ;

EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
NCOMP-DISPATCH:DECL-CELL RESERVED-PTR-U8-CELL SOURCE-OWNER-A
NCOMP-DISPATCH:TARGET-DECL-CELL RESERVED-PTR-U8-CELL TARGET-OWNER-A

\ The active checker owner supplies the trusted-only query, not a source name.
: TICK-QUERY-READY? ( -- bool )
   SEAL-NDICT@ 0= if false exit then
   TARGET-OWNER-A @ dup 0= if drop true exit then
   SOURCE-OWNER-A @ = ;

: TICK-QUERY ( -- n )
   SOURCE-OWNER-A @ dup 0= if drop 0 exit then
   NCOMP-DISPATCH:DECL-TRUSTED-TICK-OFF + CELL-VIEW @ ;

\ The owner record's trusted-tick field holds a raw execution token.
CAST: TICK-ACTION ( n -- [ str -- bool ] )

: TRUSTED-TICK? ( -- bool )
   TICK-QUERY-READY? 0= if false exit then
   TICK-QUERY dup 0= if drop false exit then
   TICK-ACTION TOKEN$ swap execute ;

\ A tick runs nothing, so it has no depth gate.
: TICKED ( -- ^n )
   LOOKUP {: rec:^ :}
   rec XT-GATE
   rec SCOPE-ENTRY-GUARD
   TRUSTED-TICK? if
      s" E-CAP-TRUSTED" REJECTION:OPEN
      TOKEN$ TICKS  s"  is a trust-boundary word, whose xt source may not take"
      SAY
      TOKEN$ REJECTION:AT  s" trusted only" SAY
      REJECTION:HELP  s" call a checked word that does what " SAY
      TOKEN$ TICKS  s"  does" SAY
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   rec ;

\ The run log sees the tick's target before the xt is pushed: the file may
\ execute it.
: TICK-OBSERVE ( ^n -- n ) {: rec:^ :}
   rec XREF-START {: xt:n :}
   rec RUN-COUNTED
   xt ;

\ The hook sees the operand as the token.
: PUSH-TICK ( -- )
   [: TICKED TICK-OBSERVE TOP-EV-TICK HOOK ;] CELL-LITERAL RUN-LITERAL ;

\ Whether the record the token binds is code the program loaded, which the
\ check compiles to stop at its entry.
: LOADED-REC? ( -- bool )
   REC @ MATCH nullable
      none OF false ENDOF
      some OF XREF-START LOADED-SYM 0<> ENDOF
   ;MATCH ;

\ In a check the token of a word that acts and that the program did not load,
\ and 0 for one it rejected, is marked; one whose effect is not known stops the check.
: CHECK-TICK ( -- )
   STEP-BEGINS
   SEARCH
   LOST? if [: 0 TOP-EV-TICK HOOK ;] CELL-LITERAL RUN-LITERAL else PUSH-TICK then
   STEP-SYM @ POLICY-TICK
   STEP-SYM @ EFFECT-UNKNOWN? if TOKEN$ STEP-SYM @ CAUSE-OF ITSELF STOP-UNTOLD then
   STEP-SYM @ EFFECT-LOST? if
      ['] drop COMP:XT>N execute-floor FLOORED
      STEP-SYM @ CAUSE-OF ITSELF STEP-SKIPPED exit
   then
   depth {: top:n :}
   STEP-LOST @ 0<> if top 1 - 1 STEP-SYM @ MARK exit then
   STEP-FACTS @ CTL-ACTS and 0= if exit then
   LOADED-REC? if exit then
   top 1 - 1 STEP-SYM @ CAUSE-OF MARK ;

: PUSH-XT ( -- )
   s" '" OPERAND
   ON? if CHECK-TICK else PUSH-TICK then ;

: QUOTE-LITERAL? ( -- bool )
   S\" s\q" TOKEN-IS? if PUSH-STR true exit then
   S\" c\q" TOKEN-IS? if PUSH-CSTR true exit then
   S\" .\q" TOKEN-IS? if TYPE-STR true exit then
   false ;

: ESC-LITERAL? ( -- bool )
   S\" s\\\q" TOKEN-IS? if PUSH-ESC-STR true exit then
   S\" c\\\q" TOKEN-IS? if PUSH-ESC-CSTR true exit then
   S\" .\\\q" TOKEN-IS? if TYPE-ESC-STR true exit then
   false ;

\ The interpreter asks this of every top-level token, so the length decides
\ which spellings it compares.
: LITERAL? ( -- bool )
   TOKEN$ STR:LEN case
      1 of s" '" TOKEN-IS? if PUSH-XT true exit then endof
      2 of QUOTE-LITERAL? exit endof
      3 of ESC-LITERAL? exit endof
      4 of s" char" TOKEN-IS? if PUSH-CHAR true exit then endof
      9 of s" [package]" TOKEN-IS? if PUSH-PKG true exit then endof
   endcase
   false ;

public

\ LOG-BUILD … ;LOG-BUILD logs the words run and the records declared between
\ them; the logs are read before ;LOG-BUILD releases them.
: LOG-BUILD ( -- )
   0 RUNS-N !  0 DECLS-N !  true LOGGING ! ;

: ;LOG-BUILD ( -- )
   false LOGGING !
   RUNS-RELEASE  0 RUNS-N !  0 RUNS-CAP !
   DECL-IDX-RELEASE  DECL-A-RELEASE  DECL-U-RELEASE  0 DECLS-N !  0 DECLS-CAP ! ;

: RUN-COUNT ( -- n ) RUNS-N @ ;

\ RUNS rejects a negative entry; the capacity past the count is not the log.
: RUN-RECORD@ ( n -- n )
   dup RUN-COUNT >= if E-LAYOUT-BOUNDS throw then
   RUNS @ ;

: DECL-COUNT ( -- n ) DECLS-N @ ;

\ Entry n of the declaration log: the record index and its token. n is below
\ DECL-COUNT.
: DECL@ ( n -- n str ) {: i:n :}
   i DECL-IDX @  i DECL-A @ i DECL-U @ >str ;

;package

\ Records, scope and aliases go through their primitive writers. A writer rejects
\ silently, so the words here reject first where they can.

package INTERPRETER

private

: PKG-INDEX ( ^n -- n ) PTR>N dbase@ - DREC / ;

public
\ Writes the record of package keyword t out of its context through its
\ help; the caller ends it.
: PKG-CONTEXT-REJECT ( str -- ) {: t:str :}
   s" E-PKG-CONTEXT" REJECTION:OPEN
   t TICKS  s"  is not allowed in this context" SAY
   t REJECTION:AT  s" out of context" SAY
   REJECTION:HELP  s" write " SAY  t TICKS  s"  only after " SAY
   s" package NAME" TICKS  s"  opens a package" SAY ;
\ Writes the record of a split-str token t anywhere but alone on the first
\ line of a file loaded by name, through its help; the caller ends it.
: SPLIT-STR-REJECT ( str -- ) {: t:str :}
   s" E-SPLIT-STR-LINE" REJECTION:OPEN
   t TICKS  s"  is not allowed in this context" SAY
   t REJECTION:AT  s" it takes effect only alone on " SAY
   s" the first line of a file loaded by name" SAY
   REJECTION:HELP  s" move " SAY  s" split-str" TICKS
   s" , in lower case, alone to the first line of " SAY
   s" a file loaded by name, or delete it" SAY ;
private

: PKG-CONTEXT-FAIL ( -- )
   TOKEN$ PKG-CONTEXT-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ;

EXPORT CHECKER-RESOLVE:PKG-OUTSIDE-REJECT
: PKG-OUTSIDE-FAIL ( -- )
   PKG-REC-CELL CELL@ XREF-ADDR>REC XREF-NAME$ TOKEN$ PKG-OUTSIDE-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

EXPORT CHECK:OWN-WORDLIST
EXPORT CHECK:REJECT-DUPLICATE
EXPORT CHECK:TAIL-HOLDER
EXPORT CHECK:CHECKER-CERT-HOLDER
EXPORT CHECK:ALIAS-HOLDER
: PKG-DUPLICATE ( str n -- )   over swap REJECT-DUPLICATE ;

: PKG-NAME ( -- )
   TOKEN if exit then
   TOKEN$ NAME-MISSING ;

: CODE-ROOM ( str str n -- ) {: s:str t:str used:n :}
   s t used cp@ CODE-SPACE:ROOM ;

: PKG-CODE-ROOM ( str str -- ) 0 CODE-ROOM ;

\ The operation at off in the owner record, 0 when there is no record or the
\ field is empty: the call is then skipped, not rejected.
: PKG-OPERATION ( ^u8 n -- n )
   {: rec:^ off:n :}
   rec 0= if 0 exit then
   rec off + CELL-VIEW @ ;

\ The owner record stores raw execution tokens; these views state the
\ signatures called here.
CAST: PKG-AS-ACTION ( n -- [ -- ] )
CAST: PKG-AS-NAME-ACTION ( n -- [ str -- ] )
CAST: PKG-AS-PACKAGE-ACTION ( n -- [ str str -- ] )

\ `package`, the section words and `;package` notify the target checker alone:
\ a loading checker is the target at once, the source owner only where none was.
: PKG-TARGET ( n -- n )
   TARGET-OWNER-A @ swap PKG-OPERATION ;

: PKG-NOTIFY ( n -- )
   PKG-TARGET {: xt:n :}
   xt 0= if exit then
   xt PKG-AS-ACTION execute ;

: PKG-NOTIFY-NAME ( str n -- ) {: t:str off:n :}
   off PKG-TARGET {: xt:n :}
   xt 0= if exit then
   TOKEN$ t xt PKG-AS-PACKAGE-ACTION execute ;

\ `using` notifies the active checker, then the target checker unless its
\ operation is the same one. Each records the name at the using depth before it
\ grows.
: PKG-NOTIFY-USING ( -- )
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-USING-OFF PKG-OPERATION
   {: own:n :}
   own 0<> if TOKEN$ own PKG-AS-NAME-ACTION execute then
   NCOMP-DISPATCH:DECL-USING-OFF PKG-TARGET {: target:n :}
   target 0= if exit then
   target own = if exit then
   TOKEN$ target PKG-AS-NAME-ACTION execute ;

\ An actual export names the source checker's declaration callback. A direct
\ call only adds a checker symbol and has no engine alias to bind.
: PKG-CHECK-EXPORT ( -- )
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-EXPORT-OFF PKG-OPERATION
      {: xt:n :}
   xt 0= if
      s" E-DISPATCH-UNSET" REJECTION:OPEN
      TOKEN$ TICKS  s"  has no checker to declare its export to" SAY
      TOKEN$ REJECTION:AT  s" checker-export dispatch unset" SAY
      REJECTION:HELP  s" load the checker before any export" SAY
      EXIT-STATUS:REJECTED REJECTION:END
   then
   TOKEN$ xt PKG-AS-NAME-ACTION execute ;

: PKG-REC ( -- nullable<n> )
   TOKEN$ BOOT:NAMESPACE-WL WL-PROBE ;

\ A sealed package is rejected when named again; a package is sealed only by the
\ last file that opens it.
: PKG-SEALED? ( -- bool )
   PKG-REC MATCH nullable
      none OF false ENDOF
      some OF XREF:SEALED? ENDOF
   ;MATCH ;

: PKG-SEAL-GUARD ( -- )
   PKG-SEALED? 0= if exit then
   TOKEN$ TOKEN$ SEALED-FAIL ;

: PKG-POLICY-GUARD ( -- )
   POLICY-NDICT-CELL CELL@ {: seal:n :}
   seal 0= if exit then
   PKG-REC MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec PKG-INDEX seal >= if exit then
   s" E-POLICY" REJECTION:OPEN
   s" package " SAY  TOKEN$ TICKS
   s"  predates the seal, so sealed source cannot reopen it" SAY
   TOKEN$ REJECTION:AT  s" opened before the seal" SAY
   REJECTION:HELP
   s" give the sealed source's package a name of its own" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: PKG-REOPEN ( ^n -- n ) {: rec:^ :}
   rec PKG-INDEX {: ix:n :}
   rec XREF-PKG-PRIVATE 0= if ix namespace-private then
   ix ;

public
\ A file object's link gives package record n the private wordlist its file
\ made.
: PACKAGE-PRIVATE ( n -- )
   {: ix:n :}
   ix 0 <  ix ndict@ >=  or if E-COMP-STATE throw then
   ix XREF-REC XREF-WORDLIST BOOT:NAMESPACE-WL <> if E-COMP-STATE throw then
   ix XREF-REC XREF-PKG-PRIVATE 0<> if E-COMP-STATE throw then
   ix namespace-private ;
private

\ The index of the record `package` opens; a new record takes a public and a private
\ wid.
: PKG-ENSURE ( -- n )
   PKG-REC MATCH nullable
      none OF ENDOF
      some OF PKG-REOPEN exit ENDOF
   ;MATCH
   OVERLAY-GUARD
   TOKEN$ TOKEN$ PKG-CODE-ROOM
   TOKEN$ true namespace-record ;

\ namespace-record's name rejections, as E-COMP-STATE: a colon at either edge
\ and a second colon.
: PKG-PATH-CK ( str -- )
   {: s:str :}
   s 0 COLON-AT {: q:n :}
   q 0 < if exit then
   q 0=  q 1+ s STR:LEN =  or if E-COMP-STATE throw then
   s q 1+ COLON-AT 0 < 0= if E-COMP-STATE throw then ;

public
\ A file object's link records package s, which must lie in the caller's
\ buffer, with its private wordlist right after the public one when the flag is
\ set.
: PACKAGE-RECORD ( str bool -- n )
   {: s:str own:bool :}
   s STR:LEN 1 < if E-COMP-STATE throw then
   s PKG-PATH-CK
   s s PKG-CODE-ROOM
   s BOOT:NAMESPACE-WL WL-PROBE MATCH nullable
      none OF ENDOF
      some OF drop s OWN-WORDLIST PKG-DUPLICATE ENDOF
   ;MATCH
   s own namespace-record ;
private

EXPORT CHECKER-RESOLVE:PART-PATH

\ Inside package A the token cells name `A:<token>`.
: PKG-PATH ( -- )
   TOKEN$ PART-PATH {: p:str :}
   p STR:LEN TKL-CELL CELL!  p STR:DATA TKA-CELL ADDR! ;

EXPORT CHECKER-RESOLVE:PART-GUARD

\ The using depth it opens at is the one `;package` restores, a part's its
\ package's.
: PKG-PACKAGE ( -- )
   PART-GUARD
   PKG-NAME
   TOKEN$ {: t:str :}
   PKG-PATH
   PKG-POLICY-GUARD
   t NCOMP-DISPATCH:DECL-PACKAGE-OFF PKG-NOTIFY-NAME
   PKG-SEAL-GUARD
   PKG-ENSURE {: ix:n :}
   USE-DEPTH-CELL CELL@ USE-PKG-SAVE-CELL CELL!
   ix get-current package-scope!
   PKG-PRI-CELL CELL@ CUR-CELL CELL!
   0 PKG-OUTSIDE-CELL CELL! ;

: PKG-END-PACKAGE ( -- )
   PKG-PUB-CELL CELL@ 0= if PKG-CONTEXT-FAIL then
   PKG-OUTSIDE-CELL CELL@ 0<> if PKG-OUTSIDE-FAIL then
   NCOMP-DISPATCH:DECL-END-PACKAGE-OFF PKG-NOTIFY
   PKG-PARENT-CELL CELL@ CUR-CELL CELL!
   ENCLOSING:REC CELL@ {: outer:n :}
   outer 0= if -1 0 else outer XREF-ADDR>INDEX ENCLOSING:PARENT CELL@ then
   package-scope!
   USE-PKG-SAVE-CELL CELL@ USE-DEPTH-CELL CELL! ;

: PKG-SEAL ( -- )
   PKG-PUB-CELL CELL@ 0= if PKG-CONTEXT-FAIL then
   PKG-REC-CELL CELL@ XREF-ADDR>REC XREF:SEAL ;

\ What the engine's evaluate frame keeps of the package scope beside the using
\ depth, which a throw puts back.
: PKG-STATE ( -- n n n n n n )
   ENCLOSING:REC CELL@  ENCLOSING:PARENT CELL@
   PKG-REC-CELL CELL@  PKG-PARENT-CELL CELL@  get-current  USE-PKG-SAVE-CELL CELL@ ;

\ The sealed writers run only when the failed input changed the scope. A part
\ opens only inside its enclosing package, so that package opens first.
: PKG-RECOVER ( n n n n n n -- )
   {: outer-rec:n outer-parent:n rec:n parent:n cur:n floor:n :}
   floor USE-PKG-SAVE-CELL CELL!
   ENCLOSING:REC CELL@ outer-rec <>  ENCLOSING:PARENT CELL@ outer-parent <> or
   PKG-REC-CELL CELL@ rec <> or  PKG-PARENT-CELL CELL@ parent <> or
   get-current cur <> or if
      outer-rec 0<> if outer-rec XREF-ADDR>INDEX outer-parent package-scope! then
      rec 0= if -1 0 package-scope! else rec XREF-ADDR>INDEX parent package-scope! then
      cur CUR-CELL CELL!
   then
   NCOMP-DISPATCH:DECL-PKG-RESYNC-OFF PKG-NOTIFY ;

public
\ Writes the record of `using`'s operand t, which names no package, through its
\ help; the caller stops it.
: USING-UNKNOWN-REJECT ( str -- ) {: t:str :}
   s" E-USING-UNKNOWN" REJECTION:OPEN
   s" no package is named " SAY  t TICKS
   t REJECTION:AT  s" unknown package" SAY
   REJECTION:HELP  s" load the file that defines " SAY  t TICKS
   s"  before this using, or check its spelling" SAY ;
private

EXPORT CHECKER-RESOLVE:HEAD-RECORD

: PKG-USED-WID ( -- n )
   TOKEN 0= if s" using" NAME-MISSING then
   TOKEN$ 0 COLON-AT 0 >= if
      TOKEN$ REJECTION:USING-BAD-NAME  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   TOKEN$ HEAD-RECORD MATCH nullable
      none OF TOKEN$ USING-UNKNOWN-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ENDOF
      some OF XREF-PKG-PUBLIC ENDOF
   ;MATCH ;

\ The using depth the buffer may close down to: its entry depth.
variable USE-FLOOR

: PKG-USING ( -- )
   PKG-USED-WID {: wid:n :}
   USE-DEPTH-CELL CELL@ {: d:n :}
   d USE-MAX >= if
      TOKEN$ REJECTION:USING-OVERFLOW  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   wid  d cells USE-WIDS-OFF +  CELL!
   PKG-NOTIFY-USING
   d 1+ USE-DEPTH-CELL CELL! ;

\ In an open package the most recent using must be the package's own: one
\ opened before `package` sits at or below the depth `;package` restores, so
\ closing it here would come undone there. Nor may a buffer close a using its
\ includer opened, at or below the buffer's floor: it would come back open
\ when the buffer ends.
: PKG-END-USING ( -- )
   USE-DEPTH-CELL CELL@ {: d:n :}
   d 0= if
      TOKEN$ REJECTION:USING-UNBALANCED  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   PKG-PUB-CELL CELL@ 0<>  d USE-PKG-SAVE-CELL CELL@ <=  and if
      TOKEN$ s" package" REJECTION:USING-OUTER  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   d USE-FLOOR @ <= if
      TOKEN$ s" file" REJECTION:USING-OUTER  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   d 1- USE-DEPTH-CELL CELL! ;

: PKG-TAIL ( -- str )
   TOKEN$ {: t:str :}
   t 0 COLON-AT {: q:n :}
   q 1 <  q 1+ t STR:LEN >=  or if t exit then
   t STR:DATA q 1+ ZPTR+  t STR:LEN q - 1- >str ;

EXPORT CHECKER-RESOLVE:EXPORT-PRIVATE
EXPORT CHECK:EXPORT-SYM
EXPORT CHECK:EXPORT-MISS
EXPORT CHECK:EXPORT-UNSAFE
EXPORT CHECK:CHECKER-EXPORT-WITHHELD

\ The source, the record the operand's scope found, must not be internal: an
\ alias would carry its body past the interpret gate without the DNAME-INT
\ mark, so the gate's rejection is made here. DEF-TKA and DEF-TKL take the
\ operand, which the rejections after them name.
: PKG-EXPORT-SOURCE ( nullable<n> -- ^n )
   MATCH nullable
      none OF TOKEN$ TOKEN$ EXPORT-SYM drop EXPORT-MISS ENDOF
      some OF ENDOF
   ;MATCH {: src:^ :}
   src XREF-FLAGS DNAME-INT and 0<> if TOKEN$ EXPORT-UNSAFE then
   TKA-CELL CELL@ DEF-TKA-CELL CELL!
   TKL-CELL CELL@ DEF-TKL-CELL CELL!
   src ;

\ The record index of the source's does> clause, which its export carries, or
\ -1 for a source that is not a definer.
: PKG-CLAUSE ( ^n -- n ) {: src:^ :}
   src PKG-INDEX {: k:n :}
   k XREF-DOES-COMPANION? if k 1+ exit then
   -1 ;

\ The clause takes the slot above the export's own, and its name follows the
\ export's duplicate rule: a clash is rejected at the operand's tail.
: PKG-CLAUSE-FREE ( n -- ) {: k:n :}
   PKG-TAIL CLAUSE-NAME {: clause:str :}
   clause get-current k XREF-REC ALIAS-HOLDER {: holder:n :}
   holder OWN-WORDLIST = if
      PKG-TAIL DOES-CLAUSE:SUFFIX$ PKG-TAIL REJECTION:CLAUSE-TAKEN
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   clause PKG-TAIL holder REJECT-DUPLICATE ;

: PKG-CLAUSE-ALIAS ( n -- ) {: k:n :}
   k XREF-REC XREF-NAME$ k get-current alias-record ;

\ A file object's link publishes name s, which must lie in the caller's
\ buffer, for record src in wordlist wid.
: PUBLISH-ALIAS ( str n n -- )
   {: s:str src:n wid:n :}
   s STR:LEN 1 <  wid 0 <  or if E-COMP-STATE throw then
   SEAL-NDICT@ 0<>  wid XREF-WID-PROTECTED?  and if E-COMP-STATE throw then
   src 0 <  src ndict@ >=  or if E-COMP-STATE throw then
   src XREF-REC {: rec:^ :}
   rec XREF-WORDLIST {: swid:n :}
   swid XREF:PACKAGE-WL?  swid XREF:RETIRED-WL?  or if E-COMP-STATE throw then
   rec XREF-FLAGS DNAME-INT and 0<> if E-COMP-STATE throw then
   s s PKG-CODE-ROOM
   s  s wid rec ALIAS-HOLDER  PKG-DUPLICATE
   s src wid alias-record ;

public
\ Writes the record of the source token t, an `EXPORT` with no package open,
\ through its help; the caller ends it, before the operand is read.
: EXPORT-NO-PACKAGE-REJECT ( str -- ) {: t:str :}
   s" E-EXPORT-NO-PACKAGE" REJECTION:OPEN
   s" EXPORT" TICKS  s"  publishes a word from a package, and no package is open here" SAY
   t REJECTION:AT  s" outside a package" SAY
   REJECTION:HELP  s" write " SAY  s" EXPORT NAME" TICKS
   s"  in a package, after " SAY  s" package P" TICKS ;
private

\ In a package, publish an existing word under its tail into the current
\ wordlist: its code, its immediate, wide and certified-input bits, and a
\ does> definer's clause in the slot above.
: PKG-EXPORT ( -- )
   PKG-PUB-CELL CELL@ 0= if
      TOKEN$ EXPORT-NO-PACKAGE-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP
   then
   PKG-NAME
   OVERLAY-GUARD
   TOKEN$ {: operand:str :}
   get-current XREF:SEALED-TARGET? if
      operand dup SEALED-FAIL
   then
   operand FIND-SCOPE dup MATCH nullable
      none OF drop operand EXPORT-PRIVATE ENDOF
      some OF drop ENDOF
   ;MATCH {: found:nullable<n> :}
   ON? if operand EXPORTS then
   \ A source this check rejected has no record to alias; the checker alone
   \ declares its export.
   found NULLABLE:SOME? 0= if
      operand CHECKER-EXPORT-WITHHELD if ndict@ operand PKG-TAIL EXPORTED exit then
   then
   found PKG-EXPORT-SOURCE {: src:^ :}
   PKG-TAIL {: tail:str :}
   tail  tail get-current src ALIAS-HOLDER  PKG-DUPLICATE
   src PKG-CLAUSE {: clause:n :}
   clause 0 >= if clause PKG-CLAUSE-FREE then
   \ Both names an export writes must fit before its checker declaration becomes pending.
   tail tail PKG-CODE-ROOM
   clause 0 >= if
      clause XREF-REC XREF-NAME$ dup tail STR:LEN CODE-SPACE:SPAN CODE-ROOM
   then
   PKG-CHECK-EXPORT
   ndict@ {: ix:n :}
   tail src PKG-INDEX get-current alias-record
   src PKG-INDEX ix EXPORT-SOURCE!
   clause 0 >= if clause PKG-CLAUSE-ALIAS then
   ON? if ix operand tail EXPORTED then ;

\ `host`, `target` and `keep-call` at top level are keywords; with a word of that
\ name in scope the token could mean either, so it is rejected: the word is
\ renamed, or called qualified if public.
public
\ Writes the record of keyword t, which a word in scope also names, through its
\ help; the caller ends it.
: KEYWORD-WORD-REJECT ( str -- ) {: t:str :}
   t s" keep-call" STR:=CI {: mark:bool :}
   s" E-KEYWORD-WORD" REJECTION:OPEN
   t TICKS
   mark if s"  is the keyword that marks a definition" else s"  is the section word" then SAY
   s" , and a word of that name is in scope" SAY
   t REJECTION:AT
   mark if s" keyword" else s" section word" then SAY  s"  or word in scope" SAY
   REJECTION:HELP
   s" rename the word, or call it by its qualified name if it is public" SAY ;
private

EXPORT CHECK:CHECKER-SPLIT-STR
EXPORT CHECK:CHECKER-TYPE-SPAN-STEP
EXPORT CHECK:NAME-IMM-READS
EXPORT CHECK:TYPE-SPAN-END?
EXPORT CHECKER-RESOLVE:PUBLIC-SECTION
EXPORT CHECKER-RESOLVE:PRIVATE-SECTION
EXPORT CHECKER-RESOLVE:GLOBAL-SECTION
: PKG-CLEAR ( -- )
   -1 0 package-scope!
   NCOMP-DISPATCH:DECL-PKG-RESYNC-OFF PKG-NOTIFY ;

public

\ Q runs as at top level: no package open, current where the outer package
\ opened. The scope comes back on either exit, Q's throw rethrown.
: WITHOUT-PACKAGE ( [ -- ] -- )
   {: q :}
   PKG-STATE {: outer-rec:n outer-parent:n rec:n parent:n cur:n floor:n :}
   PKG-OUTSIDE-CELL CELL@ {: outside:n :}
   PKG-CLEAR
   outer-rec 0<> if outer-parent CUR-CELL CELL! else
      rec 0<> if parent CUR-CELL CELL! then
   then
   q catch {: rc:n :}
   outer-rec outer-parent rec parent cur floor PKG-RECOVER
   outside PKG-OUTSIDE-CELL CELL!
   rc 0<> if rc throw then ;

;package

\ A definition head rejects in the engine's order and with its text: a
\ definition writer's own rejection exits without a word.

require src/lib/string.f
require src/lib/source-syntax.f
require src/core/checker.f
require src/core/check-hook.f
require src/core/does-clause.f
require src/compiler/fixed-body.f

package INTERPRETER

private

EXPORT BODY-ITEMS:EFFECT-CELL
EXPORT CHECK:IMMEDIATE-CHECK
EXPORT CHECK:CHILD
EXPORT CHECK:CHECKER-DYNAMIC-INFO
EXPORT CHECK:EFFECT-RULES?
EXPORT CHECKER-RESOLVE:REJECT-QUALIFIED
EXPORT CHECK:REJECTED-DECLARED
EXPORT CHECK:NAMED-START
EXPORT CHECK:NAMED
EXPORT CHECK:NAMED-EXIT
EXPORT CHECK:NAMED-AGAIN
EXPORT CHECK:NAMED-DOES
EXPORT CHECK:NAMED-MAKES?
EXPORT CHECK:NAMED-GIVE
EXPORT CHECK:SKIPPED-MADE
EXPORT CHECK-RUN:MAKER-END
EXPORT NDEFINITION:M-DOES
EXPORT NDEFINITION:M-VERDICT
EXPORT CHECKER-PREFIX:BIND?
EXPORT CHECKER-RESOLVE:KEYWORD-ID
EXPORT CHECKER-RESOLVE:UNHELD-ID?
EXPORT CHECKER-RESOLVE:BLOCK-OPENER-ID?
EXPORT CHECKER-RESOLVE:BLOCK-CLOSER-ID?

\ The capture reads locals before syntax. These cells describe lexical
\ lifetime only.
DYNAMIC-BUFFER BODY-LOCAL-DEPTH n
\ Each local's bare name ends at its LOCAL-END offset in LOCAL-NAMES, which
\ holds the names end to end in binding order.
DYNAMIC-BUFFER LOCAL-NAMES u8
DYNAMIC-BUFFER LOCAL-END n

: DEF-TRUST-SIG ( str -- ) trust-sig! ;

\ The block BODY-ITEMS describes. Each opener zeroes CAP-CELL, so a
\ definition's first item reserves the block again, as it must after a capture
\ released it.
DYNAMIC-BUFFER ITEM-CELLS n

: ITEMS-RESET ( -- )
   0 BODY-ITEMS:BASE-CELL CELL!  0 BODY-ITEMS:CAP-CELL CELL!
   0 BODY-ITEMS:COUNT-CELL CELL!  0 EFFECT-CELL CELL!
   0 BODY-ITEMS:LOCALS-CELL CELL! ;

: ITEM@ ( n n -- n ) {: i:n f:n :}
   i BODY-ITEMS:ITEM-CELLS * f + ITEM-CELLS @ ;

: ITEM! ( n n n -- ) {: v:n i:n f:n :}
   v i BODY-ITEMS:ITEM-CELLS * f + ITEM-CELLS ! ;

\ Drops the items of runs at or past offset at, as a rolled-back token's
\ capture drops its text.
: ITEMS-CUT ( n -- ) {: at:n :}
   BODY-ITEMS:COUNT-CELL CELL@
   begin
      dup 0 > if dup 1 - BODY-ITEMS:OFF ITEM@ at >= else false then
   while 1 - repeat
   BODY-ITEMS:COUNT-CELL CELL! ;

public
\ Ends the pending definition and clears what def-close leaves: the locals count
\ (x86-64's def-close keeps it) and the body items.
: DEF-RESET ( -- )
   def-close  0 LOCN-CELL CELL!  ITEMS-RESET ;
private

\ The engine's cells hold the compiler entries, the body hook and the checker's
\ declaration operations as raw execution tokens.
CAST: AS-COMPILE ( n -- [ str -- ] )
CAST: AS-COMPILE-FIXED ( n -- [ n n COMP:body -- ] )
CAST: AS-BODY-HOOK ( n -- [ -- ^u8 bool ] )
CAST: AS-DECLARE ( n -- [ str str -- ] )

\ A head with no compiler (COMP-CELL 0), or a body token or fixed body whose
\ latch is 0, rejects. `immediate` passes.
: DEF-NO-COMPILER ( -- )
   s" E-NO-COMPILER" REJECTION:OPEN
   s" no compiler is latched for the definition at `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:AT  s" nothing can compile this" REJECTION:EMIT-STR
   REJECTION:HELP
   s" load the native compiler, as the boot prefix does, before any definition"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The checker declaration xt given takes the name s and the signature given.
: DEF-DECLARE-NAME ( str str n -- ) {: s:str sig:str xt:n :}
   s sig xt AS-DECLARE execute ;

\ DEF-DECLARE-NAME with the name as the capture spells it, qualified.
: DEF-DECLARE ( str n -- ) {: sig:str xt:n :}
   DEF-CAPTURED-NAME sig xt DEF-DECLARE-NAME ;

public
\ The source ends inside the definition of s, whose name stands at the source
\ token t. It is written through its help, and the caller stops it.
: UNCLOSED-REJECT ( str str -- ) {: s:str t:str :}
   s" E-VS-UNTERMINATED-DEFINITION" REJECTION:OPEN
   s" the source ends inside the definition of `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   t REJECTION:AT  s" never closed" REJECTION:EMIT-STR
   REJECTION:HELP
   s" end the definition of `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` with `;` before the source ends" REJECTION:EMIT-STR ;

\ The source ends inside the locals group the source token t, its `{:`,
\ opens. It is written through its help, and the caller stops it.
: GROUP-REJECT ( str -- ) {: t:str :}
   s" E-UNCLOSED-LOCALS" REJECTION:OPEN
   s" the locals group `{:` opens is never closed" REJECTION:EMIT-STR
   t REJECTION:AT  s" never closed" REJECTION:EMIT-STR
   REJECTION:HELP
   s" close the group with `:}` before the body" REJECTION:EMIT-STR ;
private

\ The rejection marks the opener's token in the source, the name a colon
\ definition captures.
: DEF-ENDED ( -- )
   PENDTKA-CELL ADDR@ CURSOR !
   CURSOR @ {: p:^ :}
   p INPUT-END @ WORD-END p - {: pu:n :}
   DEF-CAPTURED-NAME p pu >str UNCLOSED-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ body-capture grows the block when the text would pass its capacity, so an
\ address into the text is formed after the capture, never kept across it.
: DEF-CAPTURE ( str -- ) body-capture ;

: ITEM-ROOM ( -- )
   BODY-ITEMS:CAP-CELL CELL@ {: cap:n :}
   BODY-ITEMS:COUNT-CELL CELL@ cap < if exit then
   cap 0= if BODY-ITEMS:FIRST-CAP else cap 2 * then {: grown:n :}
   grown BODY-ITEMS:ITEM-CELLS * ITEM-CELLS-RESERVE
   grown BODY-ITEMS:CAP-CELL CELL!
   0 ITEM-CELLS PTR>N BODY-ITEMS:BASE-CELL CELL! ;

\ Marks a run whose bytes the buffer read lacks as built at the token read last,
\ if the definition opened there; PENDTKA-CELL is set after the name's run
\ (off 0).
: PLACE-RUN ( n -- )
   {: off:n :}
   BODY-TEXT:COUNT-CELL CELL@ 1 - {: i:n :}
   i 0 < if exit then
   BODY-TEXT:BASE-CELL ADDR@ BODY-TEXT:CAP-CELL CELL@ +
   i BODY-SOURCE:ENTRY-BYTES * + {: run:^ :}
   run 0 FR@ off <> if exit then
   run 8 FR@ BODY-SOURCE:NONE <> if exit then
   TKA-CELL ADDR@ SRCLOC:INB-CELL ADDR@ INPUT-END @
   {: t:^ b:^ e:^ :}
   PENDTKA-CELL ADDR@ {: p:^ :}
   off 0 >  p b - 0 <  e p - 0 <= or  and if exit then
   t b - 0 <  e t - 0 <= or if exit then
   t b - BODY-SOURCE:BUILT run 8 FR! ;

\ Appends an item and captures its spelling, which the item's off and len span.
: ITEM+ ( n n n str -- ) {: kind:n a:n b:n s:str :}
   BODYLEN-CELL CELL@ {: off:n :}
   ITEM-ROOM
   s DEF-CAPTURE
   off PLACE-RUN
   BODY-ITEMS:COUNT-CELL CELL@ {: i:n :}
   kind i BODY-ITEMS:KIND ITEM!  a i BODY-ITEMS:A ITEM!  b i BODY-ITEMS:B ITEM!
   off i BODY-ITEMS:OFF ITEM!  s STR:LEN i BODY-ITEMS:LEN ITEM!
   i 1 + BODY-ITEMS:COUNT-CELL CELL! ;

\ The rejections name `:` and `kernel:` as spelled, `trusted:` as the reader
\ keyword it is.
: DEF-NAME ( bool -- ) {: trusted:bool :}
   trusted if s" trusted:" OPERAND  s" trusted:" TOKEN$ REJECTION:NOT-A-NAME exit then
   TOKEN$ {: kw:str :}
   TOKEN 0= if kw NAME-MISSING then
   kw TOKEN$ REJECTION:NOT-A-NAME ;

\ A head with no record makes a top-level package with a public wordlist
\ and no private one.
: DEF-NAMESPACE ( str -- n ) {: s:str :}
   s HEAD-RECORD MATCH nullable
      none OF ENDOF
      some OF XREF-PKG-PUBLIC exit ENDOF
   ;MATCH
   s s PKG-CODE-ROOM
   s false namespace-record XREF-REC XREF-PKG-PUBLIC ;

\ Checked where source names a definition, not in DEF-RECORD, which a file
\ object's link replays.
: DEF-SEAL-GUARD ( n str -- n ) {: wid:n s:str :}
   wid XREF:SEALED-TARGET? if s s SEALED-FAIL then
   wid ;

\ A storage definer's written name is rejected at itself where
\ DEF-QUALIFY-NAME would reject the words it names; no namespace record is made.
\ A second colon is left to DEF-QUALIFY-NAME.
: DEF-SEAL-NAME ( str -- ) {: s:str :}
   s 0 COLON-AT {: q:n :}
   q 1 <  q 1+ s STR:LEN >=  or if get-current s DEF-SEAL-GUARD drop exit then
   s q 1+ COLON-AT 0 >= if exit then
   s STR:DATA q >str HEAD-RECORD MATCH nullable
      none OF 0 ENDOF
      some OF XREF-PKG-PUBLIC ENDOF
   ;MATCH
   XREF:SEALED-TARGET? if s s SEALED-FAIL then ;

\ Records are placed at the name when a source holds it, since the definer may
\ have read past it; a name the definer built is placed at the token.
: DEF-NAME-PLACE ( str -- str ) {: s:str :}
   s STR:DATA REJECTION:PLACES? if s else TOKEN$ then ;

\ The tail the record is named and the wordlist it goes into. DEF-TKA and
\ DEF-TKL take the name token, which a `does>` clause's rejections name. A bare name
\ goes into the current wordlist; the qualifier is the first colon at neither
\ edge (`:a:b` is bare), and a second colon after it is rejected.
: DEF-QUALIFY-NAME ( str -- str n ) {: s:str :}
   s 0 COLON-AT {: q:n :}
   q 1 <  q 1+ s STR:LEN >=  or if s get-current s DEF-SEAL-GUARD exit then
   s q 1+ COLON-AT 0 >= if s  s DEF-NAME-PLACE REJECT-QUALIFIED then
   s STR:DATA q 1+ ZPTR+  s STR:LEN q - 1- >str
   s STR:DATA q >str DEF-NAMESPACE
   dup XREF:SEALED-TARGET? if s s SEALED-FAIL then ;

: DEF-QUALIFY ( -- str n )
   OVERLAY-GUARD
   TKA-CELL CELL@ DEF-TKA-CELL CELL!
   TKL-CELL CELL@ DEF-TKL-CELL CELL!
   TOKEN$ DEF-QUALIFY-NAME ;

: DEF-NAME-ONLY-KEYWORDS ( -- str )
   s" 2constant to require include sumtype variant ;variant ;sumtype" ;

: DEF-OP-KEYWORDS ( -- str )
   s" + - * / mod and or xor lshift rshift dup drop swap over nip = <> < > <= >= 1+ 1- 0= 0< negate invert f+ f- f* f/" ;

: DEF-P2-KEYWORDS ( -- str )
   s" tuck rot -rot 2dup 2drop 2swap 2over 2>r 2r> 2r@ @ !" ;

EXPORT CHECKER-RESOLVE:KEYWORD-END

: DEF-IN-TABLE? ( str str -- bool ) {: name:str t:str :}
   0 begin dup t STR:LEN < while
      {: s:n :}
      t s KEYWORD-END {: e:n :}
      name  t STR:DATA s ZPTR+ e s - >str  FOLDED= if true exit then
      e 1+
   repeat
   drop false ;

: DEF-DISPATCH-KEYWORD? ( str -- bool ) {: s:str :}
   s DEF-OP-KEYWORDS DEF-IN-TABLE? if true exit then
   s DEF-P2-KEYWORDS DEF-IN-TABLE? ;

: DEF-NAME-KEYWORD? ( str -- bool ) {: s:str :}
   s DEF-DISPATCH-KEYWORD? if true exit then
   s DEF-NAME-ONLY-KEYWORDS DEF-IN-TABLE? ;

\ The first public word of wordlist n spelled like a keyword: admitted, it would
\ mean the keyword in one place and the word in another.
: POLICY-KEYWORD ( n -- str bool ) {: wid:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-WORDLIST wid = if
         rec XREF-NAME$ {: name:str :}
         name NAME-KEYWORD? name DEF-DISPATCH-KEYWORD? or if
            name true unloop exit
         then
      then
   loop
   s" " false ;

\ Opens a record with message m, placed at the top-level token with label l.
: POLICY-OPEN ( str str -- ) {: m:str l:str :}
   s" E-POLICY" REJECTION:OPEN  m SAY
   TOKEN$ REJECTION:AT  l SAY ;

\ Ends the open record and the process: no catch lets a source go on after a
\ rejected admission or seal.
: POLICY-END ( str -- )
   REJECTION:HELP SAY
   EXIT-STATUS:POLICY REJECTION:END ;

: POLICY-UNSEALED ( str -- ) {: l:str :}
   POLICY-NDICT-CELL CELL@ 0= if exit then
   s" the vocabulary is sealed" l POLICY-OPEN
   s" admit every package before `VOCABULARY:RESTRICT`" POLICY-END ;

: ADMITS$ ( -- str ) s" admits a package" ;

: POLICY-PACKAGE ( str -- n ) {: s:str :}
   s BOOT:NAMESPACE-WL WL-PROBE MATCH nullable
      none OF ENDOF
      some OF XREF-PKG-PUBLIC exit ENDOF
   ;MATCH
   s" no package has the name the program admits" ADMITS$ POLICY-OPEN
   s" package" REJECTION:NOTE s SAY
   s" admit a package the program defines" POLICY-END ;

: POLICY-KEYWORD-CHECK ( str n -- ) {: s:str wid:n :}
   wid POLICY-KEYWORD {: name:str hit:bool :}
   hit 0= if exit then
   s" a package publishes a word spelled like a keyword" ADMITS$ POLICY-OPEN
   s" package" REJECTION:NOTE s SAY
   s" keyword" REJECTION:NOTE name SAY
   s" rename the word in that package" POLICY-END ;

: ADMIT ( n -- ) {: wid:n :}
   wid ADMITTED? if exit then
   ADMISSIONS-NEW {: node:^ :}
   wid node ADMISSION-WID !
   NEWEST-ADMISSION @ node ADMISSION-BEFORE !
   node NULLABLE:SOME NEWEST-ADMISSION ! ;

\ Admits the public words of the package s names to the sealed vocabulary.
: POLICY-ADMIT ( str -- ) {: s:str :}
   ADMITS$ POLICY-UNSEALED
   s POLICY-PACKAGE {: wid:n :}
   s wid POLICY-KEYWORD-CHECK
   wid ADMIT ;

\ Seals the dictionary as it stands. The count is never 0 in a running engine,
\ so it cannot read as unsealed.
: POLICY-SEAL ( -- )
   s" seals the vocabulary" POLICY-UNSEALED
   ndict@ POLICY-NDICT-CELL CELL! ;

\ No definition takes a keyword's name; a sealed design also keeps every
\ other name the dispatch handles out, before the dictionary's duplicate checks.
: DEF-WALL ( str str -- ) {: s:str t:str :}
   s t DEF-NAME-REJECT? if EXIT-STATUS:REJECTED REJECTION:STOP then
   POLICY-NDICT-CELL CELL@ 0<> if
      s DEF-NAME-KEYWORD? if s t POLICY-REJECT then
   then ;

\ A signature starts at the first byte past the blanks when that byte is `(`,
\ whole token or not: where it starts, and whether one does.
: DEF-SIG-START ( -- ^u8 bool )
   CURSOR @ INPUT-END @ {: p:^ e:^ :}
   p e BLANKS-END {: s:^ :}
   s e < if s c@ OPEN-COMMENT = else false then {: open:bool :}
   s open ;

: DEF-SIG-END ( ^u8 -- ^u8 bool ) {: s:^ :}
   INPUT-END @ {: e:^ :}
   s begin dup e < if dup c@ CLOSE-COMMENT <> else false then while 1 + repeat
   {: c:^ :}
   c e < if c 1 + true exit then
   e false ;

: DEF-SIG-PASS ( ^u8 ^u8 -- ) {: s:^ end:^ :}
   end CURSOR !
   s end s - >str DEF-CAPTURE ;

\ trust-sig! takes the text inside the parentheses. The inner length is the
\ engine's, two less than the whole: one less than the text for a signature
\ the input ends inside.
: DEF-SIG-INNER ( ^u8 ^u8 -- ) {: s:^ end:^ :}
   s 1 + end s - 2 - >str {: sig:str :}
   sig DEF-TRUST-SIG
   ON? if sig SIGNED then ;

: DEF-SIG-TAKE ( ^u8 ^u8 -- ) {: s:^ end:^ :}
   s end DEF-SIG-INNER
   s end DEF-SIG-PASS ;

\ `:` takes one if it is there, to the input's end if it is not closed.
: DEF-MAYBE-SIG ( -- )
   DEF-SIG-START {: s:^ open:bool :}
   open 0= if exit then
   s DEF-SIG-END drop {: end:^ :}
   s end DEF-SIG-TAKE ;

public
\ Writes the record of t, a definition's name or `does>`, with no closed
\ signature after it, through its help; the caller ends it.
: SIGNATURE-REJECT ( str -- ) {: t:str :}
   s" E-MISSING-SIGNATURE" REJECTION:OPEN
   t TICKS  s"  has no closed `( -- )` signature" SAY
   t REJECTION:AT  s" no closed signature after this" SAY
   REJECTION:HELP
   s" write the stack effect after the name, as `( n -- n )`, with its closing `)`"
   SAY ;
private

: DEF-SIG-BAD ( -- )
   TOKEN$ SIGNATURE-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A head's signature that the input ends before or inside is the source ending
\ inside the definition.
: DEF-SIG-SPAN ( bool -- ^u8 ^u8 ) {: head:bool :}
   DEF-SIG-START {: s:^ open:bool :}
   head s INPUT-END @ = and if DEF-ENDED then
   open 0= if DEF-SIG-BAD then
   s DEF-SIG-END {: end:^ closed:bool :}
   closed 0= if head if DEF-ENDED then DEF-SIG-BAD then
   s end ;

: DEF-REQUIRED-SIG ( -- )
   true DEF-SIG-SPAN DEF-SIG-TAKE ;

: DEF-COMPILER ( -- n )
   NCOMP-DISPATCH:COMP-LATCH-CELL CELL@ 0<> if
      NCOMP-DISPATCH:COMP-CELL CELL@ exit
   then
   0 ;

\ With no compiler in the latched cell the boot is broken, and the process
\ ends.
: DEF-DISPATCH ( -- )
   DEF-COMPILER 0<> if exit then
   s" E-DISPATCH-UNSET" REJECTION:OPEN
   s" the native compiler dispatch is unset at `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:AT  s" no compiler latched" REJECTION:EMIT-STR
   REJECTION:HELP
   s" load the native compiler, as the boot prefix does, before any definition"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:END ;

\ The code room and protected-wordlist tests of a name past the wall and
\ the duplicate probe, each rejection placed at t, then the open. hosted: the
\ word answers on the host, so a target section leaves it unmarked.
: DEF-OPEN-RECORD ( str str n n bool -- )
   {: s:str t:str wid:n kind:n hosted:bool :}
   s t 1 CODE-ROOM
   SEAL-NDICT@ 0<>  wid XREF-WID-PROTECTED?  and if s t SEALED-FAIL then
   SECTION-CELL CELL@ 0<>  hosted 0= and
   if kind DNAME-TARGET or else kind then {: k:n :}
   \ def-open names no word for a protected wordlist; its record stays unpublished, at ndict@.
   s wid k def-open  ndict@ t DECL+
   ON? if ndict@ DEF-CAPTURED-NAME s t kind DECLARED then ;

\ Rejects the name s, spelled and placed at t, when wordlist wid or a twin holds it.
\ In a check no dictionary record holds a name a skipped definer made.
: DEF-FREE ( str str n -- ) {: s:str t:str wid:n :}
   t  s wid TAIL-HOLDER  PKG-DUPLICATE
   ON? if  t  t CHECKER-CERT-HOLDER  PKG-DUPLICATE  then ;

public
\ The name s passes the wall, duplicate, code room and protected-wordlist
\ tests, each rejection placed at t. kind: 0 (compiled), DKIND:ADDR, VAL or CAST.
: DEF-RECORD ( str str n n -- )
   {: s:str t:str wid:n kind:n :}
   s t DEF-WALL
   s t wid DEF-FREE
   kind DKIND:MASK and {: dk:n :}
   s t wid kind  dk DKIND:ADDR =  dk DKIND:VAL = or  DEF-OPEN-RECORD ;
private

\ The capture seeded with the name, the spelling the checker is told.
: DEF-SEED ( -- )
   ITEMS-RESET
   0 BODYLEN-CELL CELL!
   TOKEN$ DEF-CAPTURE ;

: DEF-START ( n -- )
   {: kind:n :}
   DEF-SEED
   DEF-QUALIFY {: name:str wid:n :}
   name TOKEN$ wid kind DEF-RECORD ;

\ On true the body hook has installed the definition, the source resumes past
\ its `;` and the record closes.
: DEF-BODY-HOOK? ( -- bool )
   NCOMP-DISPATCH:BODY-HOOK-CELL CELL@ {: xt:n :}
   xt 0= if false exit then
   xt AS-BODY-HOOK execute {: resume:^ installed:bool :}
   installed 0= if false exit then
   resume CURSOR !
   DEF-CLOSE
   true ;

: DEF-HEAD ( bool -- ) {: trusted:bool :}
   NCOMP-DISPATCH:COMP-CELL CELL@ 0= if
      DEF-NO-COMPILER
   then
   trusted DEF-NAME
   0 DEF-START
   0 LOCN-CELL CELL!
   trusted if
      1 TRUSTED-CELL CELL!
      DEF-REQUIRED-SIG
   else
      DEF-MAYBE-SIG
   then
   DEF-BODY-HOOK? if exit then
   DEF-DISPATCH ;

: PLAIN-OPENER? ( -- bool )
   S\" s\q" TOKEN-IS? if true exit then
   S\" c\q" TOKEN-IS? if true exit then
   S\" .\q" TOKEN-IS? ;

: ESCAPED-OPENER? ( -- bool )
   S\" s\\\q" TOKEN-IS? if true exit then
   S\" c\\\q" TOKEN-IS? if true exit then
   S\" .\\\q" TOKEN-IS? ;

\ After a string keyword the body takes the literal's text as written, from one
\ byte past the keyword through its closing quote, in one capture. The scan
\ comes first, so a literal with no closing quote or with a bad escape rejects
\ as the top-level keyword does, before any of it is captured. A counted
\ string's length waits for `;`, which compiles the body.
: DEF-TEXT ( -- )
   TEXT {: t:str :}
   t STR:DATA t STR:LEN 1+ >str DEF-CAPTURE ;

: DEF-ESC-TEXT ( -- )
   ESC-SCAN drop {: s:^ q:^ :}
   q PAST
   s q s - 1+ >str DEF-CAPTURE ;

: DEF-STRING-TEXT ( -- )
   PLAIN-OPENER? if DEF-TEXT exit then
   ESCAPED-OPENER? if DEF-ESC-TEXT then ;

: LOCAL-START ( n -- n ) {: idx:n :}
   idx 0= if 0 exit then
   idx 1- LOCAL-END @ ;

\ The capture records each `{:` declaration here; the compiler reads it from the
\ body text at `;`.
: BODY-LOCAL? ( -- bool )
   TOKEN$ {: t:str :}
   LOCN-CELL CELL@ 0 ?do
      i LOCAL-END @ i LOCAL-START - t STR:LEN = if
         t  i LOCAL-START LOCAL-NAMES t STR:LEN >str  STR:=
         if true unloop exit then
      then
   loop
   false ;

: BODY-LOCAL-ONE ( -- )
   TOKEN$ {: t:str :}
   LOCN-CELL CELL@ {: idx:n :}
   t 0 COLON-AT {: colon:n :}
   colon 0 < if t STR:LEN else colon then {: len:n :}
   idx LOCAL-START {: at:n :}
   idx 1+ BODY-LOCAL-DEPTH-RESERVE  idx 1+ LOCAL-END-RESERVE
   at len + LOCAL-NAMES-RESERVE
   at len + idx LOCAL-END !
   t STR:DATA  at LOCAL-NAMES  len BYTE-COPY
   CAPDEPTH-CELL CELL@ idx BODY-LOCAL-DEPTH !
   idx 1+ LOCN-CELL CELL! ;

\ The `{:` of the locals group the source ended inside, none while it has
\ not. A REPL line's end leaves the group to the next line; RUN rejects it.
TYPED-VARIABLE GROUP-OPEN nullable<u8>

: BODY-LOCAL-GROUP ( -- )
   TOKEN$ STR:DATA {: at:^ :}
   begin TOKEN while
      TOKEN$ DEF-CAPTURE
      s" :}" TOKEN-IS? if exit then
      BODY-LOCAL-ONE
   repeat
   at NULLABLE:SOME GROUP-OPEN ! ;

\ A later rejected token can restore the count without reconstructing any local.
: BODY-BLOCK-DROP ( -- )
   begin
      LOCN-CELL CELL@ 0 > if
         LOCN-CELL CELL@ 1- BODY-LOCAL-DEPTH @ CAPDEPTH-CELL CELL@ >=
      else false then
   while
      LOCN-CELL CELL@ 1- LOCN-CELL CELL!
   repeat ;

: BODY-BLOCK-STEP ( n -- ) {: kw:n :}
   LOCN-CELL CELL@ 0= if exit then
   kw BLOCK-OPENER-ID? if
      CAPDEPTH-CELL CELL@ 1+ CAPDEPTH-CELL CELL! exit
   then
   s" else" TOKEN-IS? if BODY-BLOCK-DROP exit then
   kw BLOCK-CLOSER-ID? if
      BODY-BLOCK-DROP  CAPDEPTH-CELL CELL@ 1- CAPDEPTH-CELL CELL!
   then ;

\ Whether the token is a numeral; one out of range is rejected.
: BODY-NUMERAL? ( -- bool )
   TOKEN$ NUMERAL:READ {: v:n flt:bool num:bool range:bool :}
   range if NUMBER-RANGE then
   num ;

\ The body vocabulary the capture admits.
\ `;` and a local's name are handled before the capture.
: BODY-POLICY ( bool -- ) {: num:bool :}
   POLICY-NDICT-CELL CELL@ 0= if exit then
   num if exit then
   TOKEN$ FIND-SCOPE {: rec:nullable<n> :}
   rec MATCH nullable
      none OF ENDOF
      some OF drop TOKEN$ rec POLICY-CHECK-REC exit ENDOF
   ;MATCH
   TOKEN$ FIND {: used:nullable<n> :}
   used MATCH nullable
      none OF ENDOF
      some OF drop TOKEN$ used POLICY-CHECK-REC exit ENDOF
   ;MATCH
   s" if" TOKEN-IS? if exit then
   s" else" TOKEN-IS? if exit then
   s" then" TOKEN-IS? if exit then
   S\" s\q" TOKEN-IS? if exit then
   S\" s\\\q" TOKEN-IS? if exit then
   s" [package]" TOKEN-IS? if exit then
   s" [type]" TOKEN-IS? if exit then
   s" {:" TOKEN-IS? if exit then
   TOKEN$ TOKEN$ POLICY-REJECT ;

: DEF-PREFLIGHT ( -- )
   BODY-TEXT:BASE-CELL ADDR@ BODYLEN-CELL CELL@ >str
   TOKEN$ TRUSTED-CELL CELL@ 0<> IMMEDIATE-CHECK ;

\ The immediate the token names and the raw tokens it reads, none unless the
\ checker admits it (NAME-IMM-READS); any other meets the preflight.
: DEF-IMMEDIATE ( bool -- nullable<n> n ) {: unheld:bool :}
   unheld if NULLABLE:NONE 0 exit then
   TOKEN$ FIND-SCOPE {: found:nullable<n> :}
   found MATCH nullable
      none OF NULLABLE:NONE 0 exit ENDOF
      some OF ENDOF
   ;MATCH
   XREF-FLAGS DNAME-IMM and 0= if NULLABLE:NONE 0 exit then
   TOKEN$ found POLICY-CHECK-REC
   TOKEN$ NAME-IMM-READS {: cnt:n :}
   cnt 0 >= if found cnt exit then
   DEF-PREFLIGHT
   NULLABLE:NONE cnt ;

\ The occurrence is selected before the preflight, so a preflight that retires
\ it cannot substitute a reused dictionary slot. With CNT above 0 the immediate
\ runs with INE at the end of the CNT raw tokens after it, and INP resumes there.
\ In a check an immediate that acts does not run, and one that runs is the
\ running step.
: DEF-RUN ( ^n n -- ) {: cnt:n :}
   DEF-OCC:SELECT {: slot:n occurrence:n :}
   DEF-PREFLIGHT
   slot occurrence DEF-OCC:RESOLVE {: rec:^ :}
   INPUT-END @ {: ine:^ :}
   CURSOR @  cnt 0 ?do ine BLANKS-END ine WORD-END loop {: end:^ :}
   ON? if TOKEN$ NAME-ACTS {: sym:n :}
      sym 0<> if
         TOKEN$ sym CAUSE-OF ITSELF STOP-BODY
         end CURSOR !  sym CAUSE-OF ITSELF LOOSEN  exit
      then
   then
   cnt 0 > if end INPUT-END ! then
   rec PTR>N XREF-ADDR>INDEX RUN+
   rec XREF-START
   ON? if  STEP-XT !  [: STEP-XT @ execute-floor FLOORED ;] TOKEN$ RUN-IMMEDIATE
   else  execute-floor FLOORED  then
   cnt 0 > if ine INPUT-END !  end CURSOR ! then ;

: DEF-IMMEDIATE? ( bool -- bool )
   DEF-IMMEDIATE swap MATCH nullable
      none OF drop false ENDOF
      some OF swap DEF-RUN true ENDOF
   ;MATCH ;

\ `does>` ends a defining word's own part: DOESB takes the capture's length
\ with `does>` in it, where `;` splits the body, and the signature after it,
\ which must be there, opened and closed, is the effect of each word the
\ definer creates. Its copy, `( `, the inside and ` )`, opens the clause in the
\ capture, where created-sig! takes the inside and a clause's scan reads a
\ comment.
: DEF-CREATED ( -- )
   false DEF-SIG-SPAN {: s:^ end:^ :}
   end CURSOR !
   end s - 2 - {: len:n :}
   BODYLEN-CELL CELL@ 2 + {: at:n :}
   s 1 >str DEF-CAPTURE
   s 1 + len >str DEF-CAPTURE
   end 1 - 1 >str DEF-CAPTURE
   BODY-TEXT:BASE-CELL ADDR@ at + {: copy:^ :}
   copy len >str created-sig! ;

\ The pending parent is record NDICT. Its clause will be published under the
\ parent's name plus ;does in the same wordlist. The name is asked before the
\ signature copy or split changes any state.
: DEF-DOES-NAME ( -- )
   ndict@ XREF-REC {: parent:^ :}
   parent XREF-NAME$ {: stem:str :}
   DEF-TKA-CELL ADDR@ DEF-TKL-CELL CELL@ >str {: t:str :}
   stem CLAUSE-NAME {: clause:str :}
   clause parent XREF-WORDLIST TAIL-HOLDER {: holder:n :}
   holder OWN-WORDLIST = if
      stem DOES-CLAUSE:SUFFIX$ t REJECTION:CLAUSE-TAKEN
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   clause t holder REJECT-DUPLICATE ;

: DEF-DOES ( -- )
   DOESB-CELL CELL@ 0<> if
      TOKEN$ REJECTION:DOES-TWICE
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   DEF-DOES-NAME
   BODYLEN-CELL CELL@ {: at:n :}
   DEF-CREATED
   at DOESB-CELL CELL!
   1 CLAUSE-CELL CELL!
   \ The head's locals end here: the clause cannot name one, and a local it
   \ declares is captured from an empty scope.
   0 LOCN-CELL CELL!  0 CAPDEPTH-CELL CELL! ;

\ The engine reads `does>` as its keyword, with the token's A-Z folded, unless
\ the scope holds a word of that spelling that is not immediate, which the body
\ calls instead.
: DEF-CALL? ( -- bool )
   TOKEN$ FIND-SCOPE MATCH nullable
      none OF false ENDOF
      some OF XREF-FLAGS DNAME-IMM and 0= ENDOF
   ;MATCH ;

: DEF-DOES? ( -- bool )
   s" does>" TOKEN-IS? 0= if false exit then
   DEF-CALL? if false exit then
   DEF-DOES true ;

\ The record pending as EVAL-FRAMED-RANGE's buffer began: another pending
\ record is the buffer's own, and a throw out of the buffer puts this one back
\ in PEND-CELL.
variable ENTRY-PEND
\ TEXT-MARK as the buffer began.
variable DECL-MARK

: DEF-SOURCE-CLOSE ( -- )
   PEND-CELL CELL@ ENTRY-PEND @ <> if exit then
   DEF-CAPTURED-NAME {: name:str :}
   s" E-VS-UNTERMINATED-DEFINITION" REJECTION:OPEN
   s" this source closed `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" `, a definition it did not open" REJECTION:EMIT-STR
   name REJECTION:AT  s" opened outside this source" REJECTION:EMIT-STR
   REJECTION:HELP
   s" close `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` in the source that opens it" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: DEF-SOURCE-END ( -- )
   PEND-CELL CELL@ ENTRY-PEND @ = if exit then
   DEF-ENDED ;

EXPORT SOURCE-ROOT:TEXT-END
: DECL-SOURCE-END ( -- )
   DECL-MARK @ TEXT-END ;

\ An evaluate begun inside this native definition owns only its new tokens.
\ The checker reads the body prefix for binding, leaving the definition's
\ effect, open scopes and publication to its eventual `;`. A rejection lands in
\ evaluate's existing frame, whose token mark removes only the failed token.
TRUSTED: DEF-PREFIX-BIND ( -- )
   ENTRY-PEND @ 0= if exit then
   BODY-TEXT:BASE-CELL ADDR@
   BODYLEN-CELL CELL@ >str TOKBODY-CELL CELL@
   BIND? {: rollback:n ok:bool :}
   ok 0= if
      \ A parser operand can roll back its opener as well as the operand.
      \ The token mark must then restore the state before that opener.
      rollback TOKBODY-CELL CELL@ < if 0 TOKRAW-CELL CELL! then
      rollback TOKBODY-CELL CELL! UNDEFINED
   then ;

\ ---- the source of a definition read past --------------------------------------
\ Skipping reads the source as CAPTURE does, so that no `;` it would take as
\ data ends the definition, and writes no record: the definition has its own. It
\ tells the checker which words the source names.

: SKIP-TOKENS ( n -- ) 0 ?do TOKEN drop loop ;

: SKIP-GROUP ( -- )
   begin TOKEN while
      s" :}" TOKEN-IS? if exit then
      BODY-LOCAL-ONE
   repeat ;

\ A backslash in an escaped string takes the byte after it, a quote included.
: SKIP-ESCAPED ( -- )
   INPUT-END @ {: e:^ :}
   CURSOR @
   begin dup e < if dup c@ QUOTE <> else false then while
      dup c@ [char] \ = if 2 else 1 then +
   repeat {: q:^ :}
   q e < if q 1 + else e then CURSOR ! ;

: SKIP-TYPE ( -- )
   0 begin
      CURSOR @ {: at:^ :}
      TOKEN 0= if drop exit then
      TOKEN$ TYPE-SPAN-END? if drop  at CURSOR !  exit then
      TOKEN$ CHECKER-TYPE-SPAN-STEP
   until drop ;

\ The raw tokens the token reads as an immediate, 0 when the checker does not admit
\ it; -1 when it is none.
: IMMEDIATE-READS ( n -- n ) {: kw:n :}
   kw UNHELD-ID? if -1 exit then
   TOKEN$ FIND-SCOPE MATCH nullable
      none OF -1 exit ENDOF
      some OF ENDOF
   ;MATCH
   XREF-FLAGS DNAME-IMM and 0= if -1 exit then
   TOKEN$ NAME-IMM-READS 0 max ;

variable SKIP-DEPTH             \ the blocks open around the token
TYPED-VARIABLE SKIP-SIG str    \ the signature after `does>`, empty for none

: SKIP-BLOCK ( n -- ) {: kw:n :}
   kw BLOCK-OPENER-ID? if 1 SKIP-DEPTH +! then
   kw BLOCK-CLOSER-ID? if -1 SKIP-DEPTH +! then ;

\ Names the token, whose keyword id is kw, to the checker.
: SKIP-NAME ( n -- ) {: kw:n :}
   s" exit" TOKEN-IS? if NAMED-EXIT exit then
   s" recurse" TOKEN-IS? if NAMED-AGAIN exit then
   kw UNHELD-ID? if exit then
   TOKEN$  SKIP-DEPTH @ 0=  NAMED ;

\ `[']` and `postpone` name the word whose token they read.
: SKIP-OPERAND ( -- )
   s" [char]" TOKEN-IS? {: char:bool :}
   1 SKIP-TOKENS
   char if exit then
   TOKEN$ false NAMED ;

: SKIP-DOES ( -- )
   0 LOCN-CELL CELL!  0 CAPDEPTH-CELL CELL!  0 SKIP-DEPTH !
   NAMED-MAKES? if exit then
   NAMED-DOES
   DEF-SIG-START {: s:^ open:bool :}
   open 0= if exit then
   s DEF-SIG-END {: end:^ closed:bool :}
   closed 0= if exit then
   s 1 + end s - 2 - >str SKIP-SIG ! ;

: SKIP-TOKEN ( -- )
   SKIP-COMMENT? if exit then
   BODY-LOCAL? if exit then
   s" {:" TOKEN-IS? if SKIP-GROUP exit then
   TOKEN$ KEYWORD-ID {: kw:n :}
   kw BODY-BLOCK-STEP  kw SKIP-BLOCK
   kw IMMEDIATE-READS {: reads:n :}
   reads 0 >= if reads SKIP-TOKENS exit then
   s" does>" TOKEN-IS? if SKIP-DOES exit then
   PLAIN-OPENER? if QUOTE SKIP-PAST drop exit then
   ESCAPED-OPENER? if SKIP-ESCAPED exit then
   TOKEN$ SOURCE-SYNTAX:BODY-PARSING-KEYWORD? if SKIP-OPERAND exit then
   s" [type]" TOKEN-IS? if SKIP-TYPE exit then
   kw SKIP-NAME ;

: SKIP-BODY ( -- )
   begin TOKEN if s" ;" TOKEN-IS? 0= else false then while SKIP-TOKEN repeat ;

\ Reads the definition the token ends again from its name, naming its words to
\ the checker; the cursor and the token stay.
: SKIP-AGAIN ( -- )
   CURSOR @ TKA-CELL ADDR@ TKL-CELL CELL@ {: next:^ end:^ len:n :}
   NAMED-START  0 SKIP-DEPTH !  s" " SKIP-SIG !
   0 LOCN-CELL CELL!  0 CAPDEPTH-CELL CELL!
   DEF-TKA-CELL ADDR@ DEF-TKL-CELL CELL@ + CURSOR !
   begin TOKEN if TKA-CELL ADDR@ end < else false then while SKIP-TOKEN repeat
   0 LOCN-CELL CELL!  0 CAPDEPTH-CELL CELL!
   next CURSOR !  end TKA-CELL ADDR!  len TKL-CELL CELL! ;

\ Gives the definition a check rejected the facts its source tells, before the
\ capture that names it goes. walked: the checker walked its body.
: DEF-TOLD ( bool -- ) {: walked:bool :}
   SKIP-AGAIN
   DEF-CAPTURED-NAME {: name:str :}
   name SKIP-SIG @ walked NAMED-GIVE
   SKIP-SIG @ STR:LEN 0<> if name MAKER-END then ;

\ The latch is checked again here since a body immediate can have cleared it.
: DEF-COMPILE ( str -- )
   DEF-DISPATCH DEF-COMPILER AS-COMPILE execute ;

\ The ndict@ and cp@ the newest definition left: its `;`, or its drop, which
\ inverts the count.
variable CLOSED-N
variable CLOSED-CP

\ Drops the definition a record rejected.
: DEF-DROP ( -- )
   WITHDRAWN  DEF-ABORT
   ndict@ invert CLOSED-N !  cp@ CLOSED-CP ! ;

\ Whether nothing was recorded and no code laid since a definition was dropped.
: DROPPED? ( -- bool )
   ndict@ invert CLOSED-N @ =  cp@ CLOSED-CP @ =  and ;

\ In a check, what a closed definer makes: its source tells whether its part before
\ `does>` may end there. built: no source holds the definition.
: DEFINER-END ( bool -- ) {: built:bool :}
   built  M-DOES @ 0=  or if exit then
   SKIP-AGAIN  DEF-CAPTURED-NAME MAKER-END ;

\ Abandons the definition the compiler rejected with E-COMP-RECOVERY, which only a
\ multi-error run throws. One whose check certified it calls a rejected word and has
\ its own facts; a `TRUSTED:` body's walk records none.
: DEF-RECOVERED ( bool -- ) {: built:bool :}
   DEF-CAPTURED-NAME WITHHELD
   M-VERDICT @ -1 = if built DEFINER-END  DEF-DROP exit then
   built 0= if TRUSTED-CELL CELL@ 0= DEF-TOLD then  DEF-DROP ;

: DEF-END ( -- )
   DEF-SOURCE-CLOSE
   EFFECT-CELL CELL@ 0<> {: built:bool :}
   [: BODY-TEXT:BASE-CELL ADDR@ BODYLEN-CELL CELL@ >str DEF-COMPILE ;]
   catch
   {: rc:n :}
   rc E-COMP-RECOVERY = if built DEF-RECOVERED exit then
   rc 0<> if rc throw then
   DEF-CLOSE
   ndict@ CLOSED-N !  cp@ CLOSED-CP !
   ON? if CLOSED  built DEFINER-END then ;

\ `;`, the one byte, ends the definition and joins no capture.
: DEF-SEMI? ( -- bool )
   s" ;" TOKEN-IS? 0= if false exit then
   DEF-END true ;

\ ---- definitions built by a running word -------------------------------------
\ The source cursor stays at the running definer's call, where a rejection of
\ define-word, literal, compile, or ; locates.

\ w names the rejected operation: `define-word`, a declaration's child or an
\ item.
: DEF-NAME-REJECT ( str str -- ) {: w:str s:str :}
   w s s" not one token" REJECTION:MISSING-NAME
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: DEF-OPEN-REJECT ( str str -- ) {: w:str s:str :}
   s" E-DEFINITION-OPEN" REJECTION:OPEN
   s" cannot define `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` while another definition is open" REJECTION:EMIT-STR
   s REJECTION:AT  s" a definition is already open" REJECTION:EMIT-STR
   s" definer" REJECTION:NOTE  w REJECTION:EMIT-STR
   REJECTION:HELP
   s" end the open definition with `;` before defining `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Opens the rejection of an effect value DEFINE-RUN cannot take, such as
\ EFFECT:N or one a local's type widens past the parameter cap, through its
\ label; the quotation writes why, and the caller adds the notes, the help and
\ EXIT-STATUS:REJECTED REJECTION:STOP.
: DEF-NOT-EFFECT ( [ -- ] str -- ) {: s:str :}
   s" E-NOT-EFFECT" REJECTION:OPEN
   s" the effect `define-word` got for `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` " REJECTION:EMIT-STR  execute
   s REJECTION:AT  s" effect rejected for this name" REJECTION:EMIT-STR ;

EXPORT TFAM:TFAM-DECL-PARAM-COUNT

\ Rejects the definition s, whose effect and locals' types have more
\ distinct type parameters than the cap.
: DEF-WIDE ( str -- ) {: s:str :}
   [: s" has too many type parameters" REJECTION:EMIT-STR ;]
   s DEF-NOT-EFFECT
   TFAM-DECL-PARAM-COUNT s" " REJECTION:LIMIT
   REJECTION:HELP
   s" use fewer distinct type parameters in the effect and the locals' types"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: DEF-ONE-TOKEN? ( str -- bool ) {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:DATA s STR:LEN + {: e:^ :}
   s STR:DATA e WORD-END e = ;

\ The tail and wordlist a definition of the name takes, or its rejection.
: DEF-TARGET ( str -- str n ) {: s:str :}
   s DEF-QUALIFY-NAME {: tail:str wid:n :}
   tail  s DEF-NAME-PLACE DEF-WALL
   tail s wid DEF-FREE
   tail wid ;

\ The checker reads the signature from the effect cell; the SIG item spells
\ the effect for the listing alone, and TSIG is read for a trusted head alone.
: DEFINE-RUN ( str n -- ) {: s:str eff:n :}
   PEND-CELL CELL@ 0<> if s" define-word" s DEF-OPEN-REJECT then
   s DEF-ONE-TOKEN? 0= if s" define-word" s DEF-NAME-REJECT then
   eff EFFECT? 0= if
      [: s" is not an effect a definition can take" REJECTION:EMIT-STR ;]
      s DEF-NOT-EFFECT
      REJECTION:HELP
      s" pass `define-word` an effect, a quotation type with no return clause"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   eff EFFECT-DENSE 0= if s DEF-WIDE then
   {: dense:n :}
   s dense EFFECT-RULES? 0= if
      [: s" is not one a written signature could state" REJECTION:EMIT-STR ;]
      s DEF-NOT-EFFECT
      REJECTION:HELP
      s" give `define-word` an effect a written `( -- )` signature could state"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   NCOMP-DISPATCH:COMP-CELL CELL@ 0= if
      DEF-NO-COMPILER
   then
   OVERLAY-GUARD
   s DEF-TARGET {: tail:str wid:n :}
   ITEMS-RESET
   0 BODYLEN-CELL CELL!  BODY-ITEM-KIND:NAME 0 0 s ITEM+
   \ A rejected record opens no definition, whose end would drop the item.
   [: tail TOKEN$ wid 0 false DEF-OPEN-RECORD ;] catch {: rc:n :}
   rc 0<> if ITEMS-RESET rc throw then
   0 LOCN-CELL CELL!
   dense EFFECT-CELL CELL!
   BODY-ITEM-KIND:SIG 0 0 dense EFFECT-TEXT ITEM+
   DEF-DISPATCH ;

: HANDLE-SPLIT ( str -- str str ) {: s:str :}
   s STR:DATA s STR:LEN + {: e:^ :}
   s STR:DATA e WORD-END {: w:^ :}
   w e = if s e 0 >str exit then
   s STR:DATA w s STR:DATA - >str  w 1 + e w 1 + - >str ;

: HANDLE-PROBE ( str n -- ^n ) {: s:str wid:n :}
   s wid WL-PROBE MATCH nullable
      none OF s UNDEFINED-NAME ENDOF
      some OF ENDOF
   ;MATCH ;

\ The current namespace's record of the name in the package path's public
\ section, or its private one.
: HOME-REC ( str bool str -- ^n )
   {: ps:str pub:bool t:str :}
   ps BOOT:NAMESPACE-WL WL-PROBE MATCH nullable
      none OF ps UNDEFINED-NAME ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   pub if t rec XREF-PKG-PUBLIC HANDLE-PROBE exit then
   t rec XREF-PKG-PRIVATE HANDLE-PROBE ;

\ The record a handle names in this dictionary: `global TAIL`, or `public` or
\ `private` then the package's path and TAIL.
: HANDLE-REC ( str -- ^n ) {: h:str :}
   h HANDLE-SPLIT {: k:str r:str :}
   k s" global" STR:= if r BOOT:GLOBAL-WL HANDLE-PROBE exit then
   r HANDLE-SPLIT {: path:str t:str :}
   path  k s" public" STR:=  t HOME-REC ;

\ The record of the word S run with no definition open at the source token t,
\ up to its help.
: NO-DEFINITION ( str str -- ) {: s:str t:str :}
   s" E-NO-DEFINITION" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` ran with no definition open" REJECTION:EMIT-STR
   t REJECTION:AT  s" no definition is open here" REJECTION:EMIT-STR
   REJECTION:HELP ;

: BUILT-PENDING ( str -- ) {: s:str :}
   PEND-CELL CELL@ 0<> if exit then
   s TOKEN$ NO-DEFINITION
   s" open a definition with `define-word` before `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

public
\ Writes the record of the `;` at the source token t, which closes no
\ definition, through its help: the caller stops it.
: STRAY-END-REJECT ( str -- ) {: t:str :}
   s" ;" t NO-DEFINITION
   s" a definition begins with `: NAME` and this `;` closes none: delete it, or write `: NAME` where the definition begins"
   REJECTION:EMIT-STR ;
private

: STRAY-END ( -- )
   PEND-CELL CELL@ 0<> if exit then
   TOKEN$ STRAY-END-REJECT
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ What `;` runs: it ends the definition.
: END-RUN ( -- )
   STRAY-END DEF-END ;

\ A quotation is its code's entry, which a word's tick shares with its record.
CAST: QUOT-ENTRY ( [ R -- S ] -- n )

: NAMELESS-REJECT ( -- )
   s" E-NAMELESS-WORD" REJECTION:OPEN
   s" `compile,` got a quotation no named word enters" REJECTION:EMIT-STR
   TOKEN$ REJECTION:AT  s" quotation with no named word" REJECTION:EMIT-STR
   REJECTION:HELP
   s" pass `compile,` the execution token of a named word, as `'` gives one"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects a call of a retired word, and of a package word whose package is
\ not in the current namespace.
: CALLEE-CHECK ( ^n -- ) {: r:^ :}
   r XREF-WORDLIST {: wid:n :}
   wid XREF-RETIRED-WL = if r XREF-NAME$ UNDEFINED-NAME then
   wid WL:GLOBAL? if exit then
   wid XREF:NS-RECORD MATCH nullable
      none OF E-COMP-STATE throw ENDOF
      some OF drop ENDOF
   ;MATCH ;

\ Appends a call of the word at record index R, spelled S, which the checker
\ binds.
: CALL-ITEM ( str n -- ) {: s:str r:n :}
   r XREF-REC CALLEE-CHECK
   BODY-ITEM-KIND:CALL r 0 s ITEM+ ;

\ Appends a call of the word at entry E.
: COMPILE-CALL ( n -- ) {: e:n :}
   e XREF:ENTRY-REC {: r:n :}
   r -1 = if NAMELESS-REJECT then
   r XREF-REC XREF-NAME$ r CALL-ITEM ;

\ What `compile,` runs: it appends a call of the word whose entry the quotation is.
: COMPILE-RUN ( [ R -- S ] -- )
   s" compile," BUILT-PENDING QUOT-ENTRY COMPILE-CALL ;

\ A cell's decimal spelling, written from the end of LIT-DIGITS: 20 bytes
\ hold any i64 and its sign, and one more a local's `l`. `/` truncates, so a
\ negative value's remainders are at most 0.
21 BUFFER: LIT-DIGITS
variable LIT-AT

: LIT-DIGIT ( n -- ) {: c:n :}
   LIT-AT @ 1 - LIT-AT !
   c >U8 LIT-DIGITS LIT-AT @ + c! ;

: LIT-REM ( n -- n ) {: v:n :}
   v v 10 / 10 * - {: r:n :}
   r 0 < if 0 r - else r then ;

: LIT-SPAN ( -- str ) LIT-DIGITS LIT-AT @ +  21 LIT-AT @ - >str ;

: LIT$ ( n -- str ) {: v:n :}
   21 LIT-AT !
   v begin dup LIT-REM 48 + LIT-DIGIT  10 / dup 0= until drop
   v 0 < if 45 LIT-DIGIT then
   LIT-SPAN ;

\ A local's spelling in the listing: `l` and its index.
: LOCAL$ ( n -- str ) LIT$ drop  108 LIT-DIGIT  LIT-SPAN ;

\ What `literal` runs: an INT item, spelled in decimal.
: LITERAL-RUN ( n -- ) {: v:n :}
   s" literal" BUILT-PENDING
   BODY-ITEM-KIND:INT v 0 v LIT$ ITEM+ ;

\ Appends a call of the word a lookup of the name found.
: FOUND-CALL ( str nullable<n> -- ) {: s:str found:nullable<n> :}
   found MATCH nullable
      none OF s UNDEFINED-NAME ENDOF
      some OF PTR>N XREF-ADDR>INDEX s swap CALL-ITEM ENDOF
   ;MATCH ;

: ITEM-OP-REJECT ( n -- ) {: op:n :}
   s" E-ITEM-OP" REJECTION:OPEN
   s" an item's op is not one " SAY  s" ITEM-ABI" TICKS  s"  names" SAY
   TOKEN$ REJECTION:AT  s" unknown item op" SAY
   s" op" REJECTION:NOTE  op REJECTION:EMIT-N
   REJECTION:HELP  s" pass an op " SAY  s" ITEM-ABI" TICKS  s"  defines" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects the item S unless define-word opened the definition: only its
\ effect numbers the parameters a local's type is read by.
: LOCAL-UNBUILT ( str -- ) {: s:str :}
   EFFECT-CELL CELL@ 0<> if exit then
   s" E-NO-DEFINITION" REJECTION:OPEN
   s" the local " SAY  s TICKS
   s"  needs a definition " SAY  s" define-word" TICKS  s"  opened" SAY
   TOKEN$ REJECTION:AT  s" not opened by " SAY  s" define-word" TICKS
   REJECTION:HELP  s" open the definition with " SAY  s" define-word" TICKS
   s" , whose effect numbers the local's type parameters" SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Appends a local of type node T, whose index is the LOCAL items before it;
\ its node numbers T's parameters on from the definition's effect.
: LOCAL-ITEM ( str n -- ) TYPE-ARG {: s:str t:n :}
   s LOCAL-UNBUILT
   t TYPE-DENSE 0= if DEF-CAPTURED-NAME DEF-WIDE then
   {: dense:n :}
   BODY-ITEMS:LOCALS-CELL CELL@ {: i:n :}
   BODY-ITEM-KIND:LOCAL dense i i LOCAL$ ITEM+
   i 1 + BODY-ITEMS:LOCALS-CELL CELL! ;

\ Rejects variable s, whose type has more distinct type parameters than the
\ cap.
: VARIABLE-WIDE ( str -- ) {: s:str :}
   s" E-BAD-STORAGE" REJECTION:OPEN
   s" the type `EFFECT:VARIABLE-OF` got for `" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" ` has too many type parameters" REJECTION:EMIT-STR
   s REJECTION:AT  s" type rejected for this name" REJECTION:EMIT-STR
   TFAM-DECL-PARAM-COUNT s" " REJECTION:LIMIT
   REJECTION:HELP
   s" use fewer distinct type parameters in the variable's type"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Declares variable s of type node T. T's parameters carry the file's
\ numbering, so they are numbered 0, 1 ... as define-word numbers an effect's;
\ an empty name is rejected as one first.
: VARIABLE-RUN ( str n -- ) TYPE-ARG {: s:str t:n :}
   s STR:LEN 0 <> if t EFFECT-DENSE 0= if s VARIABLE-WIDE then else t then
   {: dense:n :}
   s dense LBUF:TYPED-VARIABLE-NODE ;

\ A string item's text: `s" `, its bytes and the closing quote.
DYNAMIC-BUFFER STRING-TEXT u8

\ No item: the body walk reads the run as source, the literal a body's
\ s" ..." text is.
: STRING-ITEM ( str -- ) {: s:str :}
   s STR:LEN 4 + STRING-TEXT-RESERVE
   S\" s\q " STR:DATA  0 STRING-TEXT  3 BYTE-COPY
   s STR:DATA  3 STRING-TEXT  s STR:LEN BYTE-COPY
   34  s STR:LEN 3 + STRING-TEXT c!
   BODYLEN-CELL CELL@ {: off:n :}
   0 STRING-TEXT  s STR:LEN 4 + >str DEF-CAPTURE
   off PLACE-RUN ;

\ Appends a call of the word S names. One this check rejected has no
\ dictionary record: its spelling joins the capture as source with no item, so
\ the body walk binds the rejected record and the definition is withheld
\ quietly, as a colon definition that calls it is.
: CALL-RUN ( str -- ) {: s:str :}
   s LOOKUP-NAME {: found:nullable<n> :}
   found NULLABLE:SOME? 0= if
      s TOP-REJECTED 0<> if
         BODYLEN-CELL CELL@ {: off:n :}
         s DEF-CAPTURE  off PLACE-RUN exit
      then
   then
   s found FOUND-CALL ;

\ Runs a definer's item: ITEM-ABI op OP, spelling S, and V, a TYPE's or
\ LOCAL's schema node or a LOCAL-REF's index. Every op but STRING takes one
\ token.
: ITEM-RUN ( str n n -- ) {: s:str v:n op:n :}
   s BUILT-PENDING
   op ITEM-ABI:STRING = if s STRING-ITEM exit then
   s DEF-ONE-TOKEN? 0= if s" item" s DEF-NAME-REJECT then
   op ITEM-ABI:KEYWORD = if BODY-ITEM-KIND:KEYWORD 0 0 s ITEM+ exit then
   op ITEM-ABI:OPERAND = if BODY-ITEM-KIND:OPERAND 0 0 s ITEM+ exit then
   op ITEM-ABI:TYPE = if
      BODY-ITEM-KIND:TYPE v TYPE-ARG 0 s ITEM+ exit
   then
   op ITEM-ABI:LOCAL = if s v LOCAL-ITEM exit then
   op ITEM-ABI:LOCAL-REF = if
      s LOCAL-UNBUILT  BODY-ITEM-KIND:LOCAL-REF v 0 v LOCAL$ ITEM+ exit
   then
   op ITEM-ABI:CALL = if s CALL-RUN exit then
   op ITEM-ABI:CALL-EXACT = if
      s XREF-FIND {: rec:nullable<n> :}
      s rec POLICY-CHECK-REC
      s rec FOUND-CALL exit
   then
   op ITEM-OP-REJECT ;

\ Whether the last token stepped was a body's `[:`: a `( … )` straight after it
\ is the literal's declared effect and joins the capture.
variable QUOT-HEAD   false QUOT-HEAD !

\ Appends the comment just read to the capture as `( `, the inside and ` )` when
\ HEAD says it follows `[:`; no other comment in a body is captured.
: QUOT-HEAD-CAPTURE ( bool -- ) {: head:bool :}
   head 0= if exit then
   TOKEN$ COMMENT-END CLOSE-COMMENT <> if exit then
   TKA-CELL ADDR@ CURSOR @ {: s:^ end:^ :}
   s 1 >str DEF-CAPTURE
   s 1 + end s - 2 - >str DEF-CAPTURE
   end 1 - 1 >str DEF-CAPTURE ;

: CAPTURE ( -- )
   NCOMP-DISPATCH:COMP-LATCH-CELL CELL@ 0= if DEF-NO-COMPILER then
   RAWNEXT-CELL CELL@ 0 > if
      TOKEN$ TYPE-SPAN-END? if 0 RAWNEXT-CELL CELL! then
   then
   RAWNEXT-CELL CELL@ 0 > if
      RAWNEXT-CELL CELL@ 1- TOKEN$ CHECKER-TYPE-SPAN-STEP
      if drop 0 else 1+ then RAWNEXT-CELL CELL!
      TOKEN$ DEF-CAPTURE  DEF-PREFIX-BIND  exit
   then
   RAWNEXT-CELL CELL@ 0<> if
      0 RAWNEXT-CELL CELL!
      TOKEN$ DEF-CAPTURE  DEF-PREFIX-BIND  exit
   then
   DEF-SEMI? if exit then
   BODY-LOCAL? if
      TOKEN$ DEF-CAPTURE  DEF-PREFIX-BIND  exit
   then
   BODY-NUMERAL? {: num:bool :}
   num BODY-POLICY
   TOKEN$ DEF-CAPTURE
   s" [:" TOKEN-IS? QUOT-HEAD !
   s" {:" TOKEN-IS? if BODY-LOCAL-GROUP DEF-PREFIX-BIND exit then
   TOKEN$ KEYWORD-ID {: kw:n :}
   kw BODY-BLOCK-STEP
   num kw UNHELD-ID? or DEF-IMMEDIATE? if exit then
   DEF-DOES? if exit then
   DEF-STRING-TEXT
   TOKEN$ SOURCE-SYNTAX:BODY-PARSING-KEYWORD? if -1 RAWNEXT-CELL CELL! then
   s" [type]" TOKEN-IS? if 1 RAWNEXT-CELL CELL! then
   DEF-PREFIX-BIND ;

\ ---- reading on past a rejected definition -----------------------------------

\ Whether a record rejected what q reads, or an earlier one a type or word it uses, which
\ UNKNOWN-USED then holds; any other throw goes on.
: REJECTED? ( [ -- ] -- bool )
   REJECTION:TALLY {: q tally:n :}
   0 UNKNOWN-USED !
   q catch {: rc:n :}
   rc 0= if false exit then
   rc NAMES-NO-TYPE? if SIG-LOST UNKNOWN-USED !  true exit then
   REJECTION:TALLY tally >  UNKNOWN-USED @ 0<> or
   rc EXIT-STATUS:REJECTED =  and if true exit then
   rc throw ;

\ Tells the checker of the open definition a record rejected, whose source was
\ read past.
: DEF-REJECTED ( -- )
   DEF-CAPTURED-NAME {: name:str :}
   name TSIG-A-CELL ADDR@ TSIG-U-CELL CELL@ >str REJECTED-DECLARED
   name WITHHELD
   false DEF-TOLD ;

\ The token's locals and an immediate's input end are put back before the skip.
: CAPTURE-CHECKED ( -- )
   TKA-CELL ADDR@ INPUT-END @ LOCN-CELL CELL@ CAPDEPTH-CELL CELL@
   {: at:^ ine:^ locn:n depth:n :}
   [: CAPTURE ;] REJECTED? 0= if exit then
   at CURSOR !  ine INPUT-END !
   locn LOCN-CELL CELL!  depth CAPDEPTH-CELL CELL!
   SKIP-BODY  DEF-REJECTED  DEF-DROP ;

\ A text evaluated inside a definition it did not open leaves a rejection to
\ the source that opened it.
: COMPILING? ( -- bool )
   PEND-CELL CELL@ 0= if false exit then
   MULTI-ERR? 0= if CAPTURE true exit then
   ENTRY-PEND @ 0= if CAPTURE-CHECKED else CAPTURE then
   true ;

\ Whether the definition a definer named the token for is open. One rejected
\ before its name was judged is opened here, unless the name is rejected too.
: NAME-OPEN? ( -- bool )
   PEND-CELL CELL@ 0<> if true exit then
   REJECTION:QUIET@ {: was:n :}
   -1 REJECTION:QUIET!
   [: s" " TOKEN$ REJECTION:NOT-A-NAME  0 DEF-START ;] catch {: rc:n :}
   was REJECTION:QUIET!
   rc 0= if true exit then
   rc EXIT-STATUS:REJECTED = if false exit then
   rc throw ;

\ The skip reads the name raw, but a comment opener where the name is missing
\ as the comment it opens.
: HEAD ( bool -- ) {: trusted:bool :}
   MULTI-ERR? 0= if trusted DEF-HEAD exit then
   CURSOR @ {: at:^ :}
   [: trusted DEF-HEAD ;] REJECTED? 0= if exit then
   PEND-CELL CELL@ 0= if DEF-ABORT then
   at CURSOR !
   TOKEN if NAME-OPEN? SKIP-COMMENT? drop else false then {: open:bool :}
   SKIP-BODY
   open if DEF-REJECTED then
   DEF-DROP ;

\ Whether a check reads on past the definer's name that comes next: a definer
\ with none left in the input ends the source.
: READS-ON? ( -- bool )
   MULTI-ERR? 0= if false exit then
   CURSOR @ INPUT-END @ {: p:^ e:^ :}
   p e BLANKS-END e < ;

\ Whether the token is a keyword, a number or a word, one the check rejected
\ included.
: NAMES? ( -- bool )
   TOKEN$ KEYWORD-ID 0 >= if true exit then
   TOKEN$ NUMERAL:READ {: v:n flt:bool num:bool range:bool :}
   num range or if true exit then
   TOKEN$ bare-scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   rec NULLABLE:SOME?  flags SCOPE-FIND-AMBIGUOUS and 0<>  or if true exit then
   TOKEN$ TOP-REJECTED 0<> ;

\ Passes the comments after one read as a name, and the token after them when it
\ names nothing: the name the definer missed. The token stays.
: SKIP-MISSED ( -- )
   TKA-CELL ADDR@ TKL-CELL CELL@ {: a:^ u:n :}
   begin CURSOR @  TOKEN if SKIP-COMMENT? else false then while drop repeat
   {: at:^ :}
   NAMES? if at CURSOR ! then
   a TKA-CELL ADDR!  u TKL-CELL CELL! ;

\ Whether a record rejected the word q defines, which is then dropped; the input
\ goes on after the name, or after the comment a `(` or `\` in its place opens.
: NAME-REJECTED? ( [ -- ] -- bool )
   REJECTED? 0= if false exit then
   NAME-OPEN? if DEF-REJECTED then
   DEF-DROP
   TKA-CELL ADDR@ TKL-CELL CELL@ + CURSOR !
   SKIP-COMMENT? if SKIP-MISSED then
   true ;

: SKIP-SIGNATURE ( -- )
   DEF-SIG-START {: s:^ open:bool :}
   open if s DEF-SIG-END drop CURSOR ! then ;

\ Runs q, a definer's keyword. sig: a signature follows its name.
: DEFINER ( [ -- ] bool -- ) {: q sig:bool :}
   READS-ON? 0= if q execute exit then
   q NAME-REJECTED? sig and if SKIP-SIGNATURE then ;

\ A created word is published whole where its keyword is read.

\ The keyword joins the capture, and the checker reads it, `NAME create` for a
\ created word, its verdict dropped: a definer's word always publishes. The
\ check runs on the program's stack, so neither this word nor its callers keep
\ locals.
: DEF-HOOK ( str -- )
   DEF-CAPTURE
   BODY-TEXT:BASE-CELL ADDR@ BODYLEN-CELL CELL@ >str
   CHECK:DEFINITION drop ;

: DEF-ADDR-HOOK ( -- )
   s" create" DEF-HOOK ;

: DEF-RAW-ACTIVE ( -- n )
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-RAW-OFF PKG-OPERATION {: own:n :}
   own 0<> if own exit then
   NCOMP-DISPATCH:DECL-RAW-OFF PKG-TARGET {: target:n :}
   target 0= if
      s" E-DISPATCH-UNSET" REJECTION:OPEN
      s" the trust-raw dispatch is unset at `" REJECTION:EMIT-STR
      TOKEN$ REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
      TOKEN$ REJECTION:AT  s" no trust-raw declaration latched" REJECTION:EMIT-STR
      REJECTION:HELP
      s" load the checker, which sets the trust-raw dispatch, before this definer"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:END
   then
   target ;

\ A created word's effect, raw dictionary storage, as the facts text the
\ checker's trust-raw reads; the checker seals it.
: DEF-ADDR-PUBLISH ( -- )
   DEF-RAW-ACTIVE {: own:n :}
   s" ( -- ^a ) " own DEF-DECLARE
   SOURCE-OWNER-A @ 0= if exit then
   NCOMP-DISPATCH:DECL-RAW-OFF PKG-TARGET {: target:n :}
   target 0= if exit then
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-RAW-OFF PKG-OPERATION target = if exit then
   s" ( -- ^a ) " target DEF-DECLARE ;

\ The DATA address a created word's body pushes, as a number.
: DEF-HERE ( -- n ) here PTR>N ;

\ The pending record's fixed body ( val entry kind ): entry is a routine body's
\ routine or an element or movable body's stride, 0 for every other kind.
: DEF-FIXED ( n n COMP:body -- )
   NCOMP-DISPATCH:COMP-LATCH-CELL CELL@ {: latch:n :}
   latch 0= if DEF-NO-COMPILER then
   NCOMP-DISPATCH:FIXED-COMP-CELL CELL@ AS-COMPILE-FIXED execute ;

\ The cell-aligned here a created body pushes, kept as the latest body start.
: DEF-ANCHOR ( -- n )
   POINTER-STORAGE:ALIGN-APART DEF-HERE dup COMMA-BASE-CELL CELL! ;

\ The fixed body pushes the anchor, and ends in the slot a `does>` patches.
: DEF-ADDR-TAIL ( -- )
   DEF-ANCHOR 0 COMP-BODY:ADDRESS DEF-FIXED
   DEF-CLOSE ;

\ No record slot or code space left is rejected after the name, naming it.
: DEF-ADDR-START ( str bool -- ) {: kw:str cell?:bool :}
   kw OPERAND  kw TOKEN$ REJECTION:NOT-A-NAME
   DKIND:ADDR DNAME-ALLOC or cell? if DNAME-CELL or then DEF-START
   DEF-ADDR-TAIL ;

\ The name passes the tests `create` makes of it, and no word is made.
: MADE-NAME ( n n -- ) {: effect:n cause:n :}
   s" create" OPERAND  s" create" TOKEN$ REJECTION:NOT-A-NAME
   DKIND:ADDR DEF-START
   TOKEN$ effect SKIPPED-MADE  cause FROM+
   DEF-DROP ;
: MAKE-NAME-INSTALL ( -- ) [: MADE-NAME ;] is MAKE-NAME ;
MAKE-NAME-INSTALL

\ A compiled defining word reaches `create` through the engine primitive,
\ which calls this word through CREATEP-CELL. The keyword's hook belongs to the
\ interpreting `create` only; `-- ^a` is published at both, or the word
\ made is E-UNDEFINED where it is next read.
: DEF-CREATE ( -- )
   s" create" false DEF-ADDR-START
   DEF-ADDR-PUBLISH ;

: DEF-ADDR ( str bool -- )
   DEF-ADDR-START
   DEF-ADDR-HOOK
   DEF-ADDR-PUBLISH ;

variable DEF-VALUE

: DEF-CONSTANT-NAME ( -- )
   s" constant" OPERAND  s" constant" TOKEN$ REJECTION:NOT-A-NAME ;

\ A constant's record opens as DKIND:VAL after the top item is judged; in a check
\ one of an unknown cell acts and holds the stand-in 0, which a count still reads.
: DEF-CONSTANT-TAIL ( -- )
   ON? if depth 1 - 1 MARKED else 0 false then {: cause:n marked:bool :}
   DKIND:VAL DEF-START
   [: DEF-VALUE ! ;] CELL-TAKE RUN-LITERAL
   DEF-VALUE @ 0 COMP-BODY:VALUE DEF-FIXED
   DEF-CLOSE
   s" constant" DEF-HOOK
   DEF-CAPTURED-NAME TOP-CONSTANT
   marked if
      TOP-CONSTANT-ACTS cause FROM+
      depth {: top:n :}
      top 0 top RAN
   then ;

: DEF-CONSTANT ( -- )
   TOKEN$ {: kw:str :}
   DEF-CONSTANT-NAME
   kw TOKEN$ TOP-TAKE
   DEF-CONSTANT-TAIL ;

\ Drops the program's cell that a constant with a rejected name takes.
: CONSTANT-DROP ( -- )
   ['] drop COMP:XT>N execute-floor FLOORED
   depth {: top:n :}
   top 0 top RAN ;

\ The `constant` keyword. The cell is judged between the name's two parts, and
\ its rejection is the source's own, which it ends.
: CONSTANT-KEYWORD ( -- )
   READS-ON? 0= if DEF-CONSTANT exit then
   TOKEN$ {: kw:str :}
   [: DEF-CONSTANT-NAME ;] NAME-REJECTED? {: bad:bool :}
   kw TOKEN$ TOP-TAKE
   BELOW-TAKEN @ 0<> if bad 0= if TOKEN$ LOST-WORD then exit then
   bad if CONSTANT-DROP exit then
   [: DEF-CONSTANT-TAIL ;] NAME-REJECTED? if CONSTANT-DROP then ;

\ `cast:` and `linear:` have no body or `;`: each completes where its keyword
\ is read, with a compiler latched, and calls no def hook.

\ With the input at its end the rejection names the keyword as spelled, at the
\ end's line.
: DEF-CAST-NAME ( -- )
   TOKEN if exit then
   TOKEN$ NAME-MISSING ;

\ The signature must be there, opened and closed, before the qualifier's
\ rejections, and INP passes it first, so those name the line it ends on.
\ def-open clears TSIG, so trust-sig! takes the signature once the record is
\ open.
: DEF-CAST-HEAD ( -- )
   DEF-SEED
   false DEF-SIG-SPAN {: s:^ end:^ :}
   s end DEF-SIG-PASS
   DEF-QUALIFY {: name:str wid:n :}
   name TOKEN$ wid DKIND:CAST DEF-RECORD
   s end DEF-SIG-INNER ;

\ A name the checker rejects throws before DEF-FIXED counts the record, so no
\ callable name is left.
: DEF-REGISTER-IDENTITY ( str str n -- ) {: s:str sig:str off:n :}
   SOURCE-OWNER-A @ off PKG-OPERATION {: own:n :}
   own 0<> if s sig own DEF-DECLARE-NAME then
   off PKG-TARGET {: target:n :}
   target 0= if exit then
   SOURCE-OWNER-A @ off PKG-OPERATION target = if exit then
   s sig target DEF-DECLARE-NAME ;

: DEF-REGISTER-CAST ( -- )
   DEF-CAPTURED-NAME TSIG-A-CELL ADDR@ TSIG-U-CELL CELL@ >str
   NCOMP-DISPATCH:DECL-CAST-OFF DEF-REGISTER-IDENTITY ;

EXPORT CHECK:REC-WIDE-PUBLISH

\ The record takes the wide mark the checker's registrar latched.
: DEF-CAST-FACTS ( -- )
   REC-WIDE-PUBLISH ;

: DEF-CAST ( -- )
   TOKEN$ {: kw:str :}
   DEF-CAST-NAME  kw TOKEN$ REJECTION:NOT-A-NAME
   DEF-CAST-HEAD
   DEF-REGISTER-CAST
   0 0 COMP-BODY:CAST DEF-FIXED  DEF-CLOSE
   DEF-CAST-FACTS ;

\ ---- child words a declaration makes ------------------------------------------
\ CHILD-RUN makes the word NAME for a declaration, with no text: a fixed body of
\ its CHILD-ABI shape, whose value and effect CHILD makes from the shape,
\ parameter and stored type while the record is pending. A storage child's body
\ pushes its own data address, which the declaration fills after the return.

\ The handle of a routine child's routine.
: ROUTINE$ ( n -- str ) {: shape:n :}
   shape CHILD-ABI:BIND = if s" private LBUF BIND" exit then
   shape CHILD-ABI:GROW = if s" private LBUF GROW" exit then
   shape CHILD-ABI:RESERVE = if s" private DYNAMIC-STORAGE ENSURE" exit then
   shape CHILD-ABI:RELEASE = if s" private DYNAMIC-STORAGE EMPTY" exit then
   shape CHILD-ABI:HEAP-NEW = if
      s" private DYNAMIC-STORAGE TAKE-RECORD" exit
   then
   shape CHILD-ABI:HEAP-RELEASE = if
      s" private DYNAMIC-STORAGE FREE-RECORD" exit
   then
   shape CHILD-ABI:WORK = if s" private CWORK WORK" exit then
   shape CHILD-ABI:WORKS = if s" private CWORK WORK-AT" exit then
   shape CHILD-ABI:ARENA-NEW = if s" private ARENA-DECL NEW" exit then
   s" private ARENA-DECL NEW-DISPOSE" ;

\ A routine child's entry: in hb's session the definer's tick; in a build the
\ build's own, by name: the definer may be hb's, whose code no object names.
: ROUTINE ( n n -- n ) {: shape:n param:n :}
   data-base BOOT:IMAGE-BASE-CELL + @ 0= if param exit then
   shape ROUTINE$ HANDLE-REC XREF-START ;

\ A product's MAKE and UNMAKE, a DEFTYPE converter and a payload-free family's
\ TAG only retype the cells on the stack: their body is a cast.
: CHILD-CAST? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:MAKE =
   shape CHILD-ABI:UNMAKE = or
   shape CHILD-ABI:NOMINAL-IN = or
   shape CHILD-ABI:NOMINAL-OUT = or ;

\ A shape is a CHILD-ABI constant: those left are the routine children's.
: CHILD-BODY ( n n -- COMP:body n ) {: shape:n param:n :}
   shape CHILD-ABI:CELL-OFF =
   shape CHILD-ABI:PTR-OFF = or
   shape CHILD-ABI:BYTE-OFF = or
   shape CHILD-ABI:FIELD = or if COMP-BODY:OFFSET 0 exit then
   shape CHILD-ABI:INDEX = if COMP-BODY:INDEX 0 exit then
   shape CHILD-ABI:VALUE =
   shape CHILD-ABI:VARIANT = or if COMP-BODY:VALUE 0 exit then
   shape CHILD-ABI:STORED = if COMP-BODY:ADDRESS 0 exit then
   shape CHILD-ABI:INIT-GET = if COMP-BODY:GETTER 0 exit then
   shape CHILD-ABI:INIT-SET = if COMP-BODY:SETTER 0 exit then
   shape CHILD-ABI:SPAN = if COMP-BODY:BYTES 0 exit then
   shape CHILD-CAST? if COMP-BODY:CAST 0 exit then
   shape CHILD-ABI:BUFFER = if COMP-BODY:ELEMENT param exit then
   shape CHILD-ABI:DEFERRED =
   shape CHILD-ABI:DYNAMIC = or if COMP-BODY:MOVABLE param exit then
   shape CHILD-ABI:USER = if COMP-BODY:USER 0 exit then
   shape CHILD-ABI:USERS = if COMP-BODY:USERS 0 exit then
   COMP-BODY:ROUTINE shape param ROUTINE ;

: CHILD-ANCHORED? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:STORED >= shape CHILD-ABI:ARENA-DISPOSE <= and
   shape CHILD-ABI:DEFERRED = or ;

\ A value or variant child is a constant, whose call folds to its number; a
\ STORED child an address, pushed inline; a cast child's call compiles nothing.
: CHILD-KIND ( n -- n ) {: shape:n :}
   shape CHILD-ABI:VALUE =
   shape CHILD-ABI:VARIANT = or if DKIND:VAL exit then
   shape CHILD-CAST? if DKIND:CAST exit then
   shape CHILD-ABI:STORED = if DKIND:ADDR DNAME-ALLOC or exit then
   shape CHILD-ABI:DYNAMIC = if DNAME-ALLOC DNAME-BUFFER or exit then
   shape CHILD-ANCHORED? if DNAME-ALLOC exit then
   0 ;

\ The value, variant, address, element and movable children answer on the host.
: CHILD-HOSTED? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:VALUE =  shape CHILD-ABI:VARIANT = or
   shape CHILD-ABI:STORED = or
   shape CHILD-ABI:BUFFER = or  shape CHILD-ABI:DEFERRED = or
   shape CHILD-ABI:DYNAMIC = or ;

: CHILD-RECORD ( str n -- ) {: s:str shape:n :}
   s DEF-TARGET {: tail:str wid:n :}
   s DEF-NAME-PLACE {: p:str :}
   0 BODYLEN-CELL CELL!  s DEF-CAPTURE
   tail p wid shape CHILD-KIND  shape CHILD-HOSTED?  DEF-OPEN-RECORD
   ON? if shape CHILD-MADE then ;

\ An indexed task-variable child's stride: its stored type's bytes.
: USERS-STRIDE ( str -- n )
   CHECKER-DYNAMIC-INFO 0= if
      s" interpreter.f: a task-variable child's type has no bytes"
      EXIT-STATUS:INTERNAL die
   then ;

\ The fixed body's value and entry. The anchor is taken after CHILD, whose
\ facts may open an intern segment at here. A task-variable child's value is
\ its distance below the area's end, its parameter.
: CHILD-FIXED ( n n str n n -- n n )
   {: shape:n param:n ts:str val:n entry:n :}
   shape CHILD-ANCHORED? if DEF-ANCHOR entry exit then
   shape CHILD-ABI:USER = if param 0 exit then
   shape CHILD-ABI:USERS = if param ts USERS-STRIDE exit then
   val 0 ;

: CHILD-CLOSE ( n n str -- n )
   {: shape:n param:n ts:str :}
   DEF-CAPTURED-NAME shape param ts CHILD {: val:n h:n :}
   shape param CHILD-BODY {: kind:COMP:body entry:n :}
   shape param ts val entry CHILD-FIXED
   kind DEF-FIXED
   DEF-CLOSE
   DEF-CAST-FACTS
   h ;

: CHILD-DEFINE ( str n n str -- n )
   {: s:str shape:n param:n ts:str :}
   s shape CHILD-RECORD  shape param ts CHILD-CLOSE ;

\ Answers the child's effect handle. TYPE is empty for the shapes before STORED.
: CHILD-RUN ( str n n str -- n )
   {: s:str shape:n param:n ts:str :}
   PEND-CELL CELL@ 0<> if s" child word" s DEF-OPEN-REJECT then
   s DEF-ONE-TOKEN? 0= if s" child word" s DEF-NAME-REJECT then
   shape param CHILD-BODY 2drop
   NCOMP-DISPATCH:COMP-CELL CELL@ 0= if DEF-NO-COMPILER then
   OVERLAY-GUARD
   s shape param ts CHILD-DEFINE ;

\ A qualified linear name is rejected by the certifier before DEF-QUALIFY can
\ create its namespace. A second colon is left to DEF-QUALIFY's syntax rejection.
: LINEAR-QUALIFIED? ( -- bool )
   TOKEN$ {: t:str :}
   t 0 COLON-AT {: q:n :}
   q 0 <= q 1+ t STR:LEN >= or if false exit then
   t q 1+ COLON-AT 0< ;

\ A qualified name's certifier gets the name token, which its rejection places:
\ with no pending record the capture maps to no input.
: DEF-LINEAR ( -- )
   s" linear:" OPERAND  s" linear:" TOKEN$ REJECTION:NOT-A-NAME
   DEF-SEED
   false DEF-SIG-SPAN {: s:^ end:^ :}
   s end DEF-SIG-PASS
   LINEAR-QUALIFIED? if
      TOKEN$ s 1 + end s - 2 - >str NCOMP-DISPATCH:DECL-LINEAR-OFF
      DEF-REGISTER-IDENTITY
      s" E-BAD-QUALIFIED" REJECTION:OPEN
      s" the linear type `" REJECTION:EMIT-STR  TOKEN$ REJECTION:EMIT-STR
      s" ` has a qualified name" REJECTION:EMIT-STR
      TOKEN$ REJECTION:AT  s" qualified name" REJECTION:EMIT-STR
      REJECTION:HELP
      s" declare the `linear:` type with a bare name inside its package"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   DEF-QUALIFY {: name:str wid:n :}
   name TOKEN$ wid DKIND:CAST DEF-RECORD
   s end DEF-SIG-INNER
   DEF-CAPTURED-NAME TSIG-A-CELL ADDR@ TSIG-U-CELL CELL@ >str
   NCOMP-DISPATCH:DECL-LINEAR-OFF DEF-REGISTER-IDENTITY
   0 0 COMP-BODY:CAST DEF-FIXED  DEF-CLOSE
   DEF-CAST-FACTS ;

\ `defer NAME ( in -- out )` declares a word that calls the execution token in
\ its dispatch cell, an aligned DATA cell that starts with `defer-unset`'s and
\ that `is` in a body re-points. The cell is allotted before the qualifier,
\ and the checker gets the effect before the body compiles, which asks it
\ whether the defer returns.

public
\ `defer`, the source token t, has no name after it. It is written through
\ its help, and the caller stops it.
: DEFER-NO-NAME ( str -- ) {: t:str :}
   t s" a name" t s" no name follows" REJECTION:MISSING-OPERAND
   s" write the defer's name and signature after `" REJECTION:EMIT-STR
   t REJECTION:EMIT-STR  s" `, as `defer NAME ( n -- n )`" REJECTION:EMIT-STR ;
private

\ With the input at its end the token cells still hold the keyword, which the
\ rejection names.
: DEFER-NAME ( -- )
   TOKEN if exit then
   TOKEN$ DEFER-NO-NAME  EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The global word: no package's own defer-unset stands in for it.
: DEFER-UNSET-XT ( -- n )
   s" defer-unset" BOOT:GLOBAL-WL HANDLE-PROBE XREF-START ;

\ The cell holds an execution token, so xt! declares it one: a snapshot moves
\ it with the code region.
TRUSTED: DEF-XT! ( n n -- ) xt! ;

: DEFER-CELL ( n -- n )
   {: xt:n :}
   POINTER-STORAGE:ALIGN-APART
   DEF-HERE {: cell:n :}
   1 cells allot
   xt cell DEF-XT!
   cell ;

\ The checker's own source declares defers before it defines its trust-decl,
\ so a defer's name and signature wait in the next pending slot until the
\ checker replays both registrations to the target owner.
: DEFER-READY? ( -- bool )
   NCOMP-DISPATCH:DECL-EFFECT-OFF PKG-TARGET 0<>
   NCOMP-DISPATCH:DECL-DEFER-OFF PKG-TARGET 0<> and ;

\ A full table, or a name or signature past its slot field, ends the process
\ naming the defer.
: PD-FULL ( -- )
   s" E-DEFER-TABLE-FULL" REJECTION:OPEN
   s" the pre-trust defer table has no room for `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   TOKEN$ REJECTION:AT  s" this defer does not fit" REJECTION:EMIT-STR
   REJECTION:HELP
   s" declare this defer after the checker's trust declarations, or shorten its name and signature"
   REJECTION:EMIT-STR
   EXIT-STATUS:FULL REJECTION:END ;

: PD-PUT ( str n n n -- ) {: s:str cap:n lenoff:n off:n :}
   s STR:LEN cap > if PD-FULL then
   s STR:LEN lenoff CELL!
   s STR:DATA data-base off + BYTE-VIEW s STR:LEN BYTE-COPY ;

: PD-HOLD ( str -- ) {: sig:str :}
   PD-TABLE-OFF CELL@ {: count:n :}
   count PD-CAP >= if PD-FULL then
   PD-TABLE-OFF PD-SLOTS-REL + count PD-SLOT * + {: slot:n :}
   DEF-CAPTURED-NAME PD-NAME-CAP slot PD-NLEN-OFF + slot PD-NAME-OFF + PD-PUT
   sig PD-SIG-CAP slot PD-SLEN-OFF + slot PD-SIG-OFF + PD-PUT
   count 1 + PD-TABLE-OFF CELL! ;

\ The active owner's operation at off, then the target owner's, 0 when the
\ active owner's field holds the same one.
: DEF-OWNERS ( n -- n n ) {: off:n :}
   SOURCE-OWNER-A @ off PKG-OPERATION {: own:n :}
   off PKG-TARGET {: target:n :}
   own  target own = if 0 else target then ;

\ Before the target owner is ready only the active owner's two are called, and
\ the pending slot holds the defer for the target's.
: DEFER-REGISTER ( str -- ) {: sig:str :}
   DEFER-READY? {: ready:bool :}
   NCOMP-DISPATCH:DECL-EFFECT-OFF DEF-OWNERS {: own:n target:n :}
   own 0<> if sig own DEF-DECLARE then
   ready target 0<> and if sig target DEF-DECLARE then
   NCOMP-DISPATCH:DECL-DEFER-OFF DEF-OWNERS {: down:n dtarget:n :}
   down 0<> if DEF-CAPTURED-NAME down PKG-AS-NAME-ACTION execute then
   ready dtarget 0<> and if DEF-CAPTURED-NAME dtarget PKG-AS-NAME-ACTION execute then
   ready 0= if sig PD-HOLD then ;

\ defer-unset is looked up before DEF-SEED, so its rejection leaves no capture.
: DEF-DEFER ( -- )
   DEFER-UNSET-XT {: unset:n :}
   TOKEN$ {: kw:str :}
   DEFER-NAME  kw TOKEN$ REJECTION:NOT-A-NAME
   DEF-SEED
   false DEF-SIG-SPAN {: s:^ end:^ :}
   s end DEF-SIG-PASS
   unset DEFER-CELL {: cell:n :}
   DEF-QUALIFY {: name:str wid:n :}
   name TOKEN$ wid 0 DEF-RECORD
   s end DEF-SIG-INNER
   s 1 + end s - 2 - >str DEFER-REGISTER
   cell 0 COMP-BODY:DEFERRED DEF-FIXED
   DEF-CLOSE ;

EXPORT CHECK:TOP-KEYWORD-ID
EXPORT CHECK:KW-PACKAGE
EXPORT CHECK:KW-PUBLIC
EXPORT CHECK:KW-PRIVATE
EXPORT CHECK:KW-GLOBAL
EXPORT CHECK:KW-END-PACKAGE
EXPORT CHECK:KW-HOST
EXPORT CHECK:KW-TARGET
EXPORT CHECK:KW-SEAL
EXPORT CHECK:KW-USING
EXPORT CHECK:KW-END-USING
EXPORT CHECK:KW-EXPORT
EXPORT CHECK:KW-SPLIT-STR
EXPORT CHECK:KW-COLON
EXPORT CHECK:KW-KERNEL
EXPORT CHECK:KW-TRUSTED
EXPORT CHECK:KW-CREATE
EXPORT CHECK:KW-VARIABLE
EXPORT CHECK:KW-CONSTANT
EXPORT CHECK:KW-DEFER
EXPORT CHECK:KW-CAST
EXPORT CHECK:KW-LINEAR
EXPORT CHECK:KW-IMMEDIATE
EXPORT CHECK:KW-KEEP-CALL

\ Rejects the top-level keyword a word in scope also names.
: KEYWORD-CLASH ( -- )
   SEARCH
   REC @ MATCH nullable
      none OF ENDOF
      some OF drop TOKEN$ KEYWORD-WORD-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ENDOF
   ;MATCH ;

\ Whether keep-call may mark the newest record: nothing was recorded and no
\ code laid since a ; closed a definition, and no undefine retired it.
: KEEPABLE? ( -- bool )
   ndict@ CLOSED-N @ <>  cp@ CLOSED-CP @ <> or if false exit then
   ndict@ 1- XREF-REC XREF-RETIRED? 0= ;

\ `keep-call` marks the definition whose `;` it follows, and no other record.
\ UNCOPY moves CP back, so the kept CP follows it.
: KEEP-CALL-MARK ( -- )
   DROPPED? if exit then
   KEEPABLE? if NPUB:UNCOPY  cp@ CLOSED-CP ! exit then
   s" E-NO-DEFINITION" REJECTION:OPEN
   s" keep-call" TICKS  s"  must follow the " SAY  s" ;" TICKS
   s"  of the definition it marks" SAY
   TOKEN$ REJECTION:AT  s" no definition just closed" SAY
   REJECTION:HELP  s" write " SAY  s" keep-call" TICKS
   s"  right after the definition's " SAY  s" ;" TICKS
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Runs the token's code if it is a top-level keyword. `immediate` marks the
\ newest record, whatever it is, and checks nothing.
: KEYWORD? ( -- bool )
   TOKEN$ TOP-KEYWORD-ID {: id:n :}
   id 0< if false exit then
   0 STEP-SYM !                                      \ no word's step is this one
   id KW-HOST =  id KW-TARGET = or if
      KEYWORD-CLASH
      id KW-TARGET = if 1 else 0 then SECTION-CELL CELL!
      true exit
   then
   id case
      KW-PACKAGE of PKG-PACKAGE endof
      KW-PUBLIC of
         PKG-PUB-CELL CELL@ 0= if PKG-CONTEXT-FAIL then
         PUBLIC-SECTION
      endof
      KW-PRIVATE of
         PKG-PRI-CELL CELL@ 0= if PKG-CONTEXT-FAIL then
         PRIVATE-SECTION
      endof
      KW-GLOBAL of
         PKG-PUB-CELL CELL@ 0= if PKG-CONTEXT-FAIL then
         GLOBAL-SECTION
      endof
      KW-END-PACKAGE of PKG-END-PACKAGE endof
      KW-SEAL of PKG-SEAL endof
      KW-USING of PKG-USING endof
      KW-END-USING of PKG-END-USING endof
      KW-EXPORT of PKG-EXPORT endof
      KW-SPLIT-STR of
         CHECKER-SPLIT-STR @ 0= if
            TOKEN$ SPLIT-STR-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP
         then
      endof
      KW-COLON of false HEAD endof
      KW-KERNEL of false HEAD endof
      KW-TRUSTED of true HEAD endof
      KW-CREATE of [: s" create" false DEF-ADDR ;] false DEFINER endof
      KW-VARIABLE of
         [: s" variable" true DEF-ADDR 1 cells allot ;] false DEFINER
      endof
      KW-CONSTANT of CONSTANT-KEYWORD endof
      KW-DEFER of [: DEF-DEFER ;] true DEFINER endof
      KW-CAST of [: DEF-CAST ;] true DEFINER endof
      KW-LINEAR of [: DEF-LINEAR ;] true DEFINER endof
      KW-IMMEDIATE of DROPPED? 0= if imm-mark then endof
      KW-KEEP-CALL of KEYWORD-CLASH KEEP-CALL-MARK endof
   endcase
   true ;

public

: INSTALL-CREATE ( -- )
   ['] DEF-CREATE data-base CREATEP-CELL + xt! ;

;package

require src/lib/memory.f
require src/habu/address-cells.f
require src/habu/stepper.f
require src/core/compile-reads.f

package INTERPRETER

private

EXPORT CODE-RECLAIM:TRUNCATE
EXPORT SOURCE-ROOT:TEXT-MARK
EXPORT SOURCE-ROOT:TEXT-UNWOUND

\ A number is pushed and a word run, each under the floor: the token's effect
\ on the stack is the program's, so this word, and every word here that
\ runs program code, states none of it.
: PUSH-NUM ( -- )
   [: VALUE @ TOP-EV-NUM HOOK ;] CELL-LITERAL RUN-LITERAL ;

: DISPATCH ( -- )
   NUMERAL? if PUSH-NUM exit then
   RUN-WORD ;

\ The design seal admits its syntax tokens and numbers. Another top-level
\ token is resolved once here, before a parsing word can consume its operand;
\ STEP then runs that same admitted record. Native compilation checks body
\ tokens, and DEF-IMMEDIATE checks one it executes while capturing a body.
: POLICY-SYNTAX? ( -- bool )
   s" :" TOKEN-IS? if true exit then
   s" if" TOKEN-IS? if true exit then
   s" else" TOKEN-IS? if true exit then
   s" then" TOKEN-IS? if true exit then
   s" {:" TOKEN-IS? if true exit then
   s" :}" TOKEN-IS? if true exit then
   S\" s\q" TOKEN-IS? if true exit then
   S\" s\\\q" TOKEN-IS? if true exit then
   s" [package]" TOKEN-IS? if true exit then
   s" package" TOKEN-IS? if true exit then
   s" public" TOKEN-IS? if true exit then
   s" private" TOKEN-IS? if true exit then
   s" global" TOKEN-IS? if true exit then
   s" ;package" TOKEN-IS? if true exit then
   s" using" TOKEN-IS? if true exit then
   s" ;using" TOKEN-IS? ;

: POLICY-PRE ( -- bool )
   POLICY-NDICT-CELL CELL@ 0= if false exit then
   PEND-CELL CELL@ 0<> if false exit then
   POLICY-SYNTAX? if false exit then
   TOKEN$ NUMERAL:READ {: v:n flt:bool num:bool range:bool :}
   range if NUMBER-RANGE then
   num if false exit then
   SEARCH
   true ;

\ A file loader found in the target's text is the target's, which would record
\ the file in its own registry, outside the build; hb's runs it through the
\ build.
: LOADER? ( -- bool )
   s" include" TOKEN-IS? if true exit then
   s" require" TOKEN-IS? if true exit then
   s" included" TOKEN-IS? if true exit then
   s" required" TOKEN-IS? if true exit then
   s" provided" TOKEN-IS? ;

\ A package record's private wid of 0 means no private section, not hb's global wordlist.
: HOST-PKG-REC ( n -- nullable<n> ) {: src:n :}
   src SYM-PKG$ WL:NAMESPACE WL-PROBE MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   src SYM-ENTRY SYM.VIS @ SYM-PUBLIC = if
      src SYM-NAME$ rec XREF-PKG-PUBLIC XREF-FIND-WL exit
   then
   rec XREF-PKG-PRIVATE {: wid:n :}
   wid 0= if NULLABLE:NONE exit then
   src SYM-NAME$ wid XREF-FIND-WL ;

\ hb's record of the word a binding comes from, an EXPORT's source; hb's global
\ wordlist is 0, as every linked program's.
: HOST-REC ( n -- nullable<n> ) {: sym:n :}
   sym 0= if NULLABLE:NONE exit then
   sym CHECKER-SYM-SOURCE {: src:n :}
   src SYM-PKG$ STR:LEN 0<> if src HOST-PKG-REC exit then
   src SYM-NAME$ 0 XREF-FIND-WL ;

\ Whether a build runs hb's own word for the token rather than the target's.
: HOST-WORD? ( -- bool )
   data-base BOOT:IMAGE-BASE-CELL + @ 0= if false exit then
   TOKEN$ CHECKER-VERIFY-TOP-BINDING nip {: sym:n ctl:n :}
   s" nominal-provider" TOKEN-IS?  s" root-mover" TOKEN-IS? or {: annot:bool :}
   annot  s" intrinsic" TOKEN-IS? or  LOADER? or  s" undefine" TOKEN-IS? or
   0= if
      ctl CHECKER-OWNER-ABI:BINDING-ID-MASK and
      CHECKER-OWNER-ABI:BINDING-ID-SHIFT rshift {: id:n :}
      id CHECKER-OWNER-ABI:BINDING-PARSES-ID < if false exit then
      id CHECKER-OWNER-ABI:BINDING-DECLARATION-ID > if false exit then
   then
   sym HOST-REC REC !
   REC @ MATCH nullable
      none OF annot if false exit then UNDEFINED ENDOF
      some OF drop ENDOF
   ;MATCH
   true ;

: STEP ( -- )
   QUOT-HEAD @ {: head:bool :}  false QUOT-HEAD !
   \ A parser word owns its next token, even when it spells a comment opener.
   RAWNEXT-CELL CELL@ 0<> if COMPILING? drop exit then
   COMMENT? if head QUOT-HEAD-CAPTURE exit then
   POLICY-PRE {: found:bool :}
   COMPILING? if exit then
   LITERAL? if exit then
   KEYWORD? if exit then
   HOST-WORD? if RUN-FOUND exit then
   found if RUN-FOUND exit then
   DISPATCH ;

\ The kernel's nested-evaluate recovery rolls an outer definition back to the
\ token it was reading. Mark before TOKEN, including the pass that reaches EOF.
: TOKEN-MARK ( -- )
   BODYLEN-CELL CELL@ TOKBODY-CELL CELL!
   LOCN-CELL CELL@ TOKLOCN-CELL CELL!
   CAPDEPTH-CELL CELL@ TOKDEPTH-CELL CELL!
   RAWNEXT-CELL CELL@ TOKRAW-CELL CELL!
   cp@ TOKCP-CELL CELL!
   VSP-CELL CELL@ TOKVSP-CELL CELL! ;

\ Reading source on a task's thread ends the process: only the main thread
\ compiles.
: TASK-GUARD ( -- )
   TASK-TCB-CELL CELL@ 0= if exit then
   s" E-TASK-COMPILE" REJECTION:OPEN
   s" source is read on a task's thread, and only the main thread compiles"
   REJECTION:EMIT-STR
   REJECTION:HELP
   s" run `evaluate`, `include` and `require` on the main thread only"
   REJECTION:EMIT-STR
   EXIT-STATUS:TASK-COMPILE REJECTION:END ;

: RUN-TOKENS ( -- )
   TASK-GUARD  begin TOKEN-MARK TOKEN while STEP repeat ;

\ A definition this source opened ends inside its locals group.
: GROUP-SOURCE-END ( -- )
   GROUP-OPEN @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: at:^ :}
   PEND-CELL CELL@ ENTRY-PEND @ = if exit then
   at 2 >str GROUP-REJECT  EXIT-STATUS:REJECTED REJECTION:STOP ;

: RUN ( -- )
   NULLABLE:NONE GROUP-OPEN !
   RUN-TOKENS
   GROUP-SOURCE-END
   DEF-SOURCE-END
   DECL-SOURCE-END ;

\ A `package` in the buffer leaves PKG-OUTSIDE-CELL 0, which matters only in a package.
: CLEAN-END ( n -- ) {: outside:n :}
   USE-FLOOR @ {: back:n :}
   back USE-DEPTH-CELL CELL!
   USE-PKG-SAVE-CELL CELL@ back > if back USE-PKG-SAVE-CELL CELL! then
   PKG-OUTSIDE-CELL CELL@ 0<> if outside PKG-OUTSIDE-CELL CELL! then ;

\ DP-CELL as the buffer began.
$38 constant FR-DP

\ The frame on its way into the catch that links it; empty at rest.
TYPED-VARIABLE FRAME-ARG nullable<u8>

\ FRAME-ARG's frame, read by the catch it was set for.
: FRAME-HELD ( -- ^u8 )
   FRAME-ARG @ MATCH nullable
      none OF s" interpreter: a frame is linked while none is set"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

\ The source owner's held facts count, and its mark of or cut back to what a
\ buffer declares: raw execution tokens in the owner record.
CAST: AS-HELD-END ( n -- [ -- n ] )
CAST: AS-AT-MARK ( n -- [ ^u8 -- ] )

\ Writes the source owner's mark into frame f and answers its cut, or 0 when
\ no owner declares.
: OWNER-MARK ( ^u8 -- n ) {: f:^ :}
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-MARK-OFF PKG-OPERATION {: xt:n :}
   xt 0= if 0 exit then
   f EVAL-FRAME:OWNER-MARK + xt AS-AT-MARK execute
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-CUT-OFF PKG-OPERATION ;

\ Cut the owner's stores back to the frame's mark, so no name the rollback
\ retires keeps a declaration.
: OWNER-CUT ( ^u8 -- ) {: f:^ :}
   f EVAL-FRAME:CUT FR@ {: xt:n :}
   xt 0= if exit then
   f EVAL-FRAME:OWNER-MARK + xt AS-AT-MARK execute ;

\ The checker's held facts count, plus one, or 0 when no owner holds facts.
: HELD-MARK ( -- n )
   SOURCE-OWNER-A @ NCOMP-DISPATCH:DECL-HELD-END-OFF PKG-OPERATION {: xt:n :}
   xt 0= if 0 exit then
   xt AS-HELD-END execute 1+ ;

\ The frame of a buffer. Its using depth is also the buffer's using floor.
: FRAME-OPEN ( -- ^u8 )
   EVAL-FRAME-SIZE MEM-ALLOC-PTR {: f:^ :}
   CURSOR @ f EVAL-INP FR-ADDR!
   INPUT-END @ f EVAL-INE FR-ADDR!
   SRCLOC:INB-CELL CELL@ f EVAL-INB FR!
   TKA-CELL CELL@ f EVAL-TKA FR!
   TKL-CELL CELL@ f EVAL-TKL FR!
   ndict@ f EVAL-FRAME:NDICT FR!
   REQUIRE-REG:MARK f EVAL-FRAME:REQUIRES FR!
   DP-CELL CELL@ f FR-DP FR!
   PEND-CELL CELL@ f EVAL-FRAME:PEND FR!
   f EVAL-PKG + {: snap:^ :}
   CUR-CELL CELL@ snap PKGSNAP-CUR FR!
   PKG-PUB-CELL CELL@ snap PKGSNAP-PUB FR!
   PKG-PRI-CELL CELL@ snap PKGSNAP-PRI FR!
   PKG-PARENT-CELL CELL@ snap PKGSNAP-PARENT FR!
   PKG-REC-CELL CELL@ snap PKGSNAP-REC FR!
   ENCLOSING:END ENCLOSING:PUB - 0 ?do
      ENCLOSING:PUB i + CELL@  f EVAL-FRAME:ENCLOSING i + FR!
   CELL +loop
   USE-DEPTH-CELL CELL@ snap PKGSNAP-USE FR!
   USE-PKG-SAVE-CELL CELL@ snap PKGSNAP:FLOOR FR!
   PKG-OUTSIDE-CELL CELL@ f EVAL-FRAME:PKG-OUTSIDE FR!
   SECTION-CELL CELL@ f EVAL-FRAME:SECTION FR!
   f OWNER-MARK f EVAL-FRAME:CUT FR!
   HELD-MARK f EVAL-FRAME:HELD FR!
   f ;

: FRAME-LINK ( ^u8 -- ) {: f:^ :}
   NULLABLE:NONE FRAME-ARG !
   EVAL-TOP-CELL CELL@ f EVAL-PREV FR!
   f PTR>N EVAL-TOP-CELL CELL!
   EVALD-CELL CELL@ 1+ EVALD-CELL CELL! ;

: FRAME-UNLINK ( ^u8 -- ) {: f:^ :}
   f EVAL-PREV FR@ EVAL-TOP-CELL CELL!
   EVALD-CELL CELL@ 1- EVALD-CELL CELL!
   f EVAL-INP FR-ADDR@ CURSOR !
   f EVAL-INE FR-ADDR@ INPUT-END !
   f EVAL-INB FR@ SRCLOC:INB-CELL CELL!
   f EVAL-TKA FR@ TKA-CELL CELL!
   f EVAL-TKL FR@ TKL-CELL CELL! ;

: FRAME-LEAVE ( ^u8 -- ) {: f:^ :}
   f FRAME-UNLINK
   f EVAL-FRAME:SECTION FR@ SECTION-CELL CELL!
   f EVAL-FRAME:PKG-OUTSIDE FR@ CLEAN-END ;


\ Whether frame f's text left records above its mark, moved DP from its own or
\ left held facts above its mark.
: REMAINS? ( ^u8 -- bool ) {: f:^ :}
   ndict@ f EVAL-FRAME:NDICT FR@ >  DP-CELL CELL@ f FR-DP FR@ <>  or
   f EVAL-FRAME:HELD FR@ {: mark:n :}
   mark 0<>  HELD-MARK mark >  and  or ;

\ In a build, pends the rejection of frame f's failed text at the line that ran
\ it; the rejection fails the build when the text left something.
: FAILED-PEND ( n ^u8 -- ) {: c:n f:^ :}
   s" E-FAILED" REJECTION:OPEN
   s" a text failed and its failure was caught, so the build writes nothing" SAY
   f EVAL-TKA FR-ADDR@ f EVAL-TKL FR@ >str REJECTION:AT
   s" this ran the text" SAY
   s" code" REJECTION:NOTE  c REJECTION:EMIT-N
   c ERROR:NAME$ {: name:str :}
   name STR:LEN 0<> if  s"  (" SAY  name SAY  s" )" SAY  then
   REQUIRE-REG:MARK f EVAL-FRAME:REQUIRES FR@ ?do
      s" registered" REJECTION:NOTE
      i REQUIRE-REG:SLOT i REQUIRE-REG:LEN >str SAY
   loop
   REJECTION:HELP
   s" let the failure end the build, or keep a text that can fail from defining, allotting or undefining" SAY
   f REMAINS? REJECTION:PEND ;

\ Code runs without its record, so the records from n up are cut; a live task
\ may read them and an open overlay owns NDICT, so then they only lose names.
\ The shadow forgets its routines for the cut records now: a record made later
\ at a cut slot, such as an alias, files no routine that would trim them.
: RECORDS-CUT ( n -- ) {: mark:n :}
   ndict@ mark > 0= if exit then
   REPLAY-SCOPE:LATCH CELL@ 0<> if mark RETIRE-ABOVE exit then
   mark RETIRE-IF-TASKS if exit then
   mark ndict!
   NSHADOW:TRIM
   STAMP-SYNC
   POLICY-NDICT-CELL CELL@ mark > if mark POLICY-NDICT-CELL CELL! then ;

\ A plain load's failed text takes back the amendments it held and the texts they
\ wrote for older records; the owner's cut took what they declared.
: HELD-CUT ( ^u8 -- ) {: f:^ :}
   f EVAL-FRAME:HELD FR@ {: mark:n :}
   mark 0= if exit then
   f EVAL-FRAME:NDICT FR@  mark 1-  HELD-RESTORE
   mark 1- DROP-FACTS ;

\ A failed text keeps its code and data, which older data may point into; the
\ source owner takes back what it declared and its files leave the registry.
: FRAME-ROLLBACK-CODE ( n ^u8 -- )
   {: c:n f:^ :}
   DEF-ABORT
   f OWNER-CUT
   BUILDING? if c f FAILED-PEND else f HELD-CUT then
   f EVAL-FRAME:NDICT FR@ RECORDS-CUT
   0 COMMA-RUN-CELL CELL!
   f EVAL-FRAME:REQUIRES FR@ REQUIRE-REG:TRUNCATE ;


: FRAME-ROLLBACK-TOKEN ( -- )
   TOKBODY-CELL CELL@ BODYLEN-CELL CELL!
   TOKLOCN-CELL CELL@ LOCN-CELL CELL!
   TOKDEPTH-CELL CELL@ CAPDEPTH-CELL CELL!
   TOKRAW-CELL CELL@ RAWNEXT-CELL CELL!
   TOKCP-CELL CELL@ TRUNCATE
   TOKVSP-CELL CELL@ VSP-CELL CELL! ;

: FRAME-RESTORE-SCOPE ( ^u8 -- ) {: f:^ :}
   f EVAL-PKG + {: snap:^ :}
   snap PKGSNAP-USE FR@ USE-DEPTH-CELL CELL!
   f EVAL-FRAME:PKG-OUTSIDE FR@ PKG-OUTSIDE-CELL CELL!
   f EVAL-FRAME:SECTION FR@ SECTION-CELL CELL!
   f EVAL-FRAME:ENCLOSING ENCLOSING:REC ENCLOSING:PUB - + FR@
   f EVAL-FRAME:ENCLOSING ENCLOSING:PARENT ENCLOSING:PUB - + FR@
   snap PKGSNAP-REC FR@ snap PKGSNAP-PARENT FR@
   snap PKGSNAP-CUR FR@ snap PKGSNAP:FLOOR FR@ PKG-RECOVER ;

: FRAME-RECOVER ( n ^u8 -- ) {: c:n f:^ :}
   f EVAL-FRAME:PEND FR@ 0= if c f FRAME-ROLLBACK-CODE else FRAME-ROLLBACK-TOKEN then
   f EVAL-INP FR-ADDR@ CURSOR !
   f EVAL-INE FR-ADDR@ INPUT-END !
   f EVAL-INB FR@ SRCLOC:INB-CELL CELL!
   f EVAL-TKA FR@ TKA-CELL CELL!
   f EVAL-TKL FR@ TKL-CELL CELL!
   f FRAME-RESTORE-SCOPE
   f EVAL-PREV FR@ EVAL-TOP-CELL CELL!
   EVALD-CELL CELL@ 1- EVALD-CELL CELL! ;

0 constant FRAME-DONE
1 constant FRAME-LINKED

\ Success is code 0, which the catch answers only when the text ran to its end.
: FRAME-EXIT ( n -- n )
   0= if FRAME-DONE else FRAME-LINKED then ;

: FRAME-FREE ( ^u8 -- )
   EVAL-FRAME-SIZE munmap 0<> if E-MEM-UNMAP throw then ;

\ Runs q, which loads files, then takes back what they declared, as a failed
\ load does: no name of theirs is found, and a later require loads one again.
\ Their records stay, in no wordlist, so a build's map and crash reports still
\ name their code. In a build q's caller runs it in every build, so no object
\ holds the retirements.
: THEN-FORGET ( [ -- renders nominal roots ] -- )
   {: q :}
   FRAME-OPEN {: f:^ :}
   [: q execute
      f OWNER-CUT
      f EVAL-FRAME:NDICT FR@ RETIRE-ABOVE
      f EVAL-FRAME:REQUIRES FR@ REQUIRE-REG:TRUNCATE ;]
   [: f FRAME-FREE ;] finally ;

\ The REPL has one source owner. A line uses a savepoint, but its successful
\ stack, pending definition, package and usings remain for the next line.
create REPL-QNL 63 c, 10 c,
variable REPL-OK
\ The used publics as a line began, which a failed line puts back: lines share
\ one source, so a line may close an earlier line's using and fill its slot.
USE-MAX TYPED-BUFFER REPL-WIDS n

: REPL-WIDS-BACK ( -- )
   USE-MAX 0 ?do  i REPL-WIDS @  i cells USE-WIDS-OFF +  CELL!  loop ;

: REPL-STACK-CLEAR ( -- )
   stack-clear ;

: REPL-RECOVER ( n ^u8 n nullable<n> -- ) {: c:n f:^ prior:n found:nullable<n> :}
   c f FRAME-ROLLBACK-CODE
   f EVAL-INP FR-ADDR@ CURSOR !
   f EVAL-INE FR-ADDR@ INPUT-END !
   f EVAL-INB FR@ SRCLOC:INB-CELL CELL!
   f EVAL-TKA FR@ TKA-CELL CELL!
   f EVAL-TKL FR@ TKL-CELL CELL!
   REPL-WIDS-BACK
   f FRAME-RESTORE-SCOPE
   prior USE-FLOOR !
   found REC ! ;

\ The REPL keeps its lines while this holds: a definition is pending or a
\ declaration is open.
: LINES-NEEDED? ( -- bool )
   PEND-CELL CELL@ 0<>  SOURCE-ROOT:OPENER$ STR:LEN 0<> or ;

EXPORT REQUIRES:NAME$
EXPORT POINTER-STORAGE:TABLE-BASE
TABLE-BASE CHAIN-FILE                \ the bytes of a CHAIN-NOTE word's file name
SCRATCH-VARIABLE CHAIN-FILE-CAP      \ in bytes

\ The first record whose code holds address a, the word before an alias or a
\ `;does` companion that shares it; none for an address no word's code holds,
\ a primitive's.
: CODE-OWNER ( n -- nullable<n> ) {: a:n :}
   ndict@ 0 ?do
      i XREF-REC {: r:^ :}
      r XREF-RETIRED? 0= if
         r XREF-START {: s:n :}
         r XREF-CODE-BYTES {: u:n :}
         u 0 >  a s >=  and  a s u + <  and if r NULLABLE:SOME unloop exit then
      then
   loop
   NULLABLE:NONE ;

\ The record of the package whose public or private wordlist is wid, none for
\ a wordlist no package has.
: WID-PACKAGE ( n -- nullable<n> ) {: wid:n :}
   wid 0= if NULLABLE:NONE exit then
   ndict@ 0 ?do
      i XREF-REC {: r:^ :}
      r XREF-WORDLIST BOOT:NAMESPACE-WL = if
         r XREF-PKG-PUBLIC wid =  r XREF-PKG-PRIVATE wid =  or if
            r NULLABLE:SOME unloop exit
         then
      then
   loop
   NULLABLE:NONE ;

\ A note labelled k of the word whose record is r: its package's name and its
\ own, and the file it came from when one did.
: CHAIN-NOTE ( str ^n -- )
   {: k:str r:^ :}
   k REJECTION:NOTE  96 REJECTION:EMIT1
   r XREF-WORDLIST WID-PACKAGE MATCH nullable
      none OF ENDOF
      some OF XREF-NAME$ REJECTION:EMIT-STR  58 REJECTION:EMIT1 ENDOF
   ;MATCH
   r XREF-NAME$ REJECTION:EMIT-STR  96 REJECTION:EMIT1
   r PTR>N XREF-ADDR>INDEX REQUIRES:RECORD-FILE {: id:n :}
   id 0= if exit then
   s"  in " REJECTION:EMIT-STR
   id CHAIN-FILE CHAIN-FILE-CAP NAME$ REJECTION:EMIT-STR ;

\ Entry i of the newest throw's call chain, a return address: the slot
\ layout.f CHAIN-CELL keeps it in.
: CHAIN-AT ( n -- n )
   {: i:n :}
   i CHAIN-HALF < if i else i CHAIN-HALF 1 - and CHAIN-HALF or then
   cells CHAIN-CELL + CELL@ ;

\ Whether address a lies in record r's entry unit, unit 0 before its body,
\ unit 1, when the units trailer gives a register shape.
: IN-ENTRY-UNIT? ( ^n n -- bool ) {: r:^ a:n :}
   r NDICT:UNITS-AT {: u:n :}
   u NDICT:UNIT-SHAPE or 0= if false exit then
   a  u 0 NDICT:UNIT-START < ;

\ Notes, labelled k, the loaded word whose call returns to address a; a word
\ hb carries, its code outside the region, and a primitive are not noted. The
\ call is the bytes before the return address, which can end the word's code.
\ A return into an entry unit, from its own body, names no caller.
: CHAIN-WORD ( str n -- )
   {: k:str a:n :}
   a 1 - NPUB:IN-REGION? 0= if exit then
   a 1 - CODE-OWNER MATCH nullable
      none OF ENDOF
      some OF {: r:^ :} r a 1 - IN-ENTRY-UNIT? 0= if k r CHAIN-NOTE then ENDOF
   ;MATCH ;

\ Notes, each labelled `called by`, entries from to to-1 of the chain.
: CALLERS ( n n -- )
   {: from:n to:n :}
   to from ?do  s" called by" i CHAIN-AT CHAIN-WORD  loop ;

\ The `called by` item for the n entries between the two halves of the band,
\ which it did not keep: one more label in the run, so JSON keeps one array.
: LEFT-OUT ( n -- )
   {: n:n :}
   s" called by" REJECTION:NOTE  s" (" REJECTION:EMIT-STR
   n REJECTION:EMIT-U  s"  calls left out)" REJECTION:EMIT-STR ;

\ Notes the call chain of the newest throw, as the switches to its catches
\ kept it (habu1.f EMIT-THROW-SWITCH): the loaded word whose `throw` began it,
\ then each loaded word whose frame it unwound, innermost first, through each
\ catch a throw on went on from. A word whose last call compiles as a tail
\ call is gone from the stack while its callee runs, so it is absent. Past
\ CHAIN-SLOTS entries only the innermost and the outermost 32 are kept, and
\ LEFT-OUT counts those between. The engine keeps each word's file
\ (REQUIRES:RECORD-FILE) but no line of its code, so a note names the word
\ and its file.
: THROW-CHAIN ( -- )
   PLACE-STAMP-CELL CELL@ {: stamp:n :}
   stamp 0=  stamp THROWS-CELL CELL@ <>  or if exit then
   CHAIN-N-CELL CELL@ {: n:n :}
   n 1 < if exit then
   s" thrown by" 0 CHAIN-AT CHAIN-WORD
   n CHAIN-SLOTS > 0= if  1 n CALLERS  exit  then
   1 CHAIN-HALF CALLERS  n CHAIN-SLOTS - LEFT-OUT  n CHAIN-HALF - n CALLERS ;

\ The record, at the running token, of a throw of code c that its text did not
\ catch, with the words on its call chain that THROW-CHAIN finds.
: THROWN-AT ( n -- )
   {: c:n :}
   c ERROR:OPEN
   SRCLOC:TOKEN$ >str REJECTION:AT  s" this threw" REJECTION:EMIT-STR
   THROW-CHAIN
   c ERROR:HELP ;

\ Ends the running text's inner catch with the code c `catch` answered.
: LEFT ( n -- )
   {: c:n :}
   c 0= if exit then
   c 1 255 BETWEEN? if c throw then
   REJECTION:CARRIED? 0= if c THROWN-AT REJECTION:SAVE then
   c REJECTION:PASS-ON ;

: REPL-LINE ( str -- bool ) {: s:str :}
   TEXT-MARK {: mark:n :}
   FRAME-OPEN {: f:^ :}
   \ The session, not this line, owns a pending definition from an earlier
   \ line, yet a failed line abandons it through this savepoint's full rollback.
   0 f EVAL-FRAME:PEND FR!
   USE-FLOOR @ {: prior:n :}
   USE-MAX 0 ?do  i cells USE-WIDS-OFF + CELL@  i REPL-WIDS !  loop
   REC @ {: found:nullable<n> :}
   s STR:DATA CURSOR !  s STR:DATA SRCLOC:INB-CELL ADDR!
   s STR:DATA s STR:LEN + INPUT-END !
   TOKENS-CELL CELL@ 1 + TOKENS-CELL CELL!
   f NULLABLE:SOME FRAME-ARG !
   [: FRAME-HELD FRAME-LINK true [: [: RUN-TOKENS ;] READER-RUN LEFT ;] READING ;]
   catch {: code:n :}
   code FRAME-EXIT {: out:n :}
   out case
      FRAME-DONE of
         f FRAME-UNLINK
      endof
      FRAME-LINKED of
         f FRAME-UNLINK
         code f prior found REPL-RECOVER
      endof
   endcase
   f FRAME-FREE
   out FRAME-DONE = {: done:bool :}
   done 0= if
      code 1 255 BETWEEN? 0= if code ERROR:UNCAUGHT then
      mark TEXT-UNWOUND
   then
   LINES-NEEDED? 0= if REJECTION:DROP-LINES then
   done 0= if
      REPL-STACK-CLEAR
      2 REPL-QNL 2 >str write drop
      false exit
   then
   true ;

\ A pending definition's name is measured up to the end of input, which goes on
\ the name's kept line.
: REPL-END ( -- )
   PEND-CELL CELL@ 0<> if
      PENDTKA-CELL ADDR@ REJECTION:KEPT-LINE {: line:str :}
      line STR:LEN 0<> if
         line STR:DATA SRCLOC:INB-CELL ADDR!
         line STR:DATA line STR:LEN + INPUT-END !
      then
   then
   [: DEF-SOURCE-END DECL-SOURCE-END ;] catch {: code:n :}
   code 0<> if s" " code die then ;

\ A definition may span lines; EOF rejects one still open.
: REPL ( -- )
   0 ENTRY-PEND !
   TEXT-MARK DECL-MARK !
   true REPL-OK !
   begin
      REPL-OK @ if S\"  ok\n" type then
      DEBUG:REPL-READ {: line:str more:bool :}
      more 0= if REPL-END exit then
      line REJECTION:KEEP-LINE REPL-LINE REPL-OK !
   again ;

\ The input base stays the buffer's first byte, so lines count from it. A range
\ starting past it continues a run of the buffer and keeps its PKG-OUTSIDE-CELL.
\ own: the text is the program's own.
: EVAL-FRAMED-RANGE ( str n n bool -- ) {: s:str first:n end:n own:bool :}
   FRAME-OPEN {: f:^ :}
   USE-FLOOR @ {: outer:n :}
   REC @ {: found:nullable<n> :}
   ENTRY-PEND @ {: prior:n :}
   DECL-MARK @ {: prior-mark:n :}
   PEND-CELL CELL@ {: entry:n :}
   entry ENTRY-PEND !
   TEXT-MARK DECL-MARK !
   USE-DEPTH-CELL CELL@ USE-FLOOR !
   first 0= if 1 PKG-OUTSIDE-CELL CELL! then
   s STR:DATA first + CURSOR !  s STR:DATA SRCLOC:INB-CELL ADDR!
   s STR:DATA end + INPUT-END !
   f NULLABLE:SOME FRAME-ARG !
   [: FRAME-HELD FRAME-LINK own [: [: RUN ;] READER-RUN LEFT ;] READING ;]
   catch {: code:n :}
   code FRAME-EXIT {: out:n :}
   out case
      FRAME-DONE of f FRAME-LEAVE endof
      FRAME-LINKED of
         code f FRAME-RECOVER
         entry 0<> if BODYLEN-CELL CELL@ ITEMS-CUT then
      endof
   endcase
   out FRAME-DONE <> if DECL-MARK @ TEXT-UNWOUND then
   prior ENTRY-PEND !  prior-mark DECL-MARK !
   out FRAME-DONE <> if
      entry PEND-CELL CELL!
   then
   outer USE-FLOOR !  found REC !
   f FRAME-FREE
   out FRAME-DONE <> if code throw then ;

public
\ `evaluate`'s provider. The text it runs may define words, which its effect
\ cannot state: a checker axiom on this name gives it renders.
: EVAL-FRAMED ( str -- ) {: s:str :}
   TOKENS-CELL CELL@ 1 + TOKENS-CELL CELL!
   [: s 0 s STR:LEN false EVAL-FRAMED-RANGE ;] REQUIRES:AS-TEXT ;

private
\ `evaluate-range` is SOURCE-ROOT's: it reads a file or the root stream.
: EVAL-OWN-RANGE ( str n n -- ) true EVAL-FRAMED-RANGE ;

\ `evaluate-closed`'s text runs on a stack of its own (habu1.f B-EVAL-CLOSED),
\ so `depth` after it counts the cells the text left.
: EVAL-CLOSED ( str -- )
   EVAL-FRAMED  depth {: left:n :}
   left 0= if exit then
   s" E-EVAL-RESIDUE" REJECTION:OPEN
   s" an evaluated closed text did not leave the stack as it found it" SAY
   s" cells" REJECTION:NOTE  left REJECTION:EMIT-N
   REJECTION:HELP
   s" a closed text must leave the stack as it found it: drop or consume what it pushes"
   SAY
   EXIT-STATUS:REJECTED REJECTION:STOP ;

public
: INSTALL-EVALUATE ( -- )
   ['] EVAL-FRAMED data-base PROVIDED-XT:EVALUATE-CELL + xt!
   ['] EVAL-CLOSED data-base PROVIDED-XT:EVALUATE-CLOSED-CELL + xt!
   ['] EVAL-OWN-RANGE data-base PROVIDED-XT:EVALUATE-RANGE-CELL + xt!
   ['] POLICY-ADMIT data-base PROVIDED-XT:POLICY-ADMIT-CELL + xt!
   ['] POLICY-SEAL data-base PROVIDED-XT:POLICY-SEAL-CELL + xt!
   ['] COMPILE-RUN data-base PROVIDED-XT:COMPILE-CELL + xt!
   ['] END-RUN data-base PROVIDED-XT:END-CELL + xt!
   ['] LITERAL-RUN data-base PROVIDED-XT:LITERAL-CELL + xt! ;

;package
