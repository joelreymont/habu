\ check-facts.f - the facts `hb --check --json` writes beside its rejections, a
\ JSON object on a line each: every file the check reads, every loader act, every
\ name a file declares and every use in a file the command line names
\ (docs/forth.md "Files"). A name waits here until what it declares is known and
\ the step that made it can no longer take it back, and a use of it with it.

require src/core/rejection.f
require src/habu/layout.f
require src/core/type-family.f
require src/core/sumtype.f
require src/core/check-hook.f
require src/core/include.f
require src/lib/string.f
require src/lib/source-lex.f
require src/habu/xref.f
require src/habu/overlay.f
require src/habu/engine-origin.f
require src/habu/primitive-source.f

package CHECK-FACTS
private

EXPORT REJECTION:DEST
EXPORT REJECTION:TEXT
EXPORT REJECTION:TEXT-LEN
EXPORT REJECTION:PART
EXPORT REJECTION:NO-PART
EXPORT REJECTION:IN-JSON
EXPORT REJECTION:UTF-READY
EXPORT REJECTION:FIELD
EXPORT REJECTION:JSON-KEY
EXPORT REJECTION:JSON-STRING
EXPORT REJECTION:HOLDS?
EXPORT REJECTION:HOLDER
EXPORT REJECTION:LOADER
EXPORT REJECTION:LINK@
EXPORT REJECTION:FRAME-BYTES$
EXPORT REJECTION:FRAME-FILE$
EXPORT REJECTION:TOKEN-BEFORE
EXPORT CHECK:CHECKER-RECORD-SYM?
EXPORT CHECK:CHECKER-SYM-IDENTITY
EXPORT CHECK:CHECKER-SYM-SOURCE
EXPORT CHECK:CHECKER-GLOBAL-SYM?
EXPORT CHECK:CHECKER-FIND-USIG-SYM
EXPORT CHECK:USIG-NEWEST
EXPORT CHECK:REND-RECORD-EFFECT
EXPORT CHECK:RQM
EXPORT CHECK:STEP-SYM
EXPORT CHECK:REC-HOME-SYM
EXPORT CHECK:UEND
EXPORT CHECK:EFF-UNTOLD?
EXPORT CHECK:RECOVERY-STATE
EXPORT CHECK:CHECKER-DECL-AT!
EXPORT CHECK:CHECKER-DECL-AT-OFF
EXPORT CHECK:CHECKER-WITH-USES
EXPORT CHECK:CHECKER-FIND-QUIET-SYM
EXPORT CHECK:CHECKER-NAMED-USE
EXPORT CHECK:TOP-REJECTED
EXPORT CHECK:NAV-USE-NOW
EXPORT CHECK:CTL-FLAGS-SYM
EXPORT CHECK:CTL-NAMES
EXPORT SRCLOC:JUST-READ$
EXPORT TFAM:SUMV-FROM-CTOR-SYM
EXPORT TFAM:SUMV-FAM@
EXPORT TFAM:SUMV-NAME$
EXPORT TFAM:TFAM-PRODUCT?
EXPORT TFAM:TFAM-VAR-START@
EXPORT TYPE-DECL:TDECL-SEEN-NAME
EXPORT TYPE-DECL:TDECL-SEEN-LEN
EXPORT TYPE-DECL:TDECL-PLACED-TOK
EXPORT SOURCE-ROOT:OPEN-STAT
EXPORT SOURCE-ROOT:REQUEST-AT
EXPORT SOURCE-ROOT:CLOSER
EXPORT SOURCE-EVENT:OBSERVE
EXPORT SOURCE-EVENT:STATE-MISSING
EXPORT SOURCE-EVENT:STATE-UNREAD
EXPORT OVERLAY:FRAMED?
EXPORT OVERLAY:READ
EXPORT BOOT:data-base
EXPORT XREF:SEAL-NDICT@
EXPORT CHECKER-RESOLVE:REC>INDEX

variable OUT             \ the descriptor the lines go to, 0 while none are written

\ ---- a line --------------------------------------------------------------------
\ Writes the line of the fact kind whose other members q writes. It is built
\ past the bytes TEXT holds, which may be a record the program has open.
: LINE ( str [ -- ] -- ) {: kind:str q :}
   DEST @ IN-JSON @ REJECTION:TEXT-MARK {: dest:n in-json:n at:n part:n utf:n :}
   1 DEST !  0 IN-JSON !  NO-PART PART !  UTF-READY
   [char] { REJECTION:EMIT1  s" fact" JSON-KEY  kind JSON-STRING
   q execute
   [char] } REJECTION:EMIT1  10 REJECTION:EMIT1
   OUT @  TEXT at +  TEXT-LEN @ at -  >str write drop
   at part utf REJECTION:TEXT-BACK  in-json IN-JSON !  dest DEST ! ;

: TEXT-MEMBER ( str str -- ) {: v:str k:str :} k FIELD v JSON-STRING ;
: N-MEMBER ( n str -- ) {: v:n k:str :} k FIELD v REJECTION:EMIT-N ;

: VISIBILITY$ ( n -- str )
   dup SYM-GLOBAL = if drop s" global" exit then
   SYM-PRIVATE = if s" private" else s" public" then ;

\ The byte of frame fr's file the address p is at.
: FILE-BYTE ( ^u8 ^u8 -- n ) FRAME-BYTES$ STR:DATA - ;

\ Where the token t of frame fr's file starts and ends.
: SPAN-MEMBERS ( str ^u8 -- ) {: t:str fr:^ :}
   t STR:DATA fr FILE-BYTE {: at:n :}
   at s" byte_start" N-MEMBER  at t STR:LEN + s" byte_end" N-MEMBER ;

\ ---- the files being read ------------------------------------------------------
\ The loader's frame of each file the check is reading, the file's visit, and
\ whether the command line names it.
DYNAMIC-BUFFER OPEN-FRAME ^u8
DYNAMIC-BUFFER OPEN-VISIT n
DYNAMIC-BUFFER OPEN-NAMED bool
variable OPEN-N
variable VISIT                          \ how many files the check began to read
DYNAMIC-BUFFER VISIT-END n              \ where each visit's path ends in VISIT-TEXT
DYNAMIC-BUFFER VISIT-TEXT u8

: VISIT-OF ( ^u8 -- n ) {: fr:^ :}
   0 OPEN-N @ 0 ?do i OPEN-FRAME @ fr = if drop i OPEN-VISIT @ then loop ;

\ The frame of the numbered file that holds the token t; none for other text.
: READ-IN ( str -- nullable<u8> ) {: t:str :}
   t STR:LEN 0= if NULLABLE:NONE exit then
   t HOLDER {: fr :}
   fr MATCH nullable
      none OF fr ENDOF
      some OF VISIT-OF 0= if NULLABLE:NONE else fr then ENDOF
   ;MATCH ;

: LOAD-LINE ( str str str -- ) {: t:str path:str outcome:str :}
   t READ-IN MATCH nullable
      none OF ENDOF
      some OF {: fr:^ :}
         s" load" [:
            fr FRAME-FILE$ s" in" TEXT-MEMBER  t fr SPAN-MEMBERS
            path s" path" TEXT-MEMBER  outcome s" outcome" TEXT-MEMBER
         ;] LINE ENDOF
   ;MATCH ;

\ What a loader act of this kind and state came to; empty for one FILE-LINES
\ tells, or that reads nothing.
: OUTCOME$ ( n n -- str ) {: kind:n state:n :}
   state STATE-MISSING = if s" missing" exit then
   state STATE-UNREAD = if s" unread" exit then
   state SOURCE-EVENT:STATE-KNOWN =  kind SOURCE-EVENT:KIND-PROVIDED <>  and
   if s" held" else s" " then ;

\ A loader act's request s, or the place of one the loader rejects, the path it
\ resolved to or was looked for at, its kind and state.
: LOADER-ACT ( str str n n -- ) {: s:str path:str kind:n state:n :}
   kind state OUTCOME$ {: outcome:str :}
   outcome STR:LEN 0= if exit then
   s SRCLOC:ORIGIN$ path outcome LOAD-LINE ;

: STAT-MEMBER ( n str -- ) {: off:n k:str :}
   OPEN-STAT off + CELL-VIEW @ k N-MEMBER ;

: DISK-MEMBERS ( -- )
   s" disk" s" source" TEXT-MEMBER
   FS-ABI:STAT-SIZE-OFF s" size" STAT-MEMBER
   FS-ABI:STAT-MTIME-SEC-OFF s" mtime_sec" STAT-MEMBER
   FS-ABI:STAT-MTIME-NS-OFF s" mtime_ns" STAT-MEMBER
   FS-ABI:STAT-CTIME-SEC-OFF s" ctime_sec" STAT-MEMBER
   FS-ABI:STAT-CTIME-NS-OFF s" ctime_ns" STAT-MEMBER ;

: VISIT-START ( n -- n ) {: v:n :}
   v 1 > if v 2 - VISIT-END @ else 0 then ;

\ The path of the file visit v read.
: VISIT-PATH$ ( n -- str ) {: v:n :}
   v VISIT-START {: at:n :}
   at VISIT-TEXT  v 1- VISIT-END @ at - >str ;

: VISIT+ ( str -- ) {: path:str :}
   VISIT @ 1+ {: v:n :}
   v VISIT-START {: at:n :}
   at path STR:LEN + {: end:n :}
   end 1 max VISIT-TEXT-RESERVE  v VISIT-END-RESERVE
   path STR:DATA at VISIT-TEXT path STR:LEN BYTE-COPY
   end v 1- VISIT-END !  v VISIT ! ;

DYNAMIC-BUFFER OPERANDS u8              \ the command line's operands, each path then a 0 byte
variable OPERANDS-U

\ A file is named when its path is one of the command line's operands.
: NAMED? ( str -- bool ) {: path:str :}
   0 OPERANDS OPERANDS-U @ >str {: all:str :}
   0 begin dup OPERANDS-U @ < while
      all 0 rot STR:SPLIT-NEXT {: operand:str next:n more:bool :}
      operand path STR:= if true exit then
      next
   repeat drop false ;

DYNAMIC-BUFFER PRIM-START n             \ where prims.f names each primitive entry, 0 to
DYNAMIC-BUFFER PRIM-END n               \ 0 for nowhere
variable PRIM-N                         \ how many they hold, 0 until they are read

\ Reads the primitives' places once, before the program's code runs: the lexer's
\ tokens are the process's, and the program's own stay.
: PRIMS-READ ( -- )
   PRIM-N @ 0<> if exit then
   PRIM-SPEC:COUNT {: n:n :}
   n PRIM-START-RESERVE  n PRIM-END-RESERVE
   PRIM-SOURCE:ENGINE-PATH$ drop {: path:str :}
   path FRAMED? if path READ 0 PRIM-SOURCE:TARGET-IN 2drop drop
   else 0 PRIM-SOURCE:TARGET 2drop 2drop then
   n 0 ?do
      i PRIM-SOURCE:TARGET-ENTRY drop  i PRIM-END !  i PRIM-START !
   loop
   LINT-LEX:RELEASE
   n PRIM-N ! ;

\ The primitives are read at the first named file: after the loader read its `#!`,
\ which settles the engine's root, and before any of the program's code.
: FILE+ ( ^u8 str -- ) {: fr:^ path:str :}
   path VISIT+
   OPEN-N @ {: k:n :}
   k 1+ dup OPEN-FRAME-RESERVE dup OPEN-VISIT-RESERVE OPEN-NAMED-RESERVE
   fr k OPEN-FRAME !  VISIT @ k OPEN-VISIT !
   path NAMED? {: named:bool :}
   named k OPEN-NAMED !
   1 OPEN-N +!
   named if PRIMS-READ then ;

\ The file the loader begins to read; one whose text a program's reader gave
\ has neither a descriptor nor a frame, and no line.
: FILE-LINES ( ^u8 -- ) {: fr:^ :}
   REJECTION:PATH$ {: path:str :}
   SOURCE-ROOT:ACTIVE-STAMP nip nip 0 >= {: disk:bool :}
   disk  path FRAMED?  or 0= if exit then
   REQUEST-AT @ path s" read" LOAD-LINE
   fr path FILE+
   s" file" [:
      path s" file" TEXT-MEMBER
      disk if DISK-MEMBERS else s" overlay" s" source" TEXT-MEMBER then
   ;] LINE ;

\ ---- uses ----------------------------------------------------------------------
\ The visit of the file the command line names that holds the token t, and where
\ t starts there; 0 0 when none does.
: USED-IN ( str -- n n ) {: t:str :}
   t HOLDER MATCH nullable
      none OF 0 0 ENDOF
      some OF {: fr:^ :}
         0 0  OPEN-N @ 0 ?do
            i OPEN-FRAME @ fr =  i OPEN-NAMED @ and if 2drop  i OPEN-VISIT @  t STR:DATA fr FILE-BYTE then
         loop ENDOF
   ;MATCH ;

\ The use at..end in the file of visit in, of the word sym that visit v declares,
\ -1 for none, at ds..de of the file path.
: USE-LINE ( n n n n n str n n -- )
   {: at:n end:n in:n sym:n v:n path:str ds:n de:n :}
   sym CHECKER-SYM-IDENTITY {: pkg:str tail:str vis:n :}
   s" use" [:
      at s" byte_start" N-MEMBER  end s" byte_end" N-MEMBER
      in VISIT-PATH$ s" in" TEXT-MEMBER  path s" file" TEXT-MEMBER
      ds s" target_start" N-MEMBER  de s" target_end" N-MEMBER
      v s" decl_visit" N-MEMBER  tail s" decl_name" TEXT-MEMBER
      pkg s" package" TEXT-MEMBER  vis VISIBILITY$ s" visibility" TEXT-MEMBER
   ;] LINE ;

\ The uses of names still held, WAIT-CELLS each: the held name, then USE-LINE's
\ numbers in order.
8 constant WAIT-CELLS
DYNAMIC-BUFFER WAITS n
variable WAIT-N

: WAIT@ ( n n -- n ) {: w:n k:n :} w WAIT-CELLS * k + WAITS @ ;

: WAIT+ ( n n n n n n n n -- )
   {: name:n at:n end:n in:n sym:n v:n ds:n de:n :}
   WAIT-N @ WAIT-CELLS * {: w:n :}
   w WAIT-CELLS + WAITS-RESERVE
   name w WAITS !  at w 1+ WAITS !  end w 2 + WAITS !  in w 3 + WAITS !
   sym w 4 + WAITS !  v w 5 + WAITS !  ds w 6 + WAITS !  de w 7 + WAITS !
   1 WAIT-N +! ;

: WAIT-LINE ( n -- ) {: w:n :}
   w 1 WAIT@  w 2 WAIT@  w 3 WAIT@  w 4 WAIT@
   w 5 WAIT@ {: v:n :}  v  v VISIT-PATH$  w 6 WAIT@  w 7 WAIT@  USE-LINE ;

: WAIT-MOVE ( n n -- ) {: from:n to:n :}
   WAIT-CELLS 0 ?do  from i WAIT@  to WAIT-CELLS * i + WAITS !  loop ;

\ Lets go of the uses that wait for held name k, writing their lines when known.
: WAITED ( n bool -- ) {: k:n known:bool :}
   0  WAIT-N @ 0 ?do
      i 0 WAIT@ k = if known if i WAIT-LINE then else i over WAIT-MOVE 1+ then
   loop
   WAIT-N ! ;

\ ---- the held names ------------------------------------------------------------
\ No STRUCTURE: `OPTION:SOME` read in a package is sought among every family, the
\ engine's own included.
DYNAMIC-BUFFER HELD-ID n                \ its dictionary record, or its symbol when it
DYNAMIC-BUFFER HELD-EFFECT n            \ has none: that one's newest effect, offset + 1
DYNAMIC-BUFFER HELD-FRAME ^u8           \ the frame of its file
DYNAMIC-BUFFER HELD-TOKEN str
DYNAMIC-BUFFER HELD-KIND str
DYNAMIC-BUFFER HELD-CLASS str
DYNAMIC-BUFFER HELD-AT n                \ its name as spelled, in HELD-TEXT, then up to
DYNAMIC-BUFFER HELD-NAME-U n            \ the next one's the signature its statement gives
variable HELD-N
variable FLOOR                          \ the names below it wait for a step outside the source read now
variable OPENED                         \ the checker's record end as the open definition's name came
DYNAMIC-BUFFER HELD-TEXT u8
variable TEXT-N
\ The token of the running step, kept while the step runs text it handed the
\ interpreter; empty between steps.
TYPED-VARIABLE STATEMENT str SCRATCH-ONLY
\ The token that opened the declaration the step closes, as `FUNCTION:` is of
\ `;FUNCTION`, or STATEMENT's own.
TYPED-VARIABLE OPENING str SCRATCH-ONLY
variable STATEMENT-SYM                  \ STATEMENT's word, an export's source

\ Whether sym, no export, is the engine's global s.
: ENGINES? ( n str -- bool ) {: sym:n s:str :}
   sym 0=  sym s CHECKER-GLOBAL-SYM? <> or if false exit then
   s BOOT:GLOBAL-WL XREF-FIND-WL MATCH nullable
      none OF false ENDOF
      some OF REC>INDEX SEAL-NDICT@ < ENDOF
   ;MATCH ;

\ Whether the running step's word is the engine's global s, under its own name or
\ an export's.
: IS? ( str -- bool ) {: s:str :}
   STATEMENT @ STR:LEN 0<> if STATEMENT-SYM @ s ENGINES? else false then ;

: TEXT+ ( str -- ) {: s:str :}
   TEXT-N @ {: at:n :}
   at s STR:LEN + 1 max HELD-TEXT-RESERVE
   s STR:DATA at HELD-TEXT s STR:LEN BYTE-COPY
   at s STR:LEN + TEXT-N ! ;

: NAME$ ( n -- str ) {: k:n :} k HELD-AT @ HELD-TEXT  k HELD-NAME-U @ >str ;

\ The signature held name k's statement gives, empty for none.
: SIG$ ( n -- str ) {: k:n :}
   k HELD-AT @ k HELD-NAME-U @ + {: at:n :}
   k 1+ HELD-N @ < if k 1+ HELD-AT @ else TEXT-N @ then {: end:n :}
   at HELD-TEXT end at - >str ;

\ Holds name k by its symbol sym from here on, as one without a record is.
: BY-SYM ( n n -- ) {: sym:n k:n :}
   sym k HELD-ID !  sym USIG-NEWEST k HELD-EFFECT ! ;

\ Lets go of the name held last.
: POP ( -- )
   -1 HELD-N +!  HELD-N @ HELD-AT @ TEXT-N !  HELD-N @ false WAITED ;

\ The effect the engine renders for sym, as a member; none when its text cannot
\ say it.
: RENDERED-MEMBER ( n -- ) {: sym:n :}
   REJECTION:TEXT-MARK RQM @ {: at:n part:n utf:n qm:n :}
   s" effect" FIELD  REJECTION:JSON-OPEN
   sym USIG-NEWEST 1- REND-RECORD-EFFECT drop
   1 DEST !  REJECTION:JSON-CLOSE
   RQM @ 0<> if at part utf REJECTION:TEXT-BACK then
   qm RQM ! ;

\ The effect as the source gives it, else as the engine renders it; none for a
\ rejected definition that gives none.
: EFFECT-MEMBER ( n n -- ) {: sym:n k:n :}
   k SIG$ {: sig:str :}
   sig STR:LEN 0 > if sig s" effect" TEXT-MEMBER exit then
   sym RECOVERY-STATE EFF-UNTOLD? 0= if sym RENDERED-MEMBER then ;

\ The line of held name k, whose symbol is sym. The effect is read from the
\ symbol, as the record's text would be: a created word's may not be laid yet,
\ and laying it here could land inside its body.
: DEFINITION-LINE ( n n -- ) {: sym:n k:n :}
   sym CHECKER-SYM-IDENTITY {: pkg:str tail:str vis:n :}
   k HELD-FRAME @ {: fr:^ :}
   s" definition" [:
      k HELD-KIND @ s" kind" TEXT-MEMBER  k HELD-CLASS @ s" class" TEXT-MEMBER
      k NAME$ s" word" TEXT-MEMBER
      fr VISIT-OF s" decl_visit" N-MEMBER
      tail s" decl_name" TEXT-MEMBER  pkg s" package" TEXT-MEMBER
      vis VISIBILITY$ s" visibility" TEXT-MEMBER
      sym k EFFECT-MEMBER
      fr FRAME-FILE$ s" file" TEXT-MEMBER
      k HELD-TOKEN @ fr SPAN-MEMBERS
   ;] LINE ;

-1 constant WRITTEN                     \ the HELD-ID of a name whose line is written

\ The symbol of held name k, 0 once its record has left its wordlist or become a
\ package's, which no DECLARED tells.
: SYM-OF ( n -- n ) {: k:n :}
   k HELD-ID @ {: id:n :}
   k HELD-EFFECT @ 0<> if id exit then
   id WRITTEN = if 0 exit then
   id XREF-REC {: rec:^ :}
   rec XREF-RETIRED?  rec XREF-WORDLIST BOOT:NAMESPACE-WL =  or if 0 else rec REC-HOME-SYM then ;

\ Whether what holds name k, a record below n or an effect, still does.
: STANDS? ( n n -- bool ) {: k:n n:n :}
   k HELD-ID @ k HELD-EFFECT @ {: id:n effect:n :}
   effect 0= if id n < exit then
   id USIG-NEWEST effect >=  id CHECKER-FIND-USIG-SYM and ;

\ Lets go of the names a throw took back, the last ones held, as record n opens
\ or would: a text's rollback takes all it made.
: CUT ( n -- ) {: n:n :}
   begin HELD-N @ 0 > while
      HELD-N @ 1- n STANDS? if exit then
      POP
   repeat ;

\ The held name whose definition is open, always the last, and true.
: OPEN-HELD ( -- n bool )
   HELD-N @ 1- {: k:n :}
   k  k 0 < if false else k HELD-EFFECT @ 0=  k HELD-ID @ ndict@ =  and then ;

\ One past the last record, that of a definition still open included.
: RECORDS-END ( -- n )
   ndict@  data-base PEND-CELL + @ 0<> if 1+ then ;

\ Writes the names held from FLOOR on that the check knows; one whose definition is
\ still open stays held.
: FLUSH ( -- )
   HELD-N @ 0= if exit then
   RECORDS-END CUT
   HELD-N @ FLOOR @ > 0= if exit then
   OPEN-HELD {: last:n open:bool :}
   open if last else HELD-N @ then FLOOR @ ?do
      i SYM-OF {: sym:n :}
      sym CHECKER-FIND-USIG-SYM {: known:bool :}
      known if sym i DEFINITION-LINE then
      i known WAITED
      WRITTEN i HELD-ID !  0 i HELD-EFFECT !
   loop
   open 0= if FLOOR @ HELD-N !  FLOOR @ HELD-AT @ TEXT-N ! then ;

\ The interpreter is at a step; one inside another step's run is part of that
\ step, which may yet take back what it made. The effects a step records for a
\ name it made, as a `does>` definer's, have the name's place, no later step's do.
: STEP-AT ( -- )
   STATEMENT @ STR:LEN 0<> if exit then
   FLUSH
   OPEN-HELD nip 0= if CHECKER-DECL-AT-OFF then ;

\ The held name that is the word sym, and whether one is.
: HELD-AS ( n -- n bool ) {: sym:n :}
   HELD-N @ begin dup 0 > while
      1-  dup SYM-OF sym = if true exit then
   repeat false ;

\ The checker bound the text s..e of the armed source to the word sym, which visit v
\ declares at ds..de, v 0 for no place and -2 less its entry for a primitive.
: USED ( n n n n n n -- ) {: s:n e:n sym:n v:n ds:n de:n :}
   REJECTION:SOURCE$ {: src:str :}
   src STR:LEN 0= if exit then           \ text the check made, now gone
   src STR:DATA s +  e s - >str USED-IN {: in:n at:n :}
   in 0= if exit then
   at e s - + {: end:n :}
   v 0 > if
      sym HELD-AS {: k:n held:bool :}
      held if k at end in sym v ds de WAIT+ exit then
      at end in sym v  v VISIT-PATH$  ds de USE-LINE exit
   then
   v 0 < if
      -2 v - {: k:n :}
      PRIM-SOURCE:ENGINE-PATH$ {: path:str fits:bool :}
      fits if at end in sym v path  k PRIM-START @  k PRIM-END @  USE-LINE then exit
   then
   sym ENGINE-ORIGIN:TARGET {: rel:str ts:n te:n name:str found:bool :}
   found if at end in sym -1  SOURCE-ROOT:ENGINE$ rel SOURCE-ROOT:JOIN  ts te USE-LINE then ;

\ ---- where and what a name is --------------------------------------------------
\ The token after t in the file of frame fr, t itself at the file's end.
: TOKEN-AFTER ( str ^u8 -- str ) {: t:str fr:^ :}
   fr FRAME-BYTES$ {: b:str :}
   b STR:LEN {: u:n :}
   t STR:DATA b STR:DATA - t STR:LEN +
   begin dup u < if dup b STR:DATA + c@ 33 < else false then while 1+ repeat {: s:n :}
   s begin dup u < if dup b STR:DATA + c@ 32 > else false then while 1+ repeat {: e:n :}
   e s = if t exit then
   b STR:DATA s + e s - >str ;

\ The token of a name its definer made from others: the statement's first
\ operand, or the statement when it read none or, as MUTUAL does, names several
\ families there. t is the token read last.
: MADE-AT ( str -- str ) {: t:str :}
   OPENING @ {: s:str :}
   s STR:DATA t STR:DATA =  s" MUTUAL" IS? or if s exit then
   s READ-IN MATCH nullable
      none OF t ENDOF
      some OF s swap TOKEN-AFTER ENDOF
   ;MATCH ;

\ The file's token the record name tail stands at, t the token it was declared
\ at: the one that spells it, the one that ran the text it is in, or MADE-AT's.
: NAME-AT ( str str -- str ) {: tail:str t:str :}
   t REJECTION:FILE-TOKEN$ {: f:str :}
   f tail HOLDS? if f exit then
   tail READ-IN MATCH nullable
      none OF ENDOF
      some OF FRAME-BYTES$ STR:DATA  tail STR:DATA tail STR:LEN +  TOKEN-BEFORE exit ENDOF
   ;MATCH
   f STR:DATA t STR:DATA <> if f exit then
   f MADE-AT ;

\ The sum variant whose constructor the definition s is, and true.
: VARIANT-OF ( str -- n bool )
   CHECKER-RECORD-SYM? dup 0= if false exit then
   SUMV-FROM-CTOR-SYM 0= if false exit then
   dup SUMV-FAM@ TFAM-PRODUCT? 0= ;

\ A SUMTYPE's variant names stay listed in order until the next declaration;
\ another declaration keeps none of its variants' tokens.
: VARIANT-AT ( n str -- str ) {: vid:n at:str :}
   s" SUMTYPE" IS? 0= if at exit then
   vid vid SUMV-FAM@ TFAM-VAR-START@ - {: k:n :}
   k TDECL-SEEN-NAME @ k TDECL-SEEN-LEN @ >str TDECL-PLACED-TOK ;

\ Whether a child of the CHILD-ABI shape answers its storage's address.
: STORES? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:STORED =  shape CHILD-ABI:BUFFER =  or
   shape CHILD-ABI:DYNAMIC = or  shape CHILD-ABI:DEFERRED = or
   shape CHILD-ABI:WORK = or  shape CHILD-ABI:WORKS = or
   shape CHILD-ABI:USER = or  shape CHILD-ABI:USERS = or ;

\ A structure's size is a created word that answers a number.
: CLASS$ ( n -- str ) {: kind:n :}
   kind DKIND:MASK and {: dk:n :}
   dk DKIND:VAL =  STEP-SYM @ CHECKER-SYM-SOURCE s" BEGIN-STRUCTURE" ENGINES? or if s" constant" exit then
   dk DKIND:ADDR = if s" storage" exit then
   s" word" ;

\ The token of the statement that declares the name at at: the keyword before it
\ when no step runs, `VARIANT` for a SUMTYPE's, the opener's when the name was
\ read before this step, else the step's own.
: KIND$ ( ^u8 str -- str ) {: fr:^ at:str :}
   STATEMENT @ {: s:str :}
   s STR:LEN 0= if fr FRAME-BYTES$ STR:DATA at STR:DATA TOKEN-BEFORE exit then
   s" SUMTYPE" IS? if s" VARIANT" exit then
   at STR:DATA PTR>N  s STR:DATA PTR>N  < if OPENING @ else s then ;

\ The effects recorded from here on are those of the name spelled w, declared at
\ the file token at; one in text that is no file's has no place.
DYNAMIC-BUFFER PLACED-NAME u8
: PLACED ( str str -- ) {: w:str at:str :}
   at READ-IN MATCH nullable
      none OF CHECKER-DECL-AT-OFF ENDOF
      some OF {: fr:^ :}
         w STR:LEN 1 max PLACED-NAME-RESERVE
         w STR:DATA 0 PLACED-NAME w STR:LEN BYTE-COPY
         at STR:DATA fr FILE-BYTE {: b:n :}
         0 PLACED-NAME w STR:LEN >str  fr VISIT-OF  b  b at STR:LEN +  CHECKER-DECL-AT! ENDOF
   ;MATCH ;

\ Holds the name spelled w that record id declares, or its symbol id when by-sym,
\ at the file token at; text that is no file's declares none.
: HOLD ( n bool str str str -- ) {: id:n by-sym:bool w:str at:str class:str :}
   at READ-IN MATCH nullable
      none OF ENDOF
      some OF {: fr:^ :}
         HELD-N @ {: k:n :}
         k 1+ dup HELD-ID-RESERVE dup HELD-EFFECT-RESERVE dup HELD-FRAME-RESERVE
         dup HELD-TOKEN-RESERVE dup HELD-KIND-RESERVE dup HELD-CLASS-RESERVE
         dup HELD-AT-RESERVE HELD-NAME-U-RESERVE
         by-sym if id k BY-SYM else id k HELD-ID !  0 k HELD-EFFECT ! then
         fr k HELD-FRAME !  at k HELD-TOKEN !  class k HELD-CLASS !
         fr at KIND$ k HELD-KIND !
         TEXT-N @ k HELD-AT !  w STR:LEN k HELD-NAME-U !  w TEXT+
         1 HELD-N +! ENDOF
   ;MATCH ;

\ Record ix opens: those held at or above it are gone.
: RECORD-OPENS ( n -- ) CUT STEP-AT ;

\ ---- what the check and the interpreter tell -----------------------------------
\ The facts go to the descriptor fd from here on.
: FACTS-TO ( n -- )
   OUT !  [: LOADER-ACT ;] OBSERVE ;

\ The command line names the file the load resolves to path.
: OPERAND+ ( str -- ) {: path:str :}
   OPERANDS-U @ {: at:n :}
   at path STR:LEN + {: end:n :}
   end 1+ OPERANDS-RESERVE
   path STR:DATA at OPERANDS path STR:LEN BYTE-COPY
   0 end OPERANDS c!
   end 1+ OPERANDS-U ! ;

\ Runs q, the check's load, with the uses it binds written when facts are.
: WITH-USES ( [ -- ] -- ) {: q :}
   OUT @ 0= if q execute else [: USED ;] q CHECKER-WITH-USES then ;

\ The interpreter begins to read a source; own: the program's own text. Answers
\ what SOURCE-OUT puts back as it ends. The step that reads it may yet take back
\ the names it made before, never a name of a file it read.
: SOURCE-IN ( bool -- n n str ) {: own:bool :}
   OPEN-N @ FLOOR @ STATEMENT @ {: files:n floor:n said:str :}
   own 0= if RECORDS-END CUT then
   own OUT @ 0<> and if
      HELD-N @ FLOOR !  s" " STATEMENT !
      REJECTION:PATH$ STR:LEN 0<> if
         LOADER @ MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF SRCLOC:REC-TOP LINK@ ENDOF
         ;MATCH MATCH nullable none OF ENDOF some OF FILE-LINES ENDOF ;MATCH
      then
   then
   files floor said ;

\ None of the words IS? asks about loads a file, so the step this one ran in, if
\ any, is none of them.
: SOURCE-OUT ( n n str bool -- ) {: files:n floor:n said:str own:bool :}
   own 0= if exit then
   FLUSH  floor FLOOR !
   files OPEN-N !  said STATEMENT !  said OPENING !  0 STATEMENT-SYM ! ;

\ The step of the token t runs; answers what STEP-OUT puts back after it.
: STEP-IN ( str -- str ) {: t:str :}
   STATEMENT @ {: said:str :}
   said STR:LEN 0= if
      t STATEMENT !  STEP-SYM @ CHECKER-SYM-SOURCE STATEMENT-SYM !
      t CLOSER @ STR:=CI if SOURCE-ROOT:OPENER$ else t then OPENING !
   then
   said ;

: STEP-OUT ( str -- ) STATEMENT !  STEP-AT ;

\ The step of the token t, which runs or ticks the word it names, a rejected one
\ included: it uses the word, and a `names:` word run right after a string
\ literal the word the literal names.
: STEP-USED ( str -- ) {: t:str :}
   OUT @ 0= if exit then
   t CHECKER-FIND-QUIET-SYM {: bound:n :}
   bound 0= if t TOP-REJECTED else bound then {: sym:n :}
   sym t NAV-USE-NOW
   sym CTL-FLAGS-SYM CTL-NAMES and 0= if exit then
   JUST-READ$ {: s:str :}
   s STR:LEN 0<> if s CHECKER-NAMED-USE then ;

\ Record ix opens for the name spelled w, its tail in the record s, at the token
\ t, of this DKIND.
: DECLARED ( n str str str n -- ) {: ix:n w:str s:str t:str kind:n :}
   OUT @ 0= if exit then
   ix RECORD-OPENS  UEND @ OPENED !
   s t NAME-AT {: at:str :}
   w VARIANT-OF if {: vid:n :}
      vid at VARIANT-AT {: name:str :}
      w name PLACED  ix false  vid SUMV-NAME$  name  s" constructor" HOLD
   else drop
      w at PLACED  ix false  w  at  kind CLASS$  HOLD
   then ;

\ The open definition has the signature sig.
: SIGNED ( str -- ) {: sig:str :}
   OPEN-HELD nip if sig STR:TRIM TEXT+ then ;

\ The open definition is a child of this CHILD-ABI shape.
: CHILD-MADE ( n -- )
   STORES? 0= if exit then
   OPEN-HELD if s" storage" swap HELD-CLASS ! else drop then ;

\ The definition open now is rejected. Its symbol stands in place of its dictionary
\ record when the checker recorded it, as text after it may use it.
: WITHDRAWN ( -- )
   CHECKER-DECL-AT-OFF
   OPEN-HELD 0= if drop exit then {: k:n :}
   k NAME$ CHECKER-RECORD-SYM? {: sym:n :}
   sym 0= if POP exit then
   sym USIG-NEWEST OPENED @ > if sym k BY-SYM else POP then ;

\ `EXPORT` is about to publish the word its operand t names.
: EXPORTS ( str -- ) {: t:str :}
   OUT @ 0= if exit then
   t  t REJECTION:FILE-TOKEN$  PLACED ;

\ `EXPORT` published the word its operand t names, under tail in this section, in
\ record ix, or in none, ix the next one's, for a word this check rejected.
: EXPORTED ( n str str -- ) {: ix:n t:str tail:str :}
   OUT @ 0= if exit then
   ix RECORD-OPENS
   ix ndict@ < {: recorded:bool :}
   recorded if ix else tail CHECKER-RECORD-SYM? then  recorded 0=
   t  t REJECTION:FILE-TOKEN$  s" export" HOLD
   CHECKER-DECL-AT-OFF ;

;package
