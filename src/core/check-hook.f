\ check-hook.f - the checks the compiler calls: CHECK:DEFINITION on each
\ definition's source, IMMEDIATE-CHECK before an immediate word inside one, the
\ facts text each record takes, FACTS-MISREADS, the read-back of those texts
\ on demand, and FILE-END, the cut of a loaded file's working set once its
\ words' texts are written.

package CHECK
EXPORT TFAM:MEMBER-SYM!
EXPORT TFAM:READ-PENDING
EXPORT TFAM:TFAM-ARITY@
EXPORT TFAM:TFAM-CHILD-ROWS
EXPORT TFAM:TFAM-DECL-PARAM-COUNT
EXPORT TFAM:TFAM-EXACT-RESOLVE
EXPORT TFAM:TFAM-PARSE-RESOLVE
EXPORT TFAM:TFAM-REQUIRE-CK
EXPORT TFAM:TFAM-STORED-ROWS
EXPORT TFAM:TFQ-SPLIT?

private

EXPORT CHECKER-PREFLIGHT:WITH-TARGET
EXPORT SCHEMA-REG:EFFECT-IN
EXPORT SCHEMA-REG:EFFECT-OUT
EXPORT SCHEMA-REG:EMPTY-EFFECT
EXPORT SCHEMA-REG:FRESH-PARAM
EXPORT SCHEMA-REG:SCHEMA-A@
EXPORT SCHEMA-REG:SCHEMA-APP
EXPORT SCHEMA-REG:SCHEMA-APP?
EXPORT SCHEMA-REG:SCHEMA-B@
EXPORT SCHEMA-REG:SCHEMA-C@
EXPORT SCHEMA-REG:SCHEMA-CON
EXPORT SCHEMA-REG:SCHEMA-NODE-OK?
EXPORT SCHEMA-REG:SCHEMA-PARAM
EXPORT SCHEMA-REG:SCHEMA-PARAM?
EXPORT SCHEMA-REG:SCHEMA-PTR
EXPORT SCHEMA-REG:SCHEMA-PTR?
EXPORT SCHEMA-REG:SCHEMA-QUOT
EXPORT SCHEMA-REG:SCHEMA-QUOT-DIN@
EXPORT SCHEMA-REG:SCHEMA-QUOT-DOUT@
EXPORT SCHEMA-REG:SCHEMA-QUOT-FACTS@
EXPORT SCHEMA-REG:SCHEMA-QUOT-HASR@
EXPORT SCHEMA-REG:SCHEMA-QUOT-RIN@
EXPORT SCHEMA-REG:SCHEMA-QUOT-ROUT@
EXPORT SCHEMA-REG:SCHEMA-QUOT?
EXPORT SCHEMA-REG:SCHEMA-ROOT+
EXPORT SCHEMA-REG:SCHEMA-ROOT-N@
EXPORT SCHEMA-REG:SCHEMA-ROOT@
EXPORT SCHEMA-REG:SCHEMA-ROW
EXPORT SCHEMA-REG:SCHEMA-ROW-LENT
EXPORT SCHEMA-REG:SCHEMA-ROW-LENT@
EXPORT SCHEMA-REG:SCHEMA-ROW-COUNT@
EXPORT SCHEMA-REG:SCHEMA-ROW-START@
EXPORT SCHEMA-REG:SCHEMA-ROW?
EXPORT SCHEMA-REG:TRANSIENT-OFF
EXPORT SCHEMA-REG:TRANSIENT-ON
EXPORT TYPE-DECL:READ-TYPE

\ ---- a duplicate only the checker sees ----------------------------------------
\ A declaration replay publishes a checked effect but defines no word, so the
\ engine's duplicate wall passes a later definition; the hook rejects it first.

BODY-TEXT:BASE-CELL RESERVED-PTR-U8-CELL BODY-BASE

\ Arms the source map from the capture's runs when a u is the pending
\ definition's text and its name lies in file text; answers whether it did.
: RUNS-ARM ( str -- bool )
   {: s:str :}
   REJECTION:SOURCE$ STR:LEN 0 <> if RES-FALSE exit then
   REJECTION:FILE-BUFFER? 0= if RES-FALSE exit then
   data-base PEND-CELL + @ 0= if RES-FALSE exit then
   BODY-BASE @ {: base:^ :}
   base NULL-PTR = if RES-FALSE exit then
   s STR:DATA base - 0 <> if RES-FALSE exit then
   data-base BODY-TEXT:COUNT-CELL + @ {: runs:n :}
   runs 0 <= if RES-FALSE exit then
   SRC-NAME @ {: nm:^ :}
   REJECTION:INPUT$ {: in:str :}
   in STR:DATA in STR:LEN + {: e:^ :}
   nm in STR:DATA - 0 <  e nm - 0 <= or if RES-FALSE exit then
   nm  e nm - >str  1 1  nm REJECTION:OWNED$ STR:DATA -  REJECTION:SOURCE!
   s  base data-base BODY-TEXT:CAP-CELL + @ + CELL-VIEW  runs  REJECTION:MAP!
   nm in STR:DATA - REJECTION:MAP-BIAS!
   RES-TRUE ;

\ Gives the checker the token that closes the text a u, which the text does
\ not hold (REJECTION:CLOSER!), so a structure still open there is rejected at
\ it as the load rejects it. Only text of the pending definition's body text is
\ closed: text that ends where the body text ends closes at the `;` the engine
\ read last; text that ends sooner is a definer's head, closed by the `does>`
\ just past it, placed in the armed source by the runs, else in the body text.
: CLOSER-ARM ( str -- )
   {: s:str :}
   REJECTION:CLOSER-OFF
   data-base PEND-CELL + @ 0= if exit then
   BODY-BASE @ {: base:^ :}
   base NULL-PTR = if exit then
   s STR:DATA base - {: x:n :}
   data-base BODYLEN-CELL + @ {: len:n :}
   x 0 <  x s STR:LEN + len > or if exit then
   x s STR:LEN + len = if SRCLOC:TOKEN$ >str s STR:DATA REJECTION:CLOSER! exit then
   REJECTION:SOURCE$ STR:LEN 0= if s STR:DATA s STR:LEN + 5 >str s STR:DATA REJECTION:CLOSER! exit then
   s STR:DATA s STR:LEN + REJECTION:>SOURCE 0= if drop exit then {: off:n :}
   off 0 <  off 5 + REJECTION:SOURCE$ STR:LEN > or if exit then
   REJECTION:SOURCE$ STR:DATA off + 5 >str s STR:DATA REJECTION:CLOSER! ;

\ RUNS-ARM, then CLOSER-ARM whatever RUNS-ARM answered.
: BODY-ARM ( str -- bool )
   {: s:str :}
   s RUNS-ARM  s CLOSER-ARM ;

\ The cleanup that takes back what BODY-ARM or RUNS-ARM armed, and the closer.
: DISARMER ( bool -- [ -- ] )
   if [: REJECTION:SOURCE-OFF ;] else [: REJECTION:CLOSER-OFF ;] then ;

\ Runs Q, a check in the pending definition's text whose capture starts with S,
\ with that source armed when a uses scope runs: a use is placed in it.
: USES-PLACED ( R str [ R -- S ] -- S )
   {: s:str q :}
   ON-USE @ 0= if q execute exit then
   q s RUNS-ARM DISARMER finally ;

TCSIG-A-CELL RESERVED-PTR-U8-CELL CREATED-SIG

\ The verdict on the pending definition's text S, read so far, or on its does>
\ clause alone, CUT bytes after its start, once the text is read into one.
: PREFIX-CHECK ( str -- n )
   {: s:str :}
   data-base DOESB-CELL + @ {: cut:n :}
   cut 0= if s CHECK-TEXT! exit then
   s STR:DATA cut +  s STR:LEN cut - >str
   CREATED-SIG @  data-base TCSIG-U-CELL + @ >str
   s FIRST-TOKEN CHECKER-SOURCE-DOES! drop ;

\ An immediate word met inside a definition, before it runs: one the checker
\ has no model for is rejected unless it parses nothing.
: IMMEDIATE-CHECK ( str str bool -- )
   drop
   {: bs:str ts:str :}
   ts NAME-IMM-READS 0 >= if exit then
   [: ts [: bs PREFIX-CHECK ;] WITH-TARGET ;]  bs RUNS-ARM DISARMER
   finally 0 <> if
      s" checker: preflight did not reject unmodeled immediate" EXIT-STATUS:INTERNAL die
   then
   EXIT-STATUS:REJECTED throw ;


\ Appends sym's tags at TEXT-LEN, after the effect text TEXT holds.
: FACTS-TAGS ( n -- )
   {: sym:n :}
   sym PDECL-FIND {: cnt:n t:str kept:bool :}
   sym CTL-WORD-SYM  sym DFER-FIND-SYM if CHECKER-OWNER-ABI:BINDING-DEFER or then
   REND-CTL drop
   sym NORET-NONZERO@ REND-NONZERO drop
   sym NORET-PASS@ REND-PASSES drop
   sym NORET-READS@ REND-READS drop
   sym PRIM-FIRST-IDX {: prim:n :}
   prim 0 <> if prim 1 - PE-FLAGS@ else 0 then REND-PE drop
   kept if cnt else -1 then t REND-PARSES drop
   sym NORET-CREATES@ REND-CREATES drop ;


\ Ends the process with the sentence TEXT holds from byte t on: a
\ facts text the checker cannot keep is an engine defect.
: TEXT-DIE ( n -- ) {: t:n :}
   TEXT t +  TEXT-LEN @ t - >str  EXIT-STATUS:INTERNAL die ;

\ Dies naming na nu, a u saying what is wrong with the facts text written for
\ it, which TEXT holds. The sentence goes after that text in TEXT,
\ which may move as it grows, so the text is copied by offset.
: FACTS-DIE ( str str -- )
   {: ns:str s:str :}
   TEXT-LEN @ {: t:n :}
   1 DEST !
   s" the facts text written for `" REJECTION:EMIT-STR
   ns REJECTION:EMIT-STR  s" ` " REJECTION:EMIT-STR
   s REJECTION:EMIT-STR  s" : " REJECTION:EMIT-STR
   t 0 ?do TEXT i + c@ REJECTION:EMIT1 loop
   t TEXT-DIE ;

\ Dies naming na nu: its amended effect has no record, or no facts text that
\ says it.
: AMENDED-DIE ( str -- )
   {: ns:str :}
   0 TEXT-LEN !  1 DEST !
   s" no facts text says the amended effect of `" REJECTION:EMIT-STR
   ns REJECTION:EMIT-STR  96 REJECTION:EMIT1
   0 TEXT-DIE ;

\ Only a record this check published, at or above MARK and still active, is
\ asked: a duplicate or an unrecorded effect publishes none.
: CHECK-FACTS ( str n -- )
   {: ns:str mark:n :}
   ns CHECKER-RECORD-SYM? {: sym:n :}
   sym 0= if exit then
   sym USIG-NEWEST {: rec1:n :}
   rec1 0= if exit then
   rec1 1 - mark < if exit then
   rec1 1 - E-PTR ER.ACTIVE @ EFF-ACTIVE <> if exit then
   sym FACTS-SAID? if
      CK-LIVE-PEND? 0= if exit then
      DOES-HELD @ 0 <> if exit then
      sym FACTS-TAGS
      RQM @ 0= if TEXT TEXT-LEN @ >str ndict@ FACTS! exit then
   then
   NMB NMU @ >str  s" cannot say its effect" FACTS-DIE ;


\ Whether sym's newest effect has a facts text that says it, left in TEXT.
: FACTS-TEXT? ( n -- bool )
   {: sym:n :}
   sym 0= if RES-FALSE exit then
   sym USIG-NEWEST {: rec1:n :}
   rec1 0= if RES-FALSE exit then
   rec1 1 - E-PTR ER.ACTIVE @ EFF-ACTIVE <> if RES-FALSE exit then
   sym FACTS-SAID? 0= if RES-FALSE exit then
   sym FACTS-TAGS
   RQM @ 0= ;

\ The facts text of a does> definer whose record ix is appended: it rejects
\ nothing and marks only ix's own symbol, never a name's.
: DOES-PUBLISHED ( n -- )
   {: ix:n :}
   ix REC-AT REC-HOME-SYM {: sym:n :}
   sym FACTS-TEXT? 0= if exit then
   TEXT TEXT-LEN @ >str ix FACTS!
   sym NORET-CREATES@ {: made:n :}
   made 0= if exit then
   0 TEXT-LEN !  made 1 - REND-MADE
   RQM @ 0 <> if drop exit then
   LAY-FACTS ;

\ Created effect made's facts text, made its offset+1, in TEXT; false when a
\ text cannot say it.
: MADE-TEXT ( n -- str bool )
   {: made:n :}
   0 TEXT-LEN !  made 1 - REND-MADE  RQM @ 0= ;

\ The checker's registrars the fields held; each entry calls its token.
variable RAW-REG
variable DECL-REG
variable DEFCAST-REG
variable TRUST-REG
CAST: REG-XT ( n -- [ str str -- ] )
CAST: TRUST-XT ( n -- [ str str -- bool ] )


\ A created word or constant takes its facts text through FIND-FACTS!, or 0 when
\ none says its effect.
: CREATED-FACTS ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> CHK-CAND @ 0 <> or if exit then
   data-base LASTC-CELL + 0 ptr-field @ {: rec:^ :}
   rec NULL-PTR = if exit then
   rec REC>INDEX {: ix:n :}
   ix 0 < if exit then
   LASTC-LINK-SYM FACTS-TEXT? if
      TEXT TEXT-LEN @ >str
   else s" " then
   ix FIND-FACTS! ;

\ The raw registrar's field entry.
: RAW-DECLARED ( str str -- )
   {: ns:str ss:str :}
   ns ss RAW-REG @ REG-XT execute
   CREATED-FACTS ;


\ The pending record's facts once a registrar recorded the live window for this
\ name; an unsaid text stores 0, so no earlier registrar's text stays.
: PENDING-FACTS ( str -- )
   {: s:str :}
   CK-LIVE-PEND? 0= if exit then
   CK-CLOSED-OPEN @ 0= if exit then
   DOES-HELD @ 0 <> if exit then
   CK-CLOSED-SYM @ CK-CLOSED-IX @ CK-CLOSED-OFF@ CK-PEND-SYM {: sym:n :}
   sym 0= if exit then
   s CHECKER-RECORD-SYM? sym <> if exit then
   sym FACTS-TEXT? if TEXT TEXT-LEN @ >str CK-CLOSED-IX @ FACTS!
   else s" " CK-CLOSED-IX @ FIND-FACTS! then ;

\ Declares a TRUSTED: definition's NAME SIG as DECLARED does and answers
\ whether the checker rejected it.
: TRUST-DECLARED ( str str -- bool )
   {: ns:str ss:str :}
   ns ss TRUST-REG @ TRUST-XT execute {: rejected:bool :}
   ns PENDING-FACTS
   rejected ;

\ The shapes whose child answers or takes `^t` for its declared type t.
: STORED-SHAPE? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:STORED =  shape CHILD-ABI:BUFFER = or
   shape CHILD-ABI:DEFERRED = or
   shape CHILD-ABI:DYNAMIC = or  shape CHILD-ABI:WORK = or
   shape CHILD-ABI:WORKS = or  shape CHILD-ABI:HEAP-NEW = or
   shape CHILD-ABI:HEAP-RELEASE = or  shape CHILD-ABI:ARENA-NEW = or
   shape CHILD-ABI:ARENA-DISPOSE = or  shape CHILD-ABI:USER = or
   shape CHILD-ABI:USERS = or ;

\ A rejected type is reported, naming the child, before the throw. A NODE other
\ than 0 is the type, which TYPE does not spell.
: STORED-ROWS ( str str n n -- n n )
   {: ns:str ts:str shape:n node:n :}
   node 0 <> if node LBUF:NODE-STORAGE-TERM else ts CHECKER-STORAGE-TERM then
   0= if
      drop
      node 0 <> if ns LBUF:NODE-TYPE-REJECT else ns ts CHECKER-STORAGE-TYPE-REJECT then
      EXIT-STATUS:REJECTED throw
   then
   shape swap TFAM-STORED-ROWS ;

\ Type t's bytes in storage: whole cells only when WHOLE, else as DYNAMIC
\ admits, which takes `u8`, `char`, `u16` and `u32` too.
: TYPE-BYTES ( str bool -- n bool )
   {: ts:str whole:bool :}
   whole 0= if ts CHECKER-DYNAMIC-INFO exit then
   ts CHECKER-STORAGE-INFO {: w:n ok:bool :}
   w CELL * ok ;

\ A storage declaration's name, stored type and that type's bytes; 0 bytes
\ when it keeps a rejection of a missing name, a name it cannot take or the type.
: DECL-LINE ( str bool -- str str n )
   {: ds:str whole:bool :}
   LBUF:STORAGE-LINE-TOKEN {: ns:str :}
   ns STR:LEN 0= if ds CHECKER-STORAGE-NAME-REJECT ns ns 0 exit then
   ds ns REJECTION:NOT-A-NAME
   LBUF:STORAGE-PARSE-TYPE {: ts:str :}
   ns ns LBUF:LBUF-NAME-OK? 0= if ns ts 0 exit then
   ts whole TYPE-BYTES 0= if
      drop ns ts CHECKER-STORAGE-TYPE-REJECT ns ts 0 exit
   then {: bytes:n :}
   ns ts bytes ;

\ The declaration registrars' field entries: each runs its registrar, then lays
\ the declared name's facts.
: DECLARED ( str str -- )
   {: ns:str ss:str :}
   ns ss DECL-REG @ REG-XT execute  ns PENDING-FACTS ;

\ Registers the effect of the pending child word NAME of SHAPE, PARAM and
\ stored TYPE, records NAME as the generic member SHAPE PARAM names if any, lays
\ its facts, and answers its body value and effect handle.
\ TYPE is read only for the shapes that answer `^t`, and not for a STORED
\ child whose PARAM is its type's node.
: CHILD ( str n n str -- n n )
   {: ns:str shape:n param:n ts:str :}
   shape STORED-SHAPE? if
      ns ts shape
      shape CHILD-ABI:STORED = if param else 0 then STORED-ROWS 0
   else shape param TFAM-CHILD-ROWS then {: din:n dout:n val:n :}
   ns din dout  shape CHILD-ABI:VARIANT =  CHECKER-CHILD-ROWS {: h:n :}
   shape param  CHECKER-REC-SYM @  MEMBER-SYM!
   ns PENDING-FACTS
   val h ;

\ The line of a definer whose element may be a `u8`, `u16` or `u32`.
: STORAGE-LINE ( str -- str str n ) RES-FALSE DECL-LINE ;

\ The line of a definer whose element is whole cells.
: CELL-LINE ( str -- str str n ) RES-TRUE DECL-LINE ;

: DEFINER-AT ( str -- )
   REJECTION:AT  s" the definer was reading here" REJECTION:EMIT-STR ;

\ Places the rejection at the token read last, the definer's own or
\ one it parsed.
: DEFINER-PLACE ( -- ) SRCLOC:TOKEN$ >str DEFINER-AT ;

\ A type: a live node, never an effect side's row. A node ends with the file
\ that made it.
: TYPE-ARG ( n -- n ) {: node:n :}
   node SCHEMA-NODE-OK? if node SCHEMA-ROW? 0= if node exit then then
   s" E-NOT-TYPE" REJECTION:OPEN
   s" a definer was given a value that is no type" REJECTION:EMIT-STR
   DEFINER-PLACE
   REJECTION:HELP
   s" pass a type EFFECT:N, EFFECT:NAMED, EFFECT:READ-TYPE or EFFECT:PTR made in this file: a type ends with the file that built it"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: UNKNOWN-HELP$ ( -- str )
   s" name n, bool, r or a family the package running the definer can name" ;

\ An effect; any other type is rejected.
: EFFECT-ARG ( n -- n ) {: node:n :}
   node TYPE-ARG SCHEMA-QUOT? if node exit then
   s" E-NOT-EFFECT" REJECTION:OPEN
   s" EFFECT:IN or EFFECT:OUT was given a type that is no effect"
   REJECTION:EMIT-STR
   DEFINER-PLACE
   REJECTION:HELP
   s" pass the effect EFFECT:EMPTY made, or one EFFECT:IN or EFFECT:OUT answered"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: FAMILY-NODE ( n -- n ) {: fam:n :}
   fam TFAM-ARITY@ {: k:n :}
   SCHEMA-ROOT-N@ {: start:n :}
   k 0 ?do FRESH-PARAM SCHEMA-ROOT+ drop loop
   fam start k SCHEMA-APP ;

\ TYPE-OP's operands are cells: a spelling arrives as its address.
CAST: >BYTES ( n -- ^u8 )

\ A built-in type's con code as a signature reads its spelling, else 0.
: BUILT-IN ( n n -- n ) {: a:n u:n :}
   u 1 = if
      a >BYTES c@ {: c:n :}
      c 110 = if CC-N exit then
      c 102 = if CC-BOOL exit then
      c 114 = if CC-R exit then
   then
   a >BYTES u >str CON-OF ;

\ EFFECT:NAMED's family tail a u is public in more than one used package.
: NAMED-AMBIG ( str -- ) {: s:str :}
   s" E-USING-AMBIGUOUS" REJECTION:OPEN
   s" EFFECT:NAMED found type family '" REJECTION:EMIT-STR
   s REJECTION:EMIT-STR
   s" ' public in more than one used package" REJECTION:EMIT-STR
   DEFINER-PLACE
   s SGBAD-AMBIG-HELP
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The type a spelling names: a built-in type's con code and 0, else 0 and the
\ family; one that names neither is rejected.
: NAMED-FAMILY ( n n -- n n )
   {: a:n u:n :}
   a u BUILT-IN dup 0 <> if 0 exit then drop
   a >BYTES u >str {: s:str :}
   SGBAD-CLEAR
   s TFQ-SPLIT? {: qual:bool :}
   TFAM-ACTIVE-PKG$ s
   qual if TFAM-EXACT-RESOLVE else TFAM-PARSE-RESOLVE then
   if {: id:n :}
      qual if s id TFAM-REQUIRE-CK then
      0 id exit
   then
   drop
   SGBAD-AMBIG? if a >BYTES u >str NAMED-AMBIG then
   s" E-UNKNOWN-SIGNATURE-TYPE" REJECTION:OPEN
   s" EFFECT:NAMED found no type named '" REJECTION:EMIT-STR
   a >BYTES u >str REJECTION:EMIT-STR  s" '" REJECTION:EMIT-STR
   DEFINER-PLACE
   REJECTION:HELP  UNKNOWN-HELP$ REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A rejected READ of the type xa xu, naming the token, or the type when the
\ reason names none; why is the STG- reason no stored form holds it, else 0.
: TEXT-TYPE-REJECT ( str str n n str -- )
   {: ts:str ws:str code:n why:n xs:str :}
   ts STR:LEN 0= if xs else ts then {: ns:str :}
   code TYPE-DECL:E-TDECL-PAYLOAD = {: unknown:bool :}
   code E-USING-AMBIGUOUS = {: ambig:bool :}
   ambig if s" E-USING-AMBIGUOUS" else
   unknown if s" E-UNKNOWN-SIGNATURE-TYPE" else s" E-BAD-SIGNATURE" then then
   REJECTION:OPEN
   ws REJECTION:EMIT-STR  s"  '" REJECTION:EMIT-STR
   ns REJECTION:EMIT-STR  s" '" REJECTION:EMIT-STR
   ns STR:LEN xs STR:LEN <> if
      s"  in the type '" REJECTION:EMIT-STR  xs REJECTION:EMIT-STR
      s" '" REJECTION:EMIT-STR
   then
   DEFINER-PLACE
   ambig if ns SGBAD-AMBIG-HELP else
      REJECTION:HELP
      why STG-UNSTORABLE-TYPE = if
         s" write a closed, copyable type, such as n or ^u8"
      else unknown if s" declare a type of that name, or correct its spelling"
      else s" write the type as a signature writes it" then then
      REJECTION:EMIT-STR
   then
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects a type variable's or region's letter in a type EFFECT:READ-TYPE was
\ given, placed at the token the engine read last, which ran the definer.
: TEXT-LETTER-REJECT ( str str -- ) {: ls:str xs:str :}
   s" E-BAD-SIGNATURE" REJECTION:OPEN
   s" the type '" REJECTION:EMIT-STR
   xs REJECTION:EMIT-STR  s" ' has the letter '" REJECTION:EMIT-STR
   ls REJECTION:EMIT-STR  s" ', which names no type" REJECTION:EMIT-STR
   DEFINER-PLACE
   REJECTION:HELP
   s" a built definition's types are concrete: " REJECTION:EMIT-STR
   s" write one such as n or ^u8 in place of '" REJECTION:EMIT-STR
   ls REJECTION:EMIT-STR  s" '" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: TEXT-TYPE ( n n -- n ) {: a:n u:n :}
   a >BYTES u >str [: a >BYTES u >str TEXT-TYPE-REJECT ;]
   [: a >BYTES u >str TEXT-LETTER-REJECT ;] READ-TYPE ;

: TYPE-NODE ( n n n -- n ) {: code:n a:n b:n :}
   code TYPE-OP-ABI:INT = if CC-N SCHEMA-CON exit then
   code TYPE-OP-ABI:NAMED = if
      a 0 <> if a SCHEMA-CON exit then
      b FAMILY-NODE exit
   then
   code TYPE-OP-ABI:PTR = if a TYPE-ARG SCHEMA-PTR exit then
   code TYPE-OP-ABI:EFFECT = if EMPTY-EFFECT exit then
   code TYPE-OP-ABI:IN = if a EFFECT-ARG b TYPE-ARG EFFECT-IN exit then
   code TYPE-OP-ABI:OUT = if a EFFECT-ARG b TYPE-ARG EFFECT-OUT exit then
   code TYPE-OP-ABI:READ = if a b TEXT-TYPE exit then
   s" E-TYPE-OP" REJECTION:OPEN
   s" the checker has no type operation " REJECTION:EMIT-STR
   code REJECTION:EMIT-N
   DEFINER-PLACE
   REJECTION:HELP
   s" this engine is older than the tree it loads: " REJECTION:EMIT-STR
   s\" build the engine in stages (docs/bootstrap.md \"Staged hosts\")"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The transient schema node a TYPE-OP-ABI code makes of a and b, else rejected.
\ NAMED's lookup, and the type entries READ's lookups would read, come first:
\ the transient region would drop an entry a lookup reads.
: TYPE-OP ( n n n -- n )
   {: code:n a:n b:n :}
   code TYPE-OP-ABI:NAMED = if a b NAMED-FAMILY else a b then {: x:n y:n :}
   code TYPE-OP-ABI:READ = if READ-PENDING then
   TRANSIENT-ON
   [: code x y TYPE-NODE ;] [: TRANSIENT-OFF ;] finally ;

\ Whether node is an effect a definition can take: a live quotation node with
\ no return clause.
: EFFECT? ( n -- bool ) {: node:n :}
   node SCHEMA-NODE-OK? 0= if RES-FALSE exit then
   node SCHEMA-ROW? if RES-FALSE exit then
   node SCHEMA-QUOT? 0= if RES-FALSE exit then
   node SCHEMA-QUOT-HASR@ 0= ;

\ EFFECT-DENSE's map: the raw index of each parameter it numbered, at that
\ parameter's dense index, and how many it met.
create DENSE-RAW TFAM-DECL-PARAM-COUNT cells allot
variable DENSE-N

\ The dense index of raw parameter index RAW, the next one when RAW is new.
\ Past the map's entries a new parameter is counted, not kept.
: DENSE-INDEX ( n -- n ) {: raw:n :}
   DENSE-N @ TFAM-DECL-PARAM-COUNT min 0 ?do
      i cells DENSE-RAW + @ raw = if i unloop exit then
   loop
   DENSE-N @ TFAM-DECL-PARAM-COUNT < if
      raw DENSE-N @ cells DENSE-RAW + !
   then
   DENSE-N @  1 DENSE-N +! ;

\ The run of schema roots an application's arguments or a row's elements are.
: CHILD-START ( n -- n )
   dup SCHEMA-APP? if SCHEMA-B@ exit then SCHEMA-ROW-START@ ;
: CHILD-COUNT ( n -- n )
   dup SCHEMA-APP? if SCHEMA-C@ exit then SCHEMA-ROW-COUNT@ ;

\ Roots the copies staged on PARAM-SCR from MARK on, contiguously, unstages
\ them and answers the first root.
: DENSE-ROOTS ( n -- n ) {: mark:n :}
   SCHEMA-ROOT-N@ {: start:n :}
   PARAM-SCR-N @ mark ?do i cells PARAM-SCR + @ SCHEMA-ROOT+ drop loop
   mark PARAM-SCR-N !
   start ;

\ NODE with each parameter renumbered by DENSE-INDEX. A node's copied children
\ are staged before its own roots are pushed, so each run of roots is contiguous.
: DENSE-COPY ( n -- n ) {: node:n :}
   node SCHEMA-PARAM? if node SCHEMA-A@ DENSE-INDEX SCHEMA-PARAM exit then
   node SCHEMA-PTR? if node SCHEMA-A@ RECURSE SCHEMA-PTR exit then
   node SCHEMA-QUOT? if
      node SCHEMA-QUOT-DIN@ RECURSE  node SCHEMA-QUOT-DOUT@ RECURSE
      node SCHEMA-QUOT-RIN@ RECURSE  node SCHEMA-QUOT-ROUT@ RECURSE
      node SCHEMA-QUOT-HASR@ node SCHEMA-QUOT-FACTS@ SCHEMA-QUOT exit
   then
   node SCHEMA-APP? node SCHEMA-ROW? or 0= if node exit then
   PARAM-SCR-N @
   0 begin dup node CHILD-COUNT < while
      dup node CHILD-START + SCHEMA-ROOT@ RECURSE PARAM-SCR+  1 +
   repeat drop
   DENSE-ROOTS {: first:n :}
   node SCHEMA-APP? if node SCHEMA-A@ first node CHILD-COUNT SCHEMA-APP exit then
   first node CHILD-COUNT node SCHEMA-ROW-LENT@ SCHEMA-ROW-LENT ;

\ A transient copy of type node, its parameters numbered on by the map the
\ open definition's EFFECT-DENSE began; false past TFAM-DECL-PARAM-COUNT.
: TYPE-DENSE ( n -- n bool ) {: node:n :}
   TRANSIENT-ON
   [: node DENSE-COPY ;] [: TRANSIENT-OFF ;] finally
   DENSE-N @ TFAM-DECL-PARAM-COUNT > if drop 0 RES-FALSE exit then
   RES-TRUE ;

\ A transient copy of effect node, its parameters numbered 0, 1 ... by first
\ occurrence, inputs then outputs, element 0 first; false past TFAM-DECL-PARAM-COUNT.
: EFFECT-DENSE ( n -- n bool ) 0 DENSE-N !  TYPE-DENSE ;

\ The span through its first `)`.
: THROUGH-CLOSE ( str -- str ) {: s:str :}
   0 begin dup s STR:LEN < if s STR:DATA over + c@ 41 <> else RES-FALSE then while 1 + repeat
   {: k:n :}
   s STR:DATA  k 1 + s STR:LEN min >str ;

\ An effect EFFECT? admits as a signature, `( n -- n )`, in the renderer's
\ buffer past its recorded text, where the next rendering replaces it.
: EFFECT-TEXT ( n -- str ) {: node:n :}
   node EFFECT-ROWS 2drop {: din:n dout:n :}
   TEXT-LEN @ {: at:n :}
   din dout 0 0 RES-FALSE REND-FACTS {: f:str :}
   at TEXT-LEN !
   f STR:DATA at +  f STR:LEN at - >str  THROUGH-CLOSE ;


: DEFERRED ( str -- )
   {: s:str :}
   s CHECKER-DEFER  s PENDING-FACTS ;


: CAST-DECLARED ( str str -- )
   {: ns:str ss:str :}
   ns ss DEFCAST-REG @ REG-XT execute  ns PENDING-FACTS ;


: LINEAR-DECLARED ( str str -- )
   {: ns:str ss:str :}
   ns ss CHECKER-LINEAR  ns PENDING-FACTS ;


\ CHECK prints no deferred verdict, which rejects a definition the engine
\ compiles, so its record is written here while the body's source is armed.
: REPORT-DEFERRED ( n -- n )
   dup VERDICT-DEFERRED = if dup DVERD !  DIAG-PRINT then ;

public

\ The check of a definition's source: a rejected or deferred body's record is
\ written, then EXIT-STATUS:REJECTED thrown. In multi-error mode the record is
\ counted and the answer is -1, which publishes the definition (zero
\ unpublishes) so its name resolves for later definitions; the driver exits
\ nonzero via MULTI-ERR-END.
: DEFINITION ( str -- n )
   {: s:str :}
   s FIRST-TOKEN {: ns:str :}
   ns  ns SOURCE-NAME$  ns CHECKER-CERT-HOLDER  REJECT-DUPLICATE
   UEND @ {: mark:n :}
   s [: CHECK-TEXT! REPORT-DEFERRED ;]
   s BODY-ARM DISARMER  finally
   dup -1 = if ns mark CHECK-FACTS then
   MULTI-ERR? if drop -1 exit then
   dup -1 <> if EXIT-STATUS:REJECTED throw then ;

private
\ Entry k's symbol's newest record takes its text again, an older one none, one undefined since its last;
\ a symbol with no record, or an effect no text says, dies: a read would take older facts.
: AMENDED-AT ( n -- )
   HELD-AMENDED@ {: ix:n sym:n :}
   sym VIS-SYM-REC FOUND>INDEX {: now:n :}
   now 0 <  ix REC-AT CK-REC-WID XREF:RETIRED-WL?  and if exit then
   now ix <> if s" " ix FIND-FACTS! then
   now 0 >=  sym FACTS-TEXT?  and 0= if sym SYM-NAME$ AMENDED-DIE then
   TEXT TEXT-LEN @ >str now FACTS! ;

: AMENDED ( n -- )
   {: from:n :}
   HELD-FACTS dup from min ?do
      i HELD-FACT@ drop HELD-AMENDED = if i AMENDED-AT then
   loop ;

\ The record count as the innermost open text or checker scope began, which its
\ rollback cuts or forgets back to; 0 with none open.
: TEXT-FLOOR ( -- n )
   RBF-DEPTH @ 0= if 0 else RBF-TOP RBF.NDICT @ then {: scope:n :}
   data-base EVAL-TOP-CELL + 0 ptr-field @ {: f:^ :}
   f NULL-PTR = if scope exit then
   f EVAL-FRAME:NDICT + CELL-VIEW @  scope max ;

\ The ends of the stores a loaded file's working set grows (the effect store, NORET, the
\ parses declarations, the defer entries, the symbols) as the file begins, and NORET-MARK there, so
\ no entry the file appends is written over one its cut keeps; -1 first in a build or a
\ checker scope.
: FILE-MARK ( -- n n n n n n )
   BUILDING?  RBF-DEPTH @ 0 <>  or if -1 0 0 0 0 0 exit then
   NORET-END @ NORET-MARK !
   UEND @  NORET-END @  PDECL-END @  DFER-END @  SYM-N @  SYM-STR-U @ ;

\ Whether record p's symbol has an effect record below uend or a NORET entry below nend.
: OLDER? ( ^u8 n n -- bool )
   {: p:^ uend:n nend:n :}
   p ER.SYMPREV @
   begin dup uend > while 1 - E-PTR ER.SYMPREV @ repeat
   0 <> if RES-TRUE exit then
   p ER.SYM @ NORET-NEWEST
   begin dup nend > while 1 - NORET-CELL NORET.SYMPREV @ repeat
   0 <> ;

\ Whether a cut to uend and nend takes an `undefine` and leaves older entries
\ of its symbol, which would answer for the retired word.
: RETIRES? ( n n -- bool )
   {: uend:n nend:n :}
   uend E-PTR
   begin dup USIG-END? 0= while
      dup ER.ACTIVE @ EFF-DELETED = if
         dup uend nend OLDER? if drop RES-TRUE exit then
      then
      USIG-NEXT
   repeat drop RES-FALSE ;

\ A scope's pop cuts its own records, a verifier window's, a candidate's and a
\ rejected definition's have no text, and a cut below a mark is another's.
: CUTS? ( n n n n -- bool )
   {: uend:n nend:n pend:n dend:n :}
   uend 0 <  RBF-DEPTH @ 0 <>  or  MULTI-ERR? or
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> or  CHK-CAND @ 0 <> or if RES-FALSE exit then
   uend UEND @ >  nend NORET-END @ > or  pend PDECL-END @ > or  dend DFER-END @ > or
   if RES-FALSE exit then
   uend nend RETIRES? 0= ;

\ Each record the entries from FROM on amended that the cut left known reads its text
\ again, over the facts it had before the amendment. A symbol the cut took names no
\ record until a bind interns it again, which reads the text.
: AMENDED-READ ( n -- )
   {: from:n :}
   SYM-N @ {: live:n :}
   HELD-FACTS dup from min ?do
      i HELD-FACT@ drop HELD-AMENDED = if
         i HELD-AMENDED@ nip {: sym:n :}
         sym live < if
            sym VIS-SYM-REC FOUND>INDEX {: now:n :}
            now 0 >= if now LINKED? if now FACTS@ now READ-FACTS then then
         then
      then
   loop ;

\ A plain load's stream ended: the entries from FROM on take their texts and leave, but an amendment
\ the enclosing text's or checker scope's rollback undoes stays; a build's piece end does this itself.
\ A file's stream then cuts its working set back to FILE-MARK's marks, for a later bind to read the
\ texts; the root stream's -1 cuts nothing. A package a file first names can stay open past the
\ file's end, so the cut keeps the package table.
: FILE-END ( n n n n n n n -- )
   {: from:n uend:n nend:n pend:n dend:n symn:n symu:n :}
   BUILDING? if exit then
   from AMENDED  from LAY-HELD
   uend nend pend dend CUTS? if
      uend CHECKER-RETRACT-RECORDS  nend NORET-RESTORE-END
      pend PDECL-REWIND  dend DFER-REWIND
      symn symu SYM-PKG-N @ SYM-REWIND
      from AMENDED-READ
   then
   TEXT-FLOOR from HELD-END ;

\ Before a plain load reads a record's text: the held amendments take theirs
\ and stay held, since the open streams and texts mark the list by count.
: AMENDED-NOW ( -- )
   BUILDING? if exit then
   0 AMENDED ;

: EFFECT-OF? ( n n -- bool ) {: sym:n k:n :} k PE-ACTIVE?  k PE-SYM@ sym =  and ;

: MORE-EFFECTS? ( n n -- bool )
   {: sym:n k:n :}
   #PE @ k 1 + ?do sym i EFFECT-OF? if RES-TRUE unloop exit then loop
   RES-FALSE ;


\ Sym's tags alone in TEXT, the facts of a primitive typed by what it
\ does (`execute`); false when it has none or a text cannot say them.
: TAGS-TEXT? ( n -- bool )
   {: sym:n :}
   0 TEXT-LEN !  0 RQM !
   sym FACTS-TAGS
   TEXT-LEN @ 0 >  RQM @ 0=  and ;


: .SYM ( n -- )
   {: sym:n :}
   sym SYM-PKG$ {: ks:str :} ks STR:LEN 0 <> if ks ERROR-TEXT:TYPE s" :" ERROR-TEXT:TYPE then
   sym SYM-NAME$ ERROR-TEXT:TYPE ;

\ Stops the build at primitive sym, whose effects TEXT cannot say in
\ part pa pu: an engine without that text would reject every call of it as
\ undefined.
: EFFECTS-UNSAID ( str n -- )
   {: ps:str sym:n :}
   s" checker: facts text does not say " ERROR-TEXT:TYPE  ps ERROR-TEXT:TYPE
   s"  of primitive " ERROR-TEXT:TYPE  sym .SYM
   s" : " ERROR-TEXT:TYPE
   TEXT TEXT-LEN @ >str EXIT-STATUS:INTERNAL die ;

\ Sym's first effect and tags in TEXT, each further effect after
\ `overload`; no effect: its tags, false if none it says. False for effects a
\ created effect ends.
: EFFECTS-TEXT? ( n -- bool )
   {: sym:n :}
   sym PRIM-FIRST-IDX {: first:n :}
   first 0= if sym TAGS-TEXT? exit then
   first 1 - {: k:n :}
   sym k MORE-EFFECTS? {: more:bool :}
   more  sym NORET-CREATES@ 0 <>  and if RES-FALSE exit then
   k PE-EFF@ FACTS-SAID-AT? 0= if s" the first effect" sym EFFECTS-UNSAID then
   sym FACTS-TAGS
   RQM @ 0 <> if s" the tags" sym EFFECTS-UNSAID then
   more 0= if RES-TRUE exit then
   \ Each overload's render clears RQM, so each is asked before the next.
   #PE @ k 1 + ?do
      sym i EFFECT-OF? if
         i REND-OVERLOAD drop
         RQM @ 0 <> if s" the overloads" sym EFFECTS-UNSAID then
      then
   loop
   RES-TRUE ;


\ Sym's effects as one facts text (EFFECTS-TEXT?), empty for sym 0 or when no
\ text can say them. The text lies in TEXT, which the next render
\ reuses.
: EFFECTS-FACTS ( n -- str )
   {: sym:n :}
   sym 0= if s" " exit then
   sym EFFECTS-TEXT? if TEXT TEXT-LEN @ >str else s" " then ;

\ A linked engine's facts text for primitive na nu: what the open build's
\ effects say of its global symbol, empty when no text can.
: PRIMITIVE-FACTS ( str -- str )
   CHECKER-GLOBAL-SYM? EFFECTS-FACTS ;

\ The facts text the open build's effects give the primitive named na nu that
\ package pa pu owns (src/habu/prims.f EPPRIM:), for the record a build lays
\ for it in that package's private wordlist; empty when no text can.
: OWNED-FACTS ( str str -- str )
   {: ps:str ns:str :}
   ps SYM-PRIVATE ns CHECKER-PKG-SYM? EFFECTS-FACTS ;

\ Whether primitive entry k, sym's, has a facts text that does not read back
\ as its effect.
: PE-READ-BACK-MISS? ( n n -- bool )
   {: sym:n k:n :}
   k PE-EFF@ FACTS-SAID-AT? 0= if RES-FALSE exit then
   sym  k PE-EFF@ FACTS-SAME-AT? 0= ;

\ TEXT holds sym's facts text, kept by the read-back that misread it.
: .MISREAD ( n -- )
   {: sym:n :}
   s" checker: facts text of " ERROR-TEXT:TYPE  sym .SYM
   s"  reads back as another effect: " ERROR-TEXT:TYPE
   TEXT TEXT-LEN @ >str ERROR-TEXT:TYPE  S\" \n" ERROR-TEXT:TYPE ;

: .UNSAID ( n -- )
   {: sym:n :}
   s" checker: " ERROR-TEXT:TYPE  sym .SYM
   S\"  has no facts text: the renderer cannot write its effect\n" ERROR-TEXT:TYPE ;

\ 1 when sym's newest active effect has no facts text, which its record keeps
\ as 0 so a later file sees no effect, or one that reads back as another
\ effect, each listed; else 0.
: READ-BACK-MISSES ( n -- n )
   {: sym:n :}
   sym USIG-NEWEST {: rec1:n :}
   rec1 0= if 0 exit then
   rec1 1 - E-PTR ER.ACTIVE @ EFF-ACTIVE <> if 0 exit then
   sym FACTS-TEXT? 0= if sym .UNSAID 1 exit then
   sym FACTS-SAME? if 0 exit then
   sym .MISREAD 1 ;

\ Whether a build asks sym's effects for a facts text: an owned primitive or a
\ word of WL:PRIMITIVES, never a keyword's (`s"`).
: LINKED-PRIM? ( n -- bool )
   {: sym:n :}
   sym SYM-PKG$ STR:LEN 0 <> if RES-TRUE exit then
   sym SYM-NAME$ WL:PRIMITIVES CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF RES-FALSE ENDOF
      some OF drop RES-TRUE ENDOF
   ;MATCH ;

\ How many of sym's primitive effects, as EFFECTS-TEXT? says them, do not read
\ back.
: PRIM-READ-BACK-MISSES ( n -- n )
   {: sym:n :}
   sym PRIM-FIRST-IDX {: first:n :}
   first 0=  sym LINKED-PRIM? 0=  or if 0 exit then
   first 1 - {: k:n :}
   sym k PE-READ-BACK-MISS? if sym .MISREAD 1 else 0 then
   #PE @ k 1 + ?do
      sym i EFFECT-OF? if sym i PE-READ-BACK-MISS? if sym .MISREAD 1 + then then
   loop ;

public
\ How many symbols' newest effects have no facts text or one that reads back as
\ another effect, and linked primitives' effects one that does: a renderer or
\ parser defect.
: FACTS-MISREADS ( -- n )
   0  SYM-N @ 1 ?do
      i READ-BACK-MISSES +
      i PRIM-READ-BACK-MISSES +
   loop ;

private
\ Only the engine reads the two cells; inside a build the builder's own checker
\ checks, so a target's never replaces it.
: INSTALL ( -- )
   BUILDING? if exit then
   ['] IMMEDIATE-CHECK set-preflight
   ['] DEFINITION set-check ;

\ Replace the checker's entries in the owner's fields, now the renderer exists.
DECLARATIONS CHECKER-OWNER-ABI:RAW-OFF + CELL-VIEW @ RAW-REG xt!
DECLARATIONS CHECKER-OWNER-ABI:EFFECT-OFF + CELL-VIEW @ DECL-REG xt!
DECLARATIONS CHECKER-OWNER-ABI:CAST-OFF + CELL-VIEW @ DEFCAST-REG xt!
DECLARATIONS CHECKER-OWNER-ABI:TRUST-DECL-OFF + CELL-VIEW @ TRUST-REG xt!
' RAW-DECLARED DECLARATIONS CHECKER-OWNER-ABI:RAW-OFF + xt!
' DECLARED DECLARATIONS CHECKER-OWNER-ABI:EFFECT-OFF + xt!
' DEFERRED DECLARATIONS CHECKER-OWNER-ABI:DEFER-OFF + xt!
' CAST-DECLARED DECLARATIONS CHECKER-OWNER-ABI:CAST-OFF + xt!
' LINEAR-DECLARED DECLARATIONS CHECKER-OWNER-ABI:LINEAR-OFF + xt!
INSTALL

;package
