\ Narrowing a triple's candidates before shape inference: pins, fixed
\ term sets and FILTER conjuncts decided on constants.
\
\ A variable's fixes, each a set of terms, narrow as those terms would: a
\ joined VALUES column with no UNDEF, a BIND of a constant, each FILTER
\ conjunct `=` or sameTerm of it and a constant `=` finds equal to no other
\ term, and each IN of it and a list of such constants. Before shape inference
\ a joined triple loses each candidate whose slot at that variable holds
\ none of one fix's terms. Each other conjunct of the group's
\ FILTERs that reads one variable and is built only of `=`, `!=`, IN,
\ NOT IN, sameTerm, isIRI, isURI, isLiteral, isBlank, STR, STRSTARTS,
\ STRENDS, CONTAINS, `&&`, `||` and `!` over it and IRI or plain string
\ constants is evaluated as runtime.sql evaluates it, comparing bytes, on
\ each term a candidate's slot at the variable can hold: its `term`, or
\ each text its part's `values` lists, as an IRI and as a plain string
\ where the part holds them. The triple loses the candidate when the
\ conjunct is false or an error on each; another term, a column without
\ `values` or any other operand leaves it undecided.
\ Before shape inference a joined triple loses each candidate whose `cols`
\ entry has `only` {k, N} once an IRI i is pinned in column k of its row,
\ N does not list i and another entry's `only` on k of the slot lists it:
\ the triple's own constant at a slot keyed on k pins it, and so does that
\ of another joined triple of its subject whose every candidate reads the
\ row by the same unique subject slot. A nested group's items
\ are narrowed with its parent's joined items before it, as one group,
\ the parent's items keeping their choices; an EXISTS group, a subquery
\ and a walk step are narrowed alone.
\ Then a triple of the group whose subject is a variable and predicate and
\ object constants, whose live choices read type sources (TYPE-RECORD?),
\ leaves the group's items where another triple of the group, every live
\ choice of which holds that variable at a slot whose `carries` names the
\ first's predicate and the graph it reads, stays: that triple's row matches
\ the object by the `carries` key instead. A triple that could leave this way
\ is no such other triple, so none is lost. It stays from a carrier whose row
\ matches no constant where the group reads its subject's own row anyway and
\ the type proves that row, as an index of that row may answer the type and
\ none the carried key. GRAPH ?g compiles its group once per graph, and a type
\ triple may leave in one and stay in another, so the match is noted on a
\ triple node that only the item it is on reads.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/sparql/statement.f
require src/lib/vector.f
require src/lib/hashmap.f
require src/lib/string-option.f
require src/lib/sparql/expression.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-prune.f
require src/lib/sparql/emit-triple.f

package SPARQL
private

\ An IRI a joined triple puts in the row `row` reads by a unique
\ subject slot, in the column `row`'s slot is keyed on.
STRUCTURE pin DERIVE addr
   FIELD row ^source
   FIELD slot n
   FIELD iri n
;STRUCTURE

\ A subject's pins; the CACHED? verdict at k*3+j says whether they
\ leave record k's slot j's `only` entry empty.
STRUCTURE pinned DERIVE addr
   FIELD subject n
   FIELD pins ^VEC:vector<pin>
   FIELD verdicts ^VEC:vector<u8>
;STRUCTURE

\ Whether the slot's `only` is on column k and lists the node.
: ONLY-LISTS? ( ^plan ^slot str n -- bool )
   {: plan sl:^ k:str node:n :}
   sl SLOT-ONLY @ MATCH nullable
      none OF false ENDOF
      some OF {: o:^ :}
         o KEY-COL @ k STR:= plan node o LISTED-KEY? and
      ENDOF
   ;MATCH ;

\ Whether one of the slots the description source's slot j reads to has
\ an `only` on column k that lists the node.
: ORIGIN-LISTS? ( ^plan ^origin n str n -- bool )
   {: plan org:^ j:n k:str node:n :}
   org ORIGIN-END @ org ORIGIN-FIRST @ ?do
      plan  plan i j RECORD-SLOT  k node ONLY-LISTS?
      if true unloop exit then
   loop false ;

\ Whether the node, pinned on r's row, leaves r's entry o at slot j empty.
: EXCLUDES? ( ^plan ^source n ^key n -- bool )
   {: plan r:^ j:n o:^ node:n :}
   plan TREE node NODE-K N-IRI <> if false exit then
   plan node o LISTED-KEY? if false exit then
   plan r SOURCE-ORIGIN @ j o KEY-COL @ node ORIGIN-LISTS? ;

\ Whether the triple item pins, at a slot of r keyed on o's column, an IRI
\ that leaves r's entry o at slot j empty.
: OWN-PIN? ( ^plan ^item ^source n ^key -- bool )
   {: plan b:^ r:^ j:n o:^ :}
   3 0 do
      r i SOURCE-SLOT o KEY-COL @ KEYED-ON? if
         plan r j o b i ITEM-PART EXCLUDES?
         if true unloop exit then
      then
   loop false ;

\ Whether record ra reads r's row through a subject slot `unique` in both, with
\ slot m keyed on column k.
: ROW-SLOT? ( ^source ^source n str -- bool )
   {: ra:^ r:^ m:n k:str :}
   ra SOURCE-ORIGIN @ ORIGIN-TABLE @ r SOURCE-ORIGIN @ ORIGIN-TABLE @ ONE-SQL?
   0= if false exit then
   ra SOURCE-S @ r SOURCE-S @ SAME-SLOT?
   ra SOURCE-S @ SLOT-UNIQUE? and
   r SOURCE-S @ SLOT-UNIQUE? and
   ra m SOURCE-SLOT k KEYED-ON? and ;

\ Whether every live choice of the item reads r's row, slot m keyed on
\ column k.
: SHARES-ROW? ( ^plan ^item ^source n str -- bool )
   {: plan a:^ r:^ m:n k:str :}
   a ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ r m k ROW-SLOT? 0= if
            false unloop exit
         then
      then
   loop true ;

\ The source of the item's first live choice, else -1.
: FIRST-LIVE ( ^item -- n )
   ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if c CHOICE-SOURCE @ unloop exit then
   loop -1 ;

: PUSH-PIN ( ^VEC:vector<pin> ^source n n -- )
   {: pins:^ ra:^ m:n iri:n :}
   pins VEC:PUSH {: p:^ :}
   ra p PIN-ROW !  m p PIN-SLOT !  iri p PIN-IRI ! ;

\ Whether a pin has the IRI and reads ra's row by a slot keyed on
\ column k.
: SAME-PIN? ( ^VEC:vector<pin> ^source str n -- bool )
   {: pins:^ ra:^ k:str iri:n :}
   pins VEC:COUNT 0 ?do
      pins i VEC:AT {: p:^ :}
      p PIN-IRI @ iri =
      p PIN-ROW @ ra p PIN-SLOT @ k ROW-SLOT? and
      if true unloop exit then
   loop false ;

\ The subject's `pinned`, none when it has no pins.
: FIND-PINNED ( ^VEC:vector<pinned> n -- nullable<pinned> )
   {: pinned:^ subj:n :}
   pinned VEC:COUNT 0 ?do
      pinned i VEC:AT {: g:^ :}
      g PINNED-SUBJECT @ subj = if
         g NULLABLE:SOME unloop exit
      then
   loop NULLABLE:NONE ;

\ A new `pinned` of the subject, no pins and every verdict 0.
: NEW-PINNED ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   pinned VEC:PUSH {: g:^ :}
   subj g PINNED-SUBJECT !
   plan WORK-AL 0 [type] pin VEC:NEW g PINNED-PINS !
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * {: n:n :}
   plan WORK-AL n [type] u8 VEC:NEW-N g PINNED-VERDICTS !
   g ;

\ The subject's `pinned`, made when none.
: PINNED-FOR ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   pinned subj FIND-PINNED MATCH nullable
      none OF plan pinned subj NEW-PINNED ENDOF
      some OF ENDOF
   ;MATCH ;

\ Pushes the pin into the subject's pins unless an equal pin, one that
\ kills exactly the choices this one would, is there.
: ADD-PIN ( ^plan ^VEC:vector<pinned> n ^source n str n -- )
   {: plan pinned:^ subj:n ra:^ m:n k:str iri:n :}
   plan pinned subj PINNED-FOR PINNED-PINS @ {: pins:^ :}
   pins ra k iri SAME-PIN? 0= if pins ra m iri PUSH-PIN then ;

\ Pins the IRI at slot m of triple a among its subject's pins when every
\ live choice of a reads ra's row, slot m keyed on its column there.
: +PIN ( ^plan ^VEC:vector<pinned> ^item ^source n -- )
   {: plan pinned:^ a:^ ra:^ m:n :}
   a m PART-CLASS PART-IRI <> if exit then
   a m ITEM-PART {: iri:n :}
   a SUBJECT-OF {: subj:n :}
   ra m SOURCE-SLOT SLOT-KEY @ MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         plan a ra m key KEY-COL @ SHARES-ROW? if
            plan pinned subj ra m key KEY-COL @ iri ADD-PIN
         then
      ENDOF
   ;MATCH ;

\ Pins the triple's IRIs through the record of its first live choice.
: +PINS ( ^plan ^VEC:vector<pinned> ^item -- )
   {: plan pinned:^ a:^ :}
   a FIRST-LIVE {: k:n :}
   k 0< if exit then
   plan k SOURCE@ {: ra:^ :}
   3 0 do plan pinned a ra i +PIN loop ;

\ The pins of the joined triples, given ones included, one `pinned`
\ per subject.
: PINS ( ^plan ^VEC:vector<item> nullable<VEC:vector<item>>
      -- ^VEC:vector<pinned> )
   {: plan items:^ given :}
   plan WORK-AL 0 [type] pinned VEC:NEW {: pinned:^ :}
   items given [:
      dup JOINED-TRIPLE? if plan pinned rot +PINS else drop then
   ;] EACH-ITEM pinned ;

\ Whether the pin puts in r's row an IRI that leaves r's entry o at
\ slot j empty.
: PIN-EXCLUDES? ( ^plan ^pin ^source n ^key -- bool )
   {: plan p:^ r:^ j:n o:^ :}
   p PIN-ROW @ r p PIN-SLOT @ o KEY-COL @ ROW-SLOT? 0= if
      false exit
   then
   plan r j o p PIN-IRI @ EXCLUDES? ;

\ Whether one of the pins leaves r's entry o at slot j empty.
: PINS-EXCLUDE? ( ^plan ^pinned ^source n ^key -- bool )
   {: plan g:^ r:^ j:n o:^ :}
   g PINNED-PINS @ {: pins:^ :}
   pins VEC:COUNT 0 ?do
      plan pins i VEC:AT r j o PIN-EXCLUDES?
      if true unloop exit then
   loop false ;

\ The verdict v holds: 0 until found, then 1 for true, else 2; q finds
\ it at the first call.
: CACHED? ( ^u8 [ -- bool ] -- bool )
   {: v:^ q :}
   v c@ 0<> if v c@ 1 = exit then
   q execute {: yes:bool :}
   yes if 1 else 2 then >U8 v c! yes ;

\ Whether the subject's pins leave record k's entry o at slot j empty,
\ decided at the first call and kept.
: VERDICT? ( ^plan ^pinned n n ^key -- bool )
   {: plan g:^ k:n j:n o:^ :}
   g PINNED-VERDICTS @ k 3 * j + VEC:AT
   [: plan g plan k SOURCE@ j o PINS-EXCLUDE? ;] CACHED? ;

\ Whether item b's own constant, or one of its subject's pins g,
\ leaves record k's entry o at slot j empty.
: PINNED-OUT? ( ^plan nullable<pinned> ^item n n ^key -- bool )
   {: plan g b:^ k:n j:n o:^ :}
   plan b plan k SOURCE@ j o OWN-PIN? if true exit then
   g MATCH nullable
      none OF false ENDOF
      some OF {: p:^ :} plan p k j o VERDICT? ENDOF
   ;MATCH ;

\ Whether item b's own constants or its subject's pins g
\ leave an `only` entry of record k, b's, empty.
: UNFILLED? ( ^plan nullable<pinned> ^item n -- bool )
   {: plan g b:^ k:n :}
   plan k SOURCE@ {: r:^ :}
   3 0 do
      i {: j:n :}
      r j SOURCE-SLOT SLOT-ONLY @ MATCH nullable
         none OF false ENDOF
         some OF {: o:^ :} plan g b k j o PINNED-OUT? ENDOF
      ;MATCH
      if true unloop exit then
   loop false ;

\ Kills each live choice of b its own constants or the pins of its
\ subject leave empty.
: DROP-CHOICES ( ^plan ^VEC:vector<pinned> ^item -- )
   {: plan pinned:^ b:^ :}
   b FIRST-LIVE 0< if exit then
   pinned b SUBJECT-OF FIND-PINNED {: g :}
   b ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan g b c CHOICE-SOURCE @ UNFILLED?
         if false c CHOICE-ALIVE ! then
      then
   loop ;

\ Kills the choices of the items and given items an `only` leaves empty, by
\ pins taken before any kill, which live in the work arena until it returns.
: DROP-UNFILLED ( ^plan ^VEC:vector<item> nullable<VEC:vector<item>> -- )
   {: plan items:^ given :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items given PINS {: pinned:^ :}
   items given [:
      dup JOINED-TRIPLE? if plan pinned rot DROP-CHOICES else drop then
   ;] EACH-ITEM work mark ARENA:CUT ;

\ Whether a row of the data block holds UNDEF in column k.
: UNDEF-AT? ( ^syntax n n -- bool )
   {: state rows:n k:n :}
   rows begin dup 0<> while
      {: list:n :}
      state state state list NODE-A@ k ROW-CELL NODE-K N-UNDEF = if
         true exit
      then
      state list NODE-B@
   repeat drop false ;

\ A fix's kind: VALUES item `item`'s column `column`, or as `term` the constant
\ of a BIND, `=` or sameTerm, a conjunct DECIDE evaluates or IN's constants.
0 constant BY-COLUMN
1 constant BY-TERM
2 constant BY-TEST
3 constant BY-TERMS

\ A fix of a variable; next indexes the variable's next fix, else -1. A
\ BY-COLUMN fix's item is its VALUES item, another's none.
STRUCTURE fix DERIVE addr
   \ var and kind share a cell: a FILTER of thousands of conjuncts makes as
   \ many fixes.
   FIELD var u32  \ below 65,536, as PLAN-NUMBERS holds it
   FIELD kind u32
   FIELD item nullable<item>
   FIELD column n
   FIELD term n
   FIELD next n
   \ None until first read; then a BY-COLUMN fix's CACHED? verdicts per
   \ store slot, a BY-TEST fix's per shape.
   FIELD verdicts nullable<VEC:vector<u8>>
;STRUCTURE

\ The fixes NARROW reads; table holds each variable's first fix plus 1, else
\ 0, none below two fixes: a lone fix is read cheaper than a table is made.
STRUCTURE fixes DERIVE addr
   FIELD list ^VEC:vector<fix>
   FIELD table nullable<VEC:vector<n>>
   \ Where the variables pass twice the fixes: HM:PROBE places each variable
   \ plus 1 in table's first half, its fix in the second; else one per variable.
   FIELD keyed bool
;STRUCTURE

\ Adds a fix of variable v, of the kind.
: +FIX ( ^fixes n n nullable<item> n n -- )
   {: fx:^ v:n kind:n f k:n term:n :}
   fx FIXES-LIST @ VEC:PUSH {: x:^ :}
   v >U32 x FIX-VAR ! kind >U32 x FIX-KIND ! f x FIX-ITEM ! k x FIX-COLUMN !
   term x FIX-TERM ! NULLABLE:NONE x FIX-VERDICTS ! ;

\ The place of variable v in the fixes' keyed table t.
: FIX-PLACE ( ^VEC:vector<n> n -- n )
   {: t:^ v:n :}
   t 0 VEC:AT dup t VEC:COUNT 2 / v 1+ HM:PROBE ;

\ The first fix of variable v, else -1.
: FIRST-FIX ( ^fixes n -- n )
   {: fx:^ v:n :}
   fx FIXES-TABLE @ MATCH nullable
      none OF
         fx FIXES-LIST @ {: list:^ :}
         list VEC:COUNT 0= if -1 exit then
         list 0 VEC:AT FIX-VAR @ v = if 0 else -1 then exit
      ENDOF
      some OF ENDOF
   ;MATCH {: t:^ :}
   fx FIXES-KEYED @ if t v FIX-PLACE t VEC:COUNT 2 / + else v then
   t swap VEC:AT @ 1- ;

\ The variable node n is, -1 for another node or a name no pattern has.
: FOUND-VAR ( ^plan n -- n )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if -1 exit then
   plan node plan PLAN-FRAME @ FIND-IN ;

\ Adds the fixes of VALUES item f: each column with no UNDEF of a
\ variable the frame has.
: +DATA-FIXES ( ^plan ^fixes ^item -- )
   {: plan fx:^ f:^ :}
   plan TREE {: state :}
   f ITEM-NODE @ {: node:n :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      plan state list NODE-A@ FOUND-VAR {: v:n :}
      v 0 >= if
         state state node NODE-B@ k UNDEF-AT? 0= if
            fx v BY-COLUMN f NULLABLE:SOME k 0 +FIX
         then
      then
      k 1+ state list NODE-B@
   repeat 2drop ;

\ Adds the fix of BIND item b when it binds a constant.
: +BIND-FIX ( ^plan ^fixes ^item -- )
   {: plan fx:^ b:^ :}
   plan TREE {: state :}
   b ITEM-NODE @ {: node:n :}
   state node NODE-A@ {: value:n :}
   state value CONSTANT? 0= if exit then
   plan state node NODE-B@ FOUND-VAR {: v:n :}
   v 0< if exit then
   fx v BY-TERM NULLABLE:NONE 0 value +FIX ;

\ Adds a fix of the kind and term to node a when a is a variable, and
\ whether it did.
: +VAR-FIX ( ^plan ^fixes n n n -- bool )
   {: plan fx:^ a:n kind:n term:n :}
   plan a FOUND-VAR {: v:n :}
   v 0< if false exit then
   fx v kind NULLABLE:NONE 0 term +FIX true ;

\ Adds the fix of `a = b` when a is a variable and b UNTYPED?, and whether
\ it did.
: +EQUAL-FIX ( ^plan ^fixes n n -- bool )
   {: plan fx:^ a:n b:n :}
   plan b UNTYPED? 0= if false exit then
   plan fx a BY-TERM b +VAR-FIX ;

\ Adds the fix of conjunct e when it is `=` or sameTerm +EQUAL-FIX takes
\ either way round or IN of a variable and an ALL-UNTYPED? list; whether it did.
: +EQUALITY ( ^plan ^fixes n -- bool )
   {: plan fx:^ e:n :}
   plan TREE {: state :}
   state e OP-IN OP? if
      plan state e NODE-B@ ALL-UNTYPED? 0= if false exit then
      plan fx state e NODE-A@ BY-TERMS state e NODE-B@ +VAR-FIX exit
   then
   state e EQUAL-OPERANDS {: a:n b:n :}
   a 0= if false exit then
   plan fx a b +EQUAL-FIX if true exit then
   plan fx b a +EQUAL-FIX ;

\ A value DECIDE finds: undecided, an error, false, true, or a term, an
\ IRI or a plain string, whose text goes with it.
0 constant V-UNSURE
1 constant V-ERROR
2 constant V-FALSE
3 constant V-TRUE
4 constant V-IRI
5 constant V-STRING

: TERM-CODE? ( n -- bool ) V-IRI >= ;

\ A test's operand: a term, whose EBV is left to the SQL, is undecided.
: AS-TEST ( n -- n ) dup TERM-CODE? if drop V-UNSURE then ;

\ What a call of operand a that is no term gives: an error, else
\ undecided.
: ERROR-OR-UNSURE ( n -- n ) V-ERROR = if V-ERROR else V-UNSURE then ;

: NOT-TEST ( n -- n )
   AS-TEST dup V-TRUE = if drop V-FALSE exit then
   dup V-FALSE = if drop V-TRUE then ;

\ a && b as SQL's AND, an error being its NULL.
: AND-TEST ( n n -- n )
   AS-TEST swap AS-TEST {: a:n b:n :}
   a V-FALSE = b V-FALSE = or if V-FALSE exit then
   a V-UNSURE = b V-UNSURE = or if V-UNSURE exit then
   a V-ERROR = b V-ERROR = or if V-ERROR exit then
   V-TRUE ;

: OR-TEST ( n n -- n ) NOT-TEST swap NOT-TEST AND-TEST NOT-TEST ;

\ `=`, or sameTerm, of two values, as sparql.equal finds two terms equal
\ only when they are of one kind and text.
: EQUAL-TEST ( n str n str -- n )
   {: a:n s:str b:n t:str :}
   a V-ERROR = b V-ERROR = or if V-ERROR exit then
   a TERM-CODE? b TERM-CODE? and 0= if V-UNSURE exit then
   a b = s t STR:= and if V-TRUE else V-FALSE then ;

\ STR of the value: a term's text as a plain string.
: STR-VALUE ( n str -- n str )
   {: a:n s:str :}
   a TERM-CODE? if V-STRING s exit then
   a ERROR-OR-UNSURE s" " ;

\ isIRI, isLiteral or isBlank of a: whether a's code is want; isBlank
\ wants V-UNSURE, which no term has.
: KIND-TEST ( n n -- n )
   {: a:n want:n :}
   a TERM-CODE? 0= if a ERROR-OR-UNSURE exit then
   a want = if V-TRUE else V-FALSE then ;

: KIND-WANTED ( ^syntax n -- n )
   {: state e:n :}
   state e NODE-OP@ OP-ISIRI OP-ISURI BETWEEN? if V-IRI exit then
   state e OP-ISLITERAL OP? if V-STRING exit then
   V-UNSURE ;

: STRING-CALL? ( ^syntax n str str -- bool )
   {: state e:n s:str t:str :}
   state e OP-STRSTARTS OP? if s t STR:STARTS-WITH? exit then
   state e OP-STRENDS OP? if s t STR:ENDS-WITH? exit then
   s t STR:CONTAINS? ;

\ STRSTARTS, STRENDS or CONTAINS e of a and b: an error where either is
\ an error or an IRI, which sparql.string reads as NULL.
: STRING-TEST ( ^syntax n n str n str -- n )
   {: state e:n a:n s:str b:n t:str :}
   a V-ERROR = b V-ERROR = or if V-ERROR exit then
   a V-IRI = b V-IRI = or if V-ERROR exit then
   a V-STRING = b V-STRING = and 0= if V-UNSURE exit then
   state e s t STRING-CALL? if V-TRUE else V-FALSE then ;

: CALL-VALUE ( ^syntax n n str n str -- n str )
   {: state e:n a:n s:str b:n t:str :}
   state e OP-STR OP? if a s STR-VALUE exit then
   state e OP-SAMETERM OP? if a s b t EQUAL-TEST s" " exit then
   state e NODE-OP@ OP-CONTAINS OP-STRENDS BETWEEN? if
      state e a s b t STRING-TEST s" " exit
   then
   a state e KIND-WANTED KIND-TEST s" " ;

\ The value of `!`, `=`, `!=` or call e of operand values a and b, b
\ undecided where e takes one operand.
: APPLY ( ^syntax n n str n str -- n str )
   {: state e:n a:n s:str b:n t:str :}
   state e NODE-K N-CALL = if state e a s b t CALL-VALUE exit then
   state e OP-NOT OP? if a NOT-TEST s" " exit then
   a s b t EQUAL-TEST
   state e OP-NE OP? if NOT-TEST then s" " ;

\ Whether DECIDE evaluates the operator or call node from its operands.
: DECIDED? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-K {: k:n :}
   k N-UNARY = if state e OP-NOT OP? exit then
   k N-BINARY = if
      state e IN? state e NODE-OP@ OP-OR OP-NE BETWEEN? or exit
   then
   k N-CALL <> if false exit then
   state e NODE-OP@ {: op:n :}
   op OP-STR =  op OP-SAMETERM OP-ISLITERAL BETWEEN? or
   op OP-CONTAINS OP-STRENDS BETWEEN? or ;

\ Whether DECIDE evaluates the node, no IN, from its OPERANDS.
: TAKES-OPERANDS? ( ^syntax n -- bool )
   {: state e:n :}
   state e DECIDED? state e IN? 0= and ;

\ The node's first and second operand, 0 for none: a unary's, a
\ binary's, or a call's first two arguments.
: OPERANDS ( ^syntax n -- n n )
   {: state e:n :}
   state e NODE-K N-CALL <> if state e NODE-A@ state e NODE-B@ exit then
   state e NODE-A@ {: list:n :}
   state list NODE-A@
   state list NODE-B@ dup 0<> if state swap NODE-A@ then ;

\ The variable both of two expressions read: -1 where neither reads one,
\ -2 where either is not decidable or they read two.
: JOIN-VAR ( n n -- n )
   {: a:n b:n :}
   a -2 = b -2 = or if -2 exit then
   a -1 = if b exit then
   b -1 = if a exit then
   a b = if a else -2 then ;

\ The variable the expression reads where DECIDE evaluates each of its
\ nodes and it reads at most one, -1 where it reads none, else -2.
defer TEST-VAR ( ^plan n -- n )

: IN-VAR ( ^plan n -- n )
   {: plan e:n :}
   plan TREE {: state :}
   plan state e NODE-A@ TEST-VAR state e NODE-B@
   begin dup 0<> while
      >r plan state r@ NODE-A@ TEST-VAR JOIN-VAR r> state swap NODE-B@
   repeat drop ;

\ TEST-VAR of a node not TAKES-OPERANDS?.
: LEAF-VAR ( ^plan n -- n )
   {: plan e:n :}
   plan TREE {: state :}
   state e NODE-K {: k:n :}
   k N-VAR = if plan e FOUND-VAR dup 0< if drop -2 then exit then
   k N-IRI = if -1 exit then
   k N-LITERAL = if state e PLAIN? if -1 else -2 then exit then
   state e DECIDED? if plan e IN-VAR else -2 then ;

\ A loop on the first operand: an `&&` or `||` chain is as long as the query.
: EXPRESSION-VAR ( ^plan n -- n )
   {: plan e:n :}
   plan TREE {: state :}
   -1 e begin state over TAKES-OPERANDS? while
      {: found:n each:n :}
      state each OPERANDS {: x:n y:n :}
      y 0= if found else plan y RECURSE found JOIN-VAR then
      dup -2 = if exit then x
   repeat plan swap LEAF-VAR JOIN-VAR ;

\ The IRI node's code and whole text, in a buffer of the work arena.
: IRI-VALUE ( ^plan n -- n str )
   {: plan e:n :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: buf:^ :}
   V-IRI plan TREE e buf IRI-NAME ;

\ The value of expression e, which TEST-VAR finds decidable, where its
\ variable holds the term of code c and text t: as runtime.sql's, where
\ an IN is the OR of its equalities, else undecided.
defer DECIDE ( ^plan n n str -- n str )

: IN-VALUE ( ^plan n n str -- n str )
   {: plan e:n c:n t:str :}
   plan TREE {: state :}
   plan state e NODE-A@ c t DECIDE {: a:n s:str :}
   V-FALSE state e NODE-B@ begin dup 0<> while
      >r a s plan state r@ NODE-A@ c t DECIDE EQUAL-TEST OR-TEST
      r> state swap NODE-B@
   repeat drop
   state e OP-NOT-IN OP? if NOT-TEST then s" " ;

\ The value of `&&` or `||` chain e. Its operands are tested from the last,
\ in a loop, as it is as long as the query: in either test one value, false
\ or true, wins over undecided, that over an error, and that over the other.
: CHAIN-VALUE ( ^plan n n str -- n )
   {: plan e:n c:n t:str :}
   plan TREE {: state :}
   state e NODE-OP@ {: op:n :}
   op OP-AND = {: both:bool :}
   both if V-TRUE else V-FALSE then e
   begin
      {: found:n each:n :}
      state each op OP? {: more:bool :}
      plan more if state each NODE-B@ else each then c t DECIDE drop
      found both if AND-TEST else OR-TEST then
      more while state each NODE-A@
   repeat ;

: EXPRESSION-VALUE ( ^plan n n str -- n str )
   {: plan e:n c:n t:str :}
   plan TREE {: state :}
   state e NODE-K {: k:n :}
   k N-VAR = if c t exit then
   k N-IRI = if plan e IRI-VALUE exit then
   k N-LITERAL = if V-STRING state e TEXT$ exit then
   state e IN? if plan e c t IN-VALUE exit then
   state e NODE-OP@ OP-OR OP-AND BETWEEN? if plan e c t CHAIN-VALUE s" " exit then
   state e OPERANDS {: x:n y:n :}
   state e plan x c t RECURSE
   y 0= if V-UNSURE s" " else plan y c t RECURSE then APPLY ;

: INSTALL-NARROW ( -- )
   [: EXPRESSION-VAR ;] is TEST-VAR
   [: EXPRESSION-VALUE ;] is DECIDE ;

INSTALL-NARROW

\ Whether conjunct e is false or an error where its variable holds the
\ term of code c and text t; what DECIDE allots is cut back.
: DIES? ( ^plan n n str -- bool )
   {: plan e:n c:n t:str :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan e c t DECIDE drop AS-TEST {: v:n :}
   work mark ARENA:CUT
   v V-FALSE = v V-ERROR = or ;

\ Adds the fix of conjunct e when TEST-VAR finds its variable.
: +TEST-FIX ( ^plan ^fixes n -- )
   {: plan fx:^ e:n :}
   plan e TEST-VAR {: v:n :}
   v 0< if exit then
   fx v BY-TEST NULLABLE:NONE 0 e +FIX ;

\ Adds the fixes of FILTER test e: per conjunct, through `&&` alone, the
\ fix +EQUALITY adds, else the one +TEST-FIX does.
: +FILTER-FIXES ( ^plan ^fixes n -- )
   {: plan fx:^ e:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan fx state e NODE-A@ RECURSE
      plan fx state e NODE-B@ RECURSE exit
   then
   plan fx e +EQUALITY if exit then
   plan fx e +TEST-FIX ;

: +FIXES ( ^plan ^fixes ^item -- )
   {: plan fx:^ it:^ :}
   it ITEM-KIND @ {: k:kind :}
   k KIND-VALUES KIND-EQ k KIND-NARROWING KIND-EQ or if
      plan fx it +DATA-FIXES exit
   then
   k KIND-BIND KIND-EQ if plan fx it +BIND-FIX then ;

\ The fixes of the VALUES and BINDs of the list's items.
: +LIST-FIXES ( ^plan ^fixes nullable<VEC:vector<item>> -- )
   {: plan fx:^ list :}
   list MATCH nullable
      none OF ENDOF
      some OF {: xs:^ :}
         xs VEC:COUNT 0 ?do plan fx xs i VEC:AT +FIXES loop
      ENDOF
   ;MATCH ;

\ Chains each variable's fixes, the newest first, through the fixes' table,
\ made in the work arena.
: LINK-FIXES ( ^plan ^fixes -- )
   {: plan fx:^ :}
   fx FIXES-LIST @ {: list:^ :}
   list VEC:COUNT {: n:n :}
   NULLABLE:NONE fx FIXES-TABLE !
   n 1 = if -1 list 0 VEC:AT FIX-NEXT ! then
   n 2 < if exit then
   n 2 * {: most:n :}
   plan PLAN-VARIABLES @ VEC:COUNT {: vars:n :}
   vars most > {: keyed:bool :}
   keyed fx FIXES-KEYED !
   keyed if 1 begin dup most < while 2 * repeat else 0 then {: cap:n :}
   plan WORK-AL keyed if cap 2 * else vars then [type] n VEC:NEW-N {: t:^ :}
   t NULLABLE:SOME fx FIXES-TABLE !
   n 0 ?do
      list i VEC:AT {: x:^ :}
      x FIX-VAR @ {: v:n :}
      keyed if
         t v FIX-PLACE dup t swap VEC:AT v 1+ swap ! cap +
      else v then
      t swap VEC:AT {: head:^ :}
      head @ 1- x FIX-NEXT !  i 1+ head !
   loop ;

\ The fixes of the VALUES and BINDs of the items and the given items, then
\ of the group's FILTER nodes, in the work arena.
: FIXES ( ^plan nullable<VEC:vector<item>> nullable<VEC:vector<item>>
      nullable<VEC:vector<n>> -- ^fixes )
   {: plan items given filters :}
   plan WORK-AL {: al:^ :}
   al [type] fixes ALLOC:NEW {: fx:^ :}
   al 0 [type] fix VEC:NEW fx FIXES-LIST !
   plan fx items +LIST-FIXES  plan fx given +LIST-FIXES
   filters MATCH nullable
      none OF ENDOF
      some OF {: fs:^ :}
         fs VEC:COUNT 0 ?do
            plan fx plan TREE fs i VEC:AT @ NODE-A@ +FILTER-FIXES
         loop
      ENDOF
   ;MATCH plan fx LINK-FIXES fx ;

\ Whether a term in column k of the data block's rows fits the slot.
: COLUMN-FITS? ( ^plan n n ^slot -- bool )
   {: plan node:n k:n sl:^ :}
   plan TREE {: state :}
   state node NODE-B@ begin dup 0<> while
      {: rows:n :} state rows NODE-A@
      k 0 ?do state swap NODE-B@ loop {: cell:n :}
      plan state cell NODE-A@ sl TERM-FITS? if true exit then
      state rows NODE-B@
   repeat drop false ;

\ The store's slots, three per source.
: SLOTS ( ^plan -- n ) PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * ;

: SHAPES ( ^plan -- n ) PLAN-STORE @ STORE-SHAPES @ VEC:COUNT ;

\ Fix x's n verdicts, made zero at the first call in the work arena,
\ with the fix.
: VERDICTS ( ^plan ^fix n -- ^VEC:vector<u8> )
   {: plan x:^ n:n :}
   x FIX-VERDICTS @ MATCH nullable
      none OF
         plan WORK-AL n [type] u8 VEC:NEW-N {: vs:^ :}
         vs NULLABLE:SOME x FIX-VERDICTS ! vs
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Whether a term of fix x's column of VALUES item f fits the slot, store
\ slot at; found once per fix and slot.
: COLUMN-HOLDS? ( ^plan ^fix ^item n ^slot -- bool )
   {: plan x:^ f:^ at:n sl:^ :}
   plan x plan SLOTS VERDICTS at VEC:AT [:
      plan f ITEM-NODE @ x FIX-COLUMN @ sl COLUMN-FITS?
   ;] CACHED? ;

\ Whether shape sh holds IRIs, and whether it holds plain strings.
: HOLDS-KINDS ( ^shape -- bool bool )
   SHAPE-HOLDS @ MATCH holds
      any OF true true ENDOF
      uris OF true false ENDOF
      literals OF {: list:^ :}
         false list XSD-STRING$ LISTED$?
      ENDOF
   ;MATCH ;

\ Whether conjunct e is false or an error on text t as an IRI where iri
\ holds and as a plain string where plain does.
: TEXT-OUT? ( ^plan n bool bool str -- bool )
   {: plan e:n iri:bool plain:bool t:str :}
   iri if plan e V-IRI t DIES? 0= if false exit then then
   plain 0= if true exit then
   plan e V-STRING t DIES? ;

\ Whether conjunct e is false or an error on each term shape k holds;
\ false for a shape without `values`.
: VALUES-OUT? ( ^plan n n -- bool )
   {: plan e:n k:n :}
   plan k SHAPE@ {: sh:^ :}
   sh SHAPE-VALUES @ MATCH nullable
      none OF false ENDOF
      some OF {: list:^ :}
         sh HOLDS-KINDS {: iri:bool plain:bool :}
         list VEC:COUNT 0 ?do
            plan e iri plain list i VEC:AT MEMBER-NAME @ TEXT-OUT?
            0= if false unloop exit then
         loop true
      ENDOF
   ;MATCH ;

\ Whether conjunct e is false or an error on the term of JSON text t;
\ false for a literal that is no plain string.
: TERM-OUT? ( ^plan n str -- bool )
   {: plan e:n t:str :}
   plan t TEXT-KNOWN {: kt:^ :}
   kt IRI-OR-PLAIN? 0= if false exit then
   kt KNOWN-TERM-URI @ if V-IRI else V-STRING then {: c:n :}
   plan e c plan kt KNOWN-TEXT$ DIES? ;

\ Whether BY-TEST fix x's conjunct is false or an error on each term the
\ slot holds; found once per fix and shape for a column slot.
: TESTED-OUT? ( ^plan ^fix ^slot -- bool )
   {: plan x:^ sl:^ :}
   x FIX-TERM @ {: e:n :}
   sl SLOT-TERM? if plan e sl SLOT-TEXT @ TERM-OUT? exit then
   sl SLOT-SHAPE @ {: shape:n :}
   plan x plan SHAPES VERDICTS shape VEC:AT
   [: plan e shape VALUES-OUT? ;] CACHED? ;

\ Whether fix x leaves the slot, store slot at, holding none of its terms.
: FIX-OUT? ( ^plan ^fix n ^slot -- bool )
   {: plan x:^ at:n sl:^ :}
   x FIX-ITEM @ MATCH nullable
      some OF {: f:^ :} plan x f at sl COLUMN-HOLDS? 0= exit ENDOF
      none OF ENDOF
   ;MATCH
   x FIX-KIND @ {: kind:n :}
   kind BY-TEST = if plan x sl TESTED-OUT? exit then
   kind BY-TERM = if plan x FIX-TERM @ sl TERM-FITS? 0= exit then
   plan sl x FIX-TERM @ TAKES-ANY? 0= ;

\ Whether a fix of variable v leaves the slot, store slot at, holding none
\ of its terms.
: VAR-OUT? ( ^plan ^fixes n n ^slot -- bool )
   {: plan fx:^ v:n at:n sl:^ :}
   fx v FIRST-FIX begin dup 0 >= while
      fx FIXES-LIST @ swap VEC:AT {: x:^ :}
      plan x at sl FIX-OUT? if true exit then
      x FIX-NEXT @
   repeat drop false ;

\ Whether a fix of a variable of triple b leaves choice c's slot at its
\ part holding none of the fix's terms.
: UNFIXED? ( ^plan ^fixes ^item ^choice -- bool )
   {: plan fx:^ b:^ c:^ :}
   c CHOICE-SOURCE @ {: k:n :}
   plan k SOURCE@ {: r:^ :}
   b ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      b i COLUMN-PART {: part:n :}
      plan fx cols i VEC:AT BINDING-VAR @ k 3 * part + r part SOURCE-SLOT
      VAR-OUT? if true unloop exit then
   loop false ;

\ Kills each live choice of b UNFIXED? holds of.
: DROP-UNFIXED-CHOICES ( ^plan ^fixes ^item -- )
   {: plan fx:^ b:^ :}
   b ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan fx b c UNFIXED? if false c CHOICE-ALIVE ! then
      then
   loop ;

\ Kills each choice of the items and the given items UNFIXED? holds of,
\ by the fixes of them and the FILTERs, in the work arena until it returns.
: DROP-UNFIXED ( ^plan ^VEC:vector<item> nullable<VEC:vector<item>>
      ^VEC:vector<n> -- )
   {: plan items:^ given filters:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items NULLABLE:SOME given filters NULLABLE:SOME FIXES {: fx:^ :}
   fx FIXES-LIST @ VEC:COUNT 0<> if
      items given [:
         dup JOINED-TRIPLE? if
            >r plan fx r> DROP-UNFIXED-CHOICES
         else drop then
      ;] EACH-ITEM
   then work mark ARENA:CUT ;

: +ALIVE ( ^VEC:vector<u8> ^item -- )
   {: flags:^ it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if 1 else 0 then >U8 flags VEC:PUSH c!
   loop ;

\ One byte per choice of the items, in order, 1 where it is alive.
: ALIVE-FLAGS ( ^plan nullable<VEC:vector<item>> -- ^VEC:vector<u8> )
   {: plan items :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: flags:^ :}
   items MATCH nullable
      none OF ENDOF
      some OF {: its:^ :} its VEC:COUNT 0 ?do flags its i VEC:AT +ALIVE loop
      ENDOF
   ;MATCH flags ;

\ Sets the item's choices alive by the flags from k on; the index after.
: RESTORE-CHOICES ( ^VEC:vector<u8> n ^item -- n )
   {: flags:^ k:n it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      flags k i + VEC:AT c@ 0<> cs i VEC:AT CHOICE-ALIVE !
   loop k cs VEC:COUNT + ;

\ Sets the items' choices alive by the flags ALIVE-FLAGS gave.
: RESTORE-ALIVE ( nullable<VEC:vector<item>> ^VEC:vector<u8> -- )
   {: items flags:^ :}
   items MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: its:^ :}
   0 its VEC:COUNT 0 ?do
      flags swap its i VEC:AT RESTORE-CHOICES
   loop drop ;

\ Whether the item is a triple of a variable subject, a constant predicate
\ and object, with live choices, each reading a TYPE-RECORD?.
: TYPE-TRIPLE? ( ^plan ^item -- bool )
   {: plan a:^ :}
   a ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if false exit then
   a FIRST-LIVE 0< if false exit then
   a 0 PART-CLASS PART-VAR <> if false exit then
   a 1 PART-CLASS PART-IRI <> if false exit then
   plan TREE a 2 ITEM-PART CONSTANT? 0= if false exit then
   a ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ TYPE-RECORD? 0= if
            false unloop exit
         then
      then
   loop true ;

\ Whether the `carries` answers type triple a: an item's choices all read its
\ graph, and a type triple's hold its predicate as their p term.
: CARRIES-TYPE? ( ^plan ^item nullable<carry> -- bool )
   {: plan a:^ ca :}
   ca MATCH nullable
      none OF false ENDOF
      some OF {: carry:^ :}
         carry CARRY-GRAPH @ a ITEM-GRAPH @ STR:=
         plan a FIRST-LIVE SOURCE@ SOURCE-P @ SLOT-TEXT @
         carry CARRY-P @ STR:= and
      ENDOF
   ;MATCH ;

\ Whether every live choice of b holds type triple a's subject, whose
\ VARIABLE-NUMBER is number, at part j in a slot whose `carries` answers a.
: CARRIES-AT? ( ^plan ^item n ^item n -- bool )
   {: plan a:^ number:n b:^ j:n :}
   plan TREE {: state :}
   b j PART-CLASS PART-VAR <> if false exit then
   state a 0 ITEM-PART number b j ITEM-PART SAME-AS? 0= if false exit then
   b ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan a plan c CHOICE-SOURCE @ SOURCE@ j SOURCE-SLOT SLOT-CARRIES @
         CARRIES-TYPE? 0= if false unloop exit then
      then
   loop true ;

\ Whether a live choice of the item reads a constant of its triple from a
\ column.
: MATCHES-CONSTANT? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan TREE {: state :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ {: r:^ :}
         false 3 0 do
            state it i ITEM-PART CONSTANT? if r i SOURCE-SLOT SLOT-TERM? 0= or then
         loop if true unloop exit then
      then
   loop false ;

\ Whether a triple of item k's run, k or another of its subject,
\ MATCHES-CONSTANT?.
: ROW-MATCHED? ( ^plan ^VEC:vector<item> n -- bool )
   {: plan items:^ k:n :}
   plan TREE {: state :}
   items k VEC:AT 0 ITEM-PART {: subj:n :}
   items VEC:COUNT items k RUN-FIRST ?do
      items i VEC:AT {: x:^ :}
      x RUN-ITEM? 0= if false unloop exit then
      x JOINED-TRIPLE? if
         state x 0 ITEM-PART subj SAME-NODE? if
            plan x MATCHES-CONSTANT? if true unloop exit then
         then
      then
   loop false ;

\ Whether x, no type triple, as one may leave, has live choices, each reading
\ its subject by a `unique` column on a source type triple a is COVERED-BY?.
: ROW-PROVEN? ( ^plan ^item ^item -- bool )
   {: plan a:^ x:^ :}
   x FIRST-LIVE 0< if false exit then
   plan x TYPE-TRIPLE? if false exit then
   x ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ {: r:^ :}
         r SOURCE-S @ SLOT-UNIQUE? 0= if false unloop exit then
         plan a r COVERED-BY? 0= if false unloop exit then
      then
   loop true ;

\ Whether a triple of type triple k's run reads the row of k's subject,
\ ROW-PROVEN? by k.
: SUBJECT-READ? ( ^plan ^VEC:vector<item> n -- bool )
   {: plan items:^ k:n :}
   plan TREE {: state :}
   items k VEC:AT {: a:^ :}
   a 0 ITEM-PART {: subj:n :}
   items VEC:COUNT items k RUN-FIRST ?do
      items i VEC:AT {: x:^ :}
      x RUN-ITEM? 0= if false unloop exit then
      x JOINED-TRIPLE? if
         state x 0 ITEM-PART subj SAME-NODE? if
            plan a x ROW-PROVEN? if true unloop exit then
         then
      then
   loop false ;

\ Item k's CACHED? verdicts on ROW-MATCHED? and SUBJECT-READ?.
: MATCHED-VERDICT ( ^VEC:vector<u8> n -- ^u8 ) 2 * VEC:AT ;
: READ-VERDICT ( ^VEC:vector<u8> n -- ^u8 ) 2 * 1+ VEC:AT ;

\ Whether the verdicts found so far keep type triple ka from item kb's row.
: FOUND-STAYING? ( ^VEC:vector<u8> n n -- bool )
   {: asks:^ ka:n kb:n :}
   asks ka READ-VERDICT c@ 1 =  asks kb MATCHED-VERDICT c@ 2 =  and ;

\ Whether type triple ka stays from carrier kb's row.
: TYPE-STAYS? ( ^plan ^VEC:vector<item> ^VEC:vector<u8> n n -- bool )
   {: plan items:^ asks:^ ka:n kb:n :}
   asks kb MATCHED-VERDICT [: plan items kb ROW-MATCHED? ;] CACHED?
   if false exit then
   asks ka READ-VERDICT [: plan items ka SUBJECT-READ? ;] CACHED? ;

\ The part kb CARRIES-AT? for type triple ka, -1 for none or if ka TYPE-STAYS?.
\ kb is from ka's run: only a carrier there binds ka's subject where ka would.
: CARRIER-PART ( ^plan ^VEC:vector<item> ^VEC:vector<u8> n n -- n )
   {: plan items:^ asks:^ ka:n kb:n :}
   asks ka kb FOUND-STAYING? if -1 exit then
   items ka VEC:AT items kb VEC:AT {: a:^ b:^ :}
   ka kb =  b JOINED-TRIPLE? 0=  or  b FIRST-LIVE 0<  or if -1 exit then
   plan TREE a 0 ITEM-PART VARIABLE-NUMBER {: number:n :}
   -1 3 0 do plan a number b i CARRIES-AT? if drop i leave then loop {: j:n :}
   j 0< if -1 exit then
   plan items asks ka kb TYPE-STAYS? if -1 else j then ;

\ One byte per item, 1 where TYPE-TRIPLE? holds and another item carries it.
: TYPE-FLAGS ( ^plan ^VEC:vector<item> ^VEC:vector<u8>
      -- ^VEC:vector<u8> )
   {: plan items:^ asks:^ :}
   items VEC:COUNT {: n:n :}
   plan WORK-AL n [type] u8 VEC:NEW-N {: flags:^ :}
   n 0 ?do
      i {: k:n :}
      0 plan items k VEC:AT TYPE-TRIPLE? if
         n items k RUN-FIRST ?do
            items i VEC:AT RUN-ITEM? 0= if leave then
            plan items asks k i CARRIER-PART 0 >= if drop 1 leave then
         loop
      then >U8 flags k VEC:AT c!
   loop flags ;

\ The plan's type matches, made at the first ask by the statement's
\ allocator, as the list outlives a region.
: TYPE-MATCH-LIST ( ^plan -- ^VEC:vector<type-match> )
   {: plan :}
   plan PLAN-TYPE-MATCHES @ MATCH nullable
      none OF
         plan PLAN-STATEMENT @ TEXTS-AL @ 0 [type] type-match VEC:NEW
         dup NULLABLE:SOME plan PLAN-TYPE-MATCHES !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Gives the triple item a node of its own, equal to the one it has.
: OWN-NODE ( ^plan ^item -- )
   {: plan b:^ :}
   plan b ITEM-NODE @
   b 0 ITEM-PART b 1 ITEM-PART b 2 ITEM-PART TRIPLE-NODE
   b ITEM-NODE ! ;

\ Notes that item b's row matches constant c, a type triple's object, by
\ the `carries` key of its slot at part j, unless noted.
: +CARRY ( ^plan ^item n n -- )
   {: plan b:^ j:n c:n :}
   plan TYPE-MATCH-LIST {: list:^ :}
   false list VEC:COUNT 0 ?do
      list i VEC:AT {: e:^ :}
      e TYPE-MATCH-TRIPLE @ b ITEM-NODE @ = if
         e TYPE-MATCH-PART @ j =  e TYPE-MATCH-NODE @ c =  and if
            drop unloop exit
         then drop true
      then
   loop 0= if plan b OWN-NODE then
   list VEC:PUSH {: e:^ :}
   b ITEM-NODE @ e TYPE-MATCH-TRIPLE !
   j e TYPE-MATCH-PART !  c e TYPE-MATCH-NODE ! ;

\ Whether item k, flagged, moves its object into the row of an item not
\ flagged that carries it, the first such, noting it there.
: CARRIED? ( ^plan ^VEC:vector<item> ^VEC:vector<u8> ^VEC:vector<u8> n
      -- bool )
   {: plan items:^ asks:^ flags:^ k:n :}
   items k VEC:AT {: a:^ :}
   items VEC:COUNT items k RUN-FIRST ?do
      items i VEC:AT {: b:^ :}
      b RUN-ITEM? 0= if false unloop exit then
      flags i VEC:AT c@ 0= if
         plan items asks k i CARRIER-PART {: j:n :}
         j 0 >= if
            plan b j  a 2 ITEM-PART +CARRY
            true unloop exit
         then
      then
   loop false ;

\ Drops each type triple another triple of the group carries, the others
\ kept in order. Every type triple is decided before any item moves, as
\ CARRIED? reads each item under its own flag.
: DROP-CARRIED ( ^plan ^VEC:vector<item> -- )
   {: plan items:^ :}
   items VEC:COUNT {: n:n :}
   plan WORK-AL n 2 * [type] u8 VEC:NEW-N {: asks:^ :}
   plan items asks TYPE-FLAGS {: flags:^ :}
   plan WORK-AL n [type] u8 VEC:NEW-N {: drops:^ :}
   n 0 ?do
      flags i VEC:AT c@ 0<> if plan items asks flags i CARRIED?
      else false then bool>n >U8 drops i VEC:AT c!
   loop
   [type] item width>n {: w:n :}
   0 n 0 ?do
      drops i VEC:AT c@ 0= if
         dup i <> if
            items i VEC:AT BYTE-VIEW over items swap VEC:AT BYTE-VIEW w BYTE-COPY
         then 1+
      then
   loop items swap VEC:RESIZE-N ;

\ Narrows the items as one group with the given items under the group's
\ FILTER nodes; the given items keep their choices.
: NARROW ( ^plan ^VEC:vector<item> nullable<VEC:vector<item>> ^VEC:vector<n>
      -- )
   {: plan items:^ given filters:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan given ALIVE-FLAGS {: flags:^ :}
   plan items given filters DROP-UNFIXED
   plan items given DROP-UNFILLED plan items given PRUNE
   plan items DROP-CARRIED
   given flags RESTORE-ALIVE work mark ARENA:CUT ;

;package
