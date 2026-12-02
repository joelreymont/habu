\ Narrowing a triple's candidates before shape inference: pins and fixed
\ term sets.
\
\ A variable fixed to a set of terms, by a joined VALUES column with no
\ UNDEF, a BIND of a constant or, where neither fixes it, its first
\ FILTER conjunct `=` of it and a constant `=` finds equal to no other
\ term, narrows as those constants would:
\ before shape inference a joined triple loses each candidate whose slot
\ at that variable holds none of them. Before shape inference a joined
\ triple loses each candidate whose `cols` entry has `only` {k, N} once
\ an IRI i is pinned in column k of its row, N does not list i and
\ another entry's `only` on k of the slot lists it: the triple's own
\ constant at a slot keyed on k pins it, and so does that of another
\ joined triple of its subject whose every candidate reads the row by the
\ same unique subject slot. A nested group's items
\ are narrowed with its parent's joined items before it, as one group,
\ the parent's items keeping their choices; an EXISTS group, a subquery
\ and a walk step are narrowed alone.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/emit-plan.f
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

\ A subject node's pins; the verdict at k*3+j says whether they leave
\ record k's slot j's `only` entry empty: 0 undecided, 1 no, 2 yes.
STRUCTURE pinned DERIVE addr
   FIELD subject n
   FIELD pins ^VEC:vector<pin>
   FIELD verdicts ^VEC:vector<u8>
;STRUCTURE

\ The column slot's `only`, none for a term slot.
: SLOT-ONLY ( slot -- nullable<key> )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool d:str :} o ENDOF
      term OF drop NULLABLE:NONE ENDOF
   ;MATCH ;

\ Whether the slot's `only` is on column k and lists the node.
: ONLY-LISTS? ( ^plan slot str n -- bool )
   {: plan sl k:str node:n :}
   sl SLOT-ONLY MATCH nullable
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

\ Whether the triple pins, at a slot of r keyed on o's column, an IRI
\ that leaves r's entry o at slot j empty.
: OWN-PIN? ( ^plan n ^source n ^key -- bool )
   {: plan triple:n r:^ j:n o:^ :}
   3 0 do
      r i SLOT@ o KEY-COL @ KEYED-ON? if
         plan r j o plan TREE triple i PART EXCLUDES?
         if true unloop exit then
      then
   loop false ;

\ Whether record ra reads r's row through a unique subject slot, with
\ slot m keyed on column k.
: ROW-SLOT? ( ^source ^source n str -- bool )
   {: ra:^ r:^ m:n k:str :}
   ra SOURCE-ORIGIN @ ORIGIN-FROM @ r SOURCE-ORIGIN @ ORIGIN-FROM @ STR:=
   0= if false exit then
   ra SOURCE-S @ @ r SOURCE-S @ @ SAME-SLOT?
   ra SOURCE-S @ @ SLOT-UNIQUE? and
   ra m SLOT@ k KEYED-ON? and ;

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
: SAME-PIN? ( ^plan ^VEC:vector<pin> ^source str n -- bool )
   {: plan pins:^ ra:^ k:str iri:n :}
   pins VEC:COUNT 0 ?do
      pins i VEC:AT {: p:^ :}
      plan p PIN-IRI @ iri SAME-NODE?
      p PIN-ROW @ ra p PIN-SLOT @ k ROW-SLOT? and
      if true unloop exit then
   loop false ;

\ The subject node's `pinned`, none when it has no pins.
: FIND-PINNED ( ^plan ^VEC:vector<pinned> n -- nullable<pinned> )
   {: plan pinned:^ subj:n :}
   pinned VEC:COUNT 0 ?do
      pinned i VEC:AT {: g:^ :}
      plan g PINNED-SUBJECT @ subj SAME-NODE? if
         g NULLABLE:SOME unloop exit
      then
   loop NULLABLE:NONE ;

\ A new `pinned` of the subject node, no pins and every verdict 0.
: NEW-PINNED ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   pinned VEC:PUSH {: g:^ :}
   subj g PINNED-SUBJECT !
   plan WORK-AL 0 [type] pin VEC:NEW g PINNED-PINS !
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * {: n:n :}
   plan WORK-AL n [type] u8 VEC:NEW g PINNED-VERDICTS !
   g ;

\ The subject node's `pinned`, made when none.
: PINNED-FOR ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   plan pinned subj FIND-PINNED MATCH nullable
      none OF plan pinned subj NEW-PINNED ENDOF
      some OF ENDOF
   ;MATCH ;

\ Pushes the pin into the subject's pins unless an equal pin, one that
\ kills exactly the choices this one would, is there.
: ADD-PIN ( ^plan ^VEC:vector<pinned> n ^source n str n -- )
   {: plan pinned:^ subj:n ra:^ m:n k:str iri:n :}
   plan pinned subj PINNED-FOR PINNED-PINS @ {: pins:^ :}
   plan pins ra k iri SAME-PIN? 0= if pins ra m iri PUSH-PIN then ;

\ Pins the IRI at slot m of triple a among its subject's pins when every
\ live choice of a reads ra's row, slot m keyed on its column there.
: +PIN ( ^plan ^VEC:vector<pinned> ^item ^source n -- )
   {: plan pinned:^ a:^ ra:^ m:n :}
   plan TREE {: state :}
   state a ITEM-NODE @ m PART {: iri:n :}
   state iri NODE-K N-IRI <> if exit then
   state a ITEM-NODE @ 0 PART {: subj:n :}
   ra m SLOT@ SLOT-KEY MATCH nullable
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
: PINS ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- ^VEC:vector<pinned> )
   {: plan items:^ given:^ :}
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

\ Whether the subject's pins leave record k's entry o at slot j empty,
\ decided at the first call and kept.
: VERDICT? ( ^plan ^pinned n n ^key -- bool )
   {: plan g:^ k:n j:n o:^ :}
   g PINNED-VERDICTS @ k 3 * j + VEC:AT {: v:^ :}
   v c@ 0= if
      plan g plan k SOURCE@ j o PINS-EXCLUDE? if 2 else 1 then v c!
   then
   v c@ 2 = ;

\ Whether item b's own constant, or one of its subject's pins g,
\ leaves record k's entry o at slot j empty.
: PINNED-OUT? ( ^plan nullable<pinned> ^item n n ^key -- bool )
   {: plan g b:^ k:n j:n o:^ :}
   plan b ITEM-NODE @ plan k SOURCE@ j o OWN-PIN? if true exit then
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
      r j SLOT@ SLOT-ONLY MATCH nullable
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
   plan TREE b ITEM-NODE @ 0 PART {: subj:n :}
   plan pinned subj FIND-PINNED {: g :}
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
: DROP-UNFILLED ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- )
   {: plan items:^ given:^ :}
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
      {: list:n :} state list NODE-A@
      k 0 ?do state swap NODE-B@ loop {: cell:n :}
      state state cell NODE-A@ NODE-K N-UNDEF = if true exit then
      state list NODE-B@
   repeat drop false ;

\ A VALUES item's column or, with no item and column -1, a BIND's or a
\ FILTER equality's constant term, fixing a variable; next indexes the
\ variable's next fix, else -1.
STRUCTURE fix DERIVE addr
   FIELD item ^item
   FIELD column n
   FIELD term n
   FIELD next n
   \ A VALUES fix's: per store slot, 0 until found, then 1 when a term of
   \ its column fits the slot, else 2; NULL-PTR until first read.
   FIELD verdicts ^VEC:vector<u8>
;STRUCTURE

\ The fixes NARROW reads: heads holds each variable's first fix, else -1.
STRUCTURE fixes DERIVE addr
   FIELD heads ^VEC:vector<n>
   FIELD list ^VEC:vector<fix>
;STRUCTURE

\ Adds a fix of variable v as its first.
: +FIX ( ^fixes n ^item n n -- )
   {: fx:^ v:n f:^ k:n term:n :}
   fx FIXES-LIST @ {: list:^ :}
   fx FIXES-HEADS @ v VEC:AT {: head:^ :}
   list VEC:PUSH {: x:^ :}
   f x FIX-ITEM ! k x FIX-COLUMN ! term x FIX-TERM !
   head @ x FIX-NEXT ! NULL-PTR x FIX-VERDICTS !
   list VEC:COUNT 1- head ! ;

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
   f ITEM-DATA @ {: node:n :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      plan state list NODE-A@ FOUND-VAR {: v:n :}
      v 0 >= if
         state state node NODE-B@ k UNDEF-AT? 0= if
            fx v f k 0 +FIX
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
   fx v NULL-PTR -1 value +FIX ;

\ Adds the fix of `a = b` when a is a variable with no fix and b UNTYPED?:
\ any one fix is a condition a's slot must meet, so one suffices.
: +EQUAL-FIX ( ^plan ^fixes n n -- )
   {: plan fx:^ a:n b:n :}
   plan b UNTYPED? 0= if exit then
   plan a FOUND-VAR {: v:n :}
   v 0< if exit then
   fx FIXES-HEADS @ v VEC:AT @ 0 >= if exit then
   fx v NULL-PTR -1 b +FIX ;

\ Adds the fixes of FILTER test e: each conjunct, through `&&` alone,
\ that is `=` of a variable and an UNTYPED? constant.
: +FILTER-FIXES ( ^plan ^fixes n -- )
   {: plan fx:^ e:n :}
   plan TREE {: state :}
   state e s" &&" INFIX? if
      plan fx state e NODE-A@ RECURSE
      plan fx state e NODE-B@ RECURSE exit
   then
   state e s" =" INFIX? 0= if exit then
   state e NODE-A@ state e NODE-B@ {: a:n b:n :}
   plan fx a b +EQUAL-FIX plan fx b a +EQUAL-FIX ;

: +FIXES ( ^plan ^fixes ^item -- )
   {: plan fx:^ it:^ :}
   it ITEM-KIND @ {: k:kind :}
   k KIND-VALUES KIND-EQ k KIND-NARROWING KIND-EQ or if
      plan fx it +DATA-FIXES exit
   then
   k KIND-BIND KIND-EQ if plan fx it +BIND-FIX then ;

\ The fixes of the VALUES and BINDs of the items and the given items, then
\ of the group's FILTER nodes, in the work arena.
: FIXES ( ^plan ^VEC:vector<item> ^VEC:vector<item> ^VEC:vector<n>
      -- ^fixes )
   {: plan items:^ given:^ filters:^ :}
   plan WORK-AL {: al:^ :}
   al [type] fixes ALLOC:NEW {: fx:^ :}
   plan PLAN-VARIABLES @ VEC:COUNT {: n:n :}
   al n [type] n VEC:NEW {: heads:^ :}
   n 0 ?do -1 heads i VEC:AT ! loop
   heads fx FIXES-HEADS !
   al 0 [type] fix VEC:NEW fx FIXES-LIST !
   items given [: >r plan fx r> +FIXES ;] EACH-ITEM
   filters VEC:COUNT 0 ?do
      plan fx plan TREE filters i VEC:AT @ NODE-A@ +FILTER-FIXES
   loop fx ;

\ Whether a term in column k of the data block's rows fits the slot.
: COLUMN-FITS? ( ^plan n n slot -- bool )
   {: plan node:n k:n sl :}
   plan TREE {: state :}
   state node NODE-B@ begin dup 0<> while
      {: rows:n :} state rows NODE-A@
      k 0 ?do state swap NODE-B@ loop {: cell:n :}
      plan state cell NODE-A@ sl TERM-FITS? if true exit then
      state rows NODE-B@
   repeat drop false ;

\ The store's slots, three per source.
: SLOTS ( ^plan -- n ) PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * ;

\ The VALUES fix's verdicts, made zero at the first call in the work
\ arena, with the fix.
: VERDICTS ( ^plan ^fix -- ^VEC:vector<u8> )
   {: plan x:^ :}
   x FIX-VERDICTS @ {: had:^ :}
   had NULL-PTR <> if had exit then
   plan WORK-AL plan SLOTS [type] u8 VEC:NEW {: vs:^ :}
   vs x FIX-VERDICTS ! vs ;

\ Whether a term of fix x's column fits the slot, store slot at; found
\ once per fix and slot.
: COLUMN-HOLDS? ( ^plan ^fix n slot -- bool )
   {: plan x:^ at:n sl :}
   x FIX-ITEM @ {: f:^ :}
   plan x VERDICTS at VEC:AT {: v:^ :}
   v c@ 0<> if v c@ 1 = exit then
   plan f ITEM-DATA @ x FIX-COLUMN @ sl COLUMN-FITS? {: fits:bool :}
   fits if 1 else 2 then v c! fits ;

\ Whether fix x leaves the slot, store slot at, holding none of its terms.
: FIX-OUT? ( ^plan ^fix n slot -- bool )
   {: plan x:^ at:n sl :}
   x FIX-ITEM @ NULL-PTR = if
      plan x FIX-TERM @ sl TERM-FITS? 0= exit
   then
   plan x at sl COLUMN-HOLDS? 0= ;

\ Whether a fix of variable v leaves the slot, store slot at, holding none
\ of its terms.
: VAR-OUT? ( ^plan ^fixes n n slot -- bool )
   {: plan fx:^ v:n at:n sl :}
   fx FIXES-HEADS @ v VEC:AT @ begin dup 0 >= while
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
   b ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan TREE b ITEM-NODE @ i VAR-PART {: part:n :}
      plan fx cols i VEC:AT BINDING-VAR @ k 3 * part + r part SLOT@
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
: DROP-UNFIXED ( ^plan ^VEC:vector<item> ^VEC:vector<item>
      ^VEC:vector<n> -- )
   {: plan items:^ given:^ filters:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items given filters FIXES {: fx:^ :}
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
      cs i VEC:AT CHOICE-ALIVE @ if 1 else 0 then flags VEC:PUSH c!
   loop ;

\ One byte per choice of the items, in order, 1 where it is alive.
: ALIVE-FLAGS ( ^plan ^VEC:vector<item> -- ^VEC:vector<u8> )
   {: plan items:^ :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: flags:^ :}
   items LEN 0 ?do flags items i VEC:AT +ALIVE loop flags ;

\ Sets the item's choices alive by the flags from k on; the index after.
: RESTORE-CHOICES ( ^VEC:vector<u8> n ^item -- n )
   {: flags:^ k:n it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      flags k i + VEC:AT c@ 0<> cs i VEC:AT CHOICE-ALIVE !
   loop k cs VEC:COUNT + ;

\ Sets the items' choices alive by the flags ALIVE-FLAGS gave.
: RESTORE-ALIVE ( ^VEC:vector<item> ^VEC:vector<u8> -- )
   {: items:^ flags:^ :}
   0 items LEN 0 ?do
      flags swap items i VEC:AT RESTORE-CHOICES
   loop drop ;

\ Narrows the items as one group with the given items, which may be
\ NULL-PTR, under the group's FILTER nodes; the given items keep their
\ choices.
: NARROW ( ^plan ^VEC:vector<item> ^VEC:vector<item> ^VEC:vector<n>
      -- )
   {: plan items:^ given:^ filters:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan given ALIVE-FLAGS {: flags:^ :}
   plan items given filters DROP-UNFIXED
   plan items given DROP-UNFILLED plan items given PRUNE
   given flags RESTORE-ALIVE work mark ARENA:CUT ;

;package
