\ What is read after a point: marks, the bindings still needed and the
\ unread ones dropped.
\
\ The CTE a union's arms join, a walk's rest, those of a union joined
\ branch by branch and a volatile BIND's, SELECT expression's or FILTER's,
\ writes only the bindings read after it, decided from the items built and the
\ syntax still ahead; an evaluated variable nothing reads and no
\ substitution meets has no column, in a CTE or a lateral.
\
\ The reads of the levels below a group and the joined groups sharing its
\ items hold while that group stands, with no OPTIONAL set aside: a level
\ changes only while it, or a joined group sharing its items, is the top
\ one, and a blank node made meanwhile is none they read, a label being one
\ group's. The substitution changes only around an EXISTS or a MINUS,
\ whose level stops the scan, and while a union's arms are written, which marks
\ nothing; the nodes uncounted for one NEEDED lie in the top's FILTERs; and
\ a HAVING becomes and stops being the plan's node only while its query's
\ level is the top.
\
\ The plan's lower marks are plain, ended or tracked; its upper marks plain,
\ ended or popped. A pop of the level above plain marks ends lower ones and
\ pops upper ones, noting their level, as does a chain's end for those up to
\ its level; before a chain's arm popped upper marks end, and between two of
\ its arms those popped at its level become plain. Marks hold only under the
\ GRAPHs they were made under. A miss that finds the lower marks ended with
\ levels to keep above the scan's last, or a hit on them more than two levels
\ below under with levels to carry, tracks them: each level then carried into
\ them writes them in place, logging each byte it changes, and a pop of the
\ level above them steps them back to the level below the top's items group,
\ where they hold what a fresh walk finds; a step below where tracking began
\ ends them. A miss on tracked marks tracks them afresh. A hit nearer under
\ walks on at most two levels, so a nest's walks stay linear.
\
\ A sub-SELECT's level stops the scan too, so no scan crosses a frame: what
\ the frame around reads of its names is found once, by a scan of the levels
\ below it, and holds while it stands, those levels unchanged and nothing set
\ aside then, a set-aside needing exactly two levels.
\
\ Marks are sets: a read marks its name whatever comes before it, its order
\ changing only counts. A LATE loop's reads are found where a run of unions
\ joining by arms starts, those of the unfolded items that read their columns
\ alone, unions among them, counted and the rest kept; a union's reads end as
\ it folds, its counts lowered, so a binding is read while it is fresh, kept
\ or counted.
\
\ The FILTERs of an EXISTS's group hold the EXISTS nested in them, each
\ asked in turn whether its FILTERs read a variable. The read index numbers
\ the reads of names at and below FILTERs once, in walk order, and keeps each
\ name's numbers sorted; a FILTER met spans those of its own, so whether it
\ reads a name is a search of that name's numbers within its span. A
\ sub-SELECT's parts, whose reads but its names those above it do not count,
\ are numbered after the rest. No FILTER holds an aggregate, and no variable
\ the substitution merges is a blank node, a label being one group's: the
\ index keeps names alone. Syntax nodes do not change, so a span holds until
\ FILTERs PARSE made outside the index are asked about, which numbers theirs
\ afresh; a FILTER made later, a VALUES's IN, holds no EXISTS, and one the
\ index does not span is marked when asked.

require src/lib/sparql/parse.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/hashmap.f
require src/lib/sparql/pattern.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-filter.f

package SPARQL
private

\ Marks for a CTE point in the work arena.
: NEW-MARKS ( ^plan -- )
   {: plan :}
   plan WORK-AL {: al:^ :}
   al [type] marks ALLOC:NEW {: m:^ :}
   al plan TREE VAR-COUNT 1+ ALLOC:BYTES drop m MARKS-NAMES !
   al plan TREE VAR-COUNT 1+ ALLOC:BYTES drop m MARKS-COUNTS !
   al plan PLAN-VARIABLES @ VEC:COUNT ALLOC:BYTES drop m MARKS-BLANKS !
   false m MARKS-ALL ! 1 m MARKS-ADDS !
   m plan PLAN-MARKS ! ;

\ Makes lower marks in the syntax's arena, which no region's end or CTE
\ point's cut frees; blanks hold room for the plan's variables.
: NEW-LOWER-MARKS ( ^plan -- ^lower-marks )
   {: plan :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] lower-marks ALLOC:NEW {: lm:^ :}
   al [type] marks ALLOC:NEW {: m:^ :}
   al plan TREE VAR-COUNT 1+ ALLOC:BYTES drop m MARKS-NAMES !
   al plan TREE VAR-COUNT 1+ ALLOC:BYTES drop m MARKS-COUNTS !
   1 m MARKS-ADDS !  m lm LOWER-MARKS-MARKS !
   al VEC:NEW-BYTES {: bs:^ :}
   bs plan PLAN-VARIABLES @ VEC:CAP VEC:RESERVE-N  bs lm LOWER-MARKS-BLANKS !
   lm ;

\ Copies marks a to b, the marks of the first n blanks.
: COPY-MARKS ( ^plan ^marks ^marks n -- )
   {: plan a:^ b:^ blanks:n :}
   a MARKS-NAMES @ b MARKS-NAMES @ plan TREE VAR-COUNT 1+ BYTE-COPY
   a MARKS-COUNTS @ b MARKS-COUNTS @ plan TREE VAR-COUNT 1+ BYTE-COPY
   a MARKS-BLANKS @ b MARKS-BLANKS @ blanks BYTE-COPY
   a MARKS-ALL @ b MARKS-ALL ! ;

\ Logs entry e in the plan's undo.
: LOGGED ( ^plan n -- )
   {: plan e:n :} e >U32 plan PLAN-UNDO @ UNDO-OLD @ VEC:PUSH ! ;

\ Stores new at byte k of array arr, at a, of tracked marks, logging a
\ change.
: LOGGED! ( ^plan ^u8 n n n -- )
   {: plan a:^ new:n arr:n k:n :}
   a k + c@ {: was:n :}
   was new = if exit then
   plan was arr k UNDO-ENTRY LOGGED  new >U8 a k + c! ;

\ Stores new at byte k of array arr, at a, of the plan's marks.
: MARK! ( ^plan ^u8 n n n -- )
   {: plan a:^ new:n arr:n k:n :}
   plan PLAN-MARKS @ plan PLAN-TRACKED @ =
   if plan a new arr k LOGGED! exit then  new >U8 a k + c! ;

\ Marks every variable read.
: ALL-READ ( ^plan -- )
   {: plan :}
   plan PLAN-MARKS @ {: m:^ :}
   m MARKS-ALL @ if exit then
   m plan PLAN-TRACKED @ = if plan 0 3 0 UNDO-ENTRY LOGGED then
   true m MARKS-ALL ! ;

\ Marks the name numbered k read, its count saturating at 2. The most
\ frequent write, it stores in place, not through MARK!'s call.
: +NUMBER-READ ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-MARKS @ {: m:^ :}
   m MARKS-COUNTS @ k + {: c:^ :}
   c c@ m MARKS-ADDS @ + 2 min
   m plan PLAN-TRACKED @ = if
      plan m MARKS-COUNTS @ rot 1 k LOGGED!
      plan m MARKS-NAMES @ 1 0 k LOGGED! exit
   then >U8 c c!  1 m MARKS-NAMES @ k + c! ;

: +BLANK-READ ( ^plan n -- )
   {: plan var:n :}
   plan PLAN-MARKS @ {: m:^ :}
   m plan PLAN-TRACKED @ = if
      plan m MARKS-BLANKS @ 1 2 var LOGGED! exit
   then 1 m MARKS-BLANKS @ var + c! ;

: BLANK-VAR? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ 1 < ;

\ The syntax number of a variable's name.
: NAME-NUMBER ( ^plan n -- n )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ ;

: +VAR-READ ( ^plan n -- )
   {: plan var:n :}
   plan var BLANK-VAR? if plan var +BLANK-READ exit then
   plan plan var NAME-NUMBER +NUMBER-READ ;

\ Marks a variable or blank node read; another term reads nothing.
: +TERM-READ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node NODE-K {: kind:n :}
   kind N-VAR = if plan plan TREE node NODE-VALUE@ +NUMBER-READ exit then
   kind N-BNODE <> if exit then
   plan node plan PLAN-FRAME @ FIND-IN {: var:n :}
   var -1 > if plan var +BLANK-READ then ;

\ Whether node n is COUNT(DISTINCT *), which reads every variable.
: ALL-COUNTED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K N-CALL <> if false exit then
   state node NODE-FLAGS@ {: flags:n :}
   flags F-STAR and 0<> flags F-DISTINCT and 0<> and ;

: +NAMES-READ ( ^plan n -- )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-NAMES begin dup 0<> while
      {: list:n :} plan state list NODE-A@ +TERM-READ
      state list NODE-B@
   repeat drop ;

\ Whether node n needs no walk, being none or a term leaf the uncounted
\ list lacks; marks such a leaf read.
: +LEAF-READ? ( ^plan nullable<VEC:vector<n>> n -- bool )
   {: plan uncounted node:n :}
   node 0= if true exit then
   plan TREE node NODE-K TERM-KIND? 0= if false exit then
   uncounted node NUMBER-LISTED? if false exit then
   plan node +TERM-READ true ;

\ Marks each variable at or below node n read, an EXISTS's group's too,
\ but of a subquery only its names and of an alias only its expression;
\ a read in a repeated FILTER or conjunct, or in an uncounted one, is not
\ counted.
: +NODE-READS ( ^plan n -- )
   {: plan top:n :}
   plan TREE {: state :}
   plan PLAN-MARKS @ {: m:^ :} m MARKS-ADDS @ {: adds:n :}
   plan PLAN-LATER @ MATCH nullable
      none OF INDEXES ENDOF
      some OF LATER-UNCOUNTED @ ENDOF
   ;MATCH {: uncounted :}
   top begin dup 0<> while
      {: node:n :}
      state node REPEATED? uncounted node NUMBER-LISTED? or
      if 0 m MARKS-ADDS ! then
      plan node +TERM-READ
      state node ALL-COUNTED? if plan ALL-READ then
      state node NODE-K {: kind:n :}
      kind N-SELECT = if plan node +NAMES-READ then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      kind N-SELECT = if 0 else
         kind N-ALIAS <> if
            plan uncounted one +LEAF-READ?
            0= if plan one RECURSE then
         then
         plan uncounted two +LEAF-READ?
         0= if plan two RECURSE then
         plan uncounted three +LEAF-READ?
         0= if plan three RECURSE then
         plan uncounted next +LEAF-READ? if 0 else next then
      then
   repeat drop adds m MARKS-ADDS ! ;

\ +NODE-READS, its reads counted where counted holds.
: +READS-WHERE ( ^plan n bool -- )
   {: plan node:n counted:bool :}
   plan PLAN-MARKS @ {: m:^ :} m MARKS-ADDS @ {: adds:n :}
   counted 0= if 0 m MARKS-ADDS ! then
   plan node +NODE-READS  adds m MARKS-ADDS ! ;

\ Whether marks m hold every name read, or the name numbered k read.
: NAME-MARKED? ( ^marks n -- bool )
   {: m:^ k:n :}
   m MARKS-ALL @ if true exit then
   m MARKS-NAMES @ k + c@ 0<> ;

\ Whether the substitution binds a variable of name k.
: OUTER-NAMED? ( ^plan n -- bool )
   {: plan k:n :}
   plan PLAN-OUTER @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: l:^ :} l LAYER-BINDINGS @ {: bs:^ :}
            bs VEC:COUNT 0 ?do
               plan bs i VEC:AT BINDING-VAR @ NAME-NUMBER k = if
                  true unloop exit
               then
            loop l LAYER-UNDER @ true
         ENDOF
      ;MATCH
   while repeat drop false ;

\ Marks what e, bound to node v's variable, reads; counted only where v is
\ read, its readers marked first, or the substitution binds it. A variable e
\ is read as often as v, a copy's reads being its value's.
: +BOUND-READS ( ^plan n n -- )
   {: plan e:n v:n :}
   plan TREE v NODE-VALUE@ {: k:n :}
   plan PLAN-MARKS @ {: m:^ :}
   m k NAME-MARKED? if true else plan k OUTER-NAMED? then {: counted:bool :}
   counted plan TREE e NODE-K N-VAR = and if
      m MARKS-ADDS @ {: adds:n :}
      m MARKS-COUNTS @ k + c@ m MARKS-ALL @ if 1+ then 1 max adds *
      m MARKS-ADDS !  plan e +NODE-READS  adds m MARKS-ADDS ! exit
   then
   plan e counted +READS-WHERE ;

\ The cells of list, in order, in the work arena.
: LIST-CELLS ( ^plan n -- ^VEC:vector<n> )
   {: plan list:n :}
   plan TREE {: state :}
   plan WORK-AL 0 [type] n VEC:NEW {: cells:^ :}
   cells state list LIST-LENGTH VEC:RESERVE-N
   list begin dup 0<> while dup cells VEC:PUSH ! state swap NODE-B@ repeat
   drop cells ;

\ Marks the variables pattern n binds that the bindings around it meet;
\ MINUS and FILTER bind none.
: +SCOPE-READS ( ^plan n -- )
   {: plan part:n :}
   plan TREE {: state :}
   state part NODE-K case
      N-GROUP of
         state part NODE-A@ begin dup 0<> while
            {: list:n :} plan state list NODE-A@ RECURSE
            state list NODE-B@
         repeat drop
      endof
      N-UNION of
         plan state part NODE-A@ RECURSE plan state part NODE-B@ RECURSE
      endof
      N-OPTIONAL of plan state part NODE-A@ RECURSE endof
      N-GRAPH of
         plan state part NODE-A@ +TERM-READ
         plan state part NODE-B@ RECURSE
      endof
      N-BIND of plan state part NODE-B@ +TERM-READ endof
      N-SELECT of plan part +NAMES-READ endof
      N-MINUS of endof
      N-FILTER of endof
      \ A triple, an object list, a collection or a VALUES.
      plan part +NODE-READS
   endcase ;

: +GROUP-FILTER-READS ( ^plan n -- )
   {: plan group:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if plan part +NODE-READS then
      state list NODE-B@
   repeat drop ;

\ Marks what a part after the one compiling reads of it.
: +PART-READS ( ^plan n -- )
   {: plan part:n :}
   plan TREE {: state :}
   state part NODE-K case
      N-OPTIONAL of
         plan part +SCOPE-READS
         plan state part NODE-A@ +GROUP-FILTER-READS
      endof
      N-MINUS of plan state part NODE-A@ +SCOPE-READS endof
      N-BIND of plan state part NODE-A@ state part NODE-B@ +BOUND-READS endof
      N-FILTER of plan part +NODE-READS endof
      plan part +SCOPE-READS
   endcase ;

: +FILTER-READS ( ^plan nullable<VEC:vector<n>> -- )
   {: plan list :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: fs:^ :}
   fs VEC:COUNT 0 ?do plan fs i VEC:AT @ +NODE-READS loop ;

\ Whether term node n reads the variable, as +TERM-READ marks it.
: READS-VAR? ( ^plan n n -- bool )
   {: plan node:n var:n :}
   plan TREE node NODE-K {: kind:n :}
   kind N-VAR = if
      plan var BLANK-VAR? 0=
      plan TREE node NODE-VALUE@ plan var NAME-NUMBER = and exit
   then
   kind N-BNODE <> if false exit then
   plan node plan PLAN-FRAME @ FIND-IN var = ;

\ How many times the nodes at and below n read the variable: once at each
\ place +NODE-READS marks, but none in a repeated FILTER or conjunct.
: NODE-READ-COUNT ( ^plan n n -- n )
   {: plan top:n var:n :}
   plan TREE {: state :}
   0 top begin dup 0<> while
      {: node:n :}
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      state node REPEATED? if 0 else
         plan node var READS-VAR? if 1+ then
         state node ALL-COUNTED? if 1+ then
         state node NODE-K {: kind:n :}
         kind N-SELECT = if
            state node QUERY-NAMES begin dup 0<> while
               {: list:n :}
               plan state list NODE-A@ var READS-VAR? if 1+ then
               state list NODE-B@
            repeat drop 0
         else
            kind N-ALIAS <> if plan one var RECURSE + then
            plan two var RECURSE + plan three var RECURSE + next
         then
      then
   repeat drop ;

: FILTER-READ-COUNT ( ^plan ^VEC:vector<n> n -- n )
   {: plan fs:^ var:n :}
   0 fs VEC:COUNT 0 ?do plan fs i VEC:AT @ var NODE-READ-COUNT + loop ;

: +COLUMN-READS ( ^plan nullable<VEC:vector<binding>> -- )
   {: plan list :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do plan cols i VEC:AT BINDING-VAR @ +VAR-READ loop ;

: +ENDS-READ ( ^plan n -- )
   {: plan triple:n :}
   plan TREE {: state :}
   plan state triple NODE-A@ +TERM-READ
   plan state triple NODE-C@ +TERM-READ ;

\ Marks what the item reads as it folds: a walk's ends, a BIND's
\ expression, a MINUS what its group binds, else its columns and an
\ OPTIONAL's FILTERs.
: +ITEM-READS ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-KIND @ {: k:kind :}
   k KIND-PATH-WALK KIND-EQ if plan it ITEM-NODE @ +ENDS-READ exit then
   k KIND-MINUS KIND-EQ if
      plan plan TREE it ITEM-NODE @ NODE-A@ +SCOPE-READS exit
   then
   k KIND-BIND KIND-EQ if
      plan TREE it ITEM-NODE @ {: state e:n :}
      plan state e NODE-A@ state e NODE-B@ +BOUND-READS exit
   then
   plan it ITEM-COLUMNS @ +COLUMN-READS
   k KIND-OPTIONAL KIND-EQ if plan it ITEM-FILTERS @ +FILTER-READS then ;

\ Marks what an item built around the pattern compiling reads of it: an
\ OPTIONAL's columns, a BIND's variable, a MINUS nothing, else as folding.
: +BUILT-READS ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-KIND @ {: k:kind :}
   k KIND-MINUS KIND-EQ if exit then
   k KIND-BIND KIND-EQ if
      plan plan TREE it ITEM-NODE @ NODE-B@ +TERM-READ exit
   then
   k KIND-OPTIONAL KIND-EQ if plan it ITEM-COLUMNS @ +COLUMN-READS exit then
   plan it +ITEM-READS ;

: +ITEMS-BUILT ( ^plan ^level -- )
   {: plan l:^ :}
   l LEVEL-ITEMS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: items:^ :}
   items VEC:COUNT 0 ?do plan items i VEC:AT +BUILT-READS loop ;

\ Marks object o of a path triple or object list when it is the subject.
: +PATH-AHEAD ( ^plan n n -- )
   {: plan part:n o:n :}
   plan TREE {: state :}
   state state part NODE-B@ NODE-K N-PATH <> if exit then
   state state part NODE-A@ o ONE-NAME? if plan o +TERM-READ then ;

\ Marks the subject and the objects after object o of an object list,
\ which its later triples read, while one remains.
: +OBJECTS-AHEAD ( ^plan n n -- )
   {: plan run:n object:n :}
   plan TREE {: state :}
   state run NODE-A@ {: s:n :}
   state run NODE-C@ object =
   state run NODE-D@ begin dup 0<> while
      {: seen:bool cell:n :} state cell NODE-A@ {: o:n :}
      seen if plan o +TERM-READ plan s +TERM-READ then
      seen o object = or state cell NODE-B@
   repeat 2drop ;

\ Finds, once per cell of level l at depth k, what the reads around it read
\ of the cell: its part, a triple part's object and, in k's vector, the parts
\ after it. Only the level standing at k refills k's vector.
: FIND-PARTS ( ^plan ^level n -- )
   {: plan l:^ k:n :}
   l LEVEL-CELL @ {: cell:n :}
   l LEVEL-FOUND @ cell = if exit then
   plan TREE {: state :}
   state cell NODE-A@ {: part:n :}
   part l LEVEL-PART !
   state part NODE-K N-TRIPLE = if state part NODE-C@ else 0 then
   l LEVEL-TRIPLE-OBJECT !
   plan PLAN-AFTERS @ {: afters:^ :}
   afters VEC:COUNT k <= if afters k 1+ VEC:RESIZE-N then
   afters k VEC:AT {: at:^ :}
   at @ MATCH nullable
      none OF
         afters VEC:ALLOCATOR 0 [type] n VEC:NEW dup NULLABLE:SOME at !
      ENDOF
      some OF ENDOF
   ;MATCH {: after:^ :}
   after 0 VEC:RESIZE
   state cell NODE-B@ begin dup 0<> while
      {: list:n :} state list NODE-A@ after VEC:PUSH !
      state list NODE-B@
   repeat drop
   cell l LEVEL-FOUND ! ;

\ Marks the later reads of the part a level compiles: an object list's,
\ a path triple's object that is its subject.
: +PART-AHEAD ( ^plan ^level -- )
   {: plan l:^ :}
   l LEVEL-PART @ {: part:n :}
   plan TREE part NODE-K {: kind:n :}
   kind N-TRIPLE = if plan part l LEVEL-TRIPLE-OBJECT @ +PATH-AHEAD exit then
   kind N-OBJECTS <> if exit then
   l LEVEL-OBJECT @ {: o:n :}
   plan part o +OBJECTS-AHEAD plan part o +PATH-AHEAD ;

\ Marks what the parts after the one compiling at depth k read, the last
\ first.
: +PARTS-AFTER ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-AFTERS @ k VEC:AT @ MATCH nullable
      none OF exit ENDOF some OF ENDOF
   ;MATCH {: after:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   after VEC:COUNT 0 ?do
      plan after after VEC:COUNT 1- i - VEC:AT @ +PART-READS
   loop work mark ARENA:CUT ;

\ Marks what a group around the pattern compiling, at depth k, reads of it.
: +AROUND-READS ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   plan l +ITEMS-BUILT
   plan l LEVEL-FILTERS @ +FILTER-READS
   plan l k FIND-PARTS plan k +PARTS-AFTER plan l +PART-AHEAD ;

\ The reads marked so far read a table's column, which it writes once: they
\ count once together.
: ONCE-READS ( ^plan -- )
   {: plan :}
   plan PLAN-MARKS @ {: m:^ :}
   m MARKS-ALL @ if 0 else 1 then {: most:n :}
   m MARKS-COUNTS @ {: cs:^ :}
   plan TREE VAR-COUNT 1+ 0 ?do
      cs i + c@ most > if plan cs most 1 i MARK! then
   loop ;

\ Marks the folding group's reads after item it, last first: FILTERs but early
\ ones, then items; from the fence they count once, the early FILTERs in full.
: +FOLD-READS ( ^plan ^level ^item -- )
   {: plan l:^ it:^ :}
   plan PLAN-LATER @ MATCH nullable
      none OF -1 INDEXES ENDOF
      some OF dup LATER-FENCE @ swap LATER-EARLY @ ENDOF
   ;MATCH {: fence:n early :}
   l LEVEL-FILTERS @ MATCH nullable
      none OF ENDOF
      some OF {: fs:^ :}
         fs VEC:COUNT 0 ?do
            fs i VEC:AT @ {: f:n :}
            early f NUMBER-LISTED? 0= if plan f +NODE-READS then
         loop
      ENDOF
   ;MATCH
   l LEVEL-ITEMS @ MATCH nullable
      none OF ENDOF
      some OF {: items:^ :}
         items VEC:COUNT fence = if plan ONCE-READS plan early +FILTER-READS then
         items VEC:COUNT 0 ?do
            items VEC:COUNT 1- i - {: k:n :} items k VEC:AT {: x:^ :}
            x ITEM-FOLDED @ 0= x it <> and if plan x +ITEM-READS then
            k fence = if plan ONCE-READS plan early +FILTER-READS then
         loop
      ENDOF
   ;MATCH ;

\ Marks what the SELECT expression at cell c reads.
: +CELL-READS ( ^plan n -- )
   {: plan c:n :}
   plan TREE {: state :}
   state c NODE-A@ {: e:n :}
   state e NODE-K N-ALIAS = if plan e state e NODE-B@ +BOUND-READS then ;

\ Marks what the SELECT expressions from cell list on read, the last first.
: +PROJECTION-READS ( ^plan n -- )
   {: plan list:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan list LIST-CELLS {: cells:^ :}
   cells VEC:COUNT 0 ?do
      plan cells cells VEC:COUNT 1- i - VEC:AT @ +CELL-READS
   loop work mark ARENA:CUT ;

\ Marks what the modifiers read: ORDER BY's, uncounted over DISTINCT's
\ groups, and with every GROUP BY's and HAVING's, uncounted in its own test.
: +MODIFIER-READS ( ^plan n bool -- )
   {: plan query:n every:bool :}
   plan TREE {: state :}
   state query NODE-FLAGS@ F-DISTINCT and 0= state query ORDER-NAMED? 0= or
   {: solutions:bool :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K case
         N-GROUPBY of every if plan m +NODE-READS then endof
         N-HAVING of
            every if plan m m plan PLAN-NODE @ <> +READS-WHERE then
         endof
         N-ORDER of plan m solutions +READS-WHERE endof
      endcase
      state list NODE-B@
   repeat drop ;

\ Whether a LATER count fences the top level at 0, the SELECT's stand.
: STAND-FENCED? ( ^plan -- bool )
   PLAN-LATER @ MATCH nullable
      none OF false ENDOF
      some OF LATER-FENCE @ 0= ENDOF
   ;MATCH ;

\ Marks what a query reads after the pattern compiling: its expressions,
\ modifiers and trailing VALUES, or at a projection ORDER BY's but not the
\ later expressions'; at the top level, STAND-FENCED? makes them count once.
: +QUERY-HEAD ( ^plan ^level -- )
   {: plan l:^ :}
   plan TREE {: state :}
   l LEVEL-NODE @ {: query:n :}
   l LEVEL-CELL @ {: cell:n :}
   cell 0= if
      plan query true +MODIFIER-READS
      plan state query QUERY-VALUES@ +NODE-READS
      \ Grouping evaluates an aggregate whose alias nothing reads.
      plan state query QUERY-AGGREGATES +NODE-READS
      plan state query NODE-A@ +PROJECTION-READS exit
   then
   plan query false +MODIFIER-READS
   plan STAND-FENCED? l plan TOP-LEVEL = and if plan ONCE-READS then ;

\ Marks what a SELECT level's expressions after its cell read, the last first.
: +LATER-CELLS ( ^plan ^level -- )
   {: plan l:^ :}
   l LEVEL-KIND @ EDGE-SELECT EDGE-EQ 0= if exit then
   l LEVEL-CELL @ {: cell:n :}
   cell 0<> if plan plan TREE cell NODE-B@ +PROJECTION-READS then ;

\ Marks what a query reads after the pattern compiling.
: +QUERY-READS ( ^plan ^level -- )
   {: plan l:^ :} plan l +QUERY-HEAD  plan l +LATER-CELLS ;

\ Marks, on fresh marks, sub-SELECT level s's reads: each projected name
\ counted once and read where around holds; then the query's +QUERY-HEAD.
: +SUBQUERY-READS ( ^plan n ^VEC:vector<bool> -- )
   {: plan s:n around:^ :}
   plan TREE {: state :}
   plan PLAN-MARKS @ {: m:^ :}
   plan PLAN-LEVELS @ s VEC:AT {: l:^ :}
   0 state l LEVEL-NODE @ QUERY-NAMES begin dup 0<> while
      {: j:n list:n :} state state list NODE-A@ NODE-VALUE@ {: k:n :}
      around j VEC:AT @ if plan m MARKS-NAMES @ 1 0 k MARK! then
      plan m MARKS-COUNTS @ 1 1 k MARK!
      j 1+ state list NODE-B@
   repeat 2drop  plan l +QUERY-HEAD ;

\ Whether a level of the kind stops the scan for those around it: a marker of
\ what a CTE point there has already met, or a subquery's frame.
: STOP? ( edge -- bool )
   MATCH edge
      group OF false ENDOF
      minus OF true ENDOF
      exists OF true ENDOF
      semi OF true ENDOF
      steps OF true ENDOF
      select OF true ENDOF
   ;MATCH ;

\ The level a scan down from level k stops at: the innermost STOP? one at
\ or below k, else the outermost.
: STOP-LEVEL ( ^plan n -- n )
   {: plan k:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   k begin
      dup 0 > if dup ls swap VEC:AT LEVEL-KIND @ STOP? 0= else false then
   while 1- repeat ;

\ Marks what the OPTIONALs set aside to join after the slice read.
: +AFTER-SLICE-READS ( ^plan ^VEC:vector<^item> -- )
   {: plan late:^ :}
   late VEC:COUNT 0 ?do plan late i VEC:AT @ +ITEM-READS loop ;

\ Marks what the scan's last level, no sub-SELECT's, reads: steps their ends, a
\ MINUS the items before it, the statement what joins after slicing, its
\ +QUERY-HEAD.
: +BASE-READS ( ^plan n -- )
   {: plan low:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls low VEC:AT {: l:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF ENDOF
      minus OF plan ls low 1- VEC:AT +ITEMS-BUILT ENDOF
      exists OF ENDOF
      semi OF ENDOF
      steps OF plan l LEVEL-NODE @ +ENDS-READ ENDOF
      select OF
         plan l LEVEL-NODE @ +NAMES-READ
         plan plan PLAN-AFTER-SLICE @ +AFTER-SLICE-READS plan l +QUERY-HEAD
      ENDOF
   ;MATCH ;

\ Marks what a level above the scan's last reads, the innermost folding.
: +LEVEL-READS ( ^plan n bool ^item -- )
   {: plan k:n inner:bool it:^ :}
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF
         inner if plan l it +FOLD-READS else plan k +AROUND-READS then
      ENDOF
      minus OF ENDOF
      exists OF ENDOF
      semi OF ENDOF
      steps OF ENDOF
      select OF ENDOF
   ;MATCH ;

\ For x and each GRAPH around it between low and top, outermost first, marks
\ what the levels up to its own read, then its variable; gives the next level.
: +GRAPH-LEVELS ( ^plan nullable<graph-var> n n -- n )
   {: plan around low:n top:n :}
   around MATCH nullable none OF low 1+ exit ENDOF some OF ENDOF ;MATCH
   {: x:^ :}
   plan x GRAPH-VAR-UNDER @ low top RECURSE {: from:n :}
   x GRAPH-VAR-LEVEL @ {: k:n :}
   k low > k top < and 0= if from exit then
   k 1+ from ?do plan i false NULL-PTR +LEVEL-READS loop
   plan x GRAPH-VAR-NODE @ +TERM-READ k 1+ ;

\ Marks what the levels between a and b read, the variables of their GRAPHs
\ around the branch compiling included.
: +SPAN-READS ( ^plan n n -- )
   {: plan a:n b:n :}
   plan plan PLAN-GRAPHS @ a b +GRAPH-LEVELS {: from:n :}
   b from ?do plan i false NULL-PTR +LEVEL-READS loop ;

\ Sub-SELECT level s's names read around it; a base's are found first, so
\ no two of these scans' marks are live at once.
: AROUND-NAMES ( ^plan n -- ^VEC:vector<bool> )
   {: plan s:n :}
   plan PLAN-LEVELS @ s VEC:AT LEVEL-AROUND @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   plan TREE {: state :}
   plan s 1- STOP-LEVEL {: base:n :}
   base 0 > plan PLAN-LEVELS @ base VEC:AT LEVEL-KIND @ EDGE-SELECT EDGE-EQ and
   {: sub:bool :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-MARKS @ {: was:^ :}
   sub if plan base plan base RECURSE plan NEW-MARKS +SUBQUERY-READS
   else plan NEW-MARKS plan base +BASE-READS then
   plan plan PLAN-LEVELS @ base VEC:AT +LATER-CELLS
   plan base s +SPAN-READS
   plan PLAN-MARKS @ {: m:^ :}
   plan PLAN-LEVELS @ s VEC:AT {: l:^ :}
   l LEVEL-NODE @ {: query:n :}
   state query NODE-FLAGS@ F-DISTINCT and 0<> {: distinct:bool :}
   state query QUERY-NAMES {: names:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR state names LIST-LENGTH [type] bool
   VEC:NEW-N {: around:^ :}
   0 names begin dup 0<> while
      {: j:n list:n :} state state list NODE-A@ NODE-VALUE@ {: k:n :}
      m k NAME-MARKED? distinct or sub 0= if plan k OUTER-NAMED? or then
      around j VEC:AT !
      j 1+ state list NODE-B@
   repeat 2drop
   around NULLABLE:SOME l LEVEL-AROUND !
   was plan PLAN-MARKS !  work mark ARENA:CUT  around ;

\ Marks what the scan's last level reads but a SELECT's later expressions, a
\ sub-SELECT's from what the frame around reads of its names.
: +LOW-HEAD ( ^plan n -- )
   {: plan low:n :}
   low 0 > plan PLAN-LEVELS @ low VEC:AT LEVEL-KIND @ EDGE-SELECT EDGE-EQ and if
      plan low plan low AROUND-NAMES +SUBQUERY-READS exit
   then plan low +BASE-READS ;

\ Marks what the scan's last level reads.
: +LOW-READS ( ^plan n -- )
   {: plan low:n :}
   plan low +LOW-HEAD  plan plan PLAN-LEVELS @ low VEC:AT +LATER-CELLS ;

\ The levels below a group that is a table of the group under it read its
\ columns.
: +FENCE ( ^plan -- )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 2 < if exit then
   ls ls VEC:COUNT 1- VEC:AT {: top:^ :} ls ls VEC:COUNT 2 - VEC:AT {: under:^ :}
   top LEVEL-KIND @ EDGE-GROUP EDGE-EQ top LEVEL-NODE @ 0<> and
   under LEVEL-KIND @ EDGE-GROUP EDGE-EQ and if plan ONCE-READS then ;

\ Whether the lower marks are those of the levels from low to a level at
\ most under as they stand.
: LOWER-HOLDS? ( ^plan ^lower-marks n n -- bool )
   {: plan lm:^ low:n under:n :}
   lm LOWER-MARKS-UNDER @ {: at:n :}
   at low < at under > or if false exit then
   lm LOWER-MARKS-GRAPH-STAMP @ plan PLAN-GRAPH-STAMP @ <> if false exit then
   lm LOWER-MARKS-SET-ASIDE @ plan PLAN-AFTER-SLICE @ VEC:COUNT = ;

\ The lower marks in role, made at the first ask.
: ROLE-MARKS ( ^plan ^nullable<lower-marks> -- ^lower-marks )
   {: plan role:^ :}
   role @ MATCH nullable
      none OF plan NEW-LOWER-MARKS dup NULLABLE:SOME role ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ Keeps the plan's marks as the lower marks of the levels up to under in
\ role.
: KEEP-LOWER ( ^plan ^nullable<lower-marks> n -- )
   {: plan role:^ under:n :}
   plan role ROLE-MARKS {: lm:^ :}
   lm LOWER-MARKS-MARKS @ {: kept:^ :}
   lm LOWER-MARKS-BLANKS @ {: bs:^ :}
   plan PLAN-VARIABLES @ VEC:COUNT {: vars:n :}
   bs vars VEC:RESIZE-N  bs 0 VEC:AT kept MARKS-BLANKS !
   plan plan PLAN-MARKS @ kept vars COPY-MARKS
   under lm LOWER-MARKS-UNDER !
   plan PLAN-GRAPH-STAMP @ lm LOWER-MARKS-GRAPH-STAMP !
   plan PLAN-AFTER-SLICE @ VEC:COUNT lm LOWER-MARKS-SET-ASIDE ! ;

\ The undo of lower marks, made at their first track, emptied, with base n.
: NEW-UNDO ( ^plan ^lower-marks n -- ^undo )
   {: plan lm:^ base:n :}
   lm LOWER-MARKS-UNDO @ MATCH nullable
      none OF
         plan SYNTAX-AL {: al:^ :}
         al [type] undo ALLOC:NEW {: u:^ :}
         al 0 [type] u32 VEC:NEW u UNDO-OLD !
         al 0 [type] u32 VEC:NEW u UNDO-TOPS !
         u NULLABLE:SOME lm LOWER-MARKS-UNDO !  u
      ENDOF
      some OF {: u:^ :}
         u UNDO-OLD @ 0 VEC:RESIZE  u UNDO-TOPS @ 0 VEC:RESIZE  u
      ENDOF
   ;MATCH {: u:^ :}
   base u UNDO-BASE !  u ;

\ Makes tracked marks lm the plan's, each change to them logged in u; gives
\ the plan's marks, which equal them, for UNTRACK.
: TRACK ( ^plan ^lower-marks ^undo -- ^marks )
   {: plan lm:^ u:^ :}
   lm LOWER-MARKS-MARKS @ {: kept:^ :}
   kept plan PLAN-TRACKED !  u plan PLAN-UNDO !
   plan PLAN-MARKS @  kept plan PLAN-MARKS ! ;

\ Ends tracking: marks m become the plan's again and take lm's bytes that u
\ logged from entry start on, the only ones that changed.
: UNTRACK ( ^plan ^lower-marks ^undo ^marks n -- )
   {: plan lm:^ u:^ m:^ start:n :}
   NULL-PTR plan PLAN-TRACKED !  m plan PLAN-MARKS !
   lm LOWER-MARKS-MARKS @ {: kept:^ :}
   kept MARKS-ALL @ m MARKS-ALL !
   u UNDO-OLD @ {: old:^ :}
   old VEC:COUNT start ?do
      old i VEC:AT @ {: e:n :}
      e 2 rshift 3 and 3 <> if
         kept e ENTRY-BYTE c@ m e ENTRY-BYTE c!
      then
   loop ;

\ +GRAPH-LEVELS with each level a step: a GRAPH's variable is read in its own
\ level's step.
: +CARRY-GRAPHS ( ^plan ^undo nullable<graph-var> n n -- n )
   {: plan u:^ around low:n top:n :}
   around MATCH nullable none OF low 1+ exit ENDOF some OF ENDOF ;MATCH
   {: x:^ :}
   plan u x GRAPH-VAR-UNDER @ low top RECURSE {: from:n :}
   x GRAPH-VAR-LEVEL @ {: k:n :}
   k low > k top < and 0= if from exit then
   k 1+ from ?do
      u UNDO-OLD @ VEC:COUNT >U32 u UNDO-TOPS @ VEC:PUSH !
      plan i false NULL-PTR +LEVEL-READS
   loop
   plan x GRAPH-VAR-NODE @ +TERM-READ  k 1+ ;

\ Carries tracked marks up to level top: walks the levels above theirs
\ into them, each level a step.
: CARRY ( ^plan ^lower-marks ^undo n -- )
   {: plan lm:^ u:^ top:n :}
   lm LOWER-MARKS-BLANKS @ {: bs:^ :}
   bs plan PLAN-VARIABLES @ VEC:COUNT VEC:RESIZE-N
   bs 0 VEC:AT lm LOWER-MARKS-MARKS @ MARKS-BLANKS !
   u UNDO-OLD @ VEC:COUNT {: start:n :}  plan lm u TRACK {: m:^ :}
   plan u plan PLAN-GRAPHS @ lm LOWER-MARKS-UNDER @ top 1+
   +CARRY-GRAPHS {: from:n :}
   top 1+ from ?do
      u UNDO-OLD @ VEC:COUNT >U32 u UNDO-TOPS @ VEC:PUSH !
      plan i false NULL-PTR +LEVEL-READS
   loop
   plan lm u m start UNTRACK  top lm LOWER-MARKS-UNDER ! ;

\ The level a hit on the plan's lower marks at level at walks on from: at, or
\ the one below under's items group, the marks carried there and tracked.
: LOWER-ADVANCE ( ^plan ^lower-marks n n -- n )
   {: plan lm:^ at:n under:n :}
   plan PLAN-LEVELS @ under ITEMS-LEVEL 1- {: below:n :}
   below at > 0= if at exit then
   lm LOWER-MARKS-UNDO @ MATCH nullable
      none OF plan lm at NEW-UNDO ENDOF
      some OF ENDOF
   ;MATCH {: u:^ :}
   plan lm u below CARRY  below ;

\ Whether kept lower marks hold for the levels from low to under; if so the
\ plan's marks become theirs and the levels above them up to under's, kept.
: KEPT-READS? ( ^plan nullable<lower-marks> n n -- bool )
   {: plan kept low:n under:n :}
   kept MATCH nullable
      none OF false ENDOF
      some OF {: lm:^ :}
         plan lm low under LOWER-HOLDS? 0= if false exit then
         plan lm LOWER-MARKS-MARKS @ plan PLAN-MARKS @
         lm LOWER-MARKS-BLANKS @ VEC:COUNT COPY-MARKS
         lm LOWER-MARKS-UNDER @ {: at:n :}
         at 2 + under < if
            kept plan PLAN-LOWER @ = if plan lm at under LOWER-ADVANCE else at then
         else at then
         {: from:n :}
         from under < if
            plan from under 1+ +SPAN-READS
            plan plan PLAN-UPPER under KEEP-LOWER
         then true
      ENDOF
   ;MATCH ;

\ Marks afresh what levels low to under read, from kept marks that hold, else
\ by a walk that keeps them and those below the group that made under's items.
: LOWER-NEEDED ( ^plan n n -- )
   {: plan low:n under:n :}
   plan NEW-MARKS
   plan plan PLAN-UPPER @ low under KEPT-READS? if exit then
   plan plan PLAN-LOWER @ low under KEPT-READS? if exit then
   plan low +LOW-READS
   plan PLAN-LEVELS @ under ITEMS-LEVEL 1- {: below:n :}
   below low < if plan low under 1+ +SPAN-READS else
      plan PLAN-LOWER @ MATCH nullable
         none OF false ENDOF
         some OF {: lm:^ :}
            lm LOWER-MARKS-UNDO @ NULLABLE:SOME?
            lm LOWER-MARKS-UNDER @ 0< below low > and or dup if
               plan plan PLAN-LOWER low KEEP-LOWER
               plan lm plan lm low NEW-UNDO below CARRY
            then
         ENDOF
      ;MATCH 0= if
         plan low below 1+ +SPAN-READS  plan plan PLAN-LOWER below KEEP-LOWER
      then
      plan below under 1+ +SPAN-READS
   then
   plan plan PLAN-UPPER under KEEP-LOWER ;

\ Keeps the plan's marks, SELECT level l's +LOW-HEAD, as the select marks,
\ then carries them over the expressions after l's cell, the last first,
\ logging each one's changes as a step.
: KEEP-SELECT ( ^plan ^level -- )
   {: plan l:^ :}
   plan plan PLAN-SELECT 0 KEEP-LOWER
   plan plan PLAN-SELECT ROLE-MARKS {: lm:^ :}
   plan lm 0 NEW-UNDO {: u:^ :}
   plan lm u TRACK {: m:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan TREE l LEVEL-CELL @ NODE-B@ LIST-CELLS {: cells:^ :}
   u UNDO-TOPS @ cells VEC:COUNT VEC:RESERVE-N
   cells VEC:COUNT 0 ?do
      u UNDO-OLD @ VEC:COUNT >U32 u UNDO-TOPS @ VEC:PUSH !
      plan cells cells VEC:COUNT 1- i - VEC:AT @ +CELL-READS
   loop
   plan lm u m 0 UNTRACK
   cells VEC:COUNT lm LOWER-MARKS-UNDER !  work mark ARENA:CUT
   l LEVEL-CELL @ plan PLAN-SELECT-CELL !
   plan PLAN-FRAME @ plan PLAN-SELECT-FRAME !
   plan STAND-FENCED? plan PLAN-SELECT-ONCE ! ;

\ How many cells on from list cell a cell b lies, at most most, else -1.
: CELLS-TO ( ^syntax n n n -- n )
   {: state a:n b:n most:n :}
   a most 1+ 0 ?do
      dup b = if drop i unloop exit then
      state swap NODE-B@
   loop drop -1 ;

\ Whether the select marks hold for SELECT level l at its cell: kept for its
\ frame at a cell at or before it, with STAND-FENCED? and the set-aside count
\ as then. If so they step back to the cell and the plan's marks become theirs.
: SELECT-KEPT? ( ^plan ^level -- bool )
   {: plan l:^ :}
   plan PLAN-SELECT @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: lm:^ :}
   plan PLAN-SELECT-FRAME @ plan PLAN-FRAME @ <> if false exit then
   plan PLAN-SELECT-ONCE @ plan STAND-FENCED? xor if false exit then
   lm LOWER-MARKS-SET-ASIDE @ plan PLAN-AFTER-SLICE @ VEC:COUNT <>
   if false exit then
   lm LOWER-MARKS-UNDER @ {: held:n :}
   plan TREE plan PLAN-SELECT-CELL @ l LEVEL-CELL @ held CELLS-TO {: on:n :}
   on 0< if false exit then
   on 0 > if
      lm LOWER-MARKS-UNDO @ MATCH nullable
         none OF ENDOF
         some OF lm swap held on - UNDO-TO ENDOF
      ;MATCH
   then
   l LEVEL-CELL @ plan PLAN-SELECT-CELL !
   plan lm LOWER-MARKS-MARKS @ plan PLAN-MARKS @
   lm LOWER-MARKS-BLANKS @ VEC:COUNT COPY-MARKS  true ;

\ Whether a LATER count leaves reads in FILTERs uncounted.
: UNCOUNTED? ( ^plan -- bool )
   PLAN-LATER @ MATCH nullable
      none OF false ENDOF
      some OF LATER-UNCOUNTED @ NULLABLE:SOME? ENDOF
   ;MATCH ;

\ Marks what level low, the top, reads: a SELECT's at a cell from its select
\ marks where they hold, else by a walk that keeps them.
: TOP-NEEDED ( ^plan n -- )
   {: plan low:n :}
   plan NEW-MARKS
   plan PLAN-LEVELS @ low VEC:AT {: l:^ :}
   l LEVEL-KIND @ EDGE-SELECT EDGE-EQ l LEVEL-CELL @ 0<> and
   plan UNCOUNTED? 0= and 0= if plan low +LOW-READS exit then
   plan l SELECT-KEPT? if exit then
   plan low +LOW-HEAD  plan l KEEP-SELECT ;

\ Marks what is read once the item, NULL-PTR for an Extend step, has
\ folded: the levels down to the scan's last, outermost first.
: NEEDED ( ^plan ^item -- )
   {: plan it:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: top:n :}
   plan top STOP-LEVEL {: low:n :}
   low top = if plan low TOP-NEEDED exit then
   ls top ITEMS-LEVEL 1- {: under:n :}
   plan low under LOWER-NEEDED  plan under top +SPAN-READS
   plan +FENCE  plan top true it +LEVEL-READS ;

\ Whether the variable is read after the CTE point NEEDED marked; a
\ fresh one is until it is settled.
: LIVE? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-FRESH @ var NUMBER-LISTED? if true exit then
   plan PLAN-MARKS @ {: m:^ :}
   plan var BLANK-VAR? if m MARKS-BLANKS @ var + c@ 0<> exit then
   m plan var NAME-NUMBER NAME-MARKED? ;

\ The plan's loop reads, made at the first call.
: LOOP-READS ( ^plan -- ^loop-reads )
   {: plan :}
   plan PLAN-LOOP @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   plan SYNTAX-AL {: al:^ :}
   al [type] loop-reads ALLOC:NEW {: x:^ :}
   NULLABLE:NONE x LOOP-READS-KEPT !
   al plan TREE VAR-COUNT 1+ [type] u16 VEC:NEW-N x LOOP-READS-NAMES !
   al 0 [type] u16 VEC:NEW {: bs:^ :}
   bs plan PLAN-VARIABLES @ VEC:CAP VEC:RESERVE-N  bs x LOOP-READS-BLANKS !
   x NULLABLE:SOME plan PLAN-LOOP !  x ;

\ Adds n to the count of each column's variable.
: +COLUMN-COUNTS ( ^plan ^loop-reads nullable<VEC:vector<binding>> n -- )
   {: plan x:^ list by:n :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan var BLANK-VAR? if x LOOP-READS-BLANKS @ var
      else x LOOP-READS-NAMES @ plan var NAME-NUMBER then
      VEC:AT {: c:^ :}  c @ by + >U16 c !
   loop ;

\ Whether +ITEM-READS marks the item's columns alone.
: COLUMNS-ALONE? ( ^item -- bool )
   ITEM-KIND @ {: k:kind :}
   k KIND-PATH-WALK KIND-EQ k KIND-BIND KIND-EQ or k KIND-OPTIONAL KIND-EQ or 0= ;

\ Marks the folding group's FILTERs and its unfolded items' reads, but
\ counts those of an item that reads its columns alone.
: +LOOP-READS ( ^plan ^level ^loop-reads -- )
   {: plan l:^ x:^ :}
   plan l LEVEL-FILTERS @ +FILTER-READS
   l LEVEL-ITEMS @ MATCH nullable
      none OF ENDOF
      some OF {: items:^ :}
         items VEC:COUNT 0 ?do
            items items VEC:COUNT 1- i - VEC:AT {: it:^ :}
            it ITEM-FOLDED @ 0= if
               it COLUMNS-ALONE? if plan x it ITEM-COLUMNS @ 1 +COLUMN-COUNTS
               else plan it +ITEM-READS then
            then
         loop
      ENDOF
   ;MATCH ;

\ Finds the loop reads afresh, as NEEDED marks but counting the top's counted
\ items; the folding group, above level 0 and not STOP?, is never the low level.
: LOOP-NEEDED ( ^plan ^loop-reads -- )
   {: plan x:^ :}
   x LOOP-READS-NAMES @ dup 0 VEC:RESIZE plan TREE VAR-COUNT 1+ VEC:RESIZE-N
   x LOOP-READS-BLANKS @ dup 0 VEC:RESIZE
   plan PLAN-VARIABLES @ VEC:COUNT VEC:RESIZE-N
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: top:n :}
   plan top STOP-LEVEL {: low:n :}
   ls top ITEMS-LEVEL 1- {: under:n :}
   plan low under LOWER-NEEDED  plan under top +SPAN-READS
   plan +FENCE  plan ls top VEC:AT x +LOOP-READS
   plan x LOOP-READS-KEPT top KEEP-LOWER ;

\ Whether the loop reads read the variable, as LIVE? asks of NEEDED's marks;
\ a blank made since they were found is unread.
: LOOP-LIVE? ( ^plan ^loop-reads n -- bool )
   {: plan x:^ var:n :}
   plan PLAN-FRESH @ var NUMBER-LISTED? if true exit then
   x LOOP-READS-KEPT @ MATCH nullable
      none OF false exit ENDOF
      some OF LOWER-MARKS-MARKS @ ENDOF
   ;MATCH {: m:^ :}
   plan var BLANK-VAR? if
      x LOOP-READS-BLANKS @ {: bs:^ :}
      var bs VEC:COUNT < 0= if false exit then
      m MARKS-BLANKS @ var + c@ 0<> bs var VEC:AT @ 0<> or exit
   then
   plan var NAME-NUMBER {: k:n :}
   m k NAME-MARKED? x LOOP-READS-NAMES @ k VEC:AT @ 0<> or ;

\ Pushes the name +TERM-READ marks of node n.
: +INDEXED-TERM ( ^plan ^VEC:vector<u32> n -- )
   {: plan slots:^ node:n :}
   plan TREE node NODE-K N-VAR <> if exit then
   plan TREE node NODE-VALUE@ >U32 slots VEC:PUSH ! ;

\ Pushes the names +NODE-READS marks at and below node top, and a FILTER
\ top's span; a sub-SELECT's parts wait in later.
: +INDEXED-READS ( ^plan ^read-index ^VEC:vector<u32> ^VEC:vector<n> n -- )
   {: plan x:^ slots:^ later:^ top:n :}
   plan TREE {: state :}
   slots VEC:COUNT {: from:n :}
   top begin dup 0<> while
      {: node:n :}
      plan slots node +INDEXED-TERM
      state node NODE-K {: kind:n :}
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      kind N-SELECT = if
         state node QUERY-NAMES begin dup 0<> while
            {: list:n :} plan slots state list NODE-A@ +INDEXED-TERM
            state list NODE-B@
         repeat drop
         one later VEC:PUSH !  two later VEC:PUSH !
         three later VEC:PUSH !  next later VEC:PUSH !  0
      else
         kind N-ALIAS <> if plan x slots later one RECURSE then
         plan x slots later two RECURSE  plan x slots later three RECURSE next
      then
   repeat drop
   top 0= if exit then
   state top NODE-K N-FILTER <> if exit then
   x READ-INDEX-SPANS @ VEC:PUSH {: sp:^ :}
   top sp FILTER-SPAN-NODE !  from sp FILTER-SPAN-FROM !
   slots VEC:COUNT sp FILTER-SPAN-TO ! ;

\ The plan's read index, made at the first call.
: READ-INDEX ( ^plan -- ^read-index )
   {: plan :}
   plan PLAN-READ-INDEX @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   plan SYNTAX-AL {: al:^ :}
   al [type] read-index ALLOC:NEW {: x:^ :}
   al 0 [type] filter-span VEC:NEW x READ-INDEX-SPANS !
   NULLABLE:NONE x READ-INDEX-BY-NODE !
   al plan TREE VAR-COUNT 3 + [type] u32 VEC:NEW-N x READ-INDEX-STARTS !
   al 0 [type] u32 VEC:NEW x READ-INDEX-PLACES !
   x NULLABLE:SOME plan PLAN-READ-INDEX !  x ;

\ Past 6 spans an index costs least, measured at 2 to 97 of them.
6 constant SPAN-SCAN-MOST

\ Numbers afresh the reads at and below FILTERs fs, then the sub-SELECTs'
\ parts they meet, and sorts the numbers by slot.
: INDEX-READS ( ^plan ^VEC:vector<n> -- )
   {: plan fs:^ :}
   plan READ-INDEX {: x:^ :}
   x READ-INDEX-SPANS @ {: spans:^ :}  spans 0 VEC:RESIZE
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] u32 VEC:NEW {: slots:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: later:^ :}
   fs VEC:COUNT 0 ?do plan x slots later fs i VEC:AT @ +INDEXED-READS loop
   begin later VEC:COUNT dup 0<> while
      1- {: k:n :} later k VEC:AT @ {: part:n :}  later k VEC:RESIZE-N
      plan x slots later part +INDEXED-READS
   repeat drop
   \ A slot's count goes two past it, so the fill leaves each start in place.
   x READ-INDEX-STARTS @ {: starts:^ :}  starts VEC:COUNT {: room:n :}
   starts 0 VEC:RESIZE  starts room VEC:RESIZE-N
   slots VEC:COUNT 0 ?do
      starts slots i VEC:AT @ 2 + VEC:AT {: c:^ :}  c @ 1+ >U32 c !
   loop
   room 2 ?do
      starts i VEC:AT @ starts i 1- VEC:AT @ + >U32 starts i VEC:AT !
   loop
   x READ-INDEX-PLACES @ {: places:^ :}  places slots VEC:COUNT VEC:RESIZE-N
   slots VEC:COUNT 0 ?do
      starts slots i VEC:AT @ 1+ VEC:AT {: c:^ :}
      i >U32 places c @ VEC:AT !  c @ 1+ >U32 c !
   loop work mark ARENA:CUT
   spans VEC:COUNT SPAN-SCAN-MOST <= if
      x READ-INDEX-BY-NODE UNINDEX exit
   then
   x READ-INDEX-BY-NODE plan SYNTAX-AL spans VEC:COUNT
   [: spans swap 1- VEC:AT FILTER-SPAN-NODE @ ;] REINDEX ;

\ FILTER f's span in the read index, or none.
: SPAN-OF ( ^read-index n -- nullable<filter-span> )
   {: x:^ f:n :}
   x READ-INDEX-SPANS @ {: spans:^ :}
   x READ-INDEX-BY-NODE @ spans VEC:COUNT f
   [: spans swap 1- VEC:AT FILTER-SPAN-NODE @ f = ;] FIND-ENTRY {: at:n :}
   at 0= if NULLABLE:NONE exit then  spans at 1- VEC:AT NULLABLE:SOME ;

\ Whether the plan's read index spans each of FILTERs fs that PARSE made.
: INDEXED? ( ^plan ^VEC:vector<n> -- bool )
   {: plan fs:^ :}
   plan PLAN-READ-INDEX @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: x:^ :}
   plan PLAN-NUMBERS @ VEC:COUNT {: made:n :}
   fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      f made < if
         x f SPAN-OF MATCH nullable
            none OF false unloop exit ENDOF
            some OF drop ENDOF
         ;MATCH
      then
   loop true ;

\ Where slot s's reads numbered from on start in places.
: SLOT-FROM ( ^read-index n n -- n )
   {: x:^ s:n from:n :}
   x READ-INDEX-STARTS @ {: starts:^ :}  x READ-INDEX-PLACES @ {: places:^ :}
   starts s VEC:AT @  starts s 1+ VEC:AT @
   begin 2dup < while
      {: lo:n hi:n :} lo hi + 1 rshift {: mid:n :}
      places mid VEC:AT @ from < if mid 1+ >U32 hi else lo mid >U32 then
   repeat drop ;

\ Whether slot s holds a read numbered from from up to to.
: SLOT-READ? ( ^read-index n n n -- bool )
   {: x:^ s:n from:n to:n :}
   x s from SLOT-FROM {: j:n :}
   j x READ-INDEX-STARTS @ s 1+ VEC:AT @ < 0= if false exit then
   x READ-INDEX-PLACES @ j VEC:AT @ to < ;

\ Whether the span reads the variable's name.
: SPAN-READS? ( ^plan ^read-index ^filter-span n -- bool )
   {: plan x:^ sp:^ var:n :}
   plan var BLANK-VAR? if false exit then
   x plan var NAME-NUMBER sp FILTER-SPAN-FROM @ sp FILTER-SPAN-TO @ SLOT-READ? ;

\ Readies FILTERS-READ? for FILTERs fs: numbers their reads unless the read
\ index spans those PARSE made, and marks those of the others.
: SCAN-FILTERS ( ^plan ^VEC:vector<n> -- )
   {: plan fs:^ :}
   plan fs INDEXED? 0= if plan fs INDEX-READS then
   plan READ-INDEX {: x:^ :}
   plan NEW-MARKS
   fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      x f SPAN-OF MATCH nullable
         none OF plan f +NODE-READS ENDOF
         some OF drop ENDOF
      ;MATCH
   loop ;

\ Whether FILTERs fs, readied by SCAN-FILTERS, read the variable, or it is
\ fresh.
: FILTERS-READ? ( ^plan ^VEC:vector<n> n -- bool )
   {: plan fs:^ var:n :}
   plan var LIVE? if true exit then
   plan READ-INDEX {: x:^ :}
   fs VEC:COUNT 0 ?do
      x fs i VEC:AT @ SPAN-OF MATCH nullable
         none OF ENDOF
         some OF {: sp:^ :} plan x sp var SPAN-READS? if true unloop exit then
         ENDOF
      ;MATCH
   loop false ;

\ How often the marks' frame reads the variable, no blank node; a frame
\ reading every name reads each once more.
: READS-AFTER ( ^plan n -- n )
   {: plan var:n :}
   plan PLAN-MARKS @ {: m:^ :}
   m MARKS-COUNTS @ plan var NAME-NUMBER + c@ m MARKS-ALL @ if 1+ then ;

\ In the work arena, the merged values r's bindings hold as r sees them,
\ each variable's once, but those that can raise; a variable the
\ substitution binds is its first binding merged as LOOKUP merges it.
: MERGED-VALUES ( ^plan ^relation -- ^VEC:vector<^binding> )
   {: plan r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs VAR-ENDS {: ends:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: all:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      ends var VEC:AT {: e:^ :} e @ {: end:n :}
      end 0<> if
         plan plan plan PLAN-OUTER @ var LOOKUP bs i end var true
         LAYER-BINDING {: m:^ :} m NAMEABLE? if m all VEC:PUSH ! then
         0 >U16 e !
      then
   loop all ;

\ A table of n values' sql in the work arena, at most half full: its keys,
\ its used cells, each 0 or one more than its key's value's index, and cap.
: SQL-TABLE ( ^plan n -- ^n ^n n )
   {: plan n:n :}
   n 2 * 1 begin 2dup > while 2 * repeat nip {: cap:n :}
   plan WORK-AL cap [type] n VEC:NEW-N 0 VEC:AT
   plan WORK-AL cap [type] n VEC:NEW-N 0 VEC:AT cap ;

\ The used cell of sql's slot, its key set to sql: 0 until the caller sets it.
: SQL-SLOT ( ^n ^n n ^rel -- ^n )
   {: keys:^ used:^ cap:n sql:^ :}
   keys used cap sql PTR>N HM:PROBE cells {: at:n :}
   sql PTR>N keys at + !  used at + ;

\ In the work arena, how often the marks' frame reads each of values all:
\ the first value with a sql has the reads of every value with it, the
\ others 0.
: VALUE-READS ( ^plan ^VEC:vector<^binding> -- ^VEC:vector<n> )
   {: plan all:^ :}
   plan all VEC:COUNT SQL-TABLE {: keys:^ used:^ cap:n :}
   plan WORK-AL all VEC:COUNT [type] n VEC:NEW-N {: ns:^ :}
   all VEC:COUNT 0 ?do
      all i VEC:AT @ {: m:^ :}
      keys used cap m BINDING-SQL @ SQL-SLOT {: u:^ :}
      u @ 0= if i 1+ u ! then
      plan m BINDING-VAR @ READS-AFTER ns u @ 1- VEC:AT +!
   loop ns ;

\ Names r's merged values ms; r's copies of one then read its column.
: NAME-VALUES ( ^plan ^relation ^VEC:vector<^binding> -- )
   {: plan r:^ ms:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan ms VEC:COUNT SQL-TABLE {: keys:^ used:^ cap:n :}
   ms VEC:COUNT 0 ?do
      i 1+ keys used cap ms i VEC:AT @ BINDING-SQL @ SQL-SLOT !
   loop
   plan WORK-AL 0 [type] ^binding VEC:NEW {: copies:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: of:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      keys used cap b BINDING-SQL @ SQL-SLOT @ {: k:n :}
      k 0<> if
         ms k 1- VEC:AT @ {: m:^ :}
         b m <> if b copies VEC:PUSH ! m of VEC:PUSH ! then
      then
   loop
   plan r ms NAME-MERGES
   copies VEC:COUNT 0 ?do copies i VEC:AT @ of i VEC:AT @ TAKE loop ;

\ Names each of r's MERGED-VALUES the nodes own read twice, or once and
\ again once item it, NULL-PTR an Extend step, has folded.
: NAME-REREAD ( ^plan ^item ^relation ^VEC:vector<n> -- )
   {: plan it:^ r:^ own:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r MERGED-VALUES {: all:^ :}
   all VEC:COUNT 0= if work mark ARENA:CUT exit then
   plan NEW-MARKS plan own NULLABLE:SOME +FILTER-READS
   plan all VALUE-READS {: ns:^ :}
   false ns VEC:COUNT 0 ?do ns i VEC:AT @ 1 = or loop
   if plan it NEEDED plan all VALUE-READS else ns then {: now:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: ms:^ :}
   all VEC:COUNT 0 ?do
      ns i VEC:AT @ {: c:n :}
      c 1 = if now i VEC:AT @ 0<> else c 1 > then
      if all i VEC:AT @ ms VEC:PUSH ! then
   loop plan r ms NAME-VALUES work mark ARENA:CUT ;

\ Names each of r's MERGED-VALUES the query's names and ORDER BY read twice.
: NAME-PROJECTED ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r MERGED-VALUES {: all:^ :}
   all VEC:COUNT 0= if work mark ARENA:CUT exit then
   plan NEW-MARKS plan query +NAMES-READ plan query false +MODIFIER-READS
   plan all VALUE-READS {: ns:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: ms:^ :}
   all VEC:COUNT 0 ?do
      ns i VEC:AT @ 1 > if all i VEC:AT @ ms VEC:PUSH ! then
   loop plan r ms NAME-VALUES work mark ARENA:CUT ;

: DROP-DEAD ( ^plan ^relation -- )
   {: plan r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      plan var LIVE? 0= if plan swap var +WORK-INDEX then
   loop plan r rot FORGET-ALL ;

\ r drops the bindings unread once item it, which reads them, has folded.
: DROP-BEFORE ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED plan it +ITEM-READS plan r DROP-DEAD
   work mark ARENA:CUT ;

\ r drops the bindings unread once item it, NULL-PTR an Extend step, has
\ folded, keeping those node n, or 0, reads.
: DROP-BEFORE-NODE ( ^plan ^item ^relation n -- )
   {: plan it:^ r:^ node:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED plan node +NODE-READS plan r DROP-DEAD
   work mark ARENA:CUT ;

\ r, folded, drops the bindings that neither the filters nor a level read.
: DROP-OUTSIDE ( ^plan ^relation ^VEC:vector<n> -- )
   {: plan r:^ filters:^ :}
   plan EDGE-GROUP 0 plan AL 0 [type] item VEC:NEW NULLABLE:SOME
   filters NULLABLE:SOME PUSH-LEVEL
   plan NULL-PTR r 0 DROP-BEFORE-NODE  plan POP-LEVEL ;

\ Each relation drops the bindings unread once item it has folded, keeping
\ those its FILTERs read where whole is set or it TESTS-PAIRS?.
: DROP-AFTER ( ^plan ^item ^VEC:vector<relation> bool -- )
   {: plan it:^ rs:^ whole:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   whole plan it TESTS-PAIRS? or if plan it ITEM-FILTERS @ +FILTER-READS then
   rs VEC:COUNT 0 ?do plan rs i VEC:AT DROP-DEAD loop
   work mark ARENA:CUT ;

\ The list keeps only its bindings read once item it has folded, or by
\ an OPTIONAL's FILTERs as it folds, in order.
: DROP-UNREAD ( ^plan ^item ^VEC:vector<binding> -- )
   {: plan it:^ list:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   it ITEM-KIND @ KIND-OPTIONAL KIND-EQ if
      plan it ITEM-FILTERS @ +FILTER-READS
   then
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan o BINDING-VAR @ LIVE? if list over VEC:AT o MOVE-BINDING 1+ then
   loop list swap VEC:RESIZE-N
   work mark ARENA:CUT ;

\ r drops the bindings the loop reads, found afresh, do not read.
: LOOP-BEFORE ( ^plan ^loop-reads ^relation -- )
   {: plan x:^ r:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan x LOOP-NEEDED
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      plan x var LOOP-LIVE? 0= if plan swap var +WORK-INDEX then
   loop plan r rot FORGET-ALL
   work mark ARENA:CUT ;

\ The list keeps only its bindings read once item it, counted in the loop
\ reads, has folded, in order.
: LOOP-UNREAD ( ^plan ^loop-reads ^item ^VEC:vector<binding> -- )
   {: plan x:^ it:^ list:^ :}
   plan x it ITEM-COLUMNS @ -1 +COLUMN-COUNTS
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan x o BINDING-VAR @ LOOP-LIVE? if list over VEC:AT o MOVE-BINDING 1+ then
   loop list swap VEC:RESIZE-N ;

;package
