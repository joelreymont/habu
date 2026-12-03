\ Grouping a union branch by branch, and the solutions SELECT and ASK read.
\
\ Where the grouped solutions are one union's of two or more branches and
\ no key or aggregate calls EXISTS, each branch groups on its own, on its
\ keys' anchors as the whole query does, and presents its columns as the
\ union's columns do. With no aggregate, a branch binding every key to a
\ constant whose table, its first FROM item aliases aside, no other branch
\ reads is those constants where EXISTS finds a row of it, which stops at
\ the first where GROUP BY reads every row; PostgreSQL costs an EXISTS as if
\ rows lay evenly over the table, so where they lie together, probes of
\ branches sharing a table may each read all of it. Where every aggregate
\ is COUNT without DISTINCT, every GROUP BY key binds a variable and two of
\ the branches' sources read one FROM item with keys equal in text and shape
\ root, or each binding every key to a constant, the partial counts regroup,
\ one sum per row counting those alike in one scan, testing a first
\ condition they share once; one scan of constant keys has no GROUP BY, and
\ a VALUES row per source with a solution gives its keys and counts. Else,
\ where a GROUP BY variable binds each branch always to a term no other
\ branch binds it to, each group lies in one branch: the branches' groups
\ are the groups, and a WHERE over them holds the conditions. Else, where
\ every aggregate is COUNT, MIN, MAX or SAMPLE without DISTINCT and every
\ GROUP BY key binds a variable, the branches' partial groups regroup: COUNT
\ sums its counts, 0 for none; MIN and MAX take the first of their partials
\ in ORDER BY's order, which an unbound leads as in the whole, or where the
\ union's column is native the min or max of their native partials, and
\ SAMPLE any bound one; a branch with no solution keeps no partial. SUM and
\ AVG add doubles one by one, so regrouping changes their answer, and
\ DISTINCT meets across branches: those group the whole union. A partial
\ grouped on a keyed slot whose key has a `value` function groups on the key
\ column and calls the function once per group; keys of one value regroup. A
\ union that would split, or a query grouped whole, regroups such partials
\ instead.

require src/lib/map.f
require src/lib/hashmap.f
require src/lib/le.f
require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-arms.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/emit-aggregate.f

package SPARQL
private

\ A union's leaves, the columns they are presented as, each one's GROUP BY
\ text and roots (NULL-PTR without GROUP BY), 1 per leaf ALIKE or UNPIVOTED
\ took, and 1 per leaf whose keys are all constants.
STRUCTURE keyed DERIVE addr
   FIELD leaves ^VEC:vector<leaf>
   FIELD cols ^VEC:vector<binding>
   FIELD keys ^VEC:vector<^rel>
   FIELD roots ^VEC:vector<n>  \ leaf-major, each key's KEY-ROOT
   FIELD done ^VEC:vector<u8>
   FIELD constant ^VEC:vector<u8>
;STRUCTURE

\ Appends COUNT's bare count of the call over u.
: +BARE-COUNT ( ^plan ^rel ^relation n -- )
   {: plan v:^ u:^ call:n :}
   v s" count(" +SQL plan v u call +COUNTED v s" )" +SQL ;

\ The aggregate call over u; when partial, COUNT's bare count and the
\ native min or max of a call native in shape k.
: PART-SQL ( ^plan ^relation n bool n -- ^rel )
   {: plan u:^ call:n partial:bool k:n :}
   plan NEW-SQL {: v:^ :}
   partial k -1 > and if
      plan v u call +OPERAND plan call k v EXTREME-SQL exit
   then
   partial plan TREE call s" COUNT" CALL-IS? and 0= if
      plan u call CALL-SQL exit
   then
   plan v u call +BARE-COUNT v ;

\ Points the plan's aggregates at their SQL over u.
: PARTS ( ^plan ^relation bool -- )
   {: plan u:^ partial:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan u a AGGREGATE-NODE @ partial a AGGREGATE-NATIVE @ PART-SQL
      a AGGREGATE-SQL !
   loop ;

\ Branch b's binding of g's variable where b binds it native, else g.
: BRANCH-KEY ( ^relation ^binding -- ^binding )
   {: b:^ g:^ :}
   b g BINDING-VAR @ NATIVE-OF {: n:^ :}
   n NULL-PTR = if g else n then ;

\ g, a spread, reads p in each of its parts as a native branch's value
\ is presented there, its term their COALESCE.
: KEY-PARTS ( ^plan ^binding ^binding -- )
   {: plan p:^ g:^ :}
   plan plan TEXTS p g BINDING-SPREAD @ PRESENTED-SPREAD {: c:^ :}
   plan c [: drop true ;] TERM-COLUMNS g false SET-SQL
   c g BINDING-SPREAD ! ;

\ Appends k's key column to keys; g reads the slot's value from that
\ column as g presents it, in each of its parts where g has a spread.
: +KEY-GROUP ( ^plan ^rel ^binding ^binding -- )
   {: plan keys:^ k:^ g:^ :}
   k BINDING-KEY @ {: ky:^ :} k BINDING-ALIAS @ {: alias:str :}
   k BINDING-ALWAYS @ 0= {: maybe:bool :}
   keys ky alias +KEY-COL
   plan NEW-SQL {: probe:^ :}
   \ The store promises f only for a key a row holds; f(NULL) may be anything.
   maybe if
      probe s" CASE WHEN " +SQL probe ky alias +KEY-COL
      probe s"  IS NOT NULL THEN " +SQL
   then
   probe ky KEY-VALUE @ +SQL probe s" (" +SQL
   probe ky alias +KEY-COL probe s" )" +SQL
   maybe if probe s"  END" +SQL then
   plan WORK-AL [type] binding ALLOC:NEW {: p:^ :}
   p k BINDING-VAR @ k BINDING-SHAPE @ probe s" " SET-BINDING
   g BINDING-SPREAD @ NULL-PTR <> if plan p g KEY-PARTS exit then
   plan NEW-SQL {: v:^ :}
   plan v p g BINDING-SHAPE @ +VALUE
   v g false SET-SQL ;

\ Appends gb's keys by BRANCH-KEY; by-key, a slot whose key has a
\ `value` by +KEY-GROUP.
: +BRANCH-KEYS ( ^plan ^rel ^relation ^relation bool -- )
   {: plan keys:^ b:^ gb:^ by-key:bool :}
   gb RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      keys s" ," +SEP
      gs i VEC:AT {: g:^ :} b g BRANCH-KEY {: k:^ :}
      by-key k KEY-GROUPS? and if plan keys k g +KEY-GROUP
      else keys k +PART-VALUES then
   loop ;

\ Branch b with GROUP_CONCAT's columns, and gb, read for its bindings; keys
\ gets the key terms, then gb's columns, by +BRANCH-KEYS without a
\ GROUP_CONCAT.
: KEY-BRANCH ( ^plan n ^relation ^VEC:vector<binding> ^rel bool
      -- ^relation ^relation )
   {: plan query:n b:^ cols:^ keys:^ by-key:bool :}
   plan TREE {: state :}
   plan query plan b cols PRESENTED CONCAT-ROWS
   {: u:^ :}
   plan WORK-AL {: al:^ :} al [type] relation ALLOC:NEW {: gb:^ :}
   u RELATION-FROM @ u RELATION-WHERE @ al 0 BINDINGS-IN gb INIT-RELATION
   u RELATION-JOINED @ gb RELATION-JOINED !
   plan query u gb keys KEYS-OF
   state state query QUERY-AGGREGATES CONCATS-IN? if
      keys gb +KEY-COLUMNS
   else plan keys b gb by-key +BRANCH-KEYS then u gb ;

\ Whether branch b binds g's variable to a constant.
: CONSTANT-KEY? ( ^relation ^binding -- bool )
   {: b:^ g:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs g BINDING-VAR @ FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT {: x:^ :} x x CONSTANTS? ;

\ Whether branch b binds each of gb's keys, one at least, to a constant.
: CONSTANT-GROUPS? ( ^relation ^relation -- bool )
   {: b:^ gb:^ :}
   gb RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0<>
   gs VEC:COUNT 0 ?do b gs i VEC:AT CONSTANT-KEY? and loop ;

\ Appends gb's columns, constants, where u has a row: EXISTS stops at
\ u's first row.
: +PROBE ( ^plan ^rel ^relation ^relation -- )
   {: plan out:^ u:^ gb:^ :}
   plan out gb +SELECT-LIST
   out s"  WHERE EXISTS (SELECT" +TEXT plan out u +FROM-WHERE
   out s" )" +TEXT ;

\ Appends the groups of keys over u's FROM and WHERE, gb's columns and
\ the aggregates' SQL; without a key, u with no solution has none. Keys
\ all constants with no aggregate are one group where u has a row.
: +KEYED-GROUPS ( ^plan ^rel ^relation ^relation ^rel bool -- )
   {: plan from:^ u:^ gb:^ keys:^ constant:bool :}
   constant plan PLAN-AGGREGATES @ VEC:COUNT 0= and if
      plan from u gb +PROBE exit
   then
   plan NEW-CLAUSE {: having:^ :}
   keys EMPTY? if
      plan having plan TEXTS s" count(*)>0" TEXT-REL +CONDITION
   then
   plan from u gb keys having +GROUPED-SELECT ;

\ Appends branch b's groups, b as the union of r's columns presents it.
: +GROUPED-BRANCH ( ^plan n ^rel ^relation ^relation bool bool -- )
   {: plan query:n from:^ b:^ r:^ partial:bool alone:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan NEW-SQL {: keys:^ :}
   plan query b r RELATION-BINDINGS @ keys partial KEY-BRANCH
   {: u:^ gb:^ :}
   plan u partial PARTS
   plan from u gb keys b gb CONSTANT-GROUPS? alone and +KEYED-GROUPS
   work mark ARENA:CUT ;

\ Appends branch b, number k, as +GROUPED-BRANCH in a region of its own; the
\ aggregates it leaves there are set again before any read.
: +BRANCH-GROUPS ( n ^relation ^plan n ^rel ^relation bool bool -- )
   {: k:n b:^ plan query:n from:^ r:^ partial:bool alone:bool :}
   k 0<> if from s"  UNION ALL " +TEXT then
   plan b WRITE-WHOLE
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   plan rg REGION-ALLOCATOR NEW-TRANSIENT
   [: plan query from b r partial alone +GROUPED-BRANCH ;] IN-TEXTS
   rg END-REGION ;

: COUNTS-ONLY? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ s" COUNT" CALL-IS? 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ How many roots ks holds per leaf.
: STRIDE ( ^keyed -- n )
   {: ks:^ :}
   ks KEYED-ROOTS @ LEN ks KEYED-LEAVES @ LEN / ;

\ Whether leaves a and b of ks have equal roots, key by key.
: SAME-ROOTS? ( ^keyed n n -- bool )
   {: ks:^ a:n b:n :}
   ks KEYED-ROOTS @ {: rs:^ :} ks STRIDE {: m:n :}
   m 0 ?do
      rs a m * i + VEC:AT @  rs b m * i + VEC:AT @
      <> if false unloop exit then
   loop true ;

\ Whether leaves i and j of ls read one FROM item, by its text.
: ONE-FROM? ( ^plan ^VEC:vector<leaf> n n -- bool )
   {: plan ls:^ i:n j:n :}
   ls i VEC:AT LEAF-BRANCH @ RELATION-FROM @ {: a:^ :}
   ls j VEC:AT LEAF-BRANCH @ RELATION-FROM @ {: b:^ :}
   plan PLAN-CURSORS @ a b REL= ;

: SHARE-FROM? ( ^plan ^VEC:vector<leaf> -- bool )
   {: plan ls:^ :}
   ls LEN 0 ?do
      ls LEN i 1+ ?do
         plan ls j i ONE-FROM? if true unloop unloop exit then
      loop
   loop false ;

\ Whether tables a and b may be one table.
: ONE-TABLE? ( str str -- bool )
   {: a:str b:str :}
   a STR:LEN 0= b STR:LEN 0= or if true exit then
   a b STR:= ;

\ The table of each of b's branches, in ANY-OF's order, in the work arena; its
\ room comes first, as a source union item's ANY-OF cuts the arena per branch.
: TABLES ( ^plan ^branches -- ^VEC:vector<str> )
   {: plan b:^ :}
   plan WORK-AL 0 [type] str VEC:NEW {: ts:^ :}
   ts plan b BRANCH-COUNT VEC:RESERVE
   plan b [: nip RELATION-TABLE @ ts VEC:PUSH ! false ;] ANY-OF drop ts ;

\ Whether table t, one entry of ts, is ONE-TABLE? with no other entry.
: ALONE? ( ^VEC:vector<str> str -- bool )
   {: ts:^ t:str :}
   0 ts LEN 0 ?do ts i VEC:AT @ t ONE-TABLE? if 1+ then loop 1 = ;

\ Whether no leaf of ks but leaf k may read leaf k's table.
: ALONE-LEAF? ( ^keyed n -- bool )
   {: ks:^ k:n :}
   ks KEYED-LEAVES @ {: ls:^ :}
   ls k VEC:AT LEAF-BRANCH @ RELATION-TABLE @ {: t:str :}
   ls LEN 0 ?do
      i k <> if
         ls i VEC:AT LEAF-BRANCH @ RELATION-TABLE @ t ONE-TABLE?
         if false unloop exit then
      then
   loop true ;

\ Whether leaves i and j of ks, where they are keyed, group by one text,
\ each key native in both under one root or in neither.
: SAME-KEYS? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   plan PLAN-CURSORS @ {: cs:^ :} ks KEYED-KEYS @ {: keys:^ :}
   keys NULL-PTR = if true exit then
   cs keys i VEC:AT @ keys j VEC:AT @ REL= 0= if false exit then
   ks i j SAME-ROOTS? ;

: ONE-SCAN? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   plan ks KEYED-LEAVES @ i j ONE-FROM? 0= if false exit then
   plan ks i j SAME-KEYS? ;

\ r's bindings of the variables the query's aggregate calls and GROUP BY
\ keys read, in the work arena; the plan's marks stay as they were.
: READ-COLUMNS ( ^plan n ^relation -- ^VEC:vector<binding> )
   {: plan query:n r:^ :}
   plan PLAN-MARKS @ {: saved:^ :} plan NEW-MARKS
   plan plan TREE query QUERY-AGGREGATES +NODE-READS
   plan plan TREE query GROUP-BY-NODE +NODE-READS
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL bs VEC:COUNT BINDINGS-IN {: cols:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      plan b BINDING-VAR @ LIVE? if b cols COPY-BINDING then
   loop saved plan PLAN-MARKS ! cols ;

\ The shape root of branch b's binding of g's variable where b binds it
\ native, else -1.
: KEY-ROOT ( ^plan ^relation ^binding -- n )
   {: plan b:^ g:^ :}
   b g BRANCH-KEY {: k:^ :}
   k g = if -1 exit then
   plan k BINDING-SHAPE @ ROOT ;

\ Zeroed roots for each GROUP BY key of the query in each of k leaves.
: NEW-ROOTS ( ^plan n n -- ^VEC:vector<n> )
   {: plan query:n k:n :}
   plan TREE {: state :}
   state state state query GROUP-BY-NODE NODE-A@ LIST-LENGTH {: m:n :}
   plan WORK-AL m k * [type] n VEC:NEW ;

\ Leaf k's key text into t, its keys' roots into ks and whether it has keys
\ and binds each to a constant, read before the leaf's cut.
: KEYED-LEAF ( ^plan n ^keyed ^rel n -- )
   {: plan query:n ks:^ t:^ k:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan ks KEYED-LEAVES @ k VEC:AT CARRIED {: b:^ :}
   plan query b ks KEYED-COLS @ t false KEY-BRANCH nip {: gb:^ :}
   gb RELATION-BINDINGS @ {: gs:^ :}
   ks KEYED-ROOTS @ {: rs:^ :} k ks STRIDE * {: at:n :}
   gs VEC:COUNT 0 ?do plan b gs i VEC:AT KEY-ROOT rs at i + VEC:AT ! loop
   b gb CONSTANT-GROUPS? if 1 ks KEYED-CONSTANT @ k VEC:AT c! then
   work mark ARENA:CUT ;

\ Leaves ls and r's READ-COLUMNS in the work arena; with a GROUP BY, each
\ leaf's keys' roots and key text, in the statement's texts to outlast a cut.
: KEYED-BRANCHES ( ^plan n ^relation ^VEC:vector<leaf> -- ^keyed )
   {: plan query:n r:^ ls:^ :}
   plan WORK-AL {: al:^ :} al [type] keyed ALLOC:NEW {: ks:^ :}
   plan query r READ-COLUMNS {: cols:^ :} cols ks KEYED-COLS !
   ls ks KEYED-LEAVES !  al ls LEN [type] u8 VEC:NEW ks KEYED-DONE !
   al ls LEN [type] u8 VEC:NEW ks KEYED-CONSTANT !
   plan TREE query GROUP-BY-NODE 0= if ks exit then
   al ls LEN [type] ^rel VEC:NEW {: keys:^ :} keys ks KEYED-KEYS !
   plan query ls LEN NEW-ROOTS ks KEYED-ROOTS !
   ls LEN 0 ?do
      plan NEW-SQL {: t:^ :} t keys i VEC:AT !
      plan query ks t i KEYED-LEAF
   loop ks ;

\ Leaf k and each leaf after it ONE-SCAN? finds alike, in the work arena,
\ marked done.
: ALIKE ( ^plan ^keyed n -- ^VEC:vector<leaf> )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ {: ls:^ :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: ms:^ :}
   ls LEN k ?do
      plan ks k i ONE-SCAN? if
         1 ks KEYED-DONE @ i VEC:AT c!
         ls i VEC:AT {: f:^ :}
         ms f LEAF-BRANCH @ f LEAF-CONSTANTS @ +LEAF
      then
   loop ms ;

\ Whether leaf k of ks binds each key to a constant.
: CONSTANT-KEYS? ( ^keyed n -- bool )
   {: ks:^ k:n :} ks KEYED-CONSTANT @ k VEC:AT c@ 0<> ;

: UNPIVOTS? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   ks i CONSTANT-KEYS? ks j CONSTANT-KEYS? and 0= if false exit then
   plan ks KEYED-LEAVES @ i j ONE-FROM? ;

\ Leaf k and each leaf after it UNPIVOTS? with it, in the work arena,
\ marked done.
: UNPIVOTED ( ^plan ^keyed n -- ^VEC:vector<leaf> )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ {: ls:^ :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: ms:^ :}
   ls LEN k ?do
      plan ks k i UNPIVOTS? if
         1 ks KEYED-DONE @ i VEC:AT c!
         ls i VEC:AT {: f:^ :}
         ms f LEAF-BRANCH @ f LEAF-CONSTANTS @ +LEAF
      then
   loop ms ;

\ Appends ` FILTER (WHERE c)` where clause c holds a condition.
: +COUNT-FILTER ( ^plan ^rel ^clause -- )
   {: plan v:^ c:^ :}
   c CLAUSE-EMPTY? if exit then
   v s"  FILTER (WHERE " +SQL plan v c +CLAUSE v s" )" +SQL ;

\ Appends a's count over leaf f as cols present it, filtered by f's
\ conditions where it has some; the presentation is cut after.
: +FILTERED ( ^plan ^rel ^VEC:vector<binding> ^leaf ^aggregate -- )
   {: plan v:^ cols:^ f:^ a:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan f CARRIED cols PRESENTED {: u:^ :}
   plan v u a AGGREGATE-NODE @ +BARE-COUNT
   plan v u RELATION-WHERE @ +COUNT-FILTER work mark ARENA:CUT ;

\ Whether COUNT's operand is a variable u binds always.
: ALWAYS? ( ^plan ^relation n -- bool )
   {: plan u:^ call:n :}
   plan TREE {: state :} state state call NODE-A@ NODE-A@ {: e:n :}
   state e NODE-K N-VAR <> if false exit then
   u RELATION-BINDINGS @ {: bs:^ :} bs plan e VAR FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT BINDING-ALWAYS @ ;

\ Appends ` AND ` after any text, then the null test of COUNT's operand
\ over u; nothing for COUNT(*) or a variable u binds always.
: +OPERAND-TEST ( ^plan ^rel ^relation n -- )
   {: plan v:^ u:^ call:n :}
   plan TREE call NODE-FLAGS@ F-STAR and 0<> if exit then
   plan u call ALWAYS? if exit then
   v s"  AND " +SEP v s" (" +SQL plan v u call +COUNTED
   v s" ) IS NOT NULL" +SQL ;

\ A rest leaves of one group share and how many; group and digest, the rest's
\ REL-HASH, find it in the grouping's rests, and its first leaf writes it.
STRUCTURE term DERIVE addr
   FIELD group n
   FIELD digest n
   FIELD leaf ^leaf
   FIELD count n
   FIELD next ^term  \ the group's next, NULL-PTR after its last
;STRUCTURE

\ Leaves of one first condition, NULL-PTR for group 0's none: how many
\ have no rest, and the terms of the others, first to last.
STRUCTURE group DERIVE addr
   FIELD first ^condition
   FIELD plain n
   FIELD terms ^term
   FIELD last ^term
;STRUCTURE

\ Groups and terms, never moved; firsts and rests, slots 4-byte entries
\ each, hold 0 for none, else a group's number or a term's number plus 1.
STRUCTURE grouping DERIVE addr
   FIELD groups ^VEC:vector<group>
   FIELD terms ^VEC:vector<term>
   FIELD slots n  \ a power of two
   FIELD firsts ^u8  \ by the first condition's digest
   FIELD rests ^u8  \ by the term's group and digest
   FIELD cols ^VEC:vector<binding>
   FIELD aggregate ^aggregate  \ NULL-PTR for the WHERE's
;STRUCTURE

\ Leaf f's rest in g, of transient texts: its clause after the first
\ condition, then the operand test of g's aggregate, where it has one.
: LEAF-REST ( ^plan ^grouping ^leaf -- ^rel )
   {: plan g:^ f:^ :}
   plan WORK-AL NEW-TRANSIENT NEW-REL {: r:^ :}
   plan r f LEAF-BRANCH @ RELATION-WHERE @ +AFTER-FIRST
   g GROUPING-AGGREGATE @ {: a:^ :}
   a NULL-PTR = if r exit then
   plan plan f CARRIED g GROUPING-COLS @ PRESENTED {: u:^ :}
   plan r u a AGGREGATE-NODE @ +OPERAND-TEST r ;

\ A grouping in the work arena for n leaves, group 0 made: room for a
\ group per leaf beside group 0 and a term per leaf.
: NEW-GROUPING ( ^plan ^VEC:vector<binding> ^aggregate n -- ^grouping )
   {: plan cols:^ a:^ n:n :}
   plan WORK-AL {: al:^ :} al [type] grouping ALLOC:NEW {: g:^ :}
   cols g GROUPING-COLS ! a g GROUPING-AGGREGATE !
   al 0 [type] group VEC:NEW {: gs:^ :} gs n 1+ VEC:RESERVE
   gs VEC:PUSH drop gs g GROUPING-GROUPS !
   al 0 [type] term VEC:NEW {: ts:^ :} ts n VEC:RESERVE
   ts g GROUPING-TERMS !
   1 begin dup n 1+ 2 * < while 2 * repeat {: size:n :}
   size g GROUPING-SLOTS !
   al size 4 * ALLOC:BYTES drop g GROUPING-FIRSTS !
   al size 4 * ALLOC:BYTES drop g GROUPING-RESTS ! g ;

\ The entry a probe of g's firsts or rests for h starts at.
: HOME-SLOT ( ^grouping n -- n ) HM:HASH64 swap GROUPING-SLOTS @ 1- and ;

: SLOT-AFTER ( ^grouping n -- n ) 1+ swap GROUPING-SLOTS @ 1- and ;

: ENTRY@ ( ^u8 n -- n ) 4 * + LE:U32@ ;

: ENTRY! ( n ^u8 n -- ) 4 * + LE:U32! ;

\ A new group of first condition e, recorded in slot j.
: NEW-GROUP ( ^grouping ^condition n -- n )
   {: g:^ e:^ j:n :}
   g GROUPING-GROUPS @ {: gs:^ :} gs VEC:COUNT {: x:n :}
   e gs VEC:PUSH GROUP-FIRST !
   x g GROUPING-FIRSTS @ j ENTRY! x ;

\ The number of clause c's group: 0 where it has no condition, else its
\ first condition's, made where none is.
: GROUP-OF ( ^plan ^grouping ^clause -- n )
   {: plan g:^ c:^ :}
   c CLAUSE-CONDITIONS @ VEC:COUNT 0= if 0 exit then
   c 1 CONDITION-OF {: e:^ :} g GROUPING-GROUPS @ {: gs:^ :}
   g e CONDITION-DIGEST @ HOME-SLOT begin {: j:n :}
      g GROUPING-FIRSTS @ j ENTRY@ {: x:n :}
      x 0= if g e j NEW-GROUP exit then
      gs x VEC:AT GROUP-FIRST @ CONDITION-SQL @ {: d:^ :}
      plan PLAN-CURSORS @ d e CONDITION-SQL @ REL= if x exit then
      g j SLOT-AFTER
   again ;

\ A new term of group x, digest h and count 1, of first leaf f, recorded in
\ slot j.
: FRESH-TERM ( ^grouping n n ^leaf n -- )
   {: g:^ x:n h:n f:^ j:n :}
   g GROUPING-TERMS @ {: ts:^ :} ts VEC:COUNT {: k:n :}
   ts VEC:PUSH {: t:^ :} x t TERM-GROUP ! h t TERM-DIGEST !
   f t TERM-LEAF ! 1 t TERM-COUNT !
   g GROUPING-GROUPS @ x VEC:AT {: y:^ :} y GROUP-LAST @ {: z:^ :}
   z NULL-PTR = if t y GROUP-TERMS ! else t z TERM-NEXT ! then
   t y GROUP-LAST ! k 1+ g GROUPING-RESTS @ j ENTRY! ;

\ Whether t is group x's term of digest h and rest r, which t's first leaf
\ writes again to compare.
: SAME-REST? ( ^plan ^grouping ^term n n ^rel -- bool )
   {: plan g:^ t:^ x:n h:n r:^ :}
   t TERM-GROUP @ x <> t TERM-DIGEST @ h <> or if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-CURSORS @ plan g t TERM-LEAF @ LEAF-REST r REL=
   work mark ARENA:CUT ;

\ Adds 1 to the count of group x's term of rest r, made of first leaf f
\ where none is.
: +REST-COUNT ( ^plan ^grouping n ^rel ^leaf -- )
   {: plan g:^ x:n r:^ f:^ :}
   plan r REL-HASH {: h:n :} g GROUPING-TERMS @ {: ts:^ :}
   g h x xor HOME-SLOT begin {: j:n :}
      g GROUPING-RESTS @ j ENTRY@ {: k:n :}
      k 0= if g x h f j FRESH-TERM exit then
      ts k 1- VEC:AT {: t:^ :}
      plan g t x h r SAME-REST? if 1 t TERM-COUNT +! exit then
      g j SLOT-AFTER
   again ;

\ Counts leaf f in its group: in its plain count where its rest is empty,
\ else in its term.
: +GROUPED ( ^plan ^grouping ^leaf -- )
   {: plan g:^ f:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan g f LEAF-REST {: r:^ :}
   plan g f LEAF-BRANCH @ RELATION-WHERE @ GROUP-OF {: x:n :}
   r EMPTY? if 1 g GROUPING-GROUPS @ x VEC:AT GROUP-PLAIN +!
   else plan g x r f +REST-COUNT then work mark ARENA:CUT ;

\ Groups leaves ls, but `false` ones.
: LEAF-GROUPS ( ^plan ^VEC:vector<binding> ^VEC:vector<leaf> ^aggregate
      -- ^grouping )
   {: plan cols:^ ls:^ a:^ :}
   plan cols a ls LEN NEW-GROUPING {: g:^ :}
   ls LEN 0 ?do
      ls i VEC:AT {: f:^ :}
      plan f LEAF-BRANCH @ RELATION-WHERE @ HOLDS-FALSE? 0=
      if plan g f +GROUPED then
   loop g ;

: LEAVES? ( ^group -- bool )
   {: y:^ :} y GROUP-PLAIN @ 0<> y GROUP-TERMS @ NULL-PTR <> or ;

: +WHEN ( ^rel ^rel -- )
   {: v:^ c:^ :} v s" CASE WHEN " +SQL v c +REL v s"  THEN " +SQL ;

\ Appends group y's count per row: its plain count where not 0, then a
\ CASE per term.
: +COUNTS ( ^plan ^grouping ^rel ^group -- )
   {: plan g:^ v:^ y:^ :}
   plan WORK-ARENA {: work:^ :}
   y GROUP-PLAIN @ {: m:n :} m 0<> if v m +INT then
   y GROUP-TERMS @ begin dup NULL-PTR <> while
      {: t:^ :} m 0<> t y GROUP-TERMS @ <> or if v s"  + " +SQL then
      work ARENA:MARK {: mark:n :}
      v plan g t TERM-LEAF @ LEAF-REST +WHEN work mark ARENA:CUT
      v t TERM-COUNT @ +INT v s"  ELSE 0 END" +SQL
      t TERM-NEXT @
   repeat drop ;

\ Appends group y's count per row, in a CASE of its first condition but
\ for group 0.
: +GROUP-SUM ( ^plan ^grouping ^rel ^group -- )
   {: plan g:^ v:^ y:^ :}
   y GROUP-FIRST @ {: e:^ :}
   e NULL-PTR = if plan g v y +COUNTS exit then
   v e CONDITION-SQL @ +WHEN plan g v y +COUNTS v s"  ELSE 0 END" +SQL ;

\ `sum(...)` of the counts per row of g's groups with a leaf; `sum(0)`
\ for none.
: SUMMED-SQL ( ^plan ^grouping -- ^rel )
   {: plan g:^ :}
   plan NEW-SQL {: v:^ :} v s" sum(" +SQL
   g GROUPING-GROUPS @ {: gs:^ :}
   false gs VEC:COUNT 0 ?do
      gs i VEC:AT {: y:^ :}
      y LEAVES? if if v s"  + " +SQL then plan g v y +GROUP-SUM true then
   loop 0= if v s" 0" +SQL then v s" )" +SQL v ;

: STAR? ( ^plan ^aggregate -- bool )
   {: plan a:^ :}
   plan TREE a AGGREGATE-NODE @ NODE-FLAGS@ F-STAR and 0<> ;

\ Points each aggregate but COUNT(*) at the SUMMED-SQL of its LEAF-GROUPS
\ of ms, as cols present them.
: SUMS ( ^plan ^VEC:vector<binding> ^VEC:vector<leaf> -- )
   {: plan cols:^ ms:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :} plan WORK-ARENA {: work:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a STAR? 0= if
         work ARENA:MARK plan cols ms a LEAF-GROUPS
         plan swap SUMMED-SQL a AGGREGATE-SQL ! work swap ARENA:CUT
      then
   loop ;

\ Points each COUNT(*) at the SUMMED-SQL of g, the WHERE's grouping.
: STAR-SUMS ( ^plan ^grouping -- )
   {: plan g:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a STAR? if plan g SUMMED-SQL a AGGREGATE-SQL ! then
   loop ;

: +RESTS-OR ( ^plan ^grouping ^rel ^group -- )
   {: plan g:^ v:^ y:^ :}
   plan WORK-ARENA {: work:^ :}
   y GROUP-TERMS @ begin dup NULL-PTR <> while
      {: t:^ :} t y GROUP-TERMS @ <> if v s"  OR " +SQL then
      work ARENA:MARK {: mark:n :}
      v plan g t TERM-LEAF @ LEAF-REST +REL work mark ARENA:CUT
      t TERM-NEXT @
   repeat drop ;

\ Appends `(first)` where group y has a plain count, else `(first AND
\ (r1 OR r2 ...))` over its terms' rests; group 0 `(r1 OR r2 ...)`.
: +GROUP-OR ( ^plan ^grouping ^rel ^group -- )
   {: plan g:^ v:^ y:^ :}
   y GROUP-FIRST @ {: e:^ :} v s" (" +SQL
   e NULL-PTR = if plan g v y +RESTS-OR v s" )" +SQL exit then
   v e CONDITION-SQL @ +REL
   y GROUP-PLAIN @ 0= if
      v s"  AND (" +SQL plan g v y +RESTS-OR v s" )" +SQL
   then v s" )" +SQL ;

\ The OR of g's groups with a leaf: empty where group 0 has a plain
\ count, `false` where no group has a leaf.
: OR-OF ( ^plan ^grouping -- ^rel )
   {: plan g:^ :}
   plan NEW-SQL {: v:^ :} g GROUPING-GROUPS @ {: gs:^ :}
   gs 0 VEC:AT GROUP-PLAIN @ 0<> if v exit then
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: y:^ :}
      y LEAVES? if v s"  OR " +SEP plan g v y +GROUP-OR then
   loop v EMPTY? if v s" false" +SQL then v ;

\ The OR-OF the WHERE's LEAF-GROUPS of ms, made after SUMS so no other
\ grouping lives beside it, then its STAR-SUMS.
: SCAN-WHERE ( ^plan ^VEC:vector<binding> ^VEC:vector<leaf> -- ^rel )
   {: plan cols:^ ms:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols ms SUMS
   plan cols ms NULL-PTR LEAF-GROUPS {: g:^ :}
   plan g STAR-SUMS plan g OR-OF work mark ARENA:CUT ;

\ Leaf k's group, its gb and keys: PARTS of a lone leaf, else SCAN-WHERE,
\ made before leaf k is presented.
: SCAN-OF ( ^plan n ^VEC:vector<binding> ^keyed n ^rel
      -- ^relation ^relation )
   {: plan query:n cols:^ ks:^ k:n keys:^ :}
   plan ks k ALIKE {: ms:^ :} ms LEN 1 > {: many:bool :}
   many if plan cols ms SCAN-WHERE else NULL-PTR then
   {: cond:^ :}
   plan ks KEYED-LEAVES @ k VEC:AT CARRIED {: b:^ :}
   plan query b cols keys true KEY-BRANCH {: u:^ gb:^ :}
   many 0= if plan u true PARTS u gb exit then
   plan NEW-CLAUSE {: w:^ :} plan w cond +CONDITION
   plan WORK-AL [type] relation ALLOC:NEW {: s:^ :}
   u RELATION-FROM @ w u RELATION-BINDINGS @ s INIT-RELATION
   u RELATION-JOINED @ s RELATION-JOINED ! s gb ;

\ Appends the partial SELECT of leaf k and the leaves ALIKE takes with
\ it as cols present them.
: +SCAN ( ^plan n ^rel ^VEC:vector<binding> ^keyed n -- )
   {: plan query:n from:^ cols:^ ks:^ k:n :}
   plan NEW-SQL {: keys:^ :}
   plan query cols ks k keys SCAN-OF {: s:^ gb:^ :}
   plan from s gb keys ks k CONSTANT-KEYS? ks k ALONE-LEAF? and +KEYED-GROUPS ;

\ Column k of an unpivoted scan's counts, `cK`.
: +COUNT-NAME ( ^rel n -- ) {: v:^ k:n :} v s" c" +SQL v k +INT ;

\ How many columns of counts an unpivoted scan has per leaf.
: COUNT-WIDTH ( ^plan -- n ) PLAN-AGGREGATES @ VEC:COUNT 1+ ;

\ Appends leaf f's counts from column k: of its solutions, then of each
\ aggregate as cols present f, each filtered by f's conditions.
: +LEAF-COUNTS ( ^plan ^rel ^VEC:vector<binding> ^leaf n -- )
   {: plan v:^ cols:^ f:^ k:n :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   v s" count(*)" +SQL
   plan v f LEAF-BRANCH @ RELATION-WHERE @ +COUNT-FILTER
   v s"  AS " +SQL v k +COUNT-NAME
   as VEC:COUNT 0 ?do
      v s" , " +SQL plan v cols f as i VEC:AT +FILTERED
      v s"  AS " +SQL v k i + 1+ +COUNT-NAME
   loop ;

\ Appends ` FROM` leaves ms's FROM item and ` WHERE` their OR-OF; no WHERE
\ when one has none.
: +UNPIVOT-FROM ( ^plan ^rel ^VEC:vector<leaf> -- )
   {: plan v:^ ms:^ :}
   v ms 0 VEC:AT LEAF-BRANCH @ +FROM-OF
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NULL-PTR ms NULL-PTR LEAF-GROUPS
   plan swap OR-OF {: w:^ :} work mark ARENA:CUT
   w EMPTY? if exit then
   v s"  WHERE " +TEXT v w +REL ;

\ Appends `SELECT` the counts of leaves ms over their FROM item.
: +UNPIVOT-COUNTS
   ( ^plan ^rel ^VEC:vector<binding> ^VEC:vector<leaf> -- )
   {: plan v:^ cols:^ ms:^ :}
   v s" SELECT " +SQL
   ms LEN 0 ?do
      i 0<> if v s" , " +SQL then
      plan v cols ms i VEC:AT i plan COUNT-WIDTH * +LEAF-COUNTS
   loop plan v ms +UNPIVOT-FROM ;

\ Appends leaf f's VALUES row over s's counts from column k: whether it
\ has a solution, its keys as columns ks present f, its counts.
: +UNPIVOT-ROW ( ^plan ^rel ^VEC:vector<binding> ^leaf n -- )
   {: plan v:^ ks:^ f:^ k:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan f CARRIED ks PRESENTED RELATION-BINDINGS @ {: us:^ :}
   v s" (s." +SQL v k +COUNT-NAME v s"  > 0" +SQL
   plan v us +VALUES-OF work mark ARENA:CUT
   plan COUNT-WIDTH 1 ?do v s" , s." +SQL v k i + +COUNT-NAME loop
   v s" )" +SQL ;

\ Appends gs's columns, then the aggregates', each after prefix.
: +UNPIVOT-COLUMNS ( ^plan ^rel str ^VEC:vector<binding> -- )
   {: plan v:^ prefix:str gs:^ :}
   gs VEC:COUNT 0 ?do
      i 0<> if v s" , " +SQL then
      v prefix gs i VEC:AT +COLUMN-NAMES
   loop
   plan PLAN-AGGREGATES @ VEC:COUNT 0 ?do
      v s" , " +SQL v prefix +SQL v s" a" +SQL v i +INT
   loop ;

\ Appends the partial SELECT of leaves ms, the header's one scan of
\ their FROM item, as cols present them.
: +UNPIVOT ( ^plan n ^rel ^VEC:vector<binding> ^VEC:vector<leaf> -- )
   {: plan query:n from:^ cols:^ ms:^ :}
   plan query plan ms 0 VEC:AT CARRIED cols plan NEW-SQL false
   KEY-BRANCH nip RELATION-BINDINGS @ {: gs:^ :}
   plan WORK-AL 0 [type] binding VEC:NEW {: ks:^ :}  \ gs's columns of cols
   gs VEC:COUNT 0 ?do
      cols cols gs i VEC:AT BINDING-VAR @ FIND-VAR VEC:AT ks COPY-BINDING
   loop
   from s" SELECT " +SQL plan from s" x." gs +UNPIVOT-COLUMNS
   from s"  FROM (" +TEXT plan from cols ms +UNPIVOT-COUNTS
   from s" ) AS s CROSS JOIN LATERAL (VALUES " +TEXT
   ms LEN 0 ?do
      i 0<> if from s" , " +SQL then
      plan from ks ms i VEC:AT i plan COUNT-WIDTH * +UNPIVOT-ROW
   loop
   from s" ) AS x(ok, " +SQL plan from s" " gs +UNPIVOT-COLUMNS
   from s" ) WHERE x.ok" +SQL ;

\ Appends the partial counts of ks's leaves, a UNION ALL of one partial
\ SELECT per FROM item and keys, or UNPIVOTED leaves, each under a mark
\ cut after it.
: +SCANS ( ^plan n ^rel ^keyed -- )
   {: plan query:n from:^ ks:^ :}
   plan WORK-ARENA {: work:^ :}
   ks KEYED-COLS @ {: cols:^ :} ks KEYED-DONE @ {: done:^ :}
   false done LEN 0 ?do
      done i VEC:AT c@ 0= if
         if from s"  UNION ALL " +TEXT then
         work ARENA:MARK {: m:n :}
         plan ks i UNPIVOTED {: ms:^ :}
         ms LEN 1 > if plan query from cols ms +UNPIVOT
         else plan query from cols ks i +SCAN then
         work m ARENA:CUT true
      then
   loop drop ;

: SHARES-SCAN? ( ^plan ^keyed n -- bool )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ LEN k 1+ ?do
      plan ks KEYED-LEAVES @ k i ONE-FROM? if
         plan ks k i SAME-KEYS?
         ks k CONSTANT-KEYS? ks i CONSTANT-KEYS? and or
         if true unloop exit then
      then
   loop false ;

\ KEYED-BRANCHES of the leaves of b's kept branches, made once two are
\ ONE-FROM?, where two are ONE-SCAN? or UNPIVOTS?; else NULL-PTR.
: SCANNED ( ^plan n ^relation ^branches ^texts -- ^keyed )
   {: plan query:n r:^ b:^ tx:^ :}
   plan b tx FLAT {: ls:^ :}
   plan ls SHARE-FROM? 0= if NULL-PTR exit then
   plan query r ls KEYED-BRANCHES {: ks:^ :}
   ks KEYED-LEAVES @ LEN 0 ?do
      plan ks i SHARES-SCAN? if ks unloop exit then
   loop NULL-PTR ;

\ Appends `(` and the groups of r's branches b in one pass; given ks, their
\ partial counts per FROM item and keys.
: +BRANCHES ( ^plan n ^rel ^relation ^branches bool ^keyed -- )
   {: plan query:n from:^ r:^ b:^ partial:bool ks:^ :}
   from s" (" +TEXT
   ks NULL-PTR <> if plan query from ks +SCANS exit then
   plan b TABLES {: ts:^ :}
   plan b [: ts over RELATION-TABLE @ ALONE? >r
      plan query from r partial r> +BRANCH-GROUPS false ;] ANY-OF
   drop ;

\ The aggregate call over the partials in column c: COUNT sums them, a call
\ native in shape k takes their min or max, any other aggregates the terms.
: COMBINED-SQL ( ^plan n ^rel n -- ^rel )
   {: plan call:n c:^ k:n :}
   plan TREE {: state :}
   k -1 > if plan call k c NATIVE-SQL exit then
   plan NEW-SQL {: v:^ :}
   state call s" COUNT" CALL-IS? if
      v s" sparql.number(coalesce(sum(" +SQL v c +SPLICE
      v s" ),0),'integer')" +SQL v exit
   then
   v state call FOLD$ +SQL v c +SPLICE v s" )" +SQL v ;

\ Points each aggregate at its combination over the partials it names.
: COMBINE ( ^plan -- )
   {: plan :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a AGGREGATE-NODE @ a AGGREGATE-SQL @ a AGGREGATE-NATIVE @
      COMBINED-SQL a AGGREGATE-SQL !
   loop ;

\ The groups of r's branches b, each grouped on its own, HAVING over them.
: SPLIT ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan NEW-RELATION {: g:^ :}
   plan query r g plan NEW-SQL KEYS-OF
   plan query r AGGREGATES
   g RELATION-FROM @ {: from:^ :}
   plan query from r b false NULL-PTR +BRANCHES
   plan from g CLOSE-GROUPS
   plan query g g RELATION-WHERE @ HAVING-SQL g ;

\ The groups of the partial groups of r's branches b, combined; given ks,
\ the partials are +SCANS of ks.
: COMBINED ( ^plan n ^relation ^branches ^keyed -- ^relation )
   {: plan query:n r:^ b:^ ks:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query r g keys KEYS-OF
   plan query r AGGREGATES
   plan NEW-RELATION {: p:^ :}
   p RELATION-FROM @ {: from:^ :}
   plan query from r b true ks +BRANCHES
   plan from g CLOSE-GROUPS
   plan COMBINE
   plan query p g keys GROUPS-OF g ;

\ Whether r's union may group per branch.
: BRANCHED? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query plan r RELATION-BRANCHES @ UNION-COUNT BY-BRANCHES? ;

\ Whether each kept branch of b binds var always to a term no other binds
\ it to.
: APART? ( ^plan ^branches n -- bool )
   {: plan b:^ var:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ One entry per branch fills it half at most.
   work b BRANCHES-KEPT @ LEN 2 * >COUNT
   plan PLAN-STRINGS INTERNS-KEY MAP:IN-KEYED {: terms:^ :}
   plan b [: nip var terms UNSHARED? 0= ;] ANY-OF 0=
   work mark ARENA:CUT ;

\ Whether source union item u records var among its apart variables.
: APART-IN? ( ^item n -- bool )
   {: u:^ var:n :}
   u ITEM-APART @ {: ap:^ :}
   ap LEN 0 ?do
      ap i VEC:AT @ var = if true unloop exit then
   loop false ;

\ Whether q holds for a variable a GROUP BY key of the query names.
: GROUP-VAR? ( ^plan n [ n -- bool ] -- bool )
   {: plan query:n q :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if false exit then
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-VAR = if
         plan e VAR q execute if true exit then
      then state list NODE-B@
   repeat drop false ;

\ Whether a GROUP BY variable of the query is apart in branches b: as their
\ source union item records, else APART?.
: SPLIT? ( ^plan n ^branches -- bool )
   {: plan query:n b:^ :}
   b BRANCHES-ITEM @ {: u:^ :}
   plan query [: u NULL-PTR <> if u swap APART-IN?
      else plan b rot APART? then ;] GROUP-VAR? ;

\ Whether r binds a GROUP BY variable of the query natively by a key with
\ a `value`.
: VALUED-GROUP? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query [: r swap VALUED-VAR? ;] GROUP-VAR? ;

\ Whether a branch of b is VALUED-GROUP?: as its source union item records,
\ else of the built branches.
: VALUED-BRANCH? ( ^plan n ^branches -- bool )
   {: plan query:n b:^ :}
   b BRANCHES-ITEM @ {: u:^ :}
   u NULL-PTR <> if u ITEM-VALUED @ exit then
   plan b [: nip plan query rot VALUED-GROUP? ;] ANY-OF ;

\ Whether partial groups regroup to the same answer: a GROUP BY key must
\ bind a variable, which a partial keeps.
: COMBINES? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      state call NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
      state call s" COUNT MIN MAX SAMPLE" CALL-IN? 0= if false exit then
      state list NODE-B@
   repeat drop
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if true exit then
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-K {: kind:n :}
      kind N-VAR <> kind N-ALIAS <> and if false exit then
      state list NODE-B@
   repeat drop true ;

\ The groups of r's branches b, by SPLIT where split unless a branch is
\ VALUED-GROUP? and they combine, else by COMBINED with no scan; else NULL-PTR.
: EACH-GROUPED ( ^plan n ^relation ^branches bool -- ^relation )
   {: plan query:n r:^ b:^ split:bool :}
   plan query COMBINES? {: combines:bool :}
   split if
      combines if plan query b VALUED-BRANCH? 0= else true then
      if plan query r b SPLIT exit then
   then
   combines if plan query r b NULL-PTR COMBINED exit then
   NULL-PTR ;

\ COMBINED of SCANNED's counts of r's branches b, built in a region with
\ `rows` F shared; else the groups EACH-GROUPED answers from that region.
: SCAN-GROUPED ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan query PER-BRANCH
   plan b FLAT-COUNT * MOST > if NULL-PTR exit then
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   b BRANCHES-ITEM @ NULL-PTR = if b
   else ts TEXTS-AL @ plan b ts true BRANCHES-OF NULL-PTR NEW-BRANCHES then
   {: given:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan query r given ts SCANNED {: ks:^ :}
   ks NULL-PTR <> if plan query r b ks COMBINED
   else plan query r given plan query b SPLIT? EACH-GROUPED then
   work mark ARENA:CUT rg END-REGION ;

\ The groups of r's branches b, each on its own, where that answers as
\ grouping the whole union does; else NULL-PTR.
: BRANCH-GROUPED ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan query COMBINES? plan query COUNTS-ONLY? and if
      plan query r b SCAN-GROUPED {: g:^ :}
      g NULL-PTR <> if g exit then
   then plan query r b plan query b SPLIT? EACH-GROUPED ;

\ Whether r, grouped whole, regroups partials it groups on a key.
: VALUED-WHOLE? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query COMBINES? 0= if false exit then
   plan query CALLS-EXISTS? if false exit then
   plan query r VALUED-GROUP? ;

\ The groups over r's solutions: BRANCH-GROUPED's where r is a union's,
\ else COMBINED over r alone where VALUED-WHOLE?, else r's grouped whole.
: GROUPED ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan query r BRANCHED? if
      plan query r r RELATION-BRANCHES @ BRANCH-GROUPED {: g:^ :}
      g NULL-PTR <> if g exit then
   then
   plan query r VALUED-WHOLE? if
      plan AL 0 [type] relation VEC:NEW {: bs:^ :}
      plan bs r +RELATION
      plan query r plan AL bs NULL-PTR NEW-BRANCHES NULL-PTR COMBINED exit
   then
   plan r WRITE-WHOLE plan query r CONCAT-ROWS {: s:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query s g keys KEYS-OF
   plan query s AGGREGATES
   plan query s g keys GROUPS-OF g ;

\ Joins the trailing VALUES' data block with s; no rows is no solution.
: JOIN-VALUES ( ^plan ^relation n -- )
   {: plan s:^ node:n :}
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan items node VALUES-ITEM
   items 0 VEC:AT {: it:^ :}
   it LIVE-COUNT 0= if
      plan s RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
      exit
   then
   plan items 0 1 s JOIN-STEP ;

\ The solutions SELECT and ASK read: the groups if the query groups, else r's
\ solutions that HAVING keeps, joined with the trailing VALUES.
: GROUPS ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan query GROUPS? if
      plan query r GROUPED
   else plan query r r RELATION-WHERE @ HAVING-SQL r then {: s:^ :}
   state query QUERY-VALUES@ {: data:n :}
   data 0<> if plan s data JOIN-VALUES then s ;

;package
