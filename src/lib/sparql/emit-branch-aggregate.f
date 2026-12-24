\ Grouping a union branch by branch, and the solutions SELECT and ASK read.
\
\ Where the grouped solutions are one union's of two or more branches and
\ no key or aggregate calls EXISTS, each branch groups on its own, on its
\ keys' anchors as the whole query does, and presents its columns as the
\ union's columns do. With no aggregate, a branch or source binding every key
\ to a constant is those constants where EXISTS finds a row of it, which
\ stops at the first where GROUP BY or a count reads every row; those of one
\ FROM item whose conditions are written alike share one EXISTS, their
\ constants its VALUES rows, as PostgreSQL costs an EXISTS as if rows lay
\ evenly over the table, so where they lie together, each probe of a table
\ may read all of it. Where every aggregate is COUNT without DISTINCT, every
\ GROUP BY key binds a variable and two of the branches' sources read one
\ FROM item with keys equal in text and shape root, or with an aggregate each
\ binding every key to a constant, the partial counts regroup, one sum per
\ row counting those alike in one scan, testing a first condition they share
\ once; one scan of constant keys has no GROUP BY, and a VALUES row per
\ source with a solution gives its keys and counts, its count of solutions
\ standing for each COUNT of every solution. With an
\ aggregate, sources of different `from`s giving one `rows` F read F as one
\ FROM item where they share its scan. Else, where a GROUP BY variable binds
\ each branch always to a term no other branch binds it to, each group lies
\ in one branch: the branches' groups are the groups. Else, where every
\ aggregate is COUNT, MIN, MAX or SAMPLE without DISTINCT and every GROUP BY
\ key binds a variable, the branches' partial groups regroup: COUNT sums its
\ counts, 0 for none; MIN and MAX take the first of their partials in ORDER
\ BY's order, which an unbound leads as in the whole, or where the union's
\ column is native the min or max of their native partials, and SAMPLE any
\ bound one; a branch with no solution keeps no partial. SUM and AVG add
\ doubles one by one, so regrouping changes their answer, and DISTINCT meets
\ across branches: those group the whole union. A partial grouped on a keyed
\ slot whose key has a `lookup` groups on the key column and reads the slot's
\ value from the lookup once per group; keys of one value regroup. With no
\ aggregate, such a slot as a partial's only key whose slot is `notnull`
\ reads the lookup's rows whose key some solution holds, by EXISTS: every
\ row of `from` then holds the key and the lookup its one row, so each key
\ of a solution is one of those rows, the group's value its column. A union
\ that would split, or a query grouped whole, regroups such partials instead.

require src/lib/map.f
require src/lib/hashmap.f
require src/lib/siphash.f
require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/lex.f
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
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-arms.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/emit-aggregate.f

package SPARQL
private

\ Whether a leaf has keys and binds each to a constant; until put back,
\ its GROUP BY text's TEXT-DIGEST and first leaf of equal text and roots.
STRUCTURE leaf-keys DERIVE addr
   FIELD digest n
   FIELD constant bool
   FIELD same n
   \ Its GROUP BY text, kept, where same is itself, else NULL-PTR.
   FIELD text ^rel
   \ Where constant with no aggregate, its WHERE's text, kept, and that
   \ text's TEXT-DIGEST; else NULL-PTR, the digest unset.
   FIELD where ^rel
   FIELD where-digest n
;STRUCTURE

\ Leaves, their columns as presented, 1 per leaf ALIKE or UNPIVOTED took, the
\ query; with GROUP BY, each leaf's keys and KEY-COUNT roots, else NULL-PTR;
\ the texts that keep what a leaf's built branch gives later leaves.
STRUCTURE keyed DERIVE addr
   FIELD leaves ^VEC:vector<leaf>
   FIELD cols ^VEC:vector<binding>
   FIELD done ^VEC:vector<u8>
   FIELD query n
   FIELD keys ^VEC:vector<leaf-keys>
   FIELD roots ^VEC:vector<n>
   FIELD texts ^texts
;STRUCTURE

: PART-SQL ( ^plan ^relation n bool n -- ^rel )
   {: plan u:^ call:n partial:bool k:n :}
   partial plan TREE call OP-COUNT OP? and 0= if
      plan u call k CALL-SQL exit
   then
   plan NEW-SQL {: v:^ :} plan v u call +COUNT v ;

\ Points the plan's aggregates at their SQL over u.
: PARTS ( ^plan ^relation bool -- )
   {: plan u:^ partial:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan u a AGGREGATE-CALL-NODE @ partial a AGGREGATE-CALL-NATIVE @ PART-SQL
      a AGGREGATE-CALL-SQL !
   loop ;

\ Branch b's binding of g's variable where b binds it native, else g.
: BRANCH-KEY ( ^relation ^binding -- ^binding )
   {: b:^ g:^ :}
   b RELATION-BINDINGS @ g BINDING-VAR @ NATIVE-OF {: n:^ :}
   n NULL-PTR = if g else n then ;

\ g, of spread sp, reads p in each of its parts as a native branch's
\ value is presented there, its term their COALESCE.
: KEY-PARTS ( ^plan ^binding ^binding ^spread -- )
   {: plan p:^ g:^ sp:^ :}
   plan plan TEXTS p g sp PRESENTED-SPREAD {: c:^ :}
   plan c [: drop true ;] TERM-COLUMNS g false SET-SQL
   c NULLABLE:SOME g BINDING-SPREAD ! ;

\ Appends k's key ky's column to keys; g reads the slot's value from that
\ column as g presents it, in each of its parts where g has a spread. Where
\ semi, keys gets nothing: gb reads the lookup's F2 as a, where its c2 is
\ ky's column, and g the value as a's column.
: +KEY-GROUP ( ^plan ^rel ^binding ^key ^binding ^relation bool -- )
   {: plan keys:^ k:^ ky:^ g:^ gb:^ semi:bool :}
   k BINDING-ALIAS @ {: alias:str :}
   plan NEW-SQL {: probe:^ :}
   semi if
      plan NEW-SQL {: f:^ :} ky KEY-LOOKUP-HEAD @ {: h:n :}
      h 0< if f ky KEY-FROM @ +TEXT else plan f h +HEAD then
      f s"  AS a" +SQL f gb RELATION-FROM !
      plan NEW-SQL {: on:^ :} plan on ky alias +KEY-COL
      on s"  = a." +SQL on ky KEY-ON @ +SQL
      plan NEW-CLAUSE {: w:^ :} plan w on false false +TESTED
      w gb RELATION-WHERE !
      probe s" a." +SQL probe ky KEY-SLOT-COL @ +SQL
   else plan keys ky alias +KEY-COL plan probe ky alias +LOOKUP-SQL then
   plan WORK-AL [type] binding ALLOC:NEW {: p:^ :}
   p k BINDING-VAR @ k BINDING-SHAPE @ probe s" " SET-BINDING
   g BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :} plan p g sp KEY-PARTS exit ENDOF
   ;MATCH
   plan NEW-SQL {: v:^ :}
   plan v p g BINDING-SHAPE @ +VALUE
   v g false SET-SQL ;

\ Pushes to ks each key t, k's values, writes: t itself, or each part of
\ k's spread as a rel of t's texts.
: PUSH-VALUES ( ^plan ^binding ^rel ^VEC:vector<^rel> -- )
   {: plan k:^ t:^ ks:^ :}
   k BINDING-SPREAD @ MATCH nullable
      none OF t ks VEC:PUSH ! exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      t REL-TEXTS @ NEW-REL {: v:^ :}
      plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
      v ks VEC:PUSH !
   loop ;

\ Appends gb's keys, by-key a `lookup` slot's by +KEY-GROUP, semi if alone
\ and `notnull`; pushes to ks each key as PostgreSQL compares it; answers semi.
: +BRANCH-KEYS ( ^plan ^rel ^relation ^relation bool ^VEC:vector<^rel>
      -- bool )
   {: plan keys:^ b:^ gb:^ by-key:bool ks:^ :}
   gb RELATION-BINDINGS @ {: gs:^ :}
   keys EMPTY? gs VEC:COUNT 1 = and plan PLAN-AGGREGATES @ VEC:COUNT 0= and
   {: alone:bool :}
   plan WORK-AL NEW-TRANSIENT {: ts:^ :}
   false gs VEC:COUNT 0 ?do
      keys s" ," +SEP ts NEW-REL {: t:^ :}
      gs i VEC:AT {: g:^ :} b g BRANCH-KEY {: k:^ :}
      by-key if k BINDING-KEY@ LOOKUP-OF else NULLABLE:NONE then
      MATCH nullable
         none OF
            plan t k +PART-VALUES plan k t ks PUSH-VALUES
            keys t +REL plan keys k +KEY-CAST
         ENDOF
         some OF {: ky:^ :}
            k BINDING-SLOT @ MATCH nullable
               none OF false ENDOF
               some OF SLOT-NOTNULL? ENDOF
            ;MATCH alone and {: semi:bool :}
            plan t k ky g gb semi +KEY-GROUP semi or
            semi 0= if t ks VEC:PUSH ! then keys t +REL
         ENDOF
      ;MATCH
   loop ;

\ b with GROUP_CONCAT's columns, gb, whether gb is semi, and the keys hidden in
\ gb's list as +BRANCH-KEYS leaves it; keys gets KEY-TERMS's terms, then gb's.
: KEY-BRANCH ( ^plan n ^relation ^VEC:vector<binding> ^rel bool
      -- ^relation ^relation bool n )
   {: plan query:n b:^ cols:^ keys:^ by-key:bool :}
   plan TREE {: state :}
   plan query plan b cols PRESENTED CONCAT-ROWS
   {: u:^ :}
   plan WORK-AL {: al:^ :} al [type] relation ALLOC:NEW {: gb:^ :}
   u RELATION-FROM @ u RELATION-WHERE @ al 0 BINDINGS-IN gb INIT-RELATION
   u RELATION-JOINED? gb RELATION-JOINED!
   u RELATION-PARENS? gb RELATION-PARENS!
   gb RELATION-BINDINGS @ {: gs:^ :}
   plan query u gs keys KEY-TERMS {: ks:^ :}
   state state query QUERY-AGGREGATES CONCATS-IN? if
      plan keys gs +KEY-COLUMNS false
   else plan keys b gb by-key ks +BRANCH-KEYS then {: semi:bool :}
   u gb semi plan gs ks UNLISTED ;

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

\ Appends ` WHERE EXISTS` of u's rows: EXISTS stops at u's first row.
: +ANY-ROW ( ^plan ^rel ^relation -- )
   {: plan out:^ u:^ :}
   out s"  WHERE EXISTS (SELECT" +TEXT plan out u +FROM-WHERE
   out s" )" +TEXT out +SUBPLAN ;

\ Appends gb's columns, constants, where u has a row.
: +PROBE ( ^plan ^rel ^relation ^relation bool -- )
   {: plan out:^ u:^ gb:^ first:bool :}
   plan out gb first +SELECT-AS plan out u +ANY-ROW ;

\ Appends gb's groups of keys over u as +GROUPED-SELECT; all-constant keys
\ with no aggregate probe u, not S.
: +KEYED-GROUPS ( ^plan ^rel ^relation ^relation ^rel n bool bool bool -- )
   {: plan from:^ u:^ gb:^ keys:^ hidden:n semi:bool constant:bool
      first:bool :}
   constant plan PLAN-AGGREGATES @ VEC:COUNT 0= and if
      plan from u gb first +PROBE exit
   then
   \ Keyless MIN or MAX of an empty u is one NULL row, which their combine
   \ skips; a count(*) test would keep PostgreSQL from an index's end.
   gb RELATION-BINDINGS @ VEC:COUNT 0<> plan EXTREMES? 0= or {: some:bool :}
   plan from u gb keys hidden some first semi +GROUPED-SELECT ;

\ Appends branch b's groups, b as the union of r's columns presents it.
: +GROUPED-BRANCH ( ^plan n ^rel ^relation ^relation bool bool -- )
   {: plan query:n from:^ b:^ r:^ partial:bool first:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan NEW-SQL {: keys:^ :}
   plan query b r RELATION-BINDINGS @ keys partial KEY-BRANCH
   {: u:^ gb:^ semi:bool hidden:n :}
   plan u partial PARTS
   plan from u gb keys hidden semi b gb CONSTANT-GROUPS? first +KEYED-GROUPS
   work mark ARENA:CUT ;

\ Appends branch b, number k, as +GROUPED-BRANCH in a region of its own; the
\ aggregates it leaves there are set again before any read.
: +BRANCH-GROUPS ( n ^relation ^plan n ^rel ^relation bool -- )
   {: k:n b:^ plan query:n from:^ r:^ partial:bool :}
   k 0<> if from s"  UNION ALL " +TEXT then
   plan b WRITE-WHOLE
   plan OWN-REGION {: rg:^ :}
   plan rg REGION-ALLOCATOR NEW-TRANSIENT
   [: plan query from b r partial k 0= +GROUPED-BRANCH ;] IN-TEXTS
   rg END-REGION ;

: COUNTS-ONLY? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ OP-COUNT OP? 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ Whether leaves i and j of ls read one FROM item, by its text and table.
: ONE-FROM? ( ^plan ^VEC:vector<leaf> n n -- bool )
   {: plan ls:^ i:n j:n :}
   ls i VEC:AT LEAF-SCAN @ {: a:^ :}
   ls j VEC:AT LEAF-SCAN @ {: b:^ :}
   plan PLAN-CURSORS @ a SCAN-REL @ b SCAN-REL @ REL=
   a SCAN-TABLE @ b SCAN-TABLE @ STR:= and ;

: SHARE-FROM? ( ^plan ^VEC:vector<leaf> -- bool )
   {: plan ls:^ :}
   ls VEC:COUNT 0 ?do
      ls VEC:COUNT i 1+ ?do
         plan ls j i ONE-FROM? if true unloop unloop exit then
      loop
   loop false ;

\ r's bindings of the variables the query's aggregate calls and GROUP BY
\ keys read, in the work arena; replaces the plan's marks.
: READ-COLUMNS ( ^plan n ^relation -- ^VEC:vector<binding> )
   {: plan query:n r:^ :}
   plan NEW-MARKS
   plan plan TREE query QUERY-AGGREGATES +NODE-READS
   plan plan TREE query GROUP-BY-NODE +NODE-READS
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL bs VEC:COUNT BINDINGS-IN {: cols:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      plan b BINDING-VAR @ LIVE? if b cols COPY-BINDING then
   loop cols ;

\ The shape root of branch b's binding of g's variable where b binds it
\ native, else -1.
: KEY-ROOT ( ^plan ^relation ^binding -- n )
   {: plan b:^ g:^ :}
   b g BRANCH-KEY {: k:^ :}
   k g = if -1 exit then
   plan k BINDING-SHAPE @ ROOT ;

\ Whether leaves a and b hold equal roots in rs, c per leaf, key by key.
: SAME-ROOTS? ( ^VEC:vector<n> n n n -- bool )
   {: rs:^ a:n b:n c:n :}
   c 0 ?do
      rs a c * i + VEC:AT @ rs b c * i + VEC:AT @ <> if
         false unloop exit
      then
   loop true ;

\ How many GROUP BY keys the query has.
: KEY-COUNT ( ^plan n -- n )
   {: plan query:n :}
   plan TREE {: state :}
   state state state query GROUP-BY-NODE NODE-A@ LIST-LENGTH ;

\ Whether the query of ks has an aggregate.
: AGGREGATES-KEYED? ( ^plan ^keyed -- bool )
   {: plan ks:^ :} plan TREE ks KEYED-QUERY @ QUERY-AGGREGATES 0<> ;

\ Puts leaf k of ks's GROUP BY text in text, its roots in ks's, its constant
\ flag in lk and, where set with no aggregate, its WHERE's text in w.
: +LEAF-KEYS ( ^plan ^keyed n ^rel ^rel ^leaf-keys -- )
   {: plan ks:^ k:n text:^ w:^ lk:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan ks KEYED-LEAVES @ k VEC:AT FORM {: b:^ rg:^ :}
   plan ks KEYED-QUERY @ b ks KEYED-COLS @ text false
   KEY-BRANCH 2drop nip {: gb:^ :}
   gb RELATION-BINDINGS @ {: gs:^ :} ks KEYED-ROOTS @ {: rs:^ :}
   plan ks KEYED-QUERY @ KEY-COUNT {: c:n :}
   gs VEC:COUNT 0 ?do plan b gs i VEC:AT KEY-ROOT rs k c * i + VEC:AT ! loop
   b gb CONSTANT-GROUPS? {: constant:bool :} constant lk LEAF-KEYS-CONSTANT !
   constant plan ks AGGREGATES-KEYED? 0= and if
      plan w b RELATION-WHERE @ +WHERE
   then rg END-FORM work mark ARENA:CUT ;

\ Leaf k of ks's GROUP BY text and a rel of its WHERE's where constant, or
\ NULL-PTR with an aggregate; made in region rg; +LEAF-KEYS fills lk.
: LEAF-TEXT ( ^plan ^keyed n ^region ^leaf-keys -- ^rel ^rel )
   {: plan ks:^ k:n rg:^ lk:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   ts NEW-REL {: t:^ :}
   plan ks AGGREGATES-KEYED? 0=
   if ts NEW-REL else NULL-PTR then {: w:^ :}
   plan ts [: plan ks k t w lk +LEAF-KEYS ;] IN-TEXTS t w ;

\ SipHash of r's text as written, so equal texts have equal digests
\ however their rels nest.
: TEXT-DIGEST ( ^plan ^rel -- n )
   {: plan r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: al:^ :} al VEC:NEW-BYTES {: v:^ :}
   v r SQL-LEN VEC:RESERVE-N v r WRITE-REL
   plan PLAN-STRINGS INTERNS-KEY v VEC:BYTES SIPHASH:BYTES
   work mark ARENA:CUT ;

\ Whether the query of ks has a GROUP BY.
: GROUPS-KEYED? ( ^plan ^keyed -- bool )
   {: plan ks:^ :} plan TREE ks KEYED-QUERY @ GROUP-BY-NODE 0<> ;

\ The first leaf before leaf k of ks that is its own same and groups by
\ k's text t under k's roots, else k.
: SAME-AS ( ^plan ^keyed n ^rel -- n )
   {: plan ks:^ k:n t:^ :}
   ks KEYED-KEYS @ {: v:^ :} v k VEC:AT LEAF-KEYS-DIGEST @ {: d:n :}
   plan ks KEYED-QUERY @ KEY-COUNT {: c:n :}
   k 0 ?do
      v i VEC:AT {: a:^ :}
      a LEAF-KEYS-SAME @ i = a LEAF-KEYS-DIGEST @ d = and if
         ks KEYED-ROOTS @ i k c SAME-ROOTS? if
            plan PLAN-CURSORS @ a LEAF-KEYS-TEXT @ t REL=
            if i unloop exit then
         then
      then
   loop k ;

\ Fills leaf k of ks's entry from its texts, kept in ks's texts: its GROUP
\ BY text where k is its own same, its WHERE's as the leaf-keys says.
: +LEAF-ENTRY ( ^plan ^keyed n -- )
   {: plan ks:^ k:n :}
   ks KEYED-KEYS @ k VEC:AT {: lk:^ :} plan OWN-REGION {: rg:^ :}
   plan ks k rg lk LEAF-TEXT {: t:^ w:^ :}
   plan t TEXT-DIGEST lk LEAF-KEYS-DIGEST !
   plan ks k t SAME-AS {: s:n :} s lk LEAF-KEYS-SAME !
   s k = if ks KEYED-TEXTS @ t COPY-REL lk LEAF-KEYS-TEXT ! then
   NULL-PTR lk LEAF-KEYS-WHERE !
   lk LEAF-KEYS-CONSTANT @ plan ks AGGREGATES-KEYED? 0= and if
      plan w TEXT-DIGEST lk LEAF-KEYS-WHERE-DIGEST !
      ks KEYED-TEXTS @ w COPY-REL lk LEAF-KEYS-WHERE !
   then rg END-REGION ;

\ Each leaf's keys and roots in ks, in the work arena, where the query
\ has a GROUP BY.
: +KEYS ( ^plan ^keyed -- )
   {: plan ks:^ :}
   plan ks GROUPS-KEYED? 0= if exit then
   plan WORK-AL {: al:^ :} ks KEYED-LEAVES @ VEC:COUNT {: n:n :}
   al n [type] leaf-keys VEC:NEW-N ks KEYED-KEYS !
   al n plan ks KEYED-QUERY @ KEY-COUNT * [type] n VEC:NEW-N ks KEYED-ROOTS !
   n 0 ?do plan ks i +LEAF-ENTRY loop ;

\ Whether leaves i and j of ks, where they are keyed, have one same.
: SAME-KEYS? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   ks KEYED-KEYS @ NULL-PTR = i j = or if true exit then
   ks KEYED-KEYS @ {: v:^ :}
   v i VEC:AT LEAF-KEYS-SAME @ v j VEC:AT LEAF-KEYS-SAME @ = ;

: ONE-SCAN? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   plan ks KEYED-LEAVES @ i j ONE-FROM? 0= if false exit then
   plan ks i j SAME-KEYS? ;

\ Leaves ls and r's READ-COLUMNS in the work arena, keeping texts in tx.
: KEYED-BRANCHES ( ^plan n ^relation ^VEC:vector<leaf> ^texts -- ^keyed )
   {: plan query:n r:^ ls:^ tx:^ :}
   plan WORK-AL {: al:^ :} al [type] keyed ALLOC:NEW {: ks:^ :}
   plan query r READ-COLUMNS ks KEYED-COLS !
   ls ks KEYED-LEAVES !  query ks KEYED-QUERY !  tx ks KEYED-TEXTS !
   al ls VEC:COUNT [type] u8 VEC:NEW-N ks KEYED-DONE ! ks ;

: +TAKE ( ^keyed n ^VEC:vector<n> -- )
   {: ks:^ i:n ns:^ :} 1 ks KEYED-DONE @ i VEC:AT c!  i ns VEC:PUSH ! ;

\ The indices in ks of leaf k and each later leaf not done that ONE-SCAN?
\ finds alike, in ks's order, in the work arena; those leaves marked done.
: ALIKE ( ^plan ^keyed n -- ^VEC:vector<n> )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ VEC:COUNT {: n:n :} ks KEYED-DONE @ {: done:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: ns:^ :} ns n k - VEC:RESERVE-N
   ks k ns +TAKE
   n k 1+ ?do
      done i VEC:AT c@ 0= if
         plan ks k i ONE-SCAN? if ks i ns +TAKE then
      then
   loop ns ;

\ Whether leaf k of ks has keys and binds each to a constant.
: CONSTANT-KEYS? ( ^plan ^keyed n -- bool )
   {: plan ks:^ k:n :}
   ks KEYED-KEYS @ NULL-PTR = if false exit then
   ks KEYED-KEYS @ k VEC:AT LEAF-KEYS-CONSTANT @ ;

: UNPIVOTS? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   plan ks i CONSTANT-KEYS? 0= if false exit then
   plan ks j CONSTANT-KEYS? 0= if false exit then
   plan ks KEYED-LEAVES @ i j ONE-FROM? ;

\ Whether constant leaves i and j of ks, of a query with no aggregate,
\ write one WHERE.
: SAME-WHERE? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   ks KEYED-KEYS @ {: v:^ :} v i VEC:AT {: a:^ :} v j VEC:AT {: b:^ :}
   a LEAF-KEYS-WHERE-DIGEST @ b LEAF-KEYS-WHERE-DIGEST @ <> if false exit then
   plan PLAN-CURSORS @ a LEAF-KEYS-WHERE @ b LEAF-KEYS-WHERE @ REL= ;

\ As ALIKE with UNPIVOTS? and, with no aggregate, SAME-WHERE? in place of
\ ONE-SCAN?; none where leaf k is not constant.
: UNPIVOTED ( ^plan ^keyed n -- ^VEC:vector<n> )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ VEC:COUNT {: n:n :} ks KEYED-DONE @ {: done:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: ns:^ :}
   plan ks k CONSTANT-KEYS? 0= if ns exit then
   plan ks AGGREGATES-KEYED? {: agg:bool :}
   ns n k - VEC:RESERVE-N  ks k ns +TAKE
   n k 1+ ?do
      done i VEC:AT c@ 0= if
         plan ks k i UNPIVOTS? if
            agg if true else plan ks k i SAME-WHERE? then
            if ks i ns +TAKE then
         then
      then
   loop ns ;

\ Appends ` FILTER (WHERE c)` where clause c holds a condition.
: +COUNT-FILTER ( ^plan ^rel ^clause -- )
   {: plan v:^ c:^ :}
   c CLAUSE-EMPTY? if exit then
   v s"  FILTER (WHERE " +SQL plan v c +CLAUSE v s" )" +SQL ;

\ Appends a's count over leaf f as cols present it, filtered by f's
\ conditions where it has some; the presentation is cut after.
: +FILTERED ( ^plan ^rel ^VEC:vector<binding> ^leaf ^aggregate-call -- )
   {: plan v:^ cols:^ f:^ a:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :} plan b cols PRESENTED {: u:^ :}
   plan v u a AGGREGATE-CALL-NODE @ +COUNT
   plan v u RELATION-WHERE @ +COUNT-FILTER rg END-FORM work mark ARENA:CUT ;

\ Whether COUNT's operand is a variable u binds always.
: ALWAYS? ( ^plan ^relation n -- bool )
   {: plan u:^ call:n :}
   plan TREE {: state :} state state call NODE-A@ NODE-A@ {: e:n :}
   state e NODE-K N-VAR <> if false exit then
   u RELATION-BINDINGS @ {: bs:^ :} bs plan e VAR FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT BINDING-ALWAYS? ;

\ Appends ` AND ` after any text, then the null test of COUNT's operand
\ over u, true where it did; none for COUNT(*) or a variable u binds always.
: +OPERAND-TEST ( ^plan ^rel ^relation n -- bool )
   {: plan v:^ u:^ call:n :}
   plan TREE call NODE-FLAGS@ F-STAR and 0<> if false exit then
   plan u call ALWAYS? if false exit then
   v s"  AND " +SEP v s" (" +SQL plan v u call +COUNTED
   v s" ) IS NOT NULL" +SQL true ;

\ A rest leaves of one group share and how many; group and digest, the rest's
\ REL-HASH, find it in the grouping's rests, and rest is its first leaf's,
\ kept.
STRUCTURE shared-rest DERIVE addr
   FIELD group n
   FIELD digest n
   FIELD rest ^rel
   FIELD count n
   FIELD next ^shared-rest  \ the group's next, NULL-PTR after its last
;STRUCTURE

\ Leaves of one first condition, that of the first leaf's WHERE, kept,
\ NULL-PTR for group 0's none: how many have no rest, and the rests of the
\ others, first to last.
STRUCTURE leaf-group DERIVE addr
   FIELD first ^rel
   FIELD digest n  \ the first condition's CONDITION-DIGEST
   FIELD plain n
   FIELD rests ^shared-rest
   FIELD last ^shared-rest
;STRUCTURE

\ Groups and terms, never moved; firsts holds group numbers, rests shared
\ rest numbers plus 1.
STRUCTURE grouping DERIVE addr
   FIELD groups ^VEC:vector<leaf-group>
   FIELD terms ^VEC:vector<shared-rest>
   FIELD firsts ^VEC:vector<u32>  \ by the first condition's digest
   FIELD rests ^VEC:vector<u32>  \ by the shared rest's group and digest
   FIELD cols ^VEC:vector<binding>
   FIELD aggregate ^aggregate-call  \ NULL-PTR for the WHERE's
   FIELD texts ^texts  \ of the kept firsts and rests
   FIELD own bool  \ every leaf is WHOLE?
   FIELD tested bool  \ some rest has an operand test, else all are the WHERE's
;STRUCTURE

\ The rest in g of leaf branch b, a rel of ts: its clause after the first
\ condition, then any operand test of g's aggregate, marking g tested.
: LEAF-REST ( ^plan ^texts ^grouping ^relation -- ^rel )
   {: plan ts:^ g:^ b:^ :}
   ts NEW-REL {: r:^ :}
   plan r b RELATION-WHERE @ +AFTER-FIRST
   g GROUPING-AGGREGATE @ {: a:^ :}
   a NULL-PTR <> if
      plan b g GROUPING-COLS @ PRESENTED {: u:^ :}
      plan r u a AGGREGATE-CALL-NODE @ +OPERAND-TEST
      if true g GROUPING-TESTED ! then
   then r ;

\ A grouping in the work arena for n leaves, group 0 made, keeping texts in
\ tx: room for a group per leaf beside group 0 and a shared rest per leaf.
: NEW-GROUPING ( ^plan ^VEC:vector<binding> ^aggregate-call n ^texts -- ^grouping )
   {: plan cols:^ a:^ n:n tx:^ :}
   plan WORK-AL {: al:^ :} al [type] grouping ALLOC:NEW {: g:^ :}
   cols g GROUPING-COLS ! a g GROUPING-AGGREGATE ! tx g GROUPING-TEXTS !
   true g GROUPING-OWN ! false g GROUPING-TESTED !
   al 0 [type] leaf-group VEC:NEW {: gs:^ :} gs n 1+ VEC:RESERVE-N
   gs VEC:PUSH drop gs g GROUPING-GROUPS !
   al 0 [type] shared-rest VEC:NEW {: ts:^ :} ts n VEC:RESERVE-N
   ts g GROUPING-TERMS !
   1 begin dup n 1+ 2 * < while 2 * repeat {: size:n :}
   al size [type] u32 VEC:NEW-N g GROUPING-FIRSTS !
   al size [type] u32 VEC:NEW-N g GROUPING-RESTS ! g ;

\ A new group of first condition e, of digest h, kept in g's texts,
\ recorded in slot j.
: NEW-GROUP ( ^grouping ^condition n n -- n )
   {: g:^ e:^ h:n j:n :}
   g GROUPING-GROUPS @ {: gs:^ :} gs VEC:COUNT {: x:n :}
   gs VEC:PUSH {: y:^ :} h y LEAF-GROUP-DIGEST !
   g GROUPING-TEXTS @ e CONDITION-SQL @ COPY-REL y LEAF-GROUP-FIRST !
   x >U32 g GROUPING-FIRSTS @ j VEC:AT ! x ;

\ Whether group y's first condition is e.
: FIRST-IS? ( ^plan ^leaf-group ^condition -- bool )
   {: plan y:^ e:^ :}
   plan PLAN-CURSORS @ y LEAF-GROUP-FIRST @ e CONDITION-SQL @ REL= ;

\ The number of clause c's group: 0 where it has no condition, else its
\ first condition's, made where none is.
: GROUP-OF ( ^plan ^grouping ^clause -- n )
   {: plan g:^ c:^ :}
   c CLAUSE-CONDITIONS @ VEC:COUNT 0= if 0 exit then
   c 1 CONDITION-OF {: e:^ :} g GROUPING-GROUPS @ {: gs:^ :}
   e CONDITION-DIGEST @ {: h:n :} g GROUPING-FIRSTS @ {: slots:^ :}
   slots h HM:HASH64 FIRST-SLOT begin {: j:n :}
      slots j VEC:AT @ {: x:n :}
      x 0= if g e h j NEW-GROUP exit then
      gs x VEC:AT {: y:^ :}
      y LEAF-GROUP-DIGEST @ h = if plan y e FIRST-IS? if x exit then then
      slots j NEXT-SLOT
   again ;

\ Appends group y's first condition to v, between before and after.
: +GROUP-FIRST ( ^rel ^leaf-group str str -- )
   {: v:^ y:^ before:str after:str :}
   v before +SQL v y LEAF-GROUP-FIRST @ +REL v after +SQL ;

\ A new shared rest of group x, digest h and count 1, of rest r, kept in g's
\ texts, recorded in slot j.
: FRESH-TERM ( ^grouping n n ^rel n -- )
   {: g:^ x:n h:n r:^ j:n :}
   g GROUPING-TERMS @ {: ts:^ :} ts VEC:COUNT {: k:n :}
   ts VEC:PUSH {: t:^ :} x t SHARED-REST-GROUP ! h t SHARED-REST-DIGEST !
   g GROUPING-TEXTS @ r COPY-REL t SHARED-REST-REST ! 1 t SHARED-REST-COUNT !
   g GROUPING-GROUPS @ x VEC:AT {: y:^ :} y LEAF-GROUP-LAST @ {: z:^ :}
   z NULL-PTR = if t y LEAF-GROUP-RESTS ! else t z SHARED-REST-NEXT ! then
   t y LEAF-GROUP-LAST ! k 1+ >U32 g GROUPING-RESTS @ j VEC:AT ! ;

\ Whether t is group x's shared rest of digest h and rest r.
: SAME-REST? ( ^plan ^shared-rest n n ^rel -- bool )
   {: plan t:^ x:n h:n r:^ :}
   t SHARED-REST-GROUP @ x <> t SHARED-REST-DIGEST @ h <> or if false exit then
   plan PLAN-CURSORS @ t SHARED-REST-REST @ r REL= ;

\ Adds 1 to the count of group x's shared rest of rest r, made where none is.
: +REST-COUNT ( ^plan ^grouping n ^rel -- )
   {: plan g:^ x:n r:^ :}
   plan r REL-HASH {: h:n :} g GROUPING-TERMS @ {: ts:^ :}
   g GROUPING-RESTS @ {: slots:^ :}
   slots h x xor HM:HASH64 FIRST-SLOT begin {: j:n :}
      slots j VEC:AT @ {: k:n :}
      k 0= if g x h r j FRESH-TERM exit then
      ts k 1- VEC:AT {: t:^ :}
      plan t x h r SAME-REST? if 1 t SHARED-REST-COUNT +! exit then
      slots j NEXT-SLOT
   again ;

\ Counts leaf f in its group, but where its WHERE holds false: in its plain
\ count where its rest is empty, else in its shared rest.
: +GROUPED ( ^plan ^grouping ^leaf -- )
   {: plan g:^ f:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :}
   plan b RELATION-WHERE @ HOLDS-FALSE? if
      rg END-FORM work mark ARENA:CUT exit
   then
   g GROUPING-OWN @ if b WHOLE? g GROUPING-OWN ! then
   plan OWN-REGION {: own:^ :}
   plan own REGION-ALLOCATOR NEW-TRANSIENT g b LEAF-REST {: r:^ :}
   plan g b RELATION-WHERE @ GROUP-OF {: x:n :} rg END-FORM
   r EMPTY? if 1 g GROUPING-GROUPS @ x VEC:AT LEAF-GROUP-PLAIN +!
   else plan g x r +REST-COUNT then own END-REGION work mark ARENA:CUT ;

\ Groups the leaves of ks at indices ns.
: LEAF-GROUPS ( ^plan ^VEC:vector<binding> ^keyed ^VEC:vector<n>
      ^aggregate-call -- ^grouping )
   {: plan cols:^ ks:^ ns:^ a:^ :}
   plan cols a ns VEC:COUNT ks KEYED-TEXTS @ NEW-GROUPING {: g:^ :}
   ks KEYED-LEAVES @ {: ls:^ :}
   ns VEC:COUNT 0 ?do plan g ls ns i VEC:AT @ VEC:AT +GROUPED loop g ;

: LEAVES? ( ^leaf-group -- bool )
   {: y:^ :} y LEAF-GROUP-PLAIN @ 0<> y LEAF-GROUP-RESTS @ NULL-PTR <> or ;

: +WHEN ( ^rel ^rel -- )
   {: v:^ c:^ :} v s" CASE WHEN " +SQL v c +REL v s"  THEN " +SQL ;

\ Appends group y's count per row: its plain count where not 0, then a
\ CASE per shared rest, but none where held and y's one is all it counts.
: +COUNTS ( ^rel ^leaf-group bool -- )
   {: v:^ y:^ held:bool :}
   y LEAF-GROUP-PLAIN @ {: m:n :} m 0<> if v m +INT then
   y LEAF-GROUP-RESTS @ {: t0:^ :}
   held m 0= and if
      t0 SHARED-REST-NEXT @ NULL-PTR = if v t0 SHARED-REST-COUNT @ +INT exit then
   then
   t0 begin dup NULL-PTR <> while
      {: t:^ :} m 0<> t t0 <> or if v s"  + " +SQL then
      v t SHARED-REST-REST @ +WHEN
      v t SHARED-REST-COUNT @ +INT v s"  ELSE 0 END" +SQL
      t SHARED-REST-NEXT @
   repeat drop ;

\ Appends group y's count per row, in a CASE of its first condition where
\ it has one and another group has leaves too.
: +GROUP-SUM ( ^rel ^leaf-group bool bool -- )
   {: v:^ y:^ lone:bool held:bool :}
   y LEAF-GROUP-FIRST @ NULL-PTR = lone or if v y held +COUNTS exit then
   v y s" CASE WHEN " s"  THEN " +GROUP-FIRST
   v y held +COUNTS v s"  ELSE 0 END" +SQL ;

\ The number of gs's groups with a leaf, the same in each grouping of one
\ scan's leaves, as groups go by first condition alone.
: LEAFY ( ^VEC:vector<leaf-group> -- n )
   {: gs:^ :} 0 gs VEC:COUNT 0 ?do gs i VEC:AT LEAVES? if 1+ then loop ;

\ `sum(...)` of the counts per row of g's groups with a leaf, `sum(0)` for
\ none, retesting no first or shared rest of a lone group the scan's WHERE
\ holds.
: SUMMED-SQL ( ^plan ^grouping -- ^rel )
   {: plan g:^ :}
   plan NEW-SQL {: v:^ :} v s" sum(" +SQL
   g GROUPING-GROUPS @ {: gs:^ :} gs LEAFY 1 = {: lone:bool :}
   lone g GROUPING-TESTED @ 0= and {: held:bool :}
   false gs VEC:COUNT 0 ?do
      gs i VEC:AT {: y:^ :}
      y LEAVES? if if v s"  + " +SQL then v y lone held +GROUP-SUM true then
   loop 0= if v s" 0" +SQL then v s" )" +SQL v ;

: STAR? ( ^plan ^aggregate-call -- bool )
   {: plan a:^ :}
   plan TREE a AGGREGATE-CALL-NODE @ NODE-FLAGS@ F-STAR and 0<> ;

\ Points each aggregate but COUNT(*) at the SUMMED-SQL of its LEAF-GROUPS
\ of ks's leaves at ns, as cols present them.
: SUMS ( ^plan ^VEC:vector<binding> ^keyed ^VEC:vector<n> -- )
   {: plan cols:^ ks:^ ns:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :} plan WORK-ARENA {: work:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a STAR? 0= if
         work ARENA:MARK plan cols ks ns a LEAF-GROUPS
         plan swap SUMMED-SQL a AGGREGATE-CALL-SQL ! work swap ARENA:CUT
      then
   loop ;

\ Points each COUNT(*) at the SUMMED-SQL of g, the WHERE's grouping.
: STAR-SUMS ( ^plan ^grouping -- )
   {: plan g:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a STAR? if plan g SUMMED-SQL a AGGREGATE-CALL-SQL ! then
   loop ;

: +RESTS-OR ( ^rel ^leaf-group -- )
   {: v:^ y:^ :}
   y LEAF-GROUP-RESTS @ begin dup NULL-PTR <> while
      {: t:^ :} t y LEAF-GROUP-RESTS @ <> if v s"  OR " +SQL then
      v t SHARED-REST-REST @ +REL
      t SHARED-REST-NEXT @
   repeat drop ;

\ Appends `(first)` where group y has a plain count, else `(first AND
\ (r1 OR r2 ...))` over its rests; group 0 `(r1 OR r2 ...)`.
: +GROUP-OR ( ^rel ^leaf-group -- )
   {: v:^ y:^ :}
   v s" (" +SQL
   y LEAF-GROUP-FIRST @ NULL-PTR = if v y +RESTS-OR v s" )" +SQL exit then
   v y s" " s" " +GROUP-FIRST
   y LEAF-GROUP-PLAIN @ 0= if v s"  AND (" +SQL v y +RESTS-OR v s" )" +SQL then
   v s" )" +SQL ;

\ The OR of g's groups with a leaf: empty where group 0 has a plain
\ count, `false` where no group has a leaf.
: OR-OF ( ^plan ^grouping -- ^rel )
   {: plan g:^ :}
   plan NEW-SQL {: v:^ :} g GROUPING-GROUPS @ {: gs:^ :}
   gs 0 VEC:AT LEAF-GROUP-PLAIN @ 0<> if v exit then
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: y:^ :}
      y LEAVES? if v s"  OR " +SEP v y +GROUP-OR then
   loop v EMPTY? if v s" false" +SQL then v ;

\ The OR-OF the WHERE's LEAF-GROUPS of ks's leaves at ns, made after SUMS
\ so no other grouping lives beside it, then its STAR-SUMS.
: SCAN-WHERE ( ^plan ^VEC:vector<binding> ^keyed ^VEC:vector<n> -- ^rel )
   {: plan cols:^ ks:^ ns:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols ks ns SUMS
   plan cols ks ns NULL-PTR LEAF-GROUPS {: g:^ :}
   plan g STAR-SUMS plan g OR-OF work mark ARENA:CUT ;

\ Leaf k's group, its gb and keys, as KEY-BRANCH: PARTS of a lone leaf, else
\ SCAN-WHERE made before leaf k is presented; and the region its FORM holds.
: SCAN-OF ( ^plan n ^VEC:vector<binding> ^keyed n ^rel
      -- ^relation ^relation ^region bool n )
   {: plan query:n cols:^ ks:^ k:n keys:^ :}
   plan ks k ALIKE {: ns:^ :} ns VEC:COUNT 1 > {: many:bool :}
   many if plan cols ks ns SCAN-WHERE else NULL-PTR then
   {: cond:^ :}
   plan ks KEYED-LEAVES @ k VEC:AT FORM {: b:^ rg:^ :}
   plan query b cols keys true KEY-BRANCH {: u:^ gb:^ semi:bool hidden:n :}
   many 0= if plan u true PARTS u gb rg semi hidden exit then
   plan NEW-CLAUSE {: w:^ :} plan w cond +CONDITION
   plan WORK-AL [type] relation ALLOC:NEW {: s:^ :}
   u RELATION-FROM @ w u RELATION-BINDINGS @ s INIT-RELATION
   u RELATION-JOINED? s RELATION-JOINED!
   u RELATION-PARENS? s RELATION-PARENS! u s TABLES-TO s gb rg semi hidden ;

\ Appends the partial SELECT of leaf k and the leaves ALIKE takes with
\ it as cols present them.
: +SCAN ( ^plan n ^rel ^VEC:vector<binding> ^keyed n bool -- )
   {: plan query:n from:^ cols:^ ks:^ k:n first:bool :}
   plan NEW-SQL {: keys:^ :}
   plan query cols ks k keys SCAN-OF {: s:^ gb:^ rg:^ semi:bool hidden:n :}
   plan from s gb keys hidden semi plan ks k CONSTANT-KEYS? first
   +KEYED-GROUPS
   rg END-FORM ;

\ Column k of an unpivoted scan's counts, `cK`.
: +COUNT-NAME ( ^rel n -- ) {: v:^ k:n :} v s" c" +SQL v k +INT ;

\ How many columns of counts an unpivoted scan numbers per leaf: of its
\ solutions, then of each aggregate.
: COUNT-WIDTH ( ^plan -- n ) PLAN-AGGREGATES @ VEC:COUNT 1+ ;

\ Whether aggregate a counts every solution of leaf f as cols present f:
\ COUNT(*), or COUNT of a variable f binds always, without DISTINCT.
: SOLUTIONS? ( ^plan ^VEC:vector<binding> ^leaf ^aggregate-call -- bool )
   {: plan cols:^ f:^ a:^ :}
   a AGGREGATE-CALL-NODE @ {: call:n :}
   plan TREE call NODE-FLAGS@ {: flags:n :}
   flags F-DISTINCT and 0<> if false exit then
   flags F-STAR and 0<> if true exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :}
   plan plan b cols PRESENTED call ALWAYS? rg END-FORM
   work mark ARENA:CUT ;

\ The column of aggregate i of leaf f, whose counts start at column k:
\ of f's solutions where SOLUTIONS?, else its own.
: COUNT-COLUMN ( ^plan ^VEC:vector<binding> ^leaf n n -- n )
   {: plan cols:^ f:^ k:n i:n :}
   plan cols f plan PLAN-AGGREGATES @ i VEC:AT SOLUTIONS?
   if k else k i + 1+ then ;

\ Appends leaf f's counts from column k, each filtered by f's conditions:
\ of its solutions, then of each aggregate but SOLUTIONS? as cols present f;
\ answers their entries.
: +LEAF-COUNTS ( ^plan ^rel ^VEC:vector<binding> ^leaf n -- n )
   {: plan v:^ cols:^ f:^ k:n :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   v s" count(*)" +SQL
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :}
   plan v b RELATION-WHERE @ +COUNT-FILTER rg END-FORM work mark ARENA:CUT
   v s"  AS " +SQL v k +COUNT-NAME
   1 as VEC:COUNT 0 ?do
      plan cols f as i VEC:AT SOLUTIONS? 0= if
         v s" , " +SQL plan v cols f as i VEC:AT +FILTERED
         v s"  AS " +SQL v k i + 1+ +COUNT-NAME 1+
      then
   loop ;

\ A fence computes an inlined source's columns once a row; only the tests
\ every leaf writes go inside it. Where every leaf is WHOLE? it reads any
\ LEAVES-SCAN.
: FENCE? ( ^scan ^grouping -- bool )
   {: s:^ g:^ :}
   s SCAN-JOINED @ s SCAN-REL @ EMPTY? or if false exit then
   g GROUPING-OWN @ ;

\ The rows read of an origin with a `scan` that leaf f's branch, as FORM
\ builds it unjoined, begins with: its origin, test and number; else NULL-PTR.
: LEAF-READ ( ^plan ^leaf -- ^origin row-test n )
   {: plan f:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :}
   b RELATION-JOINED? if NULL-PTR else b RELATION-READ @ then {: rd:^ :}
   rd NULL-PTR = if NULL-PTR ROW-TEST-UNTESTED -1
   else rd ROWS-READ-ORIGIN @ rd ROWS-READ-TEST @ rd ROWS-READ-NUMBER @ then
   rg END-FORM work mark ARENA:CUT ;

\ The FROM item of ks's leaves at ns read through a scan slot where each has
\ a LEAF-READ, else NULL-PTR; the leaves share one F, so the first's S is
\ every leaf's.
: LEAVES-SCAN ( ^plan ^keyed ^VEC:vector<n> -- ^rel )
   {: plan ks:^ ns:^ :}
   ks KEYED-LEAVES @ {: ls:^ :}
   ns VEC:COUNT 1 ?do
      plan ls ns i VEC:AT @ VEC:AT LEAF-READ drop drop
      NULL-PTR = if NULL-PTR unloop exit then
   loop
   plan ls ns 0 VEC:AT @ VEC:AT LEAF-READ {: o:^ t:row-test k:n :}
   o NULL-PTR = if NULL-PTR exit then
   plan o t k SCAN-FROM ;

\ Appends to v ` WHERE` and the conditions the WHERE of each leaf of ks at
\ ns writes, a leaf whose WHERE holds false aside; nothing for none.
: +SHARED-TESTS ( ^plan ^rel ^keyed ^VEC:vector<n> -- )
   {: plan v:^ ks:^ ns:^ :}
   ks KEYED-LEAVES @ {: ls:^ :} plan WORK-ARENA {: work:^ :}
   plan OWN-REGION {: own:^ :} own REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   NULLABLE:NONE ns VEC:COUNT 0 ?do {: acc:nullable<VEC:vector<^condition>> :}
      work ARENA:MARK {: mark:n :}
      plan ls ns i VEC:AT @ VEC:AT FORM {: b:^ rg:^ :}
      b RELATION-WHERE @ {: w:^ :}
      plan w HOLDS-FALSE? if acc
      else acc MATCH nullable
         none OF ts w COPY-CONDITIONS ENDOF
         some OF {: cs:^ :}
            0 cs VEC:COUNT 0 ?do
               cs i VEC:AT @ {: e:^ :}
               plan w e CONDITION-SQL @ e CONDITION-DIGEST @ WRITES?
               if e over cs swap VEC:AT ! 1+ then
            loop cs swap VEC:RESIZE-N cs
         ENDOF
      ;MATCH NULLABLE:SOME then
      rg END-FORM work mark ARENA:CUT
   loop MATCH nullable
      none OF ENDOF
      some OF {: cs:^ :}
         cs VEC:COUNT 0 ?do
            i 0= if v s"  WHERE " +TEXT else v s"  AND " +SQL then
            v cs i VEC:AT @ CONDITION-SQL @ +REL
         loop
      ENDOF
   ;MATCH own END-REGION ;

\ Appends ` FROM` ks's leaves at ns' item, fenced where FENCE? with their
\ +SHARED-TESTS inside and then read from their LEAVES-SCAN if any, and
\ ` WHERE` their OR-OF unless one has none.
: +UNPIVOT-FROM ( ^plan ^rel ^keyed ^VEC:vector<n> -- )
   {: plan v:^ ks:^ ns:^ :}
   ks KEYED-LEAVES @ ns 0 VEC:AT @ VEC:AT LEAF-SCAN @ {: s:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NULL-PTR ks ns NULL-PTR LEAF-GROUPS {: g:^ :}
   s g FENCE? {: fence:bool :}
   plan g OR-OF {: w:^ :} work mark ARENA:CUT
   fence if
      plan ks ns LEAVES-SCAN {: scan:^ :}
      scan NULL-PTR = if s SCAN-REL @ else scan then {: item:^ :}
      v s"  FROM (SELECT * FROM " +TEXT v item +VIEW
      plan v ks ns +SHARED-TESTS v s"  OFFSET 0) AS u" +SQL
   else v s SCAN-REL @ +FROM-OF then
   w EMPTY? if exit then
   v s"  WHERE " +TEXT v w +REL ;

\ Appends `SELECT` the counts of ks's leaves at ns over their FROM item.
: +UNPIVOT-COUNTS
   ( ^plan ^rel ^VEC:vector<binding> ^keyed ^VEC:vector<n> -- )
   {: plan v:^ cols:^ ks:^ ns:^ :}
   ks KEYED-LEAVES @ {: ls:^ :}
   v s" SELECT " +SQL
   0 ns VEC:COUNT 0 ?do
      i 0<> if v s" , " +SQL then
      ls ns i VEC:AT @ VEC:AT {: f:^ :}
      plan v cols f i plan COUNT-WIDTH * +LEAF-COUNTS +
   loop plan swap CHECK-WIDTH plan v ks ns +UNPIVOT-FROM ;

\ Appends leaf f's VALUES row over s's counts from column k: whether it has
\ a solution, its keys as ks present f, each aggregate's COUNT-COLUMN.
: +UNPIVOT-ROW
   ( ^plan ^rel ^VEC:vector<binding> ^VEC:vector<binding> ^leaf n -- )
   {: plan v:^ ks:^ cols:^ f:^ k:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan f FORM {: b:^ rg:^ :}
   plan b ks PRESENTED RELATION-BINDINGS @ {: us:^ :}
   v s" (s." +SQL v k +COUNT-NAME v s"  > 0" +SQL
   plan v us +VALUES-OF rg END-FORM work mark ARENA:CUT
   plan PLAN-AGGREGATES @ VEC:COUNT 0 ?do
      v s" , s." +SQL v plan cols f k i COUNT-COLUMN +COUNT-NAME
   loop v s" )" +SQL ;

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

\ Appends ` FROM (VALUES ` and a row per leaf of ks at ns, its keys as ps
\ present it.
: +KEY-ROWS ( ^plan ^rel ^VEC:vector<binding> ^keyed ^VEC:vector<n> -- )
   {: plan v:^ ps:^ ks:^ ns:^ :}
   ks KEYED-LEAVES @ {: ls:^ :} plan WORK-ARENA {: work:^ :}
   v s"  FROM (VALUES " +TEXT
   ns VEC:COUNT 0 ?do
      i 0<> if v s" , " +SQL then
      work ARENA:MARK {: mark:n :}
      plan ls ns i VEC:AT @ VEC:AT FORM {: b:^ rg:^ :}
      plan v NULL-PTR b ps +VALUES-ROW rg END-FORM work mark ARENA:CUT
   loop ;

\ Appends ks's leaves at ns as cols present them, the header's one scan or
\ EXISTS; the first leaf's columns are named before any other is built.
: +UNPIVOT ( ^plan n ^rel ^VEC:vector<binding> ^keyed ^VEC:vector<n> -- )
   {: plan query:n from:^ cols:^ ks:^ ns:^ :}
   ks KEYED-LEAVES @ {: ls:^ :}
   plan ls ns 0 VEC:AT @ VEC:AT FORM {: b:^ rg:^ :}
   plan query b cols plan NEW-SQL false KEY-BRANCH 2drop nip
   RELATION-BINDINGS @ {: gs:^ :}
   plan WORK-AL 0 [type] binding VEC:NEW {: ps:^ :}  \ gs's columns of cols
   gs VEC:COUNT 0 ?do
      cols cols gs i VEC:AT BINDING-VAR @ FIND-VAR VEC:AT ps COPY-BINDING
   loop
   plan PLAN-AGGREGATES @ VEC:COUNT {: aggs:n :}
   aggs 0= {: probe:bool :}
   \ The widest list: the VALUES row, its ok first where not probe.
   plan gs SQL-WIDTH aggs + probe 0= if 1+ then CHECK-WIDTH
   from s" SELECT " +SQL plan from s" x." gs +UNPIVOT-COLUMNS
   plan NEW-SQL {: names:^ :} plan names s" " gs +UNPIVOT-COLUMNS
   plan NEW-SQL {: test:^ :} probe if plan test b +ANY-ROW then
   rg END-FORM
   probe if
      plan from ps ks ns +KEY-ROWS from s" ) AS x(" +SQL from names +REL
      from s" )" +SQL from test +REL exit
   then
   from s"  FROM (" +TEXT plan from cols ks ns +UNPIVOT-COUNTS
   from s" ) AS s CROSS JOIN LATERAL (VALUES " +TEXT
   ns VEC:COUNT 0 ?do
      i 0<> if from s" , " +SQL then
      ls ns i VEC:AT @ VEC:AT {: f:^ :}
      plan from ps cols f i plan COUNT-WIDTH * +UNPIVOT-ROW
   loop
   from s" ) AS x(ok, " +SQL from names +REL
   from s" ) WHERE x.ok" +SQL ;

\ Appends the partial counts of ks's leaves, a UNION ALL of one partial
\ SELECT per FROM item and keys, or UNPIVOTED leaves, each under a mark
\ cut after it.
: +SCANS ( ^plan n ^rel ^keyed -- )
   {: plan query:n from:^ ks:^ :}
   plan WORK-ARENA {: work:^ :}
   ks KEYED-COLS @ {: cols:^ :} ks KEYED-DONE @ {: done:^ :}
   true done VEC:COUNT 0 ?do
      done i VEC:AT c@ 0= if
         {: first:bool :}
         first 0= if from s"  UNION ALL " +TEXT then
         work ARENA:MARK {: m:n :}
         plan ks i UNPIVOTED {: ns:^ :}
         ns VEC:COUNT 1 > if plan query from cols ks ns +UNPIVOT
         else plan query from cols ks i first +SCAN then
         work m ARENA:CUT false
      then
   loop drop ;

\ Whether leaf k of ks is ONE-SCAN? or UNPIVOTS? with another leaf.
: SHARES-SCAN? ( ^plan ^keyed n -- bool )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ VEC:COUNT 0 ?do
      i k <> if
         plan ks k i ONE-SCAN? plan ks k i UNPIVOTS? or
         if true unloop exit then
      then
   loop false ;

\ Puts each leaf of ks that reads F and SHARES-SCAN? with no leaf, judged
\ before any is, back on its own branch, which binds its keys as F's did.
: UNSHARED ( ^plan ^keyed -- )
   {: plan ks:^ :}
   ks KEYED-LEAVES @ {: ls:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: back:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT LEAF-TRIPLE @ NULL-PTR <> if
         plan ks i SHARES-SCAN? 0= if i back VEC:PUSH ! then
      then
   loop
   back VEC:COUNT 0 ?do
      back i VEC:AT @ {: k:n :} ls k VEC:AT {: f:^ :}
      plan WORK-AL f LEAF-BRANCH @ NEW-SCAN f LEAF-SCAN !
      NULL-PTR f LEAF-TRIPLE !
      NULL-PTR f LEAF-POOL !
      plan ks GROUPS-KEYED? if
         \ It shares no scan, so it takes a same no other leaf holds.
         ls VEC:COUNT k + ks KEYED-KEYS @ k VEC:AT LEAF-KEYS-SAME !
      then
   loop ;

\ KEYED-BRANCHES of the FLAT leaves of b, keeping texts in tx, made once
\ two are ONE-FROM?, where two are ONE-SCAN? or UNPIVOTS?; else NULL-PTR.
: SCANNED ( ^plan n ^relation ^branches ^texts -- ^keyed )
   {: plan query:n r:^ b:^ tx:^ :}
   \ Unaggregated, each leaf's EXISTS stops at its first row; one shared scan would not.
   plan b tx plan TREE query QUERY-AGGREGATES 0<> FLAT {: ls:^ :}
   plan ls SHARE-FROM? 0= if NULL-PTR exit then
   plan query r ls tx KEYED-BRANCHES {: ks:^ :} plan ks +KEYS
   \ A leaf put back shared no scan, so no other leaf loses one.
   plan ks UNSHARED
   ks KEYED-LEAVES @ VEC:COUNT 0 ?do
      plan ks i SHARES-SCAN? if ks unloop exit then
   loop NULL-PTR ;

\ Appends `(` and the groups of r's branches b in one pass; given ks, their
\ partial counts per FROM item and keys.
: +BRANCHES ( ^plan n ^rel ^relation ^branches bool ^keyed -- )
   {: plan query:n from:^ r:^ b:^ partial:bool ks:^ :}
   \ A sub-SELECT's union reads no substitution: it is taken to meet no row.
   from s" (" +TEXT plan from b BRANCHES-SCREEN @ false +SCREEN drop
   plan PLAN-OWNER @ {: owner:n :}
   b BRANCHES-SCREEN @ dup 0< if drop owner then plan PLAN-OWNER !
   ks NULL-PTR <> if plan query from ks +SCANS
   else
      plan b [: plan query from r partial +BRANCH-GROUPS false ;] ANY-OF
      drop
   then owner plan PLAN-OWNER ! ;

: COMBINED-SQL ( ^plan n ^rel n -- ^rel )
   {: plan call:n c:^ k:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   state call OP-COUNT OP? if
      k 0< if v s" sparql.number(" +SQL then
      v s" coalesce(sum(" +SQL v c +REL v s" ),0)" +SQL
      k 0< if v s" ,'integer')" +SQL else v s" ::numeric" +SQL then
      v exit
   then
   state call k NATIVE-EXTREME? if
      plan call k c EXTREME-SQL exit
   then
   v state call FOLD$ +SQL v c +REL v s" )" +SQL v ;

\ Points each aggregate at its combination over the partials it names.
: COMBINE ( ^plan -- )
   {: plan :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a AGGREGATE-CALL-NODE @ a AGGREGATE-CALL-SQL @ a AGGREGATE-CALL-NATIVE @
      COMBINED-SQL a AGGREGATE-CALL-SQL !
   loop ;

\ The groups of r's branches b, each grouped on its own.
: SPLIT ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan NEW-RELATION {: g:^ :}
   plan query r g RELATION-BINDINGS @ plan NEW-SQL KEY-TERMS drop
   plan query r AGGREGATES
   g RELATION-FROM @ {: from:^ :}
   plan query from r b false NULL-PTR +BRANCHES
   plan from g CLOSE-GROUPS 1 g +TABLES g ;

\ The groups of the partial groups of r's branches b, combined; given ks,
\ the partials are +SCANS of ks.
: COMBINED ( ^plan n ^relation ^branches ^keyed -- ^relation )
   {: plan query:n r:^ b:^ ks:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query r g RELATION-BINDINGS @ keys KEYS-OF {: hidden:n :}
   plan query r AGGREGATES
   plan NEW-RELATION {: p:^ :}
   p RELATION-FROM @ {: from:^ :}
   plan query from r b true ks +BRANCHES
   plan from g CLOSE-GROUPS 1 p +TABLES
   plan COMBINE
   plan query p g keys hidden GROUPS-OF g ;

\ r's branches where its union may group per branch, else none.
: BRANCHED ( ^plan n ^relation -- nullable<branches> )
   {: plan query:n r:^ :}
   r RELATION-BRANCHES @ dup {: b:nullable<branches> :}
   plan swap UNION-COUNT plan query rot BY-BRANCHES?
   if b else NULLABLE:NONE then ;

\ Whether each kept branch of b binds var always to a term no other binds
\ it to.
: APART? ( ^plan ^branches n -- bool )
   {: plan b:^ var:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ One entry per branch fills it half at most.
   work ARENA:ALLOCATOR
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF VEC:COUNT ENDOF
      item OF drop 0 ENDOF
   ;MATCH 2 * >COUNT
   plan PLAN-STRINGS INTERNS-KEY MAP:IN-KEYED {: terms:^ :}
   plan b [: nip RELATION-BINDINGS @ var terms UNSHARED? 0= ;] ANY-OF 0=
   work mark ARENA:CUT ;

\ Whether source union item u records var among its apart variables.
: APART-IN? ( ^item n -- bool )
   {: u:^ var:n :}
   u ITEM-APART @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: ap:^ :}
   ap VEC:COUNT 0 ?do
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
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF drop plan query [: plan b rot APART? ;] GROUP-VAR? ENDOF
      item OF {: u:^ :} plan query [: u swap APART-IN? ;] GROUP-VAR? ENDOF
   ;MATCH ;

\ Whether r binds a GROUP BY variable of the query natively by a key with
\ a `lookup`.
: LOOKUP-GROUP? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query [: r RELATION-BINDINGS @ swap LOOKUP-VAR? ;] GROUP-VAR? ;

\ Whether a branch of b is LOOKUP-GROUP?: as its source union item records,
\ else of the built branches.
: LOOKUP-BRANCH? ( ^plan n ^branches -- bool )
   {: plan query:n b:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF drop ENDOF
      item OF ITEM-LOOKUP @ exit ENDOF
   ;MATCH
   plan b [: nip plan query rot LOOKUP-GROUP? ;] ANY-OF ;

\ Whether partial groups regroup to the same answer: a GROUP BY key must
\ bind a variable, which a partial keeps.
: COMBINES? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      state call NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
      state call OP-COUNT OP? state call NODE-OP@ OP-MIN OP-MAX BETWEEN? or
      state call OP-SAMPLE OP? or 0= if false exit then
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
\ LOOKUP-GROUP? and they combine, else by COMBINED with no scan; else NULL-PTR.
: EACH-GROUPED ( ^plan n ^relation ^branches bool -- ^relation )
   {: plan query:n r:^ b:^ split:bool :}
   plan query COMBINES? {: combines:bool :}
   split if
      combines if plan query b LOOKUP-BRANCH? 0= else true then
      if plan query r b SPLIT exit then
   then
   combines if plan query r b NULL-PTR COMBINED exit then
   NULL-PTR ;

\ COMBINED of SCANNED's counts of r's branches b, texts kept in a region; else
\ EACH-GROUPED's of b's own two or more, a source union's sharing `rows` F.
: SCAN-GROUPED ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan query PER-BRANCH plan b FLAT-COUNT * MOST > if NULL-PTR exit then
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan query r b ts SCANNED {: ks:^ :}
   ks NULL-PTR <> if
      plan query r b ks COMBINED work mark ARENA:CUT rg END-REGION exit
   then
   work mark ARENA:CUT
   plan b BRANCH-COUNT 2 < if rg END-REGION NULL-PTR exit then
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF drop b ENDOF
      item OF
         drop ts TEXTS-AL @ plan b ts true BRANCHES-OF BRANCH-SOURCE-KEPT
         NEW-BRANCHES
      ENDOF
   ;MATCH
   {: given:^ :}
   plan query r given plan query b SPLIT? EACH-GROUPED
   work mark ARENA:CUT rg END-REGION ;

\ The groups of r's branches b, each on its own, where that answers as
\ grouping the whole union does, of a lone branch by its scan; else NULL-PTR.
: BRANCH-GROUPED ( ^plan n ^relation ^branches -- ^relation )
   {: plan query:n r:^ b:^ :}
   plan query COMBINES? plan query COUNTS-ONLY? and if
      plan query r b SCAN-GROUPED {: g:^ :}
      g NULL-PTR <> if g exit then
   then
   plan b BRANCH-COUNT 2 < if NULL-PTR exit then
   plan query r b plan query b SPLIT? EACH-GROUPED ;

\ Whether r, grouped whole, regroups partials it groups on a key.
: LOOKUP-WHOLE? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query COMBINES? 0= if false exit then
   plan query CALLS-EXISTS? if false exit then
   plan query r LOOKUP-GROUP? ;

\ The groups over r's solutions: BRANCH-GROUPED's where r is a union's,
\ else COMBINED over r alone where LOOKUP-WHOLE?, else r's grouped whole.
: GROUPED ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan query r BRANCHED MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         plan query r b BRANCH-GROUPED {: g:^ :}
         g NULL-PTR <> if g exit then
      ENDOF
   ;MATCH
   plan query r LOOKUP-WHOLE? if
      plan AL 0 [type] relation VEC:NEW {: bs:^ :}
      plan bs r +RELATION
      plan query r plan AL bs BRANCH-SOURCE-KEPT NEW-BRANCHES NULL-PTR
      COMBINED
      exit
   then
   plan r WRITE-WHOLE plan query r CONCAT-ROWS {: s:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query s g RELATION-BINDINGS @ keys KEYS-OF {: hidden:n :}
   plan query s AGGREGATES
   plan query s g keys hidden GROUPS-OF g ;

\ Joins the trailing VALUES' data block with s; no rows is no solution.
\ No item, one empty solution, is a join's identity: s stays as it is.
: JOIN-VALUES ( ^plan ^relation n -- )
   {: plan s:^ node:n :}
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan items node VALUES-ITEM
   items VEC:COUNT 0= if exit then
   items 0 VEC:AT {: it:^ :}
   it LIVE-COUNT 0= if
      plan s RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
      exit
   then
   plan items 0 1 NULLABLE:NONE -1 s JOIN-STEP ;

\ The node a query's grouping reads are counted at: its GROUP BY, else its
\ first aggregate call, which the list of calls holds last.
: GROUPING-NODE ( ^plan n -- n )
   {: plan query:n :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: by:n :}
   by 0<> if by exit then
   state query QUERY-AGGREGATES
   begin state over NODE-B@ dup 0<> while nip repeat drop
   state swap NODE-A@ ;

\ The solutions SELECT and ASK read: the groups if the query groups, else r's
\ solutions, those HAVING keeps, joined with the trailing VALUES.
: GROUPS ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan PLAN-NODE @ {: was:n :}
   plan query GROUPS? if
      plan query GROUPING-NODE plan PLAN-NODE !
      plan query r GROUPED  was plan PLAN-NODE !
   else r then {: s:^ :}
   state state query NODE-D@ N-HAVING KIND-NODE {: having:n :}
   having 0<> if having plan PLAN-NODE ! then
   plan query HAVINGS MATCH nullable
      none OF ENDOF
      some OF {: hs:^ :} plan s hs true TESTED ENDOF
   ;MATCH was plan PLAN-NODE !
   state query QUERY-VALUES@ {: data:n :}
   data 0<> if
      data plan PLAN-NODE !  plan s data JOIN-VALUES  was plan PLAN-NODE !
   then s ;

;package
