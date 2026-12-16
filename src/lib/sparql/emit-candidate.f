\ A triple pattern's candidate sources: its parts, key names, fit and
\ choices, and the items made of them.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/habu/fnv.f
require src/lib/sparql/iri.f
require src/lib/sparql/pattern.f
require src/lib/sparql/expression.f
require src/lib/sparql/statement.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f

package SPARQL
private

\ The triple's subject, predicate or object.
: PART ( ^syntax n n -- n )
   {: state triple:n k:n :}
   k 0= if state triple NODE-A@ exit then
   k 1 = if state triple NODE-B@ exit then
   state triple NODE-C@ ;

\ A triple node s p o, placed at node at's token.
: TRIPLE-NODE ( ^plan n n n n -- n )
   {: plan at:n s:n p:n o:n :}
   plan TREE {: state :}
   state N-TRIPLE s p BINARY-NODE {: t:n :}
   state t o NODE-C!
   state t state at NODE-TOKEN@ NODE-TOKEN! t ;

\ A leaf of the slot under the alias, its `guard` aside, its `lookup` read
\ through j.
: SLOT-SQL ( ^plan ^slot str ^joins -- ^rel )
   {: plan sl:^ alias:str j:^ :}
   plan NEW-SQL {: v:^ :} plan v sl alias j +UNGUARDED-SQL v ;

\ Whether the store's text t is the constant's.
: TERM-SAME? ( ^plan n str -- bool )
   {: plan node:n t:str :}
   plan plan node KEEP-TERM t KEPT-SAME? ;

\ Whether the texts list the term.
: LISTED? ( ^VEC:vector<str> str -- bool )
   {: ts:^ t:str :}
   ts VEC:COUNT 0 ?do
      ts i VEC:AT @ t STR:= if true unloop exit then
   loop false ;

\ Whether the slot holds a predicate outside !(...)'s member texts: any
\ column, or a term not among them.
: OUTSIDE? ( ^VEC:vector<str> ^slot -- bool )
   {: ts:^ sl:^ :}
   sl SLOT-TERM? 0= if true exit then
   ts sl SLOT-TEXT @ LISTED? 0= ;

\ The IRIs of !(...)'s members of one direction, `^p` giving p.
: MEMBERS ( ^syntax n bool -- n )
   {: state list:n inverse:bool :}
   0 list begin dup 0<> while
      {: each:n :}
      state each NODE-A@ {: m:n :}
      state m OP-INVERSE OP? inverse xor 0= if
         inverse if state m NODE-A@ else m then
         state swap rot CONS
      then
      state each NODE-B@
   repeat drop ;

\ The key set the key names.
: KEY-SET@ ( ^plan ^key -- ^key-set )
   {: plan k:^ :}
   plan PLAN-STORE @ STORE-KEYS @ k KEY-SET @ VEC:AT ;

\ Whether the constant has a key name: an IRI or a plain xsd:string.
: NAMED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K N-IRI = if true exit then
   state node NODE-K N-LITERAL <> if false exit then
   state node PLAIN? ;

\ The buffer holds a headed IRI's name.
: TERM-NAME ( ^syntax n ^VEC:vector<u8> -- str bool )
   {: state node:n buf:^ :}
   state node NODE-K N-IRI = if state node buf IRI-NAME true exit then
   state node NODE-K N-LITERAL <> if s" " false exit then
   state node TEXT$ state node NAMED? ;

\ The constant's key set name (an IRI's whole text, headed if headed, or a
\ plain xsd:string's lexical form) until the next call, and whether it has one.
: KEY-NAME ( ^plan n -- str bool )
   {: plan node:n :}
   plan TREE node plan PLAN-KEY-NAME @ TERM-NAME ;

\ Key set s's entry for kept place k.
: SET-PLACE ( ^plan n n -- ^u32 )
   {: plan s:n k:n :}
   plan PLAN-PLACES @ {: sets:^ :}
   sets s 1+ VEC:ENSURE-N
   sets s VEC:AT {: set:^ :}
   set @ MATCH nullable
      none OF plan SYNTAX-AL 0 [type] u32 VEC:NEW dup NULLABLE:SOME set ! ENDOF
      some OF ENDOF
   ;MATCH {: v:^ :}
   v k 1+ VEC:ENSURE-N
   v k VEC:AT ;

\ Where key set s's members list the constant's key name (a typed literal's
\ lexical form), else their count; kept per set where it has a kept place.
: MEMBER-PLACE ( ^plan n n -- n )
   {: plan s:n node:n :}
   plan PLAN-MEMBERS @ s VEC:AT @ {: ms:^ :}
   plan node KEPT-TERM {: k:n :}
   k 0< if ms plan node KEY-NAME drop FIND-MEMBER exit then
   plan s k SET-PLACE {: at:^ :}
   at @ {: had:n :}
   had 0<> if had 1- exit then
   ms plan node KEY-NAME drop FIND-MEMBER {: m:n :}
   m 1+ >U32 at ! m ;

\ Constant c's keys in key set s, their SQL array literal, `{}` where its
\ members do not list c; c has a key name.
: KEYS-AMONG ( ^plan n n -- str )
   {: plan s:n c:n :}
   plan PLAN-MEMBERS @ s VEC:AT @ {: ms:^ :}
   plan s c MEMBER-PLACE {: k:n :}
   k ms VEC:COUNT = if s" {}" exit then
   ms k VEC:AT MEMBER-KEYS @ ;

\ Sets the bit in seen of each node in the tables from this one to the
\ oldest.
: MARK-NODES ( nullable<intern-table> ^u8 -- )
   {: seen :}
   begin MATCH nullable
      none OF exit ENDOF
      some OF {: t:^ :}
         t INTERN-TABLE-INDEXES @ {: slots:^ :}
         slots VEC:COUNT 0 ?do
            slots i VEC:AT @ {: node:n :}
            seen node 3 rshift + {: at :}
            at c@ 1 node 7 and lshift or >U8 at c!
         loop
         t INTERN-TABLE-OLDER @
      ENDOF
   ;MATCH again ;

\ Runs the quotation on each IRI and literal node of the query in node
\ order, the order the constants first appear; the slots are in hash order.
: EACH-TERM ( ^syntax [ n -- ] -- )
   {: state each :}
   state SYNTAX-INTERNS INTERNS-NEWEST @ {: newest :}
   newest MATCH nullable none OF exit ENDOF some OF drop ENDOF ;MATCH
   state SYNTAX-NODES @ SEG-COUNT {: nodes:n :}
   state SYNTAX-WORK @ ARENA:ALLOCATOR nodes 7 + 3 rshift ALLOC:BYTES drop
   {: seen :}
   newest seen MARK-NODES
   nodes 1 ?do
      seen i 3 rshift + c@ i 7 and rshift 1 and 0<> if i each execute then
   loop ;

\ Runs the quotation on each constant's name (TERM-NAME), valid until the
\ next, then frees the terms' tables: resets work, where a compile frames.
: TERM-NAMES ( ^syntax [ str -- ] -- )
   {: state named :}
   state SYNTAX-WORK @ {: work:^ :}
   work ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   state [: state swap buf TERM-NAME if named execute else drop then ;]
   EACH-TERM
   work ARENA:RESET ;

\ Whether the key's set lists the constant at the node, which has a key name.
: LISTED-KEY? ( ^plan n ^key -- bool )
   {: plan node:n k:^ :}
   k KEY-SET @ {: s:n :}
   plan s node MEMBER-PLACE plan PLAN-MEMBERS @ s VEC:AT @ VEC:COUNT < ;

: GRAPH-FITS? ( ^plan ^source -- bool )
   {: plan src:^ :}
   src SOURCE-ORIGIN @ ORIGIN-GRAPH @ plan PLAN-GRAPH @ STR:= ;

: COLUMN-PART ( ^item n -- n )
   {: it:^ k:n :} it ITEM-PARTS @ k 2 * rshift 3 and ;

\ The node of the triple item's part k.
: ITEM-PART ( ^item n -- n )
   {: it:^ k:n :}
   k 0= if it ITEM-S @ exit then
   k 1 = if it ITEM-P @ exit then
   it ITEM-O @ ;

: PART-CLASS ( ^item n -- n )
   {: it:^ k:n :} it ITEM-PARTS @ k 2 * 6 + rshift 3 and ;

\ The triple item's subject: its column's variable, else minus its node;
\ items of one frame share it where theirs are one variable or one node.
: SUBJECT-OF ( ^item -- n )
   {: it:^ :}
   it 0 PART-CLASS PART-VAR = if
      it ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF 0 VEC:AT BINDING-VAR @ exit ENDOF
      ;MATCH
   then it ITEM-S @ negate ;

\ The shape and term choice c gives the item's kind'th column: a derived
\ table's own, else its source's slot at the triple's part. An item of no
\ columns has choices only as a triple before its first.
: KIND@ ( ^plan ^item ^choice n -- n str )
   {: plan it:^ c:^ kind:n :}
   it ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF {: cols:^ :}
         it JOINED-TRIPLE? 0= if
            cols kind VEC:AT {: b:^ :}
            b BINDING-SHAPE @ b BINDING-TERM @ exit
         then
      ENDOF
   ;MATCH
   plan c CHOICE-SOURCE @ SOURCE@ it kind COLUMN-PART SOURCE-SLOT SLOT-KIND ;

\ Whether every column of cols, the item's, of column k's variable can meet
\ it under choice c.
: MEETS? ( ^plan ^item ^VEC:vector<binding> ^choice n -- bool )
   {: plan it:^ cols:^ c:^ k:n :}
   cols k VEC:AT BINDING-VAR @ {: var:n :}
   plan it c k KIND@ {: y:n t:str :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ var = if
         plan plan it c i KIND@ y t KINDS-COMPATIBLE? 0= if
            false unloop exit
         then
      then
   loop true ;

\ Whether a variable repeated in the item's columns meets itself under
\ choice c.
: CONSISTENT? ( ^plan ^item ^choice -- bool )
   {: plan it:^ c:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF true exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan it cols c i MEETS? 0= if false unloop exit then
   loop true ;

\ Whether the substitution binds the variable always to a term shape y and
\ term t cannot hold.
: CLASHES? ( ^plan n n str -- bool )
   {: plan var:n y:n t:str :}
   plan plan PLAN-OUTER @ var BOUND-IN MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: o:^ :}
   o BINDING-ALWAYS?
   plan o BINDING-SHAPE @ o BINDING-TERM @ y t KINDS-COMPATIBLE? 0= and ;

: SUBSTITUTABLE? ( ^plan ^item ^choice -- bool )
   {: plan it:^ c:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF true exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan cols i VEC:AT BINDING-VAR @ plan it c i KIND@ CLASHES? if
         false unloop exit
      then
   loop true ;

\ The item's choice of source k, alive.
: NEW-CHOICE ( ^item n -- ^choice )
   {: it:^ k:n :}
   it ITEM-CHOICES @ VEC:PUSH {: c:^ :}
   k c CHOICE-SOURCE ! true c CHOICE-ALIVE ! c ;

: NODE-CLASS ( ^syntax n -- n )
   {: state node:n :}
   state node VARIABLE? if PART-VAR exit then
   state node NODE-K N-IRI = if PART-IRI exit then
   state node NAMED? if PART-NAMED else PART-OTHER then ;

\ The number of the triple item's parts that are variables.
: TRIPLE-PARTS ( ^plan ^item -- n )
   {: plan it:^ :}
   plan TREE {: state :}
   it ITEM-NODE @ {: triple:n :}
   state triple 0 PART >U32 it ITEM-S !
   state triple 1 PART >U32 it ITEM-P !
   state triple 2 PART >U32 it ITEM-O !
   0 3 0 do
      state it i ITEM-PART NODE-CLASS {: c:n :}
      c PART-VAR = if 1+ then
      c i 2 * 6 + lshift it ITEM-PARTS @ or it ITEM-PARTS !
   loop ;

\ The triple item's variables by part, each bound always, and the part of
\ each.
: TRIPLE-COLUMNS ( ^plan ^item n -- )
   {: plan it:^ vars:n :}
   plan vars NEW-BINDINGS {: cols:^ :}
   3 0 do
      it i PART-CLASS PART-VAR = if
         i cols VEC:COUNT 2 * lshift it ITEM-PARTS @ or it ITEM-PARTS !
         cols plan it i ITEM-PART VAR GENERIC plan PLAN-EMPTY @ s" " BIND
      then
   loop cols NULLABLE:SOME it ITEM-COLUMNS ! ;

\ A term as each record's slot is tested against it; a constant's
\ datatype, or !(...)'s member texts, are work-arena copies.
STRUCTURE part-test DERIVE addr
   FIELD node n
   FIELD var bool
   FIELD kept n  \ a constant's kept place, else -1
   FIELD known known-term
   FIELD members nullable<VEC:vector<str>>  \ !(...)'s
;STRUCTURE

\ The JSON texts of the list of IRI nodes, copied into the work arena.
: MEMBER-TEXTS ( ^plan n -- ^VEC:vector<str> )
   {: plan list:n :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:ALLOCATOR 0 [type] str VEC:NEW {: ts:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan state each NODE-A@ TERM-JSON work ARENA:COPY
      ts VEC:PUSH !
      state each NODE-B@
   repeat drop ts ;

\ Fills the test of the term at the node; NODE-KNOWN reuses its buffer,
\ so its fields are copied.
: PART-TEST! ( ^plan ^part-test n -- )
   {: plan pt:^ node:n :}
   plan TREE {: state :}
   node pt PART-TEST-NODE ! NULLABLE:NONE pt PART-TEST-MEMBERS !
   -1 pt PART-TEST-KEPT !
   state node VARIABLE? dup pt PART-TEST-VAR ! if exit then
   state node NEGATED? if
      plan state node NODE-A@ MEMBER-TEXTS NULLABLE:SOME pt PART-TEST-MEMBERS !
      exit
   then
   plan node KEEP-TERM pt PART-TEST-KEPT !
   plan node NODE-KNOWN {: kt:^ :}
   pt PART-TEST-KNOWN {: own:^ :}
   kt KNOWN-TERM-URI @ own KNOWN-TERM-URI !
   kt KNOWN-TERM-DATATYPE @ own KNOWN-TERM-DATATYPE !
   node own KNOWN-TERM-NODE ! ;

: PART-TESTS ( ^plan n -- ^VEC:vector<part-test> )
   {: plan triple:n :}
   plan WORK-AL 3 [type] part-test VEC:NEW {: parts:^ :}
   3 0 do
      plan parts i VEC:AT plan TREE triple i PART PART-TEST!
   loop parts ;

\ Whether a column of shape and key k takes the known term's constant: the
\ shape holds it and any key set lists it.
: COLUMN-TAKES? ( ^plan n nullable<key> ^known-term -- bool )
   {: plan shape:n k term:^ :}
   plan shape term HOLDS? 0= if false exit then
   k MATCH nullable
      none OF true ENDOF
      some OF {: key:^ :} plan term KNOWN-TERM-NODE @ key LISTED-KEY? ENDOF
   ;MATCH ;

\ Whether the constant fits the slot: a column that takes it, the slot's
\ own term, or for !(...) one outside it.
: PART-FITS? ( ^plan ^part-test ^slot -- bool )
   {: plan pt:^ sl:^ :}
   pt PART-TEST-MEMBERS @ MATCH nullable
      none OF ENDOF
      some OF sl OUTSIDE? exit ENDOF
   ;MATCH
   sl SLOT-TERM? if
      plan pt PART-TEST-KEPT @ sl SLOT-TEXT @ KEPT-SAME? exit
   then
   plan sl SLOT-SHAPE @ sl SLOT-KEY @ pt PART-TEST-KNOWN COLUMN-TAKES? ;

\ Whether the constant at the node fits the slot, tested in place, as a
\ part-test kept per VALUES term would pass 1 MiB.
: TERM-FITS? ( ^plan n ^slot -- bool )
   {: plan node:n sl:^ :}
   sl SLOT-TERM? if plan node sl SLOT-TEXT @ TERM-SAME? exit then
   plan sl SLOT-SHAPE @ sl SLOT-KEY @ plan node NODE-KNOWN COLUMN-TAKES? ;

\ Whether source k holds the graph and each constant part but part skip,
\ -1 for none.
: HOLDS-PARTS? ( ^plan ^VEC:vector<part-test> n n -- bool )
   {: plan parts:^ k:n skip:n :}
   plan k SOURCE@ {: src:^ :}
   plan src GRAPH-FITS? 0= if false exit then
   3 0 do
      parts i VEC:AT {: pt:^ :}
      pt PART-TEST-VAR @ 0= i skip <> and if
         plan pt src i SOURCE-SLOT PART-FITS? 0= if false unloop exit then
      then
   loop true ;

\ Adds source k, which fits the triple, as the item's choice.
: TRIPLE-CHOICE ( ^plan ^item n -- )
   {: plan it:^ k:n :}
   it k NEW-CHOICE {: c:^ :}
   plan it c CONSISTENT? plan it c SUBSTITUTABLE? and c CHOICE-ALIVE ! ;

\ An index list is none until its first push, which makes it.
: INDEXES ( -- nullable<VEC:vector<n>> ) NULLABLE:NONE ;

: +INDEX-IN ( ^ALLOC:allocator nullable<VEC:vector<n>> n
      -- nullable<VEC:vector<n>> )
   {: al:^ list k:n :}
   list MATCH nullable
      none OF al 0 [type] n VEC:NEW ENDOF
      some OF ENDOF
   ;MATCH {: out:^ :} k out VEC:PUSH ! out NULLABLE:SOME ;

: +INDEX ( ^plan nullable<VEC:vector<n>> n -- nullable<VEC:vector<n>> )
   {: plan list k:n :} plan AL list k +INDEX-IN ;

: +WORK-INDEX ( ^plan nullable<VEC:vector<n>> n
      -- nullable<VEC:vector<n>> )
   {: plan list k:n :} plan WORK-AL list k +INDEX-IN ;

\ The list with record k pushed when it holds the parts but part skip.
: +FIT ( ^plan nullable<VEC:vector<n>> ^VEC:vector<part-test> n n
      -- nullable<VEC:vector<n>> )
   {: plan list parts:^ k:n skip:n :}
   plan parts k skip HOLDS-PARTS? 0= if list exit then
   plan list k +WORK-INDEX ;

\ The records that fit the parts, in record order.
: ALL-FITTING ( ^plan ^VEC:vector<part-test> -- nullable<VEC:vector<n>> )
   {: plan parts:^ :}
   INDEXES
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan swap parts i -1 +FIT
   loop ;

\ Pushes an item of the node and kind, counting no read.
: PUSH-ITEM ( ^plan ^VEC:vector<item> n kind -- ^item )
   {: plan items:^ node:n k:kind :}
   items VEC:PUSH {: it:^ :}
   node it ITEM-NODE ! k it ITEM-KIND !
   NULLABLE:NONE it ITEM-COLUMNS !
   plan PLAN-GRAPH @ it ITEM-GRAPH !
   NULLABLE:NONE it ITEM-BRANCHES ! NULLABLE:NONE it ITEM-COLLECTED !
   NULLABLE:NONE it ITEM-WHERE !
   NULLABLE:NONE it ITEM-JOINED ! NULLABLE:NONE it ITEM-UNION-COLUMNS !
   NULLABLE:NONE it ITEM-PROBES ! NULLABLE:NONE it ITEM-APART !
   NULLABLE:NONE it ITEM-GROUP !
   false it ITEM-LOOKUP ! 0 it ITEM-PARTS ! false it ITEM-HOISTED !
   false it ITEM-WHOLE ! false it ITEM-HELD !
   0 it ITEM-READS !  s" " it ITEM-ALIAS !
   0 >U32 it ITEM-FIRST-SCREEN !  0 >U32 it ITEM-END-SCREEN !
   plan AL 0 [type] choice VEC:NEW it ITEM-CHOICES ! it ;

: NEW-ITEM ( ^plan ^VEC:vector<item> n kind -- ^item )
   {: plan items:^ node:n k:kind :}
   plan +READ plan items node k PUSH-ITEM ;

\ Whether the merge of a's run ending before at and b's ending before bt
\ takes a's k-th record before b's m-th.
: FIRST? ( ^VEC:vector<n> n n ^VEC:vector<n> n n -- bool )
   {: a:^ k:n at:n b:^ m:n bt:n :}
   m bt = if true exit then
   k at = if false exit then
   a k VEC:AT @ b m VEC:AT @ < ;

\ The records that fit the parts of a's from af to before at, whose `p` is
\ the triple's, and of b's from bf to before bt: two runs in record order,
\ merged.
: MERGED-FITTING ( ^plan ^VEC:vector<part-test> ^VEC:vector<n> n n
      ^VEC:vector<n> n n -- nullable<VEC:vector<n>> )
   {: plan parts:^ a:^ af:n at:n b:^ bf:n bt:n :}
   INDEXES af  at af - bt bf - + 0 ?do
      {: list k:n :}
      bf af + i + k - {: m:n :}
      a k at b m bt FIRST? if
         plan list parts a k VEC:AT @ 1 +FIT k 1+
      else
         plan list parts b m VEC:AT @ -1 +FIT k
      then
   loop drop ;

\ The records that fit the parts among those whose `p` can be the IRI: its
\ term's run of the store's terms, empty for a text the store lacks, and
\ the graph's run of the columns.
: IRI-FITTING ( ^plan ^VEC:vector<part-test> -- nullable<VEC:vector<n>> )
   {: plan parts:^ :}
   plan PLAN-STORE @ {: st:^ :}
   st STORE-TERMS @ {: terms:^ :}
   st STORE-COLUMNS @ {: columns:^ :}
   st STORE-RUNS @ {: runs:^ :}
   plan parts 1 VEC:AT PART-TEST-KEPT @ TEXT-PLACE {: m:n :}
   plan PLAN-GRAPH @ {: g:str :}
   runs m VEC:AT @ {: lo:n :}
   m st STORE-TEXTS @ VEC:COUNT = if lo else runs m 1+ VEC:AT @ then {: hi:n :}
   0 columns VEC:COUNT [: columns swap VEC:AT @ st swap GRAPH-OF g STR:< ;]
   SORT:PARTITION-POINT {: from:n :}
   from columns VEC:COUNT
   [: columns swap VEC:AT @ st swap GRAPH-OF g STR:= ;]
   SORT:PARTITION-POINT {: to:n :}
   plan parts terms lo hi columns from to MERGED-FITTING ;

\ The active graph's text place among the store's texts plus 1, 0 for the
\ default graph.
: GRAPH-PLACE ( ^plan -- n )
   {: plan :}
   plan PLAN-GRAPH @ {: g:str :}
   g STR:LEN 0= if 0 exit then
   plan PLAN-STORE @ STORE-TEXTS @ g FIND-MEMBER 1+ ;

\ The head of the chain that holds the fit of predicate p, subject s,
\ object o and graph g.
: FIT-HEAD ( ^VEC:vector<u32> n n n n -- ^u32 )
   {: heads:^ p:n s:n o:n g:n :}
   0 p FNV:STEP s FNV:STEP o FNV:STEP g FNV:STEP
   heads VEC:COUNT 1- and  heads swap VEC:AT ;

: FIT-OF? ( ^fit n n n n -- bool )
   {: f:^ p:n s:n o:n g:n :}
   f FIT-P @ p =  f FIT-S @ s = and
   f FIT-O @ o = and  f FIT-GRAPH @ g = and ;

\ Links the fit at as the newest of its chain.
: CHAIN-FIT ( ^VEC:vector<u32> ^VEC:vector<fit> n -- )
   {: heads:^ fits:^ at:n :}
   fits at VEC:AT {: f:^ :}
   heads f FIT-P @ f FIT-S @ f FIT-O @ f FIT-GRAPH @ FIT-HEAD
   {: head:^ :}
   head @ f FIT-OLDER !  at 1+ >U32 head ! ;

\ Doubles the heads and chains every fit again, oldest first, so each
\ chain stays newest first.
: WIDEN-FITS ( ^VEC:vector<u32> ^VEC:vector<fit> -- )
   {: heads:^ fits:^ :}
   heads VEC:COUNT 2 * {: n:n :}
   heads 0 VEC:RESIZE  heads n VEC:RESIZE-N
   fits VEC:COUNT 0 ?do heads fits i CHAIN-FIT loop ;

\ The place in fits of the fit of predicate p, subject s, object o and
\ graph g, else -1.
: FIND-FIT ( ^plan n n n n -- n )
   {: plan p:n s:n o:n g:n :}
   plan PLAN-FITS @ {: fits:^ :}
   plan PLAN-HEADS-OF-FITS @ p s o g FIT-HEAD @
   begin dup 0<> while
      1- {: at:n :}
      fits at VEC:AT {: f:^ :}
      f p s o g FIT-OF? if at exit then
      f FIT-OLDER @
   repeat drop -1 ;

\ Keeps recs as the fit of predicate p, subject s, object o and graph g.
: KEEP-FIT ( ^plan n n n n nullable<VEC:vector<n>> -- )
   {: plan p:n s:n o:n g:n recs :}
   plan PLAN-HEADS-OF-FITS @ {: heads:^ :}
   plan PLAN-FITS @ {: fits:^ :}
   plan PLAN-FIT-RECORDS @ {: records:^ :}
   fits VEC:COUNT {: at:n :}
   at 1+ 2 * heads VEC:COUNT > if heads fits WIDEN-FITS then
   fits VEC:PUSH {: f:^ :}
   p >U16 f FIT-P !  s >U16 f FIT-S !  o >U16 f FIT-O !
   g >U32 f FIT-GRAPH !  records VEC:COUNT >U32 f FIT-FIRST !
   recs MATCH nullable
      none OF ENDOF
      some OF {: rs:^ :}
         rs VEC:COUNT 0 ?do rs i VEC:AT @ >U32 records VEC:PUSH ! loop
      ENDOF
   ;MATCH
   heads fits at CHAIN-FIT ;

\ The records of the fit at, in the work arena.
: FIT-RECORDS ( ^plan n -- nullable<VEC:vector<n>> )
   {: plan at:n :}
   plan PLAN-FITS @ {: fits:^ :}
   plan PLAN-FIT-RECORDS @ {: records:^ :}
   fits at VEC:AT FIT-FIRST @ {: first:n :}
   at 1+ fits VEC:COUNT = if records VEC:COUNT
   else fits at 1+ VEC:AT FIT-FIRST @ then {: past:n :}
   INDEXES past first ?do plan swap records i VEC:AT @ +WORK-INDEX loop ;

\ IRI-FITTING's records, which depend only on the parts' kept places and
\ the graph, tested once per compile.
: KEPT-FITTING ( ^plan ^VEC:vector<part-test> -- nullable<VEC:vector<n>> )
   {: plan parts:^ :}
   parts 1 VEC:AT PART-TEST-KEPT @
   parts 0 VEC:AT PART-TEST-KEPT @ 1+  parts 2 VEC:AT PART-TEST-KEPT @ 1+
   plan GRAPH-PLACE {: p:n s:n o:n g:n :}
   plan p s o g FIND-FIT {: at:n :}
   at 0< 0= if plan at FIT-RECORDS exit then
   plan parts IRI-FITTING {: recs :}
   plan p s o g recs KEEP-FIT recs ;

\ Each record is tested once, its index kept in the work arena until the
\ choices are made; a rejection meanwhile is at the triple.
: TRIPLE-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ triple:n :}
   plan PLAN-NODE @ {: was:n :}  triple plan PLAN-NODE !
   plan items triple KIND-TRIPLE NEW-ITEM {: it:^ :}
   plan it TRIPLE-PARTS {: vars:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan triple PART-TESTS {: parts:^ :}
   plan TREE {: state :}
   state state triple NODE-B@ NODE-K N-IRI = if
      plan parts KEPT-FITTING
   else plan parts ALL-FITTING then MATCH nullable
      none OF ENDOF
      some OF {: recs:^ :}
         it ITEM-CHOICES @ recs VEC:COUNT VEC:RESERVE-N
         plan it vars TRIPLE-COLUMNS
         recs VEC:COUNT 0 ?do plan it recs i VEC:AT @ TRIPLE-CHOICE loop
      ENDOF
   ;MATCH
   work mark ARENA:CUT  was plan PLAN-NODE ! ;

\ The CTEs +LIST-CTE appended to the statement's WITH and to the home's, the
\ same list outside an EXISTS: the sum moves exactly when one is appended.
: ADDED-CTES ( ^plan -- n )
   {: plan :} plan PLAN-CTES @ CTES-ADDED @ plan PLAN-HOME @ CTES-ADDED @ + ;

\ The reads so far and ADDED-CTES, marking where a table's text starts.
: TABLE-MARK ( ^plan -- n n ) dup PLAN-READS @ swap ADDED-CTES ;

\ Sets the last item's ITEM-READS, a derived table begun at TABLE-MARK's two:
\ the reads since, or 0 unless plain and ADDED-CTES is still added.
: +TABLE-READS ( ^plan ^VEC:vector<item> n n bool -- )
   {: plan items:^ reads:n added:n plain:bool :}
   plain plan ADDED-CTES added = and if plan PLAN-READS @ reads - else 0 then
   items dup VEC:COUNT 1- VEC:AT ITEM-READS ! ;

\ A joined derived table of the node with its columns and the tables it
\ brings, the item's one choice.
: CHILD-ITEM ( ^plan ^VEC:vector<item> n ^rel ^VEC:vector<binding> n bool
      -- )
   {: plan items:^ node:n t:^ cols:^ tables:n empty:bool :}
   plan items node KIND-TABLE NEW-ITEM {: it:^ :} tables >U16 it ITEM-TABLES !
   t it ITEM-TABLE ! cols NULLABLE:SOME it ITEM-COLUMNS !
   empty 0= it -1 NEW-CHOICE CHOICE-ALIVE ! ;

: LIVE-COUNT ( ^item -- n )
   ITEM-CHOICES @ {: cs:^ :}
   0 cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if 1+ then
   loop ;

\ Whether the list, where there is one, holds k.
: NUMBER-LISTED? ( nullable<VEC:vector<n>> n -- bool )
   {: k:n :}
   MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT @ k = if true unloop exit then
   loop false ;

;package
