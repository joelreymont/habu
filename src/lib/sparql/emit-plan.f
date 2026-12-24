\ The SPARQL compile's records and the plan's own words: its accessors,
\ levels, SQL texts and WHERE clauses.
\
\ A relation is a FROM list and a WHERE, usable as a FROM item, and, for
\ each variable in scope, a binding: always bound or maybe, and its form,
\ a native column of one shape or a JSONB term, GENERIC or KNOWN (a term
\ the compiler knows).
\
\ A slot's column that may hold NULL is tested, by its `present` column
\ where it has one, else `IS NOT NULL`, at the end of its WHERE or ON,
\ unless an `=` of that WHERE or ON reads it (a meeting, an IN's `=`s, a
\ constant, a key match, a pair match, an equality a FILTER implies) or a
\ FILTER's conjunct there compares the column itself natively, not as an
\ IN list's member, or tests it by LIKE or `~`, not its lower or upper,
\ since PostgreSQL would count the column's null fraction twice. An `||`
\ reads a column both its arms read; a FILTER's other text is not read.
\
\ A clause writes its conditions oldest first but for a row's: where those
\ written hold, of conjuncts not volatile, a subplan test (one writing an
\ EXISTS subquery, no whole EXISTS) and a probe (a whole NOT EXISTS) reading
\ FROM item `tK` alone, they are written once, at the first test, as
\ `CASE WHEN <tests> THEN <probes> ELSE false END`, each list oldest first.
\ PostgreSQL orders a scan's quals by cost alone; the CASE runs a probe only
\ on a row tests keep.

require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/fmt.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/hashmap.f
require src/lib/adt/option.f

package SPARQL
private

-1 constant GENERIC
-2 constant KNOWN

\ The node of a parameter that is a `rows` call's string.
-1 constant CALL-NODE

\ The node of a parameter holding keys of key set n, below CALL-NODE.
: KEYS-NODE ( n -- n ) 2 + negate ;

\ A parameter with a text: 0, CALL-NODE or a KEYS-NODE and a string, or a
\ term node and its JSON text; one below 0 is untyped.
STRUCTURE argument DERIVE addr FIELD node n FIELD text str ;STRUCTURE

\ A datatype node, its IRI, and the `datatype` member its literals' JSON
\ texts end with, its comma first; the member is empty for xsd:string and
\ until a literal of the datatype is written.
STRUCTURE datatype-member DERIVE addr
   FIELD node n FIELD iri str FIELD text str
   FIELD class n  \ the class its IRI gives a literal, plus 1; 0 until asked
;STRUCTURE

\ A group node and its VALUES, merged groups' included, in the syntax arena;
\ none where it has none.
STRUCTURE gathered DERIVE addr
   FIELD group n FIELD values nullable<VEC:vector<n>> ;STRUCTURE

\ A variable: its node's key and label, and its frame: 0 for the query's
\ own, a subquery's serial for its own.
STRUCTURE name DERIVE addr
   FIELD key n FIELD label str FIELD frame n
   FIELD prev n  \ the variable of its heads' chain made before it, else -1
;STRUCTURE

\ What a spread's part reads: a column or a guarded slot under the spread's
\ alias, or SQL written for it. A name is a string every copy shares.
ENUM part-source
   VARIANT named FIELD col str
      FIELD copies n  \ the bytes each read of the column copies, else 0
   ;VARIANT
   VARIANT guarded FIELD slot ^slot ;VARIANT  \ the store's
   VARIANT written FIELD sql ^rel ;VARIANT
;ENUM

\ A column of a spread.
STRUCTURE spread-part DERIVE addr
   FIELD shape n
   FIELD source part-source
;STRUCTURE

\ A VALUES column's key column of one key set: its name and set, and whether
\ it holds each row's one key or an array of its keys.
STRUCTURE data-key DERIVE addr
   FIELD key ^key FIELD one bool
;STRUCTURE

\ A VALUES column's key columns, of its data block's rows node and column.
STRUCTURE data-keys DERIVE addr
   FIELD keys ^VEC:vector<data-key>
   FIELD rows n
   FIELD column n
;STRUCTURE

MUTUAL spread chosen binding
\ A GENERIC binding's columns, each of one shape, at most one set in a row;
\ an IF's or COALESCE's value has a part per root and the choice it makes.
STRUCTURE spread DERIVE addr
   FIELD alias str
   FIELD parts ^VEC:vector<spread-part>
   FIELD chosen nullable<chosen>
;STRUCTURE

\ An IF's or COALESCE's choice: the IF's test, none for a COALESCE, and
\ the value of each of its choices in order.
STRUCTURE chosen DERIVE addr
   FIELD test nullable<rel>
   FIELD arms ^VEC:vector<binding>
;STRUCTURE

\ Nothing appends to sql once it is stored, and copies are set only on a
\ rel no other binding holds.
\ A spread is the binding's it was made for; a copy (COPY-BINDING, TAKE)
\ shares it to read; only its owner writes it.
STRUCTURE binding DERIVE addr
   FIELD var u32
   \ Bits 1 always, every row binds it; 2 merged, sql a COALESCE a meeting
   \ names; 4 a pair, a native COALESCE of two unmerged values; 8 column.
   FIELD flags u16
   \ The union record its column reads, as k+2; 0 unknown; 1 a column of a
   \ table PostgreSQL keeps whole, which reads no union.
   FIELD screen u16
   FIELD shape n  \ a native column's shape, else GENERIC or KNOWN
   FIELD sql ^rel
   FIELD term str  \ a KNOWN or a GENERIC constant's text, else empty
   FIELD spread nullable<spread>  \ a GENERIC binding's columns
   FIELD slot nullable<slot>  \ the store's, its guard tested in sql
   FIELD alias str  \ the FROM item slot or data keys are read under, else empty
   FIELD digest str  \ sql's column's `digest`, empty with none
   FIELD fragments str  \ sql's column's `fragments`, empty with none
   FIELD data nullable<data-keys>  \ sql's VALUES column's keys
;STRUCTURE
;MUTUAL

\ A scope's layer of bindings over the one under it, none outermost; no
\ layer changes under another.
STRUCTURE layer DERIVE addr
   FIELD bindings ^VEC:vector<binding>
   FIELD under nullable<layer>
;STRUCTURE

\ A variable's maybe bindings merged by a lookup: the COALESCE's left and
\ right operands' sql and shape, and the merged binding.
STRUCTURE merged DERIVE addr
   FIELD var n
   FIELD left ^rel
   FIELD left-shape n
   FIELD right ^rel
   FIELD right-shape n
   FIELD binding ^binding
;STRUCTURE

\ A key joined by its `lookup`, and the join, written where the statement
\ reads it.
STRUCTURE key-join DERIVE addr
   FIELD key ^key
   FIELD late ^late-join
   FIELD held bool  \ joined in a closed head: read past it through its alias
;STRUCTURE

\ One pair match of a row, which writes no key match: value-triple's object
\ held to list, key-triple's part key-part, IRI iri keyed by key.
STRUCTURE row-pair DERIVE addr
   FIELD key-triple n
   FIELD key-part n
   FIELD iri n
   FIELD key ^key
   FIELD value-triple n
   FIELD list n  \ a constant's one-member list or a variable's FILTER list
   FIELD conjunct n  \ the FILTER conjunct list came from, 0 for a constant's
;STRUCTURE

\ A row the FROM reads once under the alias: of the FROM item `from`, by
\ a unique column slot, for the subject node.
STRUCTURE subject-row DERIVE addr
   FIELD node n
   FIELD number n  \ the node's VARIABLE-NUMBER
   FIELD from str  \ its source's origin's `from`, in the store
   FIELD slot ^slot  \ its source's s, in the store
   FIELD alias str
   FIELD maybe bool  \ left joined: NULL where its subject has no such row
   FIELD keyed bool  \ its FROM item reads by a key KEY-FENCE gave
   \ The `lookup` joins linked into the FROM item it is read under, none
   \ until a reader of a `lookup` reads it.
   FIELD keys nullable<VEC:vector<key-join>>
   FIELD pairs nullable<VEC:vector<row-pair>>
   FIELD outer bool  \ read once per outer row: its readers pair nothing
;STRUCTURE

STRUCTURE col DERIVE addr
   FIELD sql ^rel
   FIELD digest n  \ sql's REL-HASH
   FIELD need bool  \ to write its null test
   \ The slot's `present` column, tested in place of sql IS NOT NULL;
   \ NULL-PTR for none.
   FIELD present ^rel
   FIELD read bool  \ a strict condition of the clause drops a NULL of it
;STRUCTURE

\ digest: sql's REL-HASH, or OWN-DIGEST's for one equal to no other.
\ term: false where +OWN-TEST made it.
STRUCTURE condition DERIVE addr
   FIELD sql ^rel  FIELD digest n  FIELD term bool
   \ Whether it is a probe, else a subplan test, where row is not 0.
   FIELD probe bool
   \ Whether each variable it reads names its union record or a kept table.
   FIELD exact bool
   \ K of the one FROM item `tK` a probe or subplan test reads alone, else 0.
   FIELD row u32
;STRUCTURE

\ A WHERE or ON. An index holds entry numbers, from 1, by digest, and is
\ none while a scan of the entries costs less.
STRUCTURE clause DERIVE addr
   FIELD conditions ^VEC:vector<condition>  \ oldest first
   FIELD index nullable<VEC:vector<u32>>  \ its conditions'
   \ The columns it reads or tests, oldest first, each once.
   FIELD cols ^VEC:vector<col>
   FIELD col-index nullable<VEC:vector<u32>>
   FIELD needs n  \ its cols with need
   FIELD al ^ALLOC:allocator  \ of it, its conditions and its columns
   \ Of al, NULL-PTR until it holds a copy CLAUSE-REL makes.
   FIELD texts ^texts
;STRUCTURE

\ One way an item matches: a source's index, or -1 for a derived table.
STRUCTURE choice DERIVE addr
   FIELD source n
   FIELD alive bool
;STRUCTURE

\ A variable some branch of a union item binds natively, and a bit per store
\ shape: bit k is set where a key of root k can probe such a branch.
STRUCTURE probe DERIVE addr FIELD var n FIELD roots ^n ;STRUCTURE

\ What a group's item is.
ENUM kind DERIVE eq
   triple
   union  \ a source union, once pruned
   table  \ a derived table
   values  \ a VALUES's derived table
   narrowing
   optional minus  \ an OPTIONAL's or MINUS's group
   bind
   path-walk  \ a walk
;ENUM

\ A triple part's class: a variable or blank node, an IRI, a literal with a
\ key name, or any other node (another literal, a `!(...)` predicate).
0 constant PART-VAR
1 constant PART-IRI
2 constant PART-NAMED
3 constant PART-OTHER

\ Which of a `rows` source's c and d a row's FROM item tests: both, c alone
\ or neither.
ENUM row-test scoped unscoped untested ;ENUM

\ A column of a rows read, its place its position in the chain from 1, and the
\ column first written after it there.
STRUCTURE read-column DERIVE addr
   FIELD next nullable<read-column>
   FIELD name str
;STRUCTURE

\ A read of a source with `rows`: its alias's number and the columns written
\ under it, once each, in order; or a closed fence's columns read past it.
STRUCTURE rows-read DERIVE addr
   FIELD next nullable<rows-read>  \ the plan's rows read made before it
   FIELD number n  \ -1 for a read under `u` or a fence's, on no plan's list
   FIELD first nullable<read-column>
   FIELD last nullable<read-column>
   \ The columns as its FROM item lists them, a lasting rel.
   FIELD list ^rel
   \ Where its source's origin has a `scan`, that origin and the test its
   \ FROM item makes; else unset.
   FIELD origin ^origin
   FIELD test row-test
;STRUCTURE

\ A scan slot: a lasting child of a FROM, holding a read of origin's F
\ until the statement's reader refills it with origin's `scan` S.
STRUCTURE scan-slot DERIVE addr
   FIELD rel ^rel
   FIELD origin ^origin
   FIELD next nullable<scan-slot>  \ the slot opened before it
;STRUCTURE

\ A column a closed head selects as it reads, its text sql, under its name
\ `vK`.
STRUCTURE head-column DERIVE addr
   FIELD sql str
   FIELD name str
;STRUCTURE

\ A closed fence that kept rows, under its alias, holding aliases low..number:
\ reads lists, after its own columns, theirs read past it, named as inside it.
STRUCTURE kept-fence DERIVE addr
   FIELD next nullable<kept-fence>  \ the plan's fence closed before it
   FIELD low n
   FIELD number n
   FIELD alias str
   FIELD own n
   FIELD reads ^rows-read
   FIELD heads nullable<VEC:vector<head-column>>  \ a closed head's columns
;STRUCTURE

\ What holds an alias for a read past it: its rows read, a closed fence, or
\ neither.
ENUM read-holder
   VARIANT none ;VARIANT
   VARIANT rows FIELD read ^rows-read ;VARIANT
   VARIANT fence FIELD closed ^kept-fence ;VARIANT
;ENUM

\ Branches kept, a UNION/GRAPH chain's or ones built already, or the source
\ union item that builds them; a and b are relation and item.
ENUM branch-source<a,b>
   VARIANT kept FIELD list ^VEC:vector<a> ;VARIANT
   VARIANT item FIELD union ^b ;VARIANT
;ENUM

\ A relation's triple item of one description source whose solutions, each
\ with the other bindings, all KNOWN, are the relation's: lone, its group's
\ one triple; unfolded, an OPTIONAL's group's first, not yet folded in;
\ keyed, an OPTIONAL's group's one triple, folded at its turn by the key
\ the bindings so far give it.
ENUM held-triple<a>
   VARIANT none ;VARIANT
   VARIANT lone FIELD item ^a ;VARIANT
   VARIANT unfolded FIELD item ^a ;VARIANT
   VARIANT keyed FIELD item ^a ;VARIANT
;ENUM

\ One meeting of a FROM item and a binding outside it, one of them maybe,
\ whose value is left: the outside value or the item's own column. same is
\ that the two hold one term, true of no NULL left; it reads left and right.
STRUCTURE gate DERIVE addr
   FIELD left ^rel FIELD same ^rel FIELD right ^rel
;STRUCTURE

\ A sublink's gate on a maybe binding from outside it, and test, the
\ condition written for the meeting.
STRUCTURE outer-gate DERIVE addr
   FIELD left ^rel FIELD same ^rel FIELD right ^rel FIELD test ^rel
;STRUCTURE

\ An occurrence whose meeting with the value left its FROM item tests: its
\ place among those a join step reads of the triple with that object.
STRUCTURE inside DERIVE addr
   FIELD triple n  FIELD object n  FIELD place n
   FIELD left ^rel
;STRUCTURE

\ The branches whose union some solutions are.
MUTUAL relation item branches
STRUCTURE branches DERIVE addr
   FIELD source branch-source<relation,item>
   \ The union's columns while the fold leaves its table unjoined, until a
   \ whole read joins it.
   FIELD columns nullable<VEC:vector<binding>>
   \ Where the fold left a source union unjoined, the item's columns its fused
   \ runs meet; none on a copy of one that does not fuse, as nothing reads them.
   FIELD joined nullable<VEC:vector<binding>>
   \ While columns is set, the constants a whole read meets once it joins
   \ the table, kept out of the WHERE until then.
   FIELD meets nullable<VEC:vector<binding>>
   \ Whether the fold found the union of groups row-free, in no walk's
   \ steps and with no given end: ONCE? reads it where it is written.
   FIELD once bool
   FIELD screen n  \ its union's record in the plan's screens, else -1
;STRUCTURE

\ rows are none until the first is kept; branches are none unless its
\ solutions are a union's.
STRUCTURE relation DERIVE addr
   FIELD from ^rel
   FIELD table str  \ from's first FROM item, empty where unknown
   FIELD where ^clause
   FIELD bindings ^VEC:vector<binding>
   FIELD rows nullable<VEC:vector<subject-row>>
   \ Subject variables a read of a source with `scope` binds; none until the
   \ first.
   FIELD subjects nullable<VEC:vector<n>>
   \ The occurrences from's items meet themselves; none until the first.
   FIELD inside nullable<VEC:vector<inside>>
   FIELD branches nullable<branches>
   \ Bits: 0 empty, 1 joined (from holds more than one FROM item), 2 parens
   \ (from holds a join no `lookup` made), 3 whole (from holds a FROM item
   \ PostgreSQL scans whole for each row a lateral gives it), 4 closed (no
   \ fence closes its head: from begins with it as one table, was empty or
   \ keeps it), 5 met (each row was found by index per outer row), 6
   \ substituted (its rows read the substitution, whose bindings UNSUBSTITUTE
   \ forgot); flags, joins, tables and grouped share a cell.
   FIELD flags u8
   \ The joins +JOIN appends to from, at most 255: its FROM items but the
   \ first and each `lookup`'s LEFT JOIN.
   FIELD joins u8
   \ The FROM items it brings to the level PostgreSQL plans it in, each
   \ piece PostgreSQL pulls up counted by its own, at most 65535.
   FIELD tables u16
   \ How many leading bindings, in order, the GROUP BY from reads directly
   \ groups by; 0 where a term leads them or from reads none directly.
   FIELD grouped u32
   FIELD triple held-triple<item>
   \ An unfolded group's triple, then the OPTIONALs after it; a chain's
   \ OPTIONALs, its head folded alone; else none.
   FIELD trail nullable<VEC:vector<item>>
   \ The rows read of an origin with a `scan` that began from; else NULL-PTR.
   FIELD read ^rows-read
;STRUCTURE

\ A group's item. A triple's columns are its variables by part, made with
\ its first choice.
STRUCTURE item DERIVE addr
   FIELD node n  \ the node of the construct it stands for
   FIELD kind kind
   FIELD table ^rel  \ a narrowing item's is never set or read
   \ An OPTIONAL's are its fold's; ADOPT-ALL may take the list and
   \ CLOSE-FENCE the spreads.
   FIELD columns nullable<VEC:vector<binding>>
   FIELD filters nullable<VEC:vector<n>>  \ an OPTIONAL's
   FIELD choices ^VEC:vector<choice>  \ in record order
   FIELD live nullable<VEC:vector<n>>  \ LIVE-RECS's answer, once listed
   FIELD graph str  \ the active graph's term
   \ A UNION/GRAPH chain's, a source union's read by branch, an OPTIONAL's
   \ when its group's solutions are a union's.
   FIELD branches nullable<branches>
   \ A union's: the FILTERs pending in its group when it started, which
   \ its branches build under.
   FIELD collected nullable<VEC:vector<n>>
   \ An OPTIONAL's or MINUS's group's WHERE when the group joins as it is.
   FIELD where nullable<clause>
   FIELD folded bool  \ its step has joined it to the group's relation
   \ The next rows union folded into this item's chain; the chain's first
   \ item binds their columns after its own.
   FIELD joined nullable<item>
   FIELD union-columns nullable<VEC:vector<binding>>  \ a union's
   FIELD probes nullable<VEC:vector<probe>>  \ a union's
   \ A union's read by branch as its query's WHERE: the GROUP BY variables
   \ each branch binds always to a KNOWN term no other binds.
   FIELD apart nullable<VEC:vector<n>>
   \ A union's read by branch as its query's WHERE: whether a branch binds a
   \ GROUP BY variable natively by a key with a `lookup`.
   FIELD lookup bool
   \ An OPTIONAL's subject variable read by a unique slot, else 0.
   FIELD subject n
   \ An OPTIONAL's group of one triple, not folded so that a row may give
   \ its object.
   FIELD unfolded nullable<relation>
   \ A carrier's: its head item, then the parts of its chain; else none.
   FIELD trail nullable<VEC:vector<item>>
   \ A union's, while its step joins it to its group's relation by an inner
   \ join: that relation, whose reads hold the subjects its branches meet.
   FIELD group nullable<relation>
   \ A triple's: the part holding column k's variable, in bits 2k and 2k+1;
   \ part k's class in bits 2k+6 and 2k+7.
   FIELD parts n
   \ A triple's subject, predicate and object nodes, set with their classes
   \ when the item is made.
   FIELD s u32
   FIELD p u32
   FIELD o u32
   \ An OPTIONAL's or a group's: the first screen record its group opened.
   FIELD first-screen u32
   \ A keyed held triple's: the alias its read takes; else empty.
   FIELD alias str
   \ The FROM items its table brings to the level it joins, at most 65535.
   FIELD tables u16
   \ A fetch's run items, itself and those it carries, at most MOST; else 0.
   FIELD fetch u16
   \ A sub-SELECT's: its table reads the materialized CTE a reach reads.
   FIELD hoisted bool
   \ A sub-SELECT's, or a derived table's a kept EXISTS looks up: joined
   \ LATERAL, met inside by the values bound by then.
   FIELD held bool
   \ Its table is one PostgreSQL scans whole for each row a lateral gives
   \ it: a subquery it plans apart, a VALUES list, a CTE the statement holds,
   \ or a join of one.
   FIELD whole bool
   \ The reads a gate would copy: a derived table's text's, an OPTIONAL's or
   \ a MINUS's group's but the item's own; 0 where the item takes no gate.
   FIELD reads n
   \ A MINUS's: whether its group writes an EXISTS PostgreSQL plans twice.
   FIELD unjoined bool
   FIELD listed bool  \ live holds LIVE-RECS's answer
   \ An OPTIONAL's or a group's: the screen record count once its group was
   \ compiled.
   FIELD end-screen u32
;STRUCTURE
;MUTUAL

\ A screen record is open, then filled or dropped, never changed after.
ENUM fate DERIVE eq open filled dropped ;ENUM

\ What a clause's SubPlan conditions reach of the open screen records: none,
\ those an exact one reads, those a pulled-up semi join probes, or all.
ENUM reach DERIVE eq none read probed every ;ENUM

\ A union's screen place: lasting rels linked in its text, empty until
\ filled with the text that keeps PostgreSQL from pulling the union up.
STRUCTURE screen DERIVE addr
   FIELD head nullable<rel>  \ before the union, none until linked
   FIELD tail nullable<rel>  \ after it, none where its writer has none
   \ The texts a fill writes into head and tail, empty until linked.
   FIELD head-text str
   FIELD tail-text str
   \ The record of the union whose arms enclose this one, -1 for none.
   FIELD owner n
   FIELD arms n  \ the union's arm count once known, else 0
   FIELD fate fate
   \ Whether its union reads a variable the innermost EXISTS's substitution
   \ binds.
   FIELD meets bool
   \ Whether a condition holding a SubPlan reads its union's columns.
   FIELD read bool
   \ Whether a term-keyed semi join pulled up beside its union probes it per row.
   FIELD probed bool
   FIELD traced bool  \ whether its union's columns name it
;STRUCTURE

\ An alias's `lookup` joins: the keys joined into from's FROM so far. A
\ NULL-PTR ^joins reads a `lookup` by a scalar subquery.
STRUCTURE joins DERIVE addr
   FIELD from ^relation
   FIELD keys ^VEC:vector<key-join>
   FIELD keyed bool  \ the column a `lookup` meets comes from a read by key
;STRUCTURE

\ An OPTIONAL's own `lookup` join, which each read under its alias needs.
STRUCTURE own-join DERIVE addr
   FIELD alias str
   FIELD late ^late-join
;STRUCTURE

: BINDING-FLAG? ( ^binding n -- bool ) swap BINDING-FLAGS @ and 0<> ;

: BINDING-FLAG! ( bool ^binding n -- )
   {: on:bool b:^ bit:n :}
   b BINDING-FLAGS @ bit invert and on if bit or then
   >U16 b BINDING-FLAGS ! ;

: BYTE-FLAG? ( ^u8 n -- bool ) swap c@ and 0<> ;

: BYTE-FLAG! ( bool ^u8 u8 -- )
   rot bool>n over and swap invert rot tuck c@ and rot or >U8 swap c! ;

: RELATION-EMPTY? ( ^relation -- bool ) RELATION-FLAGS 1 BYTE-FLAG? ;
: RELATION-EMPTY! ( bool ^relation -- ) RELATION-FLAGS 1 BYTE-FLAG! ;
: RELATION-JOINED? ( ^relation -- bool ) RELATION-FLAGS 2 BYTE-FLAG? ;
: RELATION-JOINED! ( bool ^relation -- ) RELATION-FLAGS 2 BYTE-FLAG! ;
: RELATION-PARENS? ( ^relation -- bool ) RELATION-FLAGS 4 BYTE-FLAG? ;
: RELATION-PARENS! ( bool ^relation -- ) RELATION-FLAGS 4 BYTE-FLAG! ;
: RELATION-WHOLE? ( ^relation -- bool ) RELATION-FLAGS 8 BYTE-FLAG? ;
: RELATION-WHOLE! ( bool ^relation -- ) RELATION-FLAGS 8 BYTE-FLAG! ;
: RELATION-CLOSED? ( ^relation -- bool ) RELATION-FLAGS 16 BYTE-FLAG? ;
: RELATION-CLOSED! ( bool ^relation -- ) RELATION-FLAGS 16 BYTE-FLAG! ;
: RELATION-MET? ( ^relation -- bool ) RELATION-FLAGS 32 BYTE-FLAG? ;
: RELATION-MET! ( bool ^relation -- ) RELATION-FLAGS 32 BYTE-FLAG! ;
: RELATION-SUBSTITUTED? ( ^relation -- bool ) RELATION-FLAGS 64 BYTE-FLAG? ;
: RELATION-SUBSTITUTED! ( bool ^relation -- ) RELATION-FLAGS 64 BYTE-FLAG! ;

\ The relation's triple item, lone, unfolded or keyed.
: HELD-ITEM ( ^relation -- nullable<item> )
   RELATION-TRIPLE @ MATCH held-triple
      none OF NULLABLE:NONE ENDOF
      lone OF NULLABLE:SOME ENDOF
      unfolded OF NULLABLE:SOME ENDOF
      keyed OF NULLABLE:SOME ENDOF
   ;MATCH ;

\ The relation's triple item as lone: a copy's, or a group's once folded.
: FOLDED-TRIPLE ( ^relation -- held-triple<item> )
   HELD-ITEM MATCH nullable
      none OF HELD-TRIPLE-NONE ENDOF
      some OF HELD-TRIPLE-LONE ENDOF
   ;MATCH ;

: BINDING-ALWAYS? ( ^binding -- bool ) 1 BINDING-FLAG? ;
: BINDING-ALWAYS! ( bool ^binding -- ) 1 BINDING-FLAG! ;
\ Whether b is bound always to one constant term.
: CONSTANT-BINDING? ( ^binding -- bool )
   {: b:^ :} b BINDING-ALWAYS? b BINDING-TERM @ STR:LEN 0<> and ;
: BINDING-MERGED? ( ^binding -- bool ) 2 BINDING-FLAG? ;
: BINDING-MERGED! ( bool ^binding -- ) 2 BINDING-FLAG! ;
: BINDING-PAIR? ( ^binding -- bool ) 4 BINDING-FLAG? ;
: BINDING-PAIR! ( bool ^binding -- ) 4 BINDING-FLAG! ;
\ Whether sql reads a column under a FROM item's alias, guarded or not, or a
\ union branch's constant or NULL; with a spread, each of its parts is one.
: BINDING-COLUMN? ( ^binding -- bool ) 8 BINDING-FLAG? ;
: BINDING-COLUMN! ( bool ^binding -- ) 8 BINDING-FLAG! ;
\ Whether sql is the description text's own literal; setting other sql
\ clears it.
: BINDING-LITERAL? ( ^binding -- bool ) 16 BINDING-FLAG? ;
: BINDING-LITERAL! ( bool ^binding -- ) 16 BINDING-FLAG! ;
\ Whether sql is a constant made NULL where a column of its FROM is, so NULL
\ where that FROM's columns are, as a column is; setting other sql clears it.
: BINDING-WITNESSED? ( ^binding -- bool ) 32 BINDING-FLAG? ;
: BINDING-WITNESSED! ( bool ^binding -- ) 32 BINDING-FLAG! ;

\ Whether some branch of the union whose column it is binds none of it, or
\ a branch after the first made the column.
: BINDING-SKIPPED? ( ^binding -- bool ) 64 BINDING-FLAG? ;
: BINDING-SKIPPED! ( bool ^binding -- ) 64 BINDING-FLAG! ;
\ Whether the union column's parts are cast to their shapes' types, as its
\ branches bind it through different roots or a branch's parts are cast.
: BINDING-TYPED? ( ^binding -- bool ) 128 BINDING-FLAG? ;
: BINDING-TYPED! ( bool ^binding -- ) 128 BINDING-FLAG! ;
\ Whether evaluating sql can raise: a copied value, or a column PostgreSQL
\ may pull up to one.
: BINDING-RAISES? ( ^binding -- bool ) 256 BINDING-FLAG? ;
: BINDING-RAISES! ( bool ^binding -- ) 256 BINDING-FLAG! ;
\ Whether an index serves `=` on sql, as on a bare column its store indexes.
: BINDING-INDEXED? ( ^binding -- bool ) 512 BINDING-FLAG? ;
: BINDING-INDEXED! ( bool ^binding -- ) 512 BINDING-FLAG! ;
\ Whether sql reads a table past an OFFSET 0 fence, which no `=` written
\ outside the fence reaches, other than a `rows` read's fence by key, which
\ a row outside reads again by the key alone.
: BINDING-FENCED? ( ^binding -- bool ) 1024 BINDING-FLAG? ;
: BINDING-FENCED! ( bool ^binding -- ) 1024 BINDING-FLAG! ;
\ Whether every value of sql comes from a read by key: of a `rows` F by a
\ constant or a list, or by the meeting with a binding that is by key.
: BINDING-BY-KEY? ( ^binding -- bool ) 2048 BINDING-FLAG? ;
: BINDING-BY-KEY! ( bool ^binding -- ) 2048 BINDING-FLAG! ;
\ Whether a triple joined the variable to a constant, or to a variable its
\ group's FILTERs fix or its relation binds to one; set as the triple joins.
: BINDING-ANCHORED? ( ^binding -- bool ) 4096 BINDING-FLAG? ;
: BINDING-ANCHORED! ( bool ^binding -- ) 4096 BINDING-FLAG! ;
\ Whether b's value may be named where read twice: a lateral evaluates it on
\ every row, so one that can raise is not.
: NAMEABLE? ( ^binding -- bool )
   {: b:^ :} b BINDING-MERGED? b BINDING-RAISES? 0= and ;

\ Whether the item joins its group's relation.
: JOINED-ITEM? ( ^item -- bool )
   ITEM-KIND @ MATCH kind
      triple OF true ENDOF
      union OF true ENDOF
      table OF true ENDOF
      values OF true ENDOF
      narrowing OF false ENDOF
      optional OF false ENDOF
      minus OF false ENDOF
      bind OF false ENDOF
      path-walk OF false ENDOF
   ;MATCH ;

: JOINED-TRIPLE? ( ^item -- bool )
   ITEM-KIND @ {: k:kind :} k KIND-TRIPLE KIND-EQ k KIND-UNION KIND-EQ or ;

\ The rows a once group folds first, table with columns cols. Where bounds,
\ the group's walks step only from their values.
STRUCTURE anchor DERIVE addr
   FIELD group n
   FIELD table ^rel
   FIELD cols ^VEC:vector<binding>
   FIELD node n  \ the variable whose values the table's one column holds
   FIELD bounds bool
;STRUCTURE

\ A keyed nest's call's key set: the keys its group has a solution for, none
\ where statically none; node is a node of the variable it reads.
STRUCTURE nest-set DERIVE addr
   FIELD call n
   FIELD node n
   FIELD set nullable<anchor>
;STRUCTURE

\ A walk's triple, the end it starts from (seed) and the end it reaches
\ (far); its CTEs are named name and a letter.
STRUCTURE walk DERIVE addr
   FIELD node n
   FIELD seed n
   FIELD far n
   FIELD inverse bool
   FIELD rest bool  \ the seed is an end the solutions so far bind
   \ The VALUES node whose column, by index, binds the seed always to
   \ terms, which are its seeds; else 0.
   FIELD values n
   FIELD column n
   FIELD each bool  \ it starts from each rest seed alone, its WITH its own
   FIELD op n
   FIELD operand n
   FIELD probed bool  \ a step from its ends may be a LATERAL probe
   FIELD name str
   FIELD pairs ^rel  \ the steps' table
   FIELD steps nullable<relation>  \ the steps' relation, none when empty
   FIELD a n  \ the variable of the steps' first end
   FIELD b n  \ the variable of the steps' second end
   FIELD body ^rel  \ the steps' query, which pairs reads or names
   FIELD once bool  \ pairs is a CTE
   \ The anchor whose values alone the steps start from; none where they
   \ start from any node.
   FIELD within nullable<anchor>
   FIELD start n  \ the form of the steps' first end
   FIELD end n  \ the form of the steps' second end
   FIELD rooted bool  \ the steps hold an, the start's columns of the end's root
   FIELD held bool  \ the seed is a given term only an may hold
   FIELD guarded bool  \ the steps hold ag beside an
   \ Bit k, one per store shape, set where every relation of the steps
   \ binds the start to columns of root k.
   FIELD roots ^n
   \ Bit k set where, in every relation, root k is the start's and only its
   \ columns may hold the seed, a given known term, for end root k.
   FIELD helds ^n
   \ Bit k set where a relation of the steps reads the start's columns of
   \ root k as one guarded part.
   FIELD guards ^n
   FIELD kind n  \ the seeds' form
   FIELD ctes ^ctes
   FIELD r ^cte  \ nameR, of a rest walk
   FIELD s ^cte  \ nameS, where SEEDS writes it
   FIELD w ^cte  \ nameW
   FIELD shared bool  \ its CTEs are the statement's
   FIELD graph str  \ a shared walk's active graph
   \ A rest walk's: its seed's variable, and whether its seeds are r's
   \ alone, unfiltered by the node test.
   FIELD var n
   FIELD noded bool
   \ The solutions are the seed set alone, and nothing reads the pairing.
   FIELD spent bool
   FIELD digest n  \ a rest walk's nameR's digest, names aside; 0 until asked
   FIELD key n  \ a shared walk's digest, equal for walks that share
;STRUCTURE

\ A level is a group or marks a MINUS's group, an EXISTS's (semi where written
\ whole and PostgreSQL pulls it up), a walk's steps or a query's solutions.
ENUM edge DERIVE eq group minus exists semi steps select ;ENUM

\ A compile's state. Gated, FROM items may meet maybe bindings in copies and a
\ read past MOST throws E-READS; ungated, neither happens.
ENUM gating DERIVE eq gated ungated ;ENUM

\ A GRAPH of a variable around the group compiling.
STRUCTURE graph-var DERIVE addr
   FIELD node n  \ the variable
   FIELD term str  \ the graph it is bound to
   FIELD under nullable<graph-var>  \ the one around it
   FIELD level n  \ the index of the level whose cell holds it
;STRUCTURE

\ A level's group-list cells besides its cell: unasked (tag 0, a zeroed
\ level's), none, ones all of one node, or ones of more than one node.
ENUM others
   VARIANT unasked ;VARIANT
   VARIANT alone ;VARIANT
   VARIANT shared FIELD node n ;VARIANT
   VARIANT mixed ;VARIANT
;ENUM

\ A pattern enclosing the one compiling. A marker's items and filters
\ are none.
STRUCTURE level DERIVE addr
   FIELD kind edge
   \ The group; a marker's MINUS, EXISTS call, steps' triple or query.
   FIELD node n
   \ A group's list cell or a query's projection cell compiled, else 0.
   FIELD cell n
   \ Whether a UNION chain or GRAPH compiles at the cell, each of its groups
   \ joining its arm as SPARQL joins the group.
   FIELD arms bool
   FIELD others others
   FIELD object n  \ the object of a triple's object list compiled, else 0
   \ The cell the next two were found for, else -1: the cell's part, and a
   \ triple part's object else 0.
   FIELD found n
   FIELD part n
   FIELD triple-object n
   \ A joined nested group's are its enclosing group's.
   FIELD items nullable<VEC:vector<item>>
   FIELD filters nullable<VEC:vector<n>>
   \ A group's: the EXISTS groups ITEMS added to its items, none until one.
   FIELD merged nullable<VEC:vector<n>>
   FIELD walk nullable<walk>  \ the walk whose pairs it compiles
   \ A group's: the enclosing items so far it was compiled with.
   FIELD given nullable<VEC:vector<item>>
   \ Its reach's columns: none until asked, empty for no reach.
   FIELD reach nullable<VEC:vector<binding>>
   FIELD reach-cte nullable<cte>  \ none for no reach
   \ A sub-SELECT's: whether the frame around reads each name it projects, in
   \ projection order; none until a scan first stops at the level.
   FIELD around nullable<VEC:vector<bool>>
   FIELD marker n  \ a group level's marker once walked, else UNKNOWN-MARKER
   \ An EXISTS call's: the fact bits its call was judged by, else 0.
   FIELD facts n
   \ A MINUS level's: whether its group holds a MINUS or an EXISTS call, where
   \ a union at the level may be screened.
   FIELD tested bool
;STRUCTURE

\ A level keeps its pushed kind until popped, and only the top pops, so an
\ answer walked at a group level holds while that level stands.
-2 constant UNKNOWN-MARKER

\ What a CTE point reads after it: by syntax number, non-zero where the frame
\ reads a name, and its count; by variable whether a blank is read.
STRUCTURE marks DERIVE addr
   FIELD names ^u8
   FIELD counts ^u8
   FIELD blanks ^u8
   FIELD adds n  \ what a read adds to its count, 0 for none
   FIELD all bool  \ the frame reads every variable
;STRUCTURE

\ What carrying marks up changed, step by step, so that they step back: a
\ step is a level, or for a SELECT's marks one of its expressions.
STRUCTURE undo DERIVE addr
   FIELD base n  \ the lowest step they step back to
   \ Per byte changed, oldest first: index * 16 + array * 4 + old byte, the
   \ arrays names, counts, blanks and the all flag; no byte passes 2.
   FIELD old ^VEC:vector<u32>
   \ Per step from base + 1 up, old's count before it.
   FIELD tops ^VEC:vector<u32>
;STRUCTURE

\ The marks of the levels from the scan's last to under, which hold while
\ the level above under stands, with no more set aside and the same GRAPHs.
STRUCTURE lower-marks DERIVE addr
   FIELD under n  \ -1 once ended, -2 - under once popped
   FIELD undo nullable<undo>  \ some once tracked: a pop steps them back
   FIELD set-aside n
   FIELD graph-stamp n
   FIELD marks ^marks  \ its blanks point into blanks
   \ A blank's mark for each variable made when they were found.
   FIELD blanks ^VEC:vector<u8>
;STRUCTURE

\ The reads a LATE loop judges r and each union's columns by: kept, all but
\ those of the unfolded items that read their columns alone, which are counted.
STRUCTURE loop-reads DERIVE addr
   FIELD kept nullable<lower-marks>
   \ by syntax number: the counted items reading it
   FIELD names ^VEC:vector<u16>
   FIELD blanks ^VEC:vector<u16>  \ by variable: the same for a blank
   FIELD cols ^VEC:vector<binding>  \ those of the union last joined by arms
   FIELD width n  \ r's SQL width while that union is the last
;STRUCTURE

\ A FILTER's reads in a read index: those numbered from up to to.
STRUCTURE filter-span DERIVE addr
   FIELD node n  FIELD from n  FIELD to n
;STRUCTURE

\ The reads of names at and below FILTERs, numbered in walk order and kept
\ by name.
STRUCTURE read-index DERIVE addr
   FIELD spans ^VEC:vector<filter-span>
   FIELD by-node nullable<VEC:vector<u32>>  \ the spans' index by node
   \ By name, where its reads start in places, the next name's where it ends.
   FIELD starts ^VEC:vector<u32>
   FIELD places ^VEC:vector<u32>  \ read numbers, by name then in walk order
;STRUCTURE

\ By naming key: query, if the query calls EXISTS, how often it names it less
\ the open EXISTS walk's namings, else 0; members, zero between uses.
STRUCTURE key-counts DERIVE addr
   FIELD query ^VEC:vector<u32>
   FIELD members ^VEC:vector<u32>
;STRUCTURE

\ An aggregate call node and its SQL. Nothing appends to sql once it is
\ stored.
STRUCTURE aggregate-call DERIVE addr
   FIELD node n
   FIELD digest n  \ the node's expression hash
   FIELD sql ^rel  \ the call within the grouped query, its column above
   FIELD always bool  \ no group leaves it unbound
   FIELD native n  \ its value's store shape, else GENERIC: sql is a term
;STRUCTURE

-1 constant NO-ROOT
-2 constant SOME-ROOT

\ What an expression is in a scope, decided from its operands' forms; it
\ holds no SQL.
STRUCTURE form DERIVE addr
   \ Its operand forms: a call's, an IN's or an operator's, or an `&&`'s or
   \ `||`'s arms, a slot none for an arm it holds no form of.
   FIELD args nullable<VEC:vector<nullable<form>>>
   \ A spread's part shapes, a term part's GENERIC last.
   FIELD roots nullable<VEC:vector<n>>
   FIELD shape u32  \ plus 2: its value's store shape, GENERIC or KNOWN
   \ Plus 2: a constant's root whose `in` keeps its exact term, else
   \ SOME-ROOT where a root holds the KNOWN term, else NO-ROOT.
   FIELD held u32
   \ Plus 2: the variable with a spread it reads, -1 for none, -2 for several
   \ or where it holds EXISTS or an aggregate.
   FIELD spread u32
   \ 0, or native text: 2 LCASE, UCASE or CONCAT of such, 3 a choice or STR
   \ holding a 2 or 3 one size may bound with it, else 1; or a FORM-TEXT@ mark.
   FIELD text u16
   FIELD chosen u8  \ the argument an IF's settled test selects, else 0
   FIELD flags u8
;STRUCTURE

\ A form's fields but roots, args and chosen are read and written only
\ through these words, straight-line but FORM-ARM so a caller may copy them.
: FORM-SHAPE@ ( ^form -- n ) FORM-SHAPE @ 2 - ;
: FORM-SHAPE! ( n ^form -- ) swap 2 + >U32 swap FORM-SHAPE ! ;
: FORM-HELD@ ( ^form -- n ) FORM-HELD @ 2 - ;
: FORM-HELD! ( n ^form -- ) swap 2 + >U32 swap FORM-HELD ! ;
: FORM-SPREAD@ ( ^form -- n ) FORM-SPREAD @ 2 - ;
: FORM-SPREAD! ( n ^form -- ) swap 2 + >U32 swap FORM-SPREAD ! ;

\ A leaf read from column K of its text's sub-SELECT is K's invert, stored as
\ 4 plus K (K < 32,768: two nodes a leaf) by x plus (3 - 2x), x out of 0-3.
: FORM-TEXT@ ( ^form -- n )
   FORM-TEXT @ dup dup + 3 swap - over 3 > bool>n and + ;

: FORM-TEXT! ( n ^form -- )
   swap dup dup + 3 swap - over 0< bool>n and + >U16 swap FORM-TEXT ! ;

: FORM-UNFLAGGED! ( ^form -- ) 0 swap FORM-FLAGS c! ;

\ No solution binds it.
: FORM-UNBOUND? ( ^form -- bool ) FORM-FLAGS 1 BYTE-FLAG? ;
: FORM-UNBOUND! ( bool ^form -- ) FORM-FLAGS 1 BYTE-FLAG! ;
\ Its value is an SQL boolean's.
: FORM-TEST? ( ^form -- bool ) FORM-FLAGS 2 BYTE-FLAG? ;
: FORM-TEST! ( bool ^form -- ) FORM-FLAGS 2 BYTE-FLAG! ;
\ NULL wherever its spread's variable is unbound.
: FORM-NULLS? ( ^form -- bool ) FORM-FLAGS 4 BYTE-FLAG? ;
: FORM-NULLS! ( bool ^form -- ) FORM-FLAGS 4 BYTE-FLAG! ;
\ A variable's or a constant's.
: FORM-ATOMIC? ( ^form -- bool ) FORM-FLAGS 8 BYTE-FLAG? ;
: FORM-ATOMIC! ( bool ^form -- ) FORM-FLAGS 8 BYTE-FLAG! ;
\ An `&&`'s or `||`'s, or holding one.
: FORM-CONNECTIVE? ( ^form -- bool ) FORM-FLAGS 16 BYTE-FLAG? ;
: FORM-CONNECTIVE! ( bool ^form -- ) FORM-FLAGS 16 BYTE-FLAG! ;
\ A call's, the most bytes its text can have found past the share, or within
\ it. Never a constant's: constants of other lengths may share its form.
: FORM-PAST? ( ^form -- bool ) FORM-FLAGS 32 BYTE-FLAG? ;
: FORM-PAST! ( bool ^form -- ) FORM-FLAGS 32 BYTE-FLAG! ;
: FORM-WITHIN? ( ^form -- bool ) FORM-FLAGS 64 BYTE-FLAG? ;
: FORM-WITHIN! ( bool ^form -- ) FORM-FLAGS 64 BYTE-FLAG! ;

\ An `&&`'s or `||`'s arm n, 0 or 1.
: FORM-ARM ( ^form n -- nullable<form> )
   {: f:^ i:n :}
   f FORM-ARGS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF i VEC:AT @ ENDOF
   ;MATCH ;

\ The form of the parent's operand i; a form that holds none stands for
\ each of its operands, else i is below ARG-COUNT.
: ARG-FORM ( ^form n -- ^form )
   {: f:^ i:n :}
   f FORM-ARGS @ MATCH nullable
      none OF f exit ENDOF
      some OF ENDOF
   ;MATCH
   i VEC:AT @ MATCH nullable none OF f ENDOF some OF ENDOF ;MATCH ;

\ How many operand forms it holds; never asked of an `&&` or `||`, which
\ answers 2 while it holds either arm.
: ARG-COUNT ( ^form -- n )
   FORM-ARGS @ MATCH nullable none OF 0 ENDOF some OF VEC:COUNT ENDOF ;MATCH ;

: LEAF? ( ^form -- bool ) FORM-TEXT@ 2 <> ;

: HOLDS-BUILT? ( ^form -- bool ) FORM-TEXT@ 3 = ;

\ Whether a constant is an IRI and, if not, its datatype IRI; its text is
\ node's, or for node -1 the value of its Results JSON text json.
STRUCTURE known-term DERIVE addr
   FIELD uri bool
   FIELD datatype str
   FIELD node n
   FIELD json str
;STRUCTURE

\ An active graph's every subject and object: the statement's CTE of
\ them, none when no source is in the graph, and the form of its k.
STRUCTURE node-set DERIVE addr
   FIELD graph str
   FIELD cte nullable<cte>
   FIELD kind n
;STRUCTURE

\ An active graph's node test for a key of form kind.
STRUCTURE node-test DERIVE addr
   FIELD graph str
   FIELD kind n
   FIELD test ^rel
;STRUCTURE

\ A type triple's constant object, matched by the `carries` key of the
\ slot at part of the triple whose row holds it, a node one item reads.
STRUCTURE type-match DERIVE addr
   FIELD triple n
   FIELD part n
   FIELD node n
;STRUCTURE

\ A store's call as the statement writes it, each string a parameter;
\ none until it is read.
STRUCTURE call-read DERIVE addr FIELD rel nullable<rel> ;STRUCTURE

\ The records fitting one predicate, subject, object and graph: fit-records
\ from first to the next fit's first, or to their count for the newest fit.
STRUCTURE fit DERIVE addr
   FIELD older u32  \ its chain's older fit's place plus 1, 0 for none
   FIELD p u16  \ the predicate's kept place
   FIELD s u16  \ the subject's kept place plus 1, 0 for a variable
   FIELD o u16  \ the object's, likewise
   FIELD graph u32
   FIELD first u32
;STRUCTURE

\ A VALUES node's column, one per column asked for; its terms are 0 where one
\ is UNDEF.
STRUCTURE data-set DERIVE addr
   FIELD values n
   FIELD column n
   FIELD terms n  \ a list, each row's
   FIELD cte nullable<cte>  \ of its terms, none until a test reads it
;STRUCTURE

\ A list's bindings by variable, the record and places in a region of its
\ own that lasts as long as the plan.
STRUCTURE finder DERIVE addr
   FIELD list ^VEC:vector<binding>  \ the list read in
   FIELD upto n  \ the list's bindings below upto are read in
   FIELD places ^VEC:vector<u16>  \ by variable: its first place plus 1
   FIELD next nullable<finder>  \ the plan's finder given back before it
;STRUCTURE

\ The relation the innermost FOLD-ALL joins into, and its finder once made.
ENUM folding
   VARIANT outside ;VARIANT
   VARIANT joining FIELD rel ^relation ;VARIANT
   VARIANT indexed FIELD rel ^relation FIELD finder ^finder ;VARIANT
;ENUM

\ A list of at most this many bindings is walked, not given a finder, which
\ takes a region and a slot per variable.
16 constant WALK-MOST

\ A binding of the substitution: below is its variable's next binder down,
\ 0 for none; always where it or one below binds on every row.
STRUCTURE binder DERIVE addr
   FIELD bound ^binding
   FIELD joined nullable<binding>  \ BINDER-BINDING's with merges, once asked
   FIELD chosen nullable<binding>  \ BINDER-BINDING's without, once asked
   FIELD below u32
   FIELD entry u32  \ the merge from 1 joined is or came up from, 0 for none
   FIELD always bool
;STRUCTURE

\ The substitution's bindings by variable, newest on top, in a region of its
\ own that ends with the last binder.
STRUCTURE substitution DERIVE addr
   FIELD region ^region
   FIELD binders ^VEC:vector<binder>  \ numbered from 1
   FIELD tops ^VEC:vector<u32>  \ by variable: its newest binder, 0 for none
   FIELD base n  \ binders numbered up to it lie under another's: hidden
;STRUCTURE

\ Values by node, open-addressed by HM:PROBE over cap cells each: a key's
\ value is never 0, which marks an empty cell.
STRUCTURE map DERIVE addr
   FIELD keys ^n  FIELD values ^n  FIELD cap n
;STRUCTURE

\ How a value's later reads count, in the work arena meanwhile: conjuncts not
\ counted, the item they count once from or -1, FILTERs counted in full there.
STRUCTURE later DERIVE addr
   FIELD uncounted nullable<VEC:vector<n>>
   FIELD fence n
   FIELD early nullable<VEC:vector<n>>
;STRUCTURE

\ An expression is written to out and reads the bindings in scope and the
\ aggregates.
STRUCTURE plan DERIVE addr
   FIELD syntax ^syntax
   FIELD store ^store
   \ Each key set's members, by its index in the store's.
   FIELD members ^VEC:vector<^VEC:vector<member>>
   \ Their fans, by the set's index and the member's place, none where the
   \ keys text gives none.
   FIELD fans nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>>
   FIELD share n  \ the bytes each value-building call's value may hold
   \ Parameter k's value: a term node, or the invert of its place in texted.
   FIELD arguments ^segs<n>
   FIELD texted ^segs<argument>  \ the parameters with a text
   FIELD strings interns  \ string and keys parameters' numbers by node and text
   FIELD rows-reads nullable<rows-read>  \ the newest rows read
   \ The open scan slots, newest first, in the statement's allocator: those
   \ no level written over has narrowed.
   FIELD scans nullable<scan-slot>
   FIELD fences nullable<kept-fence>  \ the newest closed fence that kept rows
   FIELD calls ^VEC:vector<call-read>  \ by the place in the store's calls
   \ By the place in the store's heads: its CTE, none until first read.
   FIELD head-ctes ^VEC:vector<nullable<cte>>
   \ By node PARSE made, each below 65,536: 16 bytes of MOST-MAPPED each.
   \ A term's parameter number, a variable or blank node's plan variable
   \ plus 1, an aggregate call's index in its query's aggregates plus 1, 0
   \ for none.
   FIELD numbers ^VEC:vector<u16>
   FIELD kept-places ^VEC:vector<u16>  \ its kept place plus 1, 0 for none
   \ By kept place, a triple part's or GRAPH's constant: its text's place
   \ in the store's texts, their count where the store states none.
   FIELD kept ^VEC:vector<u32>
   \ By key set, none until asked, then by kept place: the place of its
   \ key name among the set's members plus 1, 0 until asked.
   FIELD places ^VEC:vector<nullable<VEC:vector<u32>>>
   \ By node, NULL-PTR until a term is asked: where its entries in
   \ term-places start, plus 1; 0 until asked.
   FIELD term-starts ^VEC:vector<u32>
   \ By term asked, then by key set: the place of its key name among the
   \ set's members plus 1 where its keys there are not `{}`, else 0; times
   \ 2, plus 1 where the set has members and its keys are not one key.
   FIELD term-places ^VEC:vector<u32>
   \ By a fit's p, s, o and graph mixed and masked to the count, a power of
   \ two at least twice the fits': its chain's newest place plus 1, else 0.
   FIELD heads-of-fits ^VEC:vector<u32>
   FIELD fits ^VEC:vector<fit>
   FIELD fit-records ^VEC:vector<u32>
   FIELD variables ^VEC:vector<name>
   \ By a variable's frame and key mixed and masked to the count, a power of
   \ two no less than the variables': its chain's newest one plus 1, else 0.
   FIELD heads ^VEC:vector<u32>
   FIELD reads n
   FIELD nest-reads n
   FIELD gating gating  \ set before the compile, never changed
   FIELD exists bool  \ the syntax's, set before the compile
   FIELD rowed bool  \ a condition has a row, set as NEWEST-ROW! gives it
   FIELD serial n
   FIELD frame n  \ the variables'
   \ The sub-SELECT whose body compiles, 0 in the query's.
   FIELD selecting n
   FIELD graph str  \ the active graph's text, empty for the default graph
   \ The GRAPHs of a variable around the branch compiling, innermost first.
   FIELD graphs nullable<graph-var>
   \ Fresh each time graphs gains a GRAPH, whose record a later one's may
   \ reuse.
   FIELD graph-stamp n
   FIELD out ^rel
   \ The test node a condition's root reaches through `&&` and `||` alone, 0
   \ outside a condition.
   FIELD condition n
   \ The test node +CONJUNCTS writes as a whole WHERE conjunct, else 0.
   FIELD conjunct n
   \ Whether an EXISTS neither a whole conjunct nor its NOT, holding no WITH,
   \ which PostgreSQL plans twice, was written since the innermost one began.
   FIELD unjoined bool
   \ The substitution the innermost EXISTS pushed, none outside an EXISTS.
   FIELD pushed nullable<layer>
   \ The first screen record of the innermost EXISTS's body, 0 outside one.
   FIELD first-screen n
   \ Whether the innermost EXISTS's body filled a screen, and one whose
   \ union reads no variable pushed binds.
   FIELD screened bool
   FIELD unmet bool
   \ Whether the innermost EXISTS's body met its substitution by built terms.
   FIELD term-met bool
   \ Whether a term-keyed semi join pulled up into this body probes unions
   \ whose records it marks.
   FIELD probed bool
   \ The innermost EXISTS's gates on its outer bindings; none outside an
   \ EXISTS or where it records none.
   FIELD outer-gates nullable<VEC:vector<outer-gate>>
   \ The unions' screen records, by the order opened; one is cut once nothing
   \ outside can reach its union.
   FIELD screens ^VEC:vector<screen>
   \ The screens count where the FROM of the relation compiled now began.
   FIELD from-screen n
   \ The record of the union whose arms compile now, -1 outside any.
   FIELD owner n
   FIELD subplans n  \ the EXISTS calls written as subqueries
   FIELD scope nullable<layer>
   FIELD outer nullable<layer>  \ the substitution, none outside EXISTS
   FIELD substitution nullable<substitution>  \ outer's, none with no binder
   FIELD folding folding
   FIELD finders nullable<finder>  \ those given back, newest first
   \ The finder of the list the innermost +FILTERS tests, where it has one.
   FIELD testing nullable<finder>
   \ The relation the FILTERs being written test, in its WHERE or, from +ON,
   \ in the ON of its LEFT JOIN; none outside such a write and while an
   \ EXISTS compiles its group.
   FIELD filtering nullable<relation>
   \ The group whose FILTERs ITEMS may merge as EXISTS-MERGED? says: the
   \ innermost EXISTS call's, or one merged into it; 0 outside an EXISTS.
   FIELD merging n
   \ The group compiled unsubstituted for an EXISTS answered once; 0 outside.
   FIELD once n
   \ The anchor of that group; none outside.
   FIELD anchor nullable<anchor>
   \ The key sets of the keyed nests' calls written so far.
   FIELD nests ^VEC:vector<nest-set>
   \ An alias of the solution a volatile EXISTS is tested over, set while its
   \ test or value is written; empty outside.
   FIELD row str
   \ The innermost frame's, EXISTS's or union branch's, none outside all.
   FIELD region nullable<region>
   \ The leaves' region, none outside every nested group: the leaves grow
   \ while regions nested in the frame's are open, so they nest apart.
   FIELD leaf-region nullable<region>
   \ The region the group's union items hold their branches in, none until
   \ the first.
   FIELD unions nullable<region>
   FIELD ctes ^ctes  \ the statement's
   \ Where a walk's CTEs that read an enclosing row go: the innermost
   \ EXISTS's whose text reads one, else the statement's.
   FIELD home ^ctes
   FIELD aggregates ^VEC:vector<aggregate-call>
   FIELD constant known-term  \ a node's term, refilled by each call
   FIELD key-name ^VEC:vector<u8>  \ a constant's key name, refilled per call
   \ A known term's text where the query holds no copy, refilled per call.
   FIELD known-text ^VEC:vector<u8>
   FIELD sets ^VEC:vector<node-set>  \ the node CTEs written, one per graph
   FIELD tests ^VEC:vector<node-test>  \ built, one per graph and key kind
   \ The shared walks written, none equal to another: a walk read several
   \ times, or on each outer row of a subquery, is computed once. Their
   \ index by key, none while a scan costs less, and the renaming that pairs
   \ a rest walk's columns with one written before, none until two rests
   \ compare.
   FIELD walks ^VEC:vector<^walk>
   FIELD walk-index nullable<VEC:vector<u32>>
   FIELD renaming nullable<renaming>
   \ The merged bindings of maybe binding pairs; a frame's close drops those
   \ made in it, since a cut rel's address may be reused.
   FIELD merges ^VEC:vector<merged>
   \ merges' entry numbers, from 1, by key; none while there are none.
   FIELD merge-index nullable<VEC:vector<u32>>
   \ The statement's texts, or while a union's branches, an argument
   \ written apart or a work binding's value build in a region, that
   \ region's transient texts.
   FIELD texts ^texts
   \ The texts of a column's rels and a new relation's FROM: the statement's,
   \ the innermost frame's framed, or while a walk relabels, scratch texts.
   FIELD leaves ^texts
   \ The plan's allocator: the syntax's arena's, the statement's lasting one
   \ under IN-STATEMENT, or while a build runs in a region, that region's.
   FIELD al ^ALLOC:allocator
   FIELD statement ^texts  \ the lasting texts
   \ The blocks ended regions and outgrown records give back, which every
   \ region and the statement's lasting allocator take first.
   FIELD spare nullable<block>
   \ The spreads folds gave back, handed out again before a new one is made.
   FIELD spreads ^VEC:vector<^spread>
   FIELD writer ^JSON:writer
   FIELD datatype-members ^VEC:vector<datatype-member>  \ one per datatype met
   \ One per group whose VALUES were asked, none before the first, and their
   \ index by group node, none while a scan costs less.
   FIELD gathered nullable<VEC:vector<gathered>>
   FIELD gathered-index nullable<VEC:vector<u32>>
   \ By variable, the stamp of the LINKED-END pass that last marked it.
   FIELD links ^VEC:vector<n>
   FIELD stamp n  \ the last fresh stamp given
   FIELD empty ^rel  \ shared by every placeholder binding
   \ The condition `false`, with its digest.
   FIELD false ^condition
   \ Refilled for each derived table column met into a scope; a meet keeps
   \ no pointer to it.
   FIELD column ^binding
   FIELD fresh nullable<VEC:vector<n>>  \ the variables a path's `x/y` joins on
   FIELD later nullable<later>  \ none outside LATER-READS's count
   FIELD cursors ^cursors
   \ The patterns enclosing the one compiling, outermost first.
   FIELD levels ^VEC:vector<level>
   FIELD steps n  \ how many of levels are a walk's steps
   \ By level depth, the parts after the cell the level there last found, in
   \ order; none until a level there first finds one.
   FIELD afters ^VEC:vector<nullable<VEC:vector<n>>>
   FIELD marks ^marks  \ in the work arena until the CTE point cuts it
   \ The marks a carry writes in place, each change logged in undo;
   \ NULL-PTR outside a carry.
   FIELD tracked ^marks
   FIELD undo ^undo
   \ Kept by a full walk, below the group under the top; none until kept.
   FIELD lower nullable<lower-marks>
   FIELD upper nullable<lower-marks>  \ the newest kept, none until kept
   \ Kept by a SELECT level at its cell, none until kept: under counts the
   \ expressions after the cell they hold, logged one step each.
   FIELD select nullable<lower-marks>
   FIELD select-cell n  \ the cell they are at
   FIELD select-frame n  \ the level's
   \ Whether the reads before the expressions count once.
   FIELD select-once bool
   FIELD read-index nullable<read-index>  \ none until a scan needs one
   FIELD counts nullable<key-counts>  \ none until asked
   FIELD loop nullable<loop-reads>  \ none until a union joins by arms
   \ The highest level whose group is whole, else lower: a query's WHERE, or
   \ at the cell of a whole group whose list holds that cell alone.
   FIELD whole n
   \ The folding group's FILTERs as GROUP collected them, then the VALUES
   \ +JOINED-VALUES finds apart; none outside a group's fold.
   FIELD collected nullable<VEC:vector<n>>
   FIELD data-sets ^VEC:vector<^data-set>
   FIELD eq-lists ^VEC:vector<n>
   FIELD optional n  \ the OPTIONAL's group being compiled, else 0
   \ The relation an OPTIONAL's trail folds into, none outside that fold.
   FIELD unfolding nullable<relation>
   \ The node whose compile runs.
   FIELD node n
   \ The OPTIONALs set aside to join after the slice, in fold order but for
   \ those that share a row, which follow the first of them.
   FIELD after-slice ^VEC:vector<^item>
   \ The `lookup` joins' late joins, one per text, and their index by the
   \ text's digest, none while a scan costs less; by the statement's
   \ allocator, as they outlive a region.
   FIELD late-joins ^VEC:vector<^late-join>
   FIELD late-index nullable<VEC:vector<u32>>
   \ The OPTIONALs' own `lookup` joins, none until the first; by the
   \ statement's allocator, as they outlive a region.
   FIELD own-joins nullable<VEC:vector<own-join>>
   \ By EXISTS call, the bits EXISTS-FACTS found; none before the first
   \ EXISTS+, by the statement's allocator.
   FIELD facts nullable<map>
   \ The type constants narrowing moved into triples' rows, none until the
   \ first.
   FIELD type-matches nullable<VEC:vector<type-match>>
;STRUCTURE

\ PLAN-FACTS' bits of an EXISTS call; FACT-BOUND: a pattern of its level reads
\ a variable bound outside it, so each of its runs reads about one row.
1 constant FACT-SHAPED
2 constant FACT-OWN
4 constant FACT-FAR
8 constant FACT-BOUND

\ The bits PLAN-FACTS holds for the EXISTS call, 0 for a call it lacks.
: FACT-BITS ( ^plan n -- n )
   {: plan call:n :}
   plan PLAN-FACTS @ MATCH nullable
      none OF 0 ENDOF
      some OF {: m:^ :}
         m MAP-KEYS @ m MAP-VALUES @ m MAP-CAP @ call HM:PROBE cells
         m MAP-VALUES @ + @
      ENDOF
   ;MATCH ;

\ The expression as an SQL condition by its form, FORM-OF's: true where its
\ effective boolean value is, else false or NULL, which WHERE and ON drop alike.
defer SQL-TEST ( ^plan n nullable<form> -- )
\ The expression's form in the scope, in the work arena. It writes nothing.
defer FORM-OF ( ^plan n -- ^form )
\ Appends the expression's term, written by its form, FORM-OF's.
defer TERM-OF+ ( ^plan n ^form -- )
\ Appends the expression's value.
defer +VALUE-OF ( ^plan ^rel n -- )
\ The binding becomes an expression's value, written by its form, FORM-OF's.
defer VALUE-AT ( ^plan n ^form ^binding -- )
\ Whether b's value is bound, as SQL.
defer +IS-BOUND ( ^plan ^binding -- )
\ A group's `{ SELECT ... }`, the node, as a joined item.
defer SUBQUERY-ITEM ( ^plan ^VEC:vector<item> n -- )
\ A group's relation before its FILTERs, and the FILTER nodes; the
\ given items narrow it.
defer GROUP-SQL ( ^plan n nullable<VEC:vector<item>>
      -- ^relation ^VEC:vector<n> )

: TREE ( ^plan -- ^syntax ) PLAN-SYNTAX @ ;

: AL ( ^plan -- ^ALLOC:allocator ) PLAN-AL @ ;

: WORK-ARENA ( ^plan -- ^ARENA:arena ) TREE SYNTAX-WORK @ ;

\ A region of the syntax's arena, nested in none.
: OWN-REGION ( ^plan -- ^region )
   {: plan :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION ;

\ A region nested in into, or of its own where into is none.
: REGION-IN ( ^plan nullable<region> -- ^region )
   MATCH nullable
      none OF OWN-REGION ENDOF
      some OF nip SUB-REGION ENDOF
   ;MATCH ;

: NESTED-REGION ( ^plan -- ^region ) dup PLAN-REGION @ REGION-IN ;

\ The shape of FORM-OF the expression, the work arena cut back after.
: FORM-SHAPE-OF ( ^plan n -- n )
   {: plan e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF FORM-SHAPE@ work mark ARENA:CUT ;

\ Cuts the work arena back to m0 where it stands at m1: the forms lie
\ between, and the writing left nothing above them.
: DROP-FORMS ( ^plan n n -- )
   {: plan m0:n m1:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK m1 = if work m0 ARENA:CUT then ;

\ Whether a form's value is native or has a spread.
: VALUED? ( ^form -- bool )
   dup FORM-SHAPE@ 0< 0= swap FORM-ROOTS @ NULLABLE:SOME? or ;

\ Level l's other cells, by a walk of its group's list that stops at a
\ second node; the cell is in the list once at most.
: WALK-OTHERS ( ^plan ^level -- others )
   {: plan l:^ :}
   plan TREE {: state :}
   l LEVEL-CELL @ {: cell:n :}
   state l LEVEL-NODE @ NODE-A@
   dup cell = if state swap NODE-B@ then {: first:n :}
   first 0= if OTHERS-ALONE exit then
   state first NODE-A@ {: node:n :}
   state first NODE-B@ begin dup 0<> while
      {: list:n :}
      list cell <> state list NODE-A@ node <> and
      if OTHERS-MIXED exit then
      state list NODE-B@
   repeat drop node OTHERS-SHARED ;

\ Whether the list of level l's group holds no cell but its cell and picks's.
: CELL-ALONE? ( ^plan ^level n -- bool )
   {: plan l:^ picks:n :}
   l LEVEL-OTHERS @ MATCH others
      unasked OF
         plan l WALK-OTHERS l LEVEL-OTHERS !  plan l picks RECURSE
      ENDOF
      alone OF true ENDOF
      shared OF picks = ENDOF
      mixed OF false ENDOF
   ;MATCH ;

\ The query whose solutions level l compiles, else 0.
: LEVEL-QUERY ( ^level -- n )
   {: l:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF 0 ENDOF
      minus OF 0 ENDOF
      exists OF 0 ENDOF
      semi OF 0 ENDOF
      steps OF 0 ENDOF
      select OF l LEVEL-NODE @ ENDOF
   ;MATCH ;

\ Whether a walk's steps enclose the compile: the steps' table meets each
\ walked row's start, a given end PostgreSQL pushes into each branch.
: IN-STEPS? ( ^plan -- bool ) PLAN-STEPS @ 0<> ;

\ Whether the compile is in a nest: an EXISTS's or a MINUS's group inside
\ another's.
: IN-NEST? ( ^plan -- bool )
   PLAN-LEVELS @ {: ls:^ :}
   0 ls VEC:COUNT 0 ?do
      ls i VEC:AT LEVEL-KIND @ {: k:edge :}
      k EDGE-EXISTS EDGE-EQ k EDGE-SEMI EDGE-EQ or k EDGE-MINUS EDGE-EQ or
      if 1+ dup 2 = if drop true unloop exit then then
   loop drop false ;

\ Whether the top level's part, the VALUES picks aside, is all that a query's
\ WHERE holds, each group between alone in the one around it.
: WHOLE-WHERE? ( ^plan n -- bool )
   {: plan picks:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT {: k:n :}
   k 0= if false exit then
   ls k 1- VEC:AT {: l:^ :}
   l LEVEL-ITEMS @ NULLABLE:SOME? 0= if l LEVEL-QUERY 0<> exit then
   plan PLAN-WHOLE @ k 1- = if plan l picks CELL-ALONE? else false then ;

\ A level stays until the word that pushed it pops it; a pop caps the whole
\ level at the new top, so the pusher of a sub-SELECT's marker restores it.
: PUSH-LEVEL ( ^plan edge n nullable<VEC:vector<item>>
      nullable<VEC:vector<n>> -- )
   {: plan kind:edge node:n items filters :}
   plan PLAN-LEVELS @ {: ls:^ :}
   items NULLABLE:SOME? if
      plan 0 WHOLE-WHERE? if ls VEC:COUNT plan PLAN-WHOLE ! then
   then
   kind EDGE-STEPS EDGE-EQ if 1 plan PLAN-STEPS +! then
   ls VEC:PUSH {: l:^ :}
   UNKNOWN-MARKER l LEVEL-MARKER !  -1 l LEVEL-FOUND !
   kind l LEVEL-KIND ! node l LEVEL-NODE !
   items l LEVEL-ITEMS ! filters l LEVEL-FILTERS !
   NULLABLE:NONE l LEVEL-MERGED !
   NULLABLE:NONE l LEVEL-WALK ! NULLABLE:NONE l LEVEL-GIVEN !
   NULLABLE:NONE l LEVEL-REACH ! NULLABLE:NONE l LEVEL-REACH-CTE !
   NULLABLE:NONE l LEVEL-AROUND !  false l LEVEL-TESTED ! ;

\ Level k's marker where a walk down stops at it, else UNKNOWN-MARKER.
: LEVEL-MARK ( ^VEC:vector<level> n -- n )
   {: ls:^ k:n :}
   k 0< if -1 exit then
   ls k VEC:AT {: l:^ :}
   l LEVEL-MARKER @ dup UNKNOWN-MARKER <> if exit then drop
   l LEVEL-KIND @ EDGE-GROUP EDGE-EQ if UNKNOWN-MARKER else k then ;

\ The first level below top whose mark is known: its index and its mark.
: MARK-BELOW ( ^VEC:vector<level> n -- n n )
   {: ls:^ top:n :}
   top begin 1- ls over LEVEL-MARK dup UNKNOWN-MARKER = while drop repeat ;

\ Group level top's marker when it keeps none: walk down until a level answers,
\ then keep the answer in each level above that one.
: WALK-MARKER ( ^VEC:vector<level> n -- n )
   {: ls:^ top:n :}
   ls top MARK-BELOW {: at:n mark:n :}
   top 1+ at 1+ ?do mark ls i VEC:AT LEVEL-MARKER ! loop
   mark ;

\ The index of the innermost level that is not a group's, -1 when all are.
: MARKER ( ^plan -- n )
   PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: top:n :}
   top 0< if -1 exit then
   ls top VEC:AT {: l:^ :}
   l LEVEL-KIND @ EDGE-GROUP EDGE-EQ 0= if top exit then
   l LEVEL-MARKER @ dup UNKNOWN-MARKER <> if exit then drop
   ls top WALK-MARKER ;

: LOWER-POPPED ( nullable<lower-marks> n -- )
   {: kept left:n :}
   kept MATCH nullable
      none OF ENDOF
      some OF {: lm:^ :}
         lm LOWER-MARKS-UNDER @ {: at:n :}
         at 1+ left >= if -2 at - lm LOWER-MARKS-UNDER ! then
      ENDOF
   ;MATCH ;

\ The index of the level whose group made level k's items: below k
\ while a joined nested group's are its enclosing group's.
: ITEMS-LEVEL ( ^VEC:vector<level> n -- n )
   {: ls:^ k:n :}
   k begin
      dup 0 > if
         dup ls swap VEC:AT LEVEL-ITEMS @
         over 1- ls swap VEC:AT LEVEL-ITEMS @ =
      else false then
   while 1- repeat ;

\ Array arr of marks m, as an undo numbers them.
: MARKS-ARRAY ( ^marks n -- ^u8 )
   {: m:^ arr:n :}
   arr 0= if m MARKS-NAMES @ exit then
   arr 1 = if m MARKS-COUNTS @ exit then
   m MARKS-BLANKS @ ;

\ The undo entry that logs byte k of marks array arr holding was.
: UNDO-ENTRY ( n n n -- n )
   {: was:n arr:n k:n :} k 16 * arr 4 * + was + ;

\ The byte of marks m that undo entry e logs, unless e logs the all flag.
: ENTRY-BYTE ( ^marks n -- ^u8 )
   {: m:^ e:n :} m e 2 rshift 3 and MARKS-ARRAY e 4 rshift + ;

\ Steps tracked marks back to step new, below their under, the bytes logged
\ restored newest first so a byte logged twice takes its oldest value.
: UNDO-TO ( ^lower-marks ^undo n -- )
   {: lm:^ u:^ new:n :}
   new u UNDO-BASE @ - {: idx:n :}
   idx 0< if -1 lm LOWER-MARKS-UNDER ! exit then
   u UNDO-OLD @ {: old:^ :}  u UNDO-TOPS @ {: tops:^ :}
   tops idx VEC:AT @ {: mark:n :}
   lm LOWER-MARKS-MARKS @ {: m:^ :}
   old VEC:COUNT {: end:n :}
   end mark ?do
      old end 1- i - mark + VEC:AT @ {: e:n :}
      e 3 and {: was:n :}  e 2 rshift 3 and {: arr:n :}
      arr 3 = if was 0<> m MARKS-ALL !
      else was >U8 m e ENTRY-BYTE c! then
   loop
   old mark VEC:RESIZE-N  tops idx VEC:RESIZE-N  new lm LOWER-MARKS-UNDER ! ;

\ Steps tracked marks back for a pop.
: STEP-BACK ( ^lower-marks ^undo ^VEC:vector<level> -- )
   {: lm:^ u:^ ls:^ :}
   lm u ls ls VEC:COUNT 1- ITEMS-LEVEL 1- UNDO-TO ;

\ Ends lower marks whose level above is popped, or steps tracked ones back.
: LOWER-BACK ( nullable<lower-marks> ^VEC:vector<level> -- )
   {: kept ls:^ :}
   kept MATCH nullable
      none OF ENDOF
      some OF {: lm:^ :}
         lm LOWER-MARKS-UNDER @ 1+ ls VEC:COUNT >= if
            lm LOWER-MARKS-UNDO @ MATCH nullable
               none OF -1 lm LOWER-MARKS-UNDER ! ENDOF
               some OF lm swap ls STEP-BACK ENDOF
            ;MATCH
         then
      ENDOF
   ;MATCH ;

: POP-LEVEL ( ^plan -- )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls ls VEC:COUNT 1- VEC:AT LEVEL-KIND @ EDGE-STEPS EDGE-EQ
   if -1 plan PLAN-STEPS +! then
   ls ls VEC:COUNT 1- VEC:RESIZE-N
   plan PLAN-LOWER @ ls LOWER-BACK
   plan PLAN-UPPER @ ls VEC:COUNT LOWER-POPPED
   plan PLAN-WHOLE @ ls VEC:COUNT 1- min plan PLAN-WHOLE ! ;

\ Valid until the next push.
: TOP-LEVEL ( ^plan -- ^level )
   PLAN-LEVELS @ dup VEC:COUNT 1- VEC:AT ;

\ The folding group's pending FILTERs.
: GROUP-FILTERS ( ^plan -- nullable<VEC:vector<n>> ) TOP-LEVEL LEVEL-FILTERS @ ;

: SET-ASIDE? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-AFTER-SLICE @ {: late:^ :}
   late VEC:COUNT 0 ?do
      late i VEC:AT @ it = if true unloop exit then
   loop false ;

\ A record made here is read only until the word that asked for it
\ returns; that word, or one around it, cuts the work arena back.
: WORK-AL ( ^plan -- ^ALLOC:allocator ) WORK-ARENA ARENA:ALLOCATOR ;

: TEXTS ( ^plan -- ^texts ) PLAN-TEXTS @ ;

\ TEXTS's allocator: a CTE list lives until its WITH is written.
: SQL-AL ( ^plan -- ^ALLOC:allocator ) TEXTS TEXTS-AL @ ;

\ Runs q with TEXTS ts and AL its allocator, then puts both back.
: IN-TEXTS ( ^plan ^texts [ -- ] -- )
   {: plan ts:^ q :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   ts TEXTS-AL @ plan PLAN-AL ! ts plan PLAN-TEXTS !
   q execute al plan PLAN-AL ! was plan PLAN-TEXTS ! ;

\ Runs q as IN-TEXTS does and answers the rel q makes, a rel of ts.
: IN-TEXTS-REL ( ^plan ^texts [ -- ^rel ] -- ^rel )
   {: plan ts:^ q :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   ts TEXTS-AL @ plan PLAN-AL ! ts plan PLAN-TEXTS !
   q execute al plan PLAN-AL ! was plan PLAN-TEXTS ! ;

\ Runs q as IN-TEXTS does and answers the bindings q makes, of ts.
: IN-TEXTS-BINDINGS
   ( ^plan ^texts [ -- ^VEC:vector<binding> ] -- ^VEC:vector<binding> )
   {: plan ts:^ q :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   ts TEXTS-AL @ plan PLAN-AL ! ts plan PLAN-TEXTS !
   q execute al plan PLAN-AL ! was plan PLAN-TEXTS ! ;

\ A binding in the work arena, the region of its own stack its value's
\ records and SQL are made in, and the marks the binding is cut by.
: WORK-BINDING ( ^plan -- ^binding ^region n n )
   {: plan :} plan WORK-ARENA {: work:^ :} work ARENA:MARK {: m0:n :}
   plan WORK-AL [type] binding ALLOC:NEW plan OWN-REGION
   m0 work ARENA:MARK ;

\ Runs q with TEXTS scratch texts of a work binding's region rg and AL
\ its allocator.
: IN-WORK ( ^plan ^region [ -- ] -- )
   {: plan rg:^ q :}
   plan rg REGION-ALLOCATOR NEW-TRANSIENT q IN-TEXTS ;

: WORK-VALUE ( ^plan n ^form -- ^binding ^region n n )
   {: plan e:n f:^ :} plan WORK-BINDING {: b:^ rg:^ m0:n m1:n :}
   plan rg [: plan e f b VALUE-AT ;] IN-WORK b rg m0 m1 ;

\ Ends a work binding: its region, then DROP-FORMS by its marks.
: END-WORK ( ^plan ^region n n -- )
   {: plan rg:^ m0:n m1:n :} rg END-REGION plan m0 m1 DROP-FORMS ;

\ Runs q with AL and TEXTS the statement's, for what the plan reads after
\ the region q may run in ends.
: IN-STATEMENT ( ^plan [ -- ] -- )
   {: plan q :}
   plan plan PLAN-STATEMENT @ q IN-TEXTS ;

\ Lists last in the statement's WITH a CTE of the name, how its body is
\ written and the body, a rel of the statement's texts; answers it.
: +STATEMENT-CTE ( ^plan str cte-as ^rel -- ^cte )
   {: plan name:str as:cte-as body:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ plan PLAN-CTES @ name as body +CTE ;

: NEW-SQL ( ^plan -- ^rel ) TEXTS NEW-REL ;

\ An empty clause of the allocator.
: CLAUSE-IN ( ^plan ^ALLOC:allocator -- ^clause )
   {: plan al:^ :}
   al [type] clause ALLOC:NEW {: c:^ :}
   al 0 [type] condition VEC:NEW c CLAUSE-CONDITIONS !
   al 0 [type] col VEC:NEW c CLAUSE-COLS !
   NULL-PTR c CLAUSE-TEXTS ! al c CLAUSE-AL ! c ;

\ The rel the clause records for a: a itself where it stays or is of the
\ clause's allocator, else a copy in the clause's texts, as a scratch rel's
\ region may end before the clause.
: CLAUSE-REL ( ^clause ^rel -- ^rel )
   {: c:^ a:^ :}
   a STAYS? if a exit then
   a REL-TEXTS @ TEXTS-AL @ c CLAUSE-AL @ = if a exit then
   c CLAUSE-TEXTS @ {: ts:^ :}
   ts NULL-PTR = if
      c CLAUSE-AL @ NEW-TRANSIENT {: new:^ :} new c CLAUSE-TEXTS ! new
   else ts then NEW-REL {: v:^ :} v a +REL v ;

\ The digest of a condition equal to no other: its text's address, mixed.
: OWN-DIGEST ( ^rel -- n ) PTR>N HM:HASH64 ;

\ The condition's digest h for its rel a recorded as k: k's own where h was
\ a's, as OWN-DIGEST is read back from the rel.
: RECORDED-DIGEST ( n ^rel ^rel -- n )
   {: h:n a:^ k:^ :} h a OWN-DIGEST = if k OWN-DIGEST else h then ;

\ A copy of the vector in the allocator.
: COPY-VEC ( ^ALLOC:allocator ^VEC:vector<t> width<t>
      -- ^VEC:vector<t> )
   {: al:^ v:^ w :}
   v VEC:COUNT {: k:n :}
   al k w VEC:NEW-N {: c:^ :} k 0= if c exit then
   v 0 VEC:AT BYTE-VIEW c 0 VEC:AT BYTE-VIEW k w width>n * BYTE-COPY c ;

\ A copy of the index in the allocator.
: COPY-INDEX ( ^ALLOC:allocator nullable<VEC:vector<u32>>
      -- nullable<VEC:vector<u32>> )
   {: al:^ x:nullable<VEC:vector<u32>> :}
   x MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF al swap [type] u32 COPY-VEC NULLABLE:SOME ENDOF
   ;MATCH ;

: NEW-CLAUSE ( ^plan -- ^clause ) dup AL CLAUSE-IN ;

\ PostgreSQL's default join_collapse_limit and from_collapse_limit: the tables
\ a level holds before its inner items join fences of FENCE-TABLES.
8 constant WIDEST-WINDOW
4 constant FENCE-TABLES

: +TABLES ( n ^relation -- )
   {: n:n r:^ :} r RELATION-TABLES @ n + 65535 min >U16 r RELATION-TABLES ! ;

\ to takes from's tables and joins.
: TABLES-TO ( ^relation ^relation -- )
   {: from:^ to:^ :}
   from RELATION-TABLES @ to RELATION-TABLES !
   from RELATION-JOINS c@ to RELATION-JOINS c! ;

: CLAUSE-EMPTY? ( ^clause -- bool )
   {: c:^ :}
   c CLAUSE-CONDITIONS @ VEC:COUNT 0= c CLAUSE-NEEDS @ 0= and ;

: SET-COL ( ^col ^rel n -- )
   {: c:^ sql:^ h:n :}
   sql c COL-SQL ! h c COL-DIGEST ! ;

: NEW-COL ( ^ALLOC:allocator ^rel n -- ^col )
   {: al:^ sql:^ h:n :}
   al [type] col ALLOC:NEW {: c:^ :} c sql h SET-COL c ;

: REL-HASH ( ^plan ^rel -- n )
   {: plan a:^ :}
   plan WORK-ARENA plan PLAN-STRINGS INTERNS-KEY a DIGEST ;

\ Condition k of the clause, from 1.
: CONDITION-OF ( ^clause n -- ^condition )
   1- swap CLAUSE-CONDITIONS @ swap VEC:AT ;

\ Puts entry k, whose digest is h, in the index.
: INDEX-ENTRY ( ^VEC:vector<u32> n n -- )
   {: x:^ k:n h:n :} k >U32 x x h EMPTY-SLOT VEC:AT ! ;

\ Deletes the cell's index, leaving none.
: UNINDEX ( ^nullable<VEC:vector<u32>> -- )
   {: cell:^ :}
   cell @ MATCH nullable none OF ENDOF some OF VEC:DELETE ENDOF ;MATCH
   NULLABLE:NONE cell ! ;

\ Replaces the cell's index by one of al that holds entries 1 to k; digest
\ answers entry j's digest, whose low bits place it.
: REINDEX ( ^nullable<VEC:vector<u32>> ^ALLOC:allocator n [ n -- n ] -- )
   {: cell:^ al:^ k:n digest :}
   cell UNINDEX
   1 begin dup k 2 * <= while 2 * repeat {: size:n :}
   al size [type] u32 VEC:NEW-N {: x:^ :} x NULLABLE:SOME cell !
   k 1+ 1 ?do x i i digest execute INDEX-ENTRY loop ;

\ Indexes entry k, the newest, whose digest is h, in the cell's index, of al.
: INDEX-NEWEST ( ^nullable<VEC:vector<u32>> ^ALLOC:allocator n n [ n -- n ] -- )
   {: cell:^ al:^ k:n h:n digest :}
   cell @ MATCH nullable
      none OF cell al k digest REINDEX ENDOF
      some OF {: x:^ :}
         k 2 * x VEC:COUNT > if cell al k digest REINDEX exit then
         x k h INDEX-ENTRY
      ENDOF
   ;MATCH ;

\ An entry of 1 to k with digest h that same answers true for, else 0;
\ the index, where there is one, holds them.
: FIND-ENTRY ( nullable<VEC:vector<u32>> n n [ n -- bool ] -- n )
   {: index:nullable<VEC:vector<u32>> k:n h:n same :}
   index MATCH nullable
      none OF
         k 1+ 1 ?do i same execute if i unloop exit then loop 0 exit
      ENDOF
      some OF ENDOF
   ;MATCH {: x:^ :}
   x h FIRST-SLOT begin x over VEC:AT @ dup 0<> while
      {: e:n :} e same execute if drop e exit then
      x swap NEXT-SLOT
   repeat drop drop 0 ;

\ Past 8 conditions an index costs least, measured at 8 to 96 of them.
8 constant CONDITION-SCAN-MOST

\ Adds the condition, whose digest is h, CONDITION-TERM term and
\ CONDITION-EXACT exact, to the clause.
: +LISTED ( ^plan ^clause ^rel n bool bool -- )
   {: plan c:^ a:^ h:n term:bool exact:bool :}
   c CLAUSE-CONDITIONS @ {: v:^ :}
   c a CLAUSE-REL {: k:^ :} h a k RECORDED-DIGEST {: hk:n :}
   v VEC:PUSH {: e:^ :} k e CONDITION-SQL ! hk e CONDITION-DIGEST !
   term e CONDITION-TERM !  exact e CONDITION-EXACT !
   v VEC:COUNT CONDITION-SCAN-MOST <= if exit then
   c CLAUSE-INDEX c CLAUSE-AL @ v VEC:COUNT hk
   [: c swap CONDITION-OF CONDITION-DIGEST @ ;] INDEX-NEWEST ;

\ Whether condition k of the clause has digest h and writes the rel's
\ text.
: CONDITION= ( ^plan ^clause n ^rel n -- bool )
   {: plan c:^ k:n a:^ h:n :}
   c k CONDITION-OF {: e:^ :}
   e CONDITION-DIGEST @ h <> if false exit then
   plan PLAN-CURSORS @ e CONDITION-SQL @ a REL= ;

\ The entry of the clause's condition that has digest h and writes the rel's
\ text, 0 for none.
: CONDITION-ENTRY ( ^plan ^clause ^rel n -- n )
   {: plan c:^ a:^ h:n :}
   c CLAUSE-INDEX @ c CLAUSE-CONDITIONS @ VEC:COUNT h
   [: plan c rot a h CONDITION= ;] FIND-ENTRY ;

: WRITES? ( ^plan ^clause ^rel n -- bool ) CONDITION-ENTRY 0<> ;

\ Adds the volatile condition to the clause unless it is empty, without
\ comparing it with the others: each of its calls is its own evaluation.
: +FRESH ( ^plan ^clause ^rel -- )
   {: plan c:^ a:^ :}
   a EMPTY? if exit then
   plan c a a OWN-DIGEST true false +LISTED ;

\ Adds the condition, whose text names an alias made for it, to the
\ clause: it equals no other, aliases being unique within a compile.
: +NAMED ( ^plan ^clause ^rel -- )
   {: plan c:^ a:^ :} plan c a a OWN-DIGEST true false +LISTED ;

\ Gives the clause's newest condition CONDITION-ROW row and CONDITION-PROBE
\ probe, which +LISTED leaves 0 and false, and the plan PLAN-ROWED where row
\ is one.
: NEWEST-ROW! ( ^plan ^clause n bool -- )
   {: plan c:^ row:n probe:bool :}
   c c CLAUSE-CONDITIONS @ VEC:COUNT CONDITION-OF {: e:^ :}
   row >U32 e CONDITION-ROW !  probe e CONDITION-PROBE !
   row 0<> if true plan PLAN-ROWED ! then ;

\ Adds a, of row, probe and CONDITION-EXACT exact, to the clause, equal to
\ no other: a branch that hoisted it would lose its row.
: +ROW-CONDITION ( ^plan ^clause ^rel n bool bool -- )
   {: plan c:^ a:^ row:n probe:bool exact:bool :}
   plan c a a OWN-DIGEST true exact +LISTED  plan c row probe NEWEST-ROW! ;

\ Adds the condition, of CONDITION-TERM term and CONDITION-EXACT exact, to
\ the clause unless it is empty or a condition of the clause writes its text.
: +TESTED ( ^plan ^clause ^rel bool bool -- )
   {: plan c:^ a:^ term:bool exact:bool :}
   a EMPTY? if exit then
   plan a REL-HASH {: h:n :}
   plan c a h WRITES? if exit then
   plan c a h term exact +LISTED ;

\ +TESTED of a condition that may hold a term of the query.
: +CONDITION ( ^plan ^clause ^rel -- ) true false +TESTED ;

\ +TESTED of an origin's own test, which holds no term of the query: its
\ `rows` c or d, or that a variable's column holds a value.
: +OWN-TEST ( ^plan ^clause ^rel -- ) false false +TESTED ;

\ Whether nothing narrows r's read of its source: r joins nothing and each
\ condition of its WHERE that holds a term of the query reads an aggregate.
: WHOLE? ( ^relation -- bool )
   {: r:^ :}
   r RELATION-JOINED? if false exit then
   r RELATION-WHERE @ CLAUSE-CONDITIONS @ {: es:^ :}
   es VEC:COUNT 0 ?do
      es i VEC:AT {: e:^ :}
      e CONDITION-TERM @ e CONDITION-SQL @ READS-AGGREGATE? 0= and
      if false unloop exit then
   loop true ;

\ Col k of the clause, from 1.
: COL-OF ( ^clause n -- ^col ) 1- swap CLAUSE-COLS @ swap VEC:AT ;

\ Records each rel of d, COPY-CLAUSE's copy, by CLAUSE-REL, and indexes its
\ conditions by the digests RECORDED-DIGEST gives.
: RE-RECORD ( ^clause -- )
   {: d:^ :}
   d CLAUSE-CONDITIONS @ VEC:COUNT {: k:n :}
   k 1+ 1 ?do
      d i CONDITION-OF {: e:^ :} e CONDITION-SQL @ {: a:^ :}
      d a CLAUSE-REL {: v:^ :} v e CONDITION-SQL !
      e CONDITION-DIGEST @ a v RECORDED-DIGEST e CONDITION-DIGEST !
   loop
   k CONDITION-SCAN-MOST > if
      d CLAUSE-INDEX d CLAUSE-AL @ k
      [: d swap CONDITION-OF CONDITION-DIGEST @ ;] REINDEX
   then
   d CLAUSE-COLS @ VEC:COUNT 1+ 1 ?do
      d i COL-OF {: n:^ :}
      d n COL-SQL @ CLAUSE-REL n COL-SQL !
      n COL-PRESENT @ {: p:^ :}
      p NULL-PTR <> if d p CLAUSE-REL n COL-PRESENT ! then
   loop ;

\ A copy of the clause in the allocator.
: COPY-CLAUSE ( ^ALLOC:allocator ^clause -- ^clause )
   {: al:^ c:^ :}
   al [type] clause ALLOC:NEW {: d:^ :}
   c BYTE-VIEW d BYTE-VIEW [type] clause width>n BYTE-COPY
   al c CLAUSE-CONDITIONS @ [type] condition COPY-VEC
   d CLAUSE-CONDITIONS !
   al c CLAUSE-COLS @ [type] col COPY-VEC d CLAUSE-COLS !
   NULLABLE:NONE d CLAUSE-INDEX !
   al c CLAUSE-COL-INDEX @ COPY-INDEX d CLAUSE-COL-INDEX !
   NULL-PTR d CLAUSE-TEXTS ! al d CLAUSE-AL ! d RE-RECORD d ;

\ Whether the column writes sql's text, whose digest is h.
: COL-WRITES? ( ^plan ^col ^rel n -- bool )
   {: plan col:^ sql:^ h:n :}
   col COL-DIGEST @ h <> if false exit then
   plan PLAN-CURSORS @ col COL-SQL @ sql REL= ;

\ The clause's col that writes sql's text, whose digest is h.
: FIND-COL ( ^plan ^clause ^rel n -- nullable<col> )
   {: plan c:^ sql:^ h:n :}
   c CLAUSE-COL-INDEX @ c CLAUSE-COLS @ VEC:COUNT h
   [: plan c rot COL-OF sql h COL-WRITES? ;] FIND-ENTRY {: k:n :}
   k 0= if NULLABLE:NONE exit then c k COL-OF NULLABLE:SOME ;

\ Past 8 columns an index costs least, measured at 4 to 24 of them.
8 constant COL-SCAN-MOST

\ The clause's col that writes sql's text, whose digest is h, appended
\ with neither need nor read where it has none.
: CLAUSE-COL ( ^plan ^clause ^rel n -- ^col )
   {: plan c:^ sql:^ h:n :}
   plan c sql h FIND-COL MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   c CLAUSE-COLS @ {: v:^ :}
   v VEC:PUSH {: e:^ :} e c sql CLAUSE-REL h SET-COL
   v VEC:COUNT COL-SCAN-MOST > if
      c CLAUSE-COL-INDEX c CLAUSE-AL @ v VEC:COUNT h
      [: c swap COL-OF COL-DIGEST @ ;] INDEX-NEWEST
   then e ;

\ Records that a strict condition of the clause reads the column sql,
\ whose digest is h.
: +CLAUSE-READ ( ^plan ^clause ^rel n -- )
   {: plan c:^ sql:^ h:n :}
   true plan c sql h CLAUSE-COL COL-READ ! ;

\ Records that a strict condition of the clause reads x, where there is one.
: +STRICT-READ ( ^plan ^clause nullable<rel> -- )
   {: plan c:^ x :}
   x MATCH nullable
      none OF ENDOF
      some OF {: r:^ :} plan c r plan r REL-HASH +CLAUSE-READ ENDOF
   ;MATCH ;

\ Adds the strict condition a, which drops a NULL of the whole of x and
\ of y; they are read even when a repeats.
: +STRICT ( ^plan ^clause ^rel nullable<rel> nullable<rel> -- )
   {: plan c:^ a:^ x y :}
   a EMPTY? if exit then
   plan c a +CONDITION
   plan c x +STRICT-READ plan c y +STRICT-READ ;

\ Adds the condition a of a constant or key match, which drops a NULL of
\ the column col.
: +HELD ( ^plan ^clause ^rel ^rel -- )
   {: plan c:^ a:^ col:^ :}
   plan c a +CONDITION plan c col plan col REL-HASH +CLAUSE-READ ;

\ Whether the clause tests the column sql, whose digest is h.
: NEEDS? ( ^plan ^clause ^rel n -- bool )
   FIND-COL MATCH nullable
      none OF false ENDOF
      some OF COL-NEED @ ENDOF
   ;MATCH ;

\ Marks the column sql, whose digest is h, to test: by its `present`
\ column pres, else NULL-PTR and IS NOT NULL.
: +NEED ( ^plan ^clause ^rel n ^rel -- )
   {: plan c:^ sql:^ h:n pres:^ :}
   plan c sql h CLAUSE-COL {: e:^ :}
   e COL-NEED @ if exit then
   pres NULL-PTR <> if c pres CLAUSE-REL else pres then e COL-PRESENT !
   true e COL-NEED ! 1 c CLAUSE-NEEDS +! ;

\ Whether its clause writes the col's null test.
: WRITES-NEED? ( ^col -- bool )
   {: n:^ :} n COL-NEED @ n COL-READ @ 0= and ;

\ Adds the inner clause's reads to the clause's.
: +READS ( ^plan ^clause ^clause -- )
   {: plan c:^ inner:^ :}
   inner CLAUSE-COLS @ VEC:COUNT 1+ 1 ?do
      inner i COL-OF {: r:^ :}
      r COL-READ @ if plan c r COL-SQL @ r COL-DIGEST @ +CLAUSE-READ then
   loop ;

\ Adds each inner condition no condition of w writes, the inner ones being
\ distinct, with its row where PLAN-ROWED, as only then may it have one,
\ each inner need w lacks, and every inner read.
: +UNWRITTEN ( ^plan ^clause ^clause ^clause -- )
   {: plan c:^ inner:^ w:^ :}
   plan PLAN-ROWED @ if
      inner CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
         inner i CONDITION-OF {: e:^ :} e CONDITION-SQL @ {: a:^ :}
         e CONDITION-DIGEST @ {: h:n :} e CONDITION-TERM @ {: term:bool :}
         e CONDITION-EXACT @ {: exact:bool :}
         plan w a h WRITES? 0= if
            plan c a h term exact +LISTED
            plan c e CONDITION-ROW @ e CONDITION-PROBE @ NEWEST-ROW!
         then
      loop
   else
      inner CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
         inner i CONDITION-OF {: e:^ :} e CONDITION-SQL @ {: a:^ :}
         e CONDITION-DIGEST @ {: h:n :} e CONDITION-TERM @ {: term:bool :}
         e CONDITION-EXACT @ {: exact:bool :}
         plan w a h WRITES? 0= if plan c a h term exact +LISTED then
      loop
   then
   plan c inner +READS
   inner CLAUSE-COLS @ VEC:COUNT 1+ 1 ?do
      inner i COL-OF {: n:^ :} n COL-SQL @ {: a:^ :}
      n COL-DIGEST @ {: h:n :}
      n COL-NEED @ if
         plan w a h NEEDS? 0= if plan c a h n COL-PRESENT @ +NEED then
      then
   loop ;

\ Adds each inner condition and need unless the clause has one writing its
\ text; reads join.
: ABSORB ( ^plan ^clause ^clause -- )
   {: plan c:^ inner:^ :} plan c inner c +UNWRITTEN ;

\ Whether the clause holds `false`.
: HOLDS-FALSE? ( ^plan ^clause -- bool )
   {: plan c:^ :}
   plan PLAN-FALSE @ {: f:^ :}
   plan c f CONDITION-SQL @ f CONDITION-DIGEST @ WRITES? ;

\ Appends to out the col's null test: its `present` column, else its
\ column IS NOT NULL.
: +NULL-TEST ( ^rel ^col -- )
   {: out:^ n:^ :}
   n COL-PRESENT @ {: p:^ :}
   p NULL-PTR <> if out p +REL exit then
   out n COL-SQL @ +REL out s"  IS NOT NULL" +SQL ;

\ Appends to out the null test of each col of the clause writes answers
\ true for, each after ` AND ` but the first where first.
: +NULL-TESTS ( ^rel ^clause bool [ ^col -- bool ] -- )
   {: out:^ c:^ first:bool writes :}
   first c CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: n:^ :}
      n writes execute if
         0= if out s"  AND " +SQL then
         out n +NULL-TEST false
      then
   loop drop ;

\ Whether the condition is of row r and, where probe, a probe, else a
\ subplan test.
: ROW-MEMBER? ( ^condition n bool -- bool )
   {: e:^ r:n probe:bool :}
   e CONDITION-ROW @ r = e CONDITION-PROBE @ probe BOOL= and ;

\ The first condition from k of the clause that is a ROW-MEMBER? of r and
\ probe, 0 for none.
: ROW-FIRST ( ^clause n n bool -- n )
   {: c:^ k:n r:n probe:bool :}
   c CLAUSE-CONDITIONS @ VEC:COUNT 1+ k ?do
      c i CONDITION-OF r probe ROW-MEMBER? if i unloop exit then
   loop 0 ;

\ Where the conditions from k of the clause write row r's CASE: at its
\ first subplan test where it also has a probe, else 0 for none.
: CASE-AT ( ^clause n n -- n )
   {: c:^ k:n r:n :}
   r 0= if 0 exit then
   c k r true ROW-FIRST 0= if 0 exit then
   c k r false ROW-FIRST ;

\ Appends to out the conditions from k of the clause that are
\ ROW-MEMBER? of r and probe, each after ` AND ` but the first.
: +ROW-MEMBERS ( ^rel ^clause n n bool -- )
   {: out:^ c:^ k:n r:n probe:bool :}
   true c CLAUSE-CONDITIONS @ VEC:COUNT 1+ k ?do
      c i CONDITION-OF {: e:^ :}
      e r probe ROW-MEMBER? if
         0= if out s"  AND " +SQL then
         out e CONDITION-SQL @ +REL false
      then
   loop drop ;

\ Appends to out the clause's conditions from k by ` AND `, a row's CASE in
\ place, any other as sql answers for its index if at all, then the null
\ test of each col writes answers true for.
: +CONDITIONS ( ^rel ^clause n [ n -- nullable<rel> ] [ ^col -- bool ] -- )
   {: out:^ c:^ k:n sql writes :}
   true c CLAUSE-CONDITIONS @ VEC:COUNT 1+ k ?do
      c i CONDITION-OF CONDITION-ROW @ {: r:n :}
      c k r CASE-AT {: at:n :}
      at 0= if
         i sql execute MATCH nullable
            none OF ENDOF
            some OF swap 0= if out s"  AND " +SQL then out swap +REL false ENDOF
         ;MATCH
      else at i = if
         0= if out s"  AND " +SQL then
         out s" CASE WHEN " +SQL out c k r false +ROW-MEMBERS
         out s"  THEN " +SQL out c k r true +ROW-MEMBERS
         out s"  ELSE false END" +SQL false
      then then
   loop {: first:bool :} out c first writes +NULL-TESTS ;

\ Appends to out `false` alone where the clause holds it, else its
\ conditions so far, each after ` AND ` but the first, then the null test
\ of each need it writes; +CONDITIONS writes them where PLAN-ROWED, as only
\ then may one have a row.
: +CLAUSE ( ^plan ^rel ^clause -- )
   {: plan out:^ c:^ :}
   plan c HOLDS-FALSE? if out s" false" +TEXT exit then
   plan PLAN-ROWED @ if
      out c 1 [: c swap CONDITION-OF CONDITION-SQL @ NULLABLE:SOME ;]
      [: WRITES-NEED? ;] +CONDITIONS exit
   then
   c CLAUSE-CONDITIONS @ VEC:COUNT {: k:n :}
   k 1+ 1 ?do
      i 1 > if out s"  AND " +SQL then
      out c i CONDITION-OF CONDITION-SQL @ +REL
   loop out c k 0= [: WRITES-NEED? ;] +NULL-TESTS ;

\ Appends to out the clause's conditions from its second on, then its
\ null tests, as +CLAUSE writes them.
: +AFTER-FIRST ( ^plan ^rel ^clause -- )
   {: plan out:^ c:^ :}
   plan PLAN-ROWED @ if
      out c 2 [: c swap CONDITION-OF CONDITION-SQL @ NULLABLE:SOME ;]
      [: WRITES-NEED? ;] +CONDITIONS exit
   then
   c CLAUSE-CONDITIONS @ VEC:COUNT {: k:n :}
   k 1+ 2 ?do
      i 2 > if out s"  AND " +SQL then
      out c i CONDITION-OF CONDITION-SQL @ +REL
   loop out c k 2 < [: WRITES-NEED? ;] +NULL-TESTS ;

\ Appends ` WHERE ` and the clause as it is now, unless it is empty.
: +WHERE ( ^plan ^rel ^clause -- )
   {: plan out:^ c:^ :}
   c CLAUSE-EMPTY? if exit then
   out s"  WHERE " +TEXT plan out c +CLAUSE ;

: +INT ( ^rel n -- ) FMT:INT$ +SQL ;

\ Appends `vK`, variable K's column in a derived table.
: +NAME ( ^rel n -- ) {: v:^ var:n :} v s" v" +SQL v var +INT ;

\ Appends `alias.vK`.
: +NAME-OF ( ^rel str n -- )
   {: v:^ alias:str var:n :} v alias +SQL v s" ." +SQL v var +NAME ;

\ Appends `vK_i`, part i of variable K's column in a derived table.
: +PART-NAME ( ^rel n n -- )
   {: v:^ var:n i:n :} v var +NAME v s" _" +SQL v i +INT ;

: SQL+ ( ^plan str -- ) {: plan a:str :} plan PLAN-OUT @ a +SQL ;

;package
