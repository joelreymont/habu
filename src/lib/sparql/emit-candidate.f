\ A triple pattern's candidate sources: its parts, key names, fit and
\ choices, and the items made of them.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/iri.f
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

\ How many of the triple's parts are variables.
: TRIPLE-VARS ( ^syntax n -- n )
   {: state triple:n :}
   0 3 0 do state state triple i PART VARIABLE? if 1+ then loop ;

\ A leaf of the slot under the alias.
: SLOT-SQL ( ^plan slot str -- ^rel )
   {: plan sl alias:str :} plan NEW-SQL {: v:^ :} v sl alias +SLOT-SQL v ;

: TERM-SAME? ( ^plan n str -- bool )
   {: plan node:n t:str :} plan node TERM-JSON t STR:= ;

\ Whether a member of the list of IRI nodes is the term.
: LISTED? ( ^plan n str -- bool )
   {: plan list:n t:str :}
   list begin dup 0<> while
      {: each:n :}
      plan plan TREE each NODE-A@ t TERM-SAME? if true exit then
      plan TREE each NODE-B@
   repeat drop false ;

\ Whether the slot holds a predicate outside the list: any column, or a
\ term not in it.
: OUTSIDE? ( ^plan n slot -- bool )
   {: plan list:n sl :}
   sl MATCH slot
      column OF 2drop 2drop 2drop drop true ENDOF
      term OF {: t:str :} plan list t LISTED? 0= ENDOF
   ;MATCH ;

\ The IRIs of !(...)'s members of one direction, `^p` giving p.
: MEMBERS ( ^syntax n bool -- n )
   {: state list:n inverse:bool :}
   0 list begin dup 0<> while
      {: each:n :}
      state each NODE-A@ {: m:n :}
      state m s" ^" OPERATOR? inverse xor 0= if
         inverse if state m NODE-A@ else m then
         state swap rot CONS
      then
      state each NODE-B@
   repeat drop ;

\ The key set the key names.
: KEY-SET@ ( ^plan ^key -- ^key-set )
   {: plan k:^ :}
   plan PLAN-STORE @ STORE-KEYS @ k KEY-SET @ VEC:AT ;

\ The buffer holds a headed IRI's name.
: TERM-NAME ( ^syntax n ^VEC:vector<u8> -- str bool )
   {: state node:n buf:^ :}
   state node NODE-K N-IRI = if
      state node NODE-C@ 0= if state node TEXT$ true exit then
      buf 0 VEC:RESIZE
      state node HEAD$ buf VEC:APPEND state node TEXT$ buf VEC:APPEND
      buf VEC:BYTES true exit
   then
   state node NODE-K N-LITERAL <> if s" " false exit then
   state node TEXT$ state node NODE-DATATYPE$
   s" http://www.w3.org/2001/XMLSchema#string" STR:= ;

\ The constant's key set name (an IRI's whole text, headed if headed, or a
\ plain xsd:string's lexical form) until the next call, and whether it has one.
: KEY-NAME ( ^plan n -- str bool )
   {: plan node:n :}
   plan TREE node plan PLAN-KEY-NAME @ TERM-NAME ;

\ Runs the quotation on each IRI and literal node of the query.
: EACH-TERM ( ^syntax [ n -- ] -- )
   {: state each :}
   state SYNTAX-INTERNS {: table:^ :}
   table INTERNS-SLOTS @ {: slots :}
   slots NULL-PTR = if exit then
   table INTERNS-MASK @ 1+ 0 ?do
      slots i ENTRY LE:U32@ {: node:n :}
      node 0<> if node each execute then
   loop ;

\ Runs the quotation on each constant's name (TERM-NAME), valid until the
\ next, then frees the terms' table: resets work, where a compile frames.
: TERM-NAMES ( ^syntax [ str -- ] -- )
   {: state named :}
   state SYNTAX-WORK @ {: work:^ :}
   work ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   state [: state swap buf TERM-NAME if named execute else drop then ;]
   EACH-TERM
   work ARENA:RESET ;

\ Whether the node is a constant the key's set lists.
: LISTED-KEY? ( ^plan n ^key -- bool )
   {: plan node:n k:^ :}
   plan node KEY-NAME {: name:str has:bool :}
   has 0= if false exit then
   plan k KEY-SET@ name SET-LISTS? ;

\ Whether a constant of the pattern fits the slot: a column whose shape
\ holds it and whose key set, if it has a key, lists it; or the slot's
\ own term; a predicate !(...) of IRIs, a slot outside them.
: FITS? ( ^plan n slot -- bool )
   {: plan node:n sl :}
   plan TREE node NEGATED? if
      plan plan TREE node NODE-A@ sl OUTSIDE? exit
   then
   sl MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :}
         plan shape plan node NODE-KNOWN HOLDS?
         k MATCH nullable
            none OF ENDOF
            some OF {: key:^ :} plan node key LISTED-KEY? and ENDOF
         ;MATCH
      ENDOF
      term OF {: t:str :} plan node t TERM-SAME? ENDOF
   ;MATCH ;

: GRAPH-FITS? ( ^plan ^source -- bool )
   {: plan src:^ :}
   src SOURCE-ORIGIN @ ORIGIN-GRAPH @ plan PLAN-GRAPH @ STR:= ;

\ The part of the triple holding its kind'th variable.
: VAR-PART ( ^syntax n n -- n )
   {: state triple:n kind:n :}
   0 3 0 do
      state state triple i PART VARIABLE? if
         dup kind = if drop i unloop exit then 1+
      then
   loop drop -1 ;

\ The shape and term choice c gives the item's kind'th column: a derived
\ table's own, else its source's slot at the triple's part.
: KIND@ ( ^plan ^item ^choice n -- n str )
   {: plan it:^ c:^ kind:n :}
   c CHOICE-SOURCE @ 0< if
      it ITEM-COLUMNS @ kind VEC:AT {: b:^ :}
      b BINDING-SHAPE @ b BINDING-TERM @ exit
   then
   plan c CHOICE-SOURCE @ SOURCE@
   plan TREE it ITEM-NODE @ kind VAR-PART SLOT@ SLOT-KIND ;

\ Whether every column of column k's variable can meet it under choice c.
: MEETS? ( ^plan ^item ^choice n -- bool )
   {: plan it:^ c:^ k:n :}
   it ITEM-COLUMNS @ {: cols:^ :}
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
   it ITEM-COLUMNS @ VEC:COUNT 0 ?do
      plan it c i MEETS? 0= if false unloop exit then
   loop true ;

\ Whether the substitution binds the variable always to a term shape y and
\ term t cannot hold.
: CLASHES? ( ^plan n n str -- bool )
   {: plan var:n y:n t:str :}
   plan plan PLAN-OUTER @ var LOOKUP {: o:^ :}
   o NULL-PTR = if false exit then
   o BINDING-ALWAYS @
   plan o BINDING-SHAPE @ o BINDING-TERM @ y t KINDS-COMPATIBLE? 0= and ;

: SUBSTITUTABLE? ( ^plan ^item ^choice -- bool )
   {: plan it:^ c:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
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

\ The triple's variables by part, each bound always.
: TRIPLE-COLUMNS ( ^plan n -- ^VEC:vector<binding> )
   {: plan triple:n :}
   plan TREE {: state :}
   plan state triple TRIPLE-VARS NEW-BINDINGS {: cols:^ :}
   3 0 do
      state triple i PART {: node:n :}
      state node VARIABLE? if
         cols plan node VAR GENERIC plan PLAN-EMPTY @ s" " BIND
      then
   loop cols ;

\ Whether source k holds triple n's graph and every constant part.
: HOLDS-TRIPLE? ( ^plan n n -- bool )
   {: plan triple:n k:n :}
   plan k SOURCE@ {: src:^ :}
   plan src GRAPH-FITS? 0= if false exit then
   plan TREE {: state :}
   3 0 do
      state triple i PART {: node:n :}
      state node VARIABLE? 0= if
         plan node src i SLOT@ FITS? 0= if false unloop exit then
      then
   loop true ;

\ Whether source k holds the item's triple's graph and every constant part.
: TRIPLE-FITS? ( ^plan ^item n -- bool )
   {: plan it:^ k:n :} plan it ITEM-NODE @ k HOLDS-TRIPLE? ;

\ The number of the list's records from lo to before hi that fit the
\ triple.
: FITTING ( ^plan ^item ^VEC:vector<n> n n -- n )
   {: plan it:^ list:^ lo:n hi:n :}
   0 hi lo ?do
      plan it list i VEC:AT @ TRIPLE-FITS? if 1+ then
   loop ;

\ Adds source k as the triple's choice when it fits.
: TRIPLE-CHOICE ( ^plan ^item n -- )
   {: plan it:^ k:n :}
   plan it k TRIPLE-FITS? 0= if exit then
   it ITEM-NODE @ {: triple:n :}
   it ITEM-COLUMNS @ NULL-PTR = if
      plan triple TRIPLE-COLUMNS it ITEM-COLUMNS !
   then
   it k NEW-CHOICE {: c:^ :}
   plan it c CONSISTENT? plan it c SUBSTITUTABLE? and c CHOICE-ALIVE ! ;

\ Pushes an item of the node, counting no read.
: PUSH-ITEM ( ^plan ^VEC:vector<item> n -- ^item )
   {: plan items:^ node:n :}
   items VEC:PUSH {: it:^ :}
   node it ITEM-NODE ! 0 it ITEM-DATA ! 0 it ITEM-MODE !
   NULL-PTR it ITEM-COLUMNS !
   plan PLAN-GRAPH @ it ITEM-GRAPH !
   NULL-PTR it ITEM-BRANCHES ! NULL-PTR it ITEM-UNION-ITEM !
   NULL-PTR it ITEM-COLLECTED !
   NULL-PTR it ITEM-UNION-TABLE ! NULL-PTR it ITEM-WHERE !
   NULL-PTR it ITEM-JOINED ! NULL-PTR it ITEM-UNION-COLUMNS !
   NULL-PTR it ITEM-PROBES ! NULL-PTR it ITEM-APART !
   plan AL 0 [type] choice VEC:NEW it ITEM-CHOICES ! it ;

: NEW-ITEM ( ^plan ^VEC:vector<item> n -- ^item )
   {: plan items:^ node:n :}
   plan +READ plan items node PUSH-ITEM ;

\ Whether the merge of a's run ending before at and b's ending before bt
\ takes a's k-th record before b's m-th.
: FIRST? ( ^VEC:vector<n> n n ^VEC:vector<n> n n -- bool )
   {: a:^ k:n at:n b:^ m:n bt:n :}
   m bt = if true exit then
   k at = if false exit then
   a k VEC:AT @ b m VEC:AT @ < ;

\ Tries a's records from af to before at and b's from bf to before bt, two
\ runs in record order, merged.
: TRY-MERGED ( ^plan ^item ^VEC:vector<n> n n ^VEC:vector<n> n n -- )
   {: plan it:^ a:^ af:n at:n b:^ bf:n bt:n :}
   at af - bt bf - + {: n:n :}
   plan it a af at FITTING plan it b bf bt FITTING + {: fit:n :}
   plan fit +CANDIDATES
   it ITEM-CHOICES @ fit VEC:RESERVE
   af n 0 ?do
      {: k:n :}
      bf af + i + k - {: m:n :}
      a k at b m bt FIRST? if
         plan it a k VEC:AT @ TRIPLE-CHOICE k 1+
      else
         plan it b m VEC:AT @ TRIPLE-CHOICE k
      then
   loop drop ;

\ Tries the records whose `p` can be the IRI: its term's run of the store's
\ terms, and the columns.
: TRY-IRI ( ^plan ^item n -- )
   {: plan it:^ node:n :}
   plan PLAN-STORE @ {: st:^ :}
   st STORE-TERMS @ {: terms:^ :}
   st STORE-COLUMNS @ {: columns:^ :}
   plan node TERM-JSON {: t:str :}
   0 terms VEC:COUNT [: terms swap VEC:AT @ st swap P-TEXT t STR:< ;]
   SORT:PARTITION-POINT {: lo:n :}
   lo terms VEC:COUNT [: terms swap VEC:AT @ st swap P-TEXT t STR:= ;]
   SORT:PARTITION-POINT {: hi:n :}
   plan it terms lo hi columns 0 columns VEC:COUNT TRY-MERGED ;

: TRIPLE-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ triple:n :}
   plan items triple NEW-ITEM {: it:^ :}
   plan TREE {: state :}
   state triple NODE-B@ {: p:n :}
   state p NODE-K N-IRI = if plan it p TRY-IRI exit then
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT {: n:n :}
   0 n 0 ?do plan it i TRIPLE-FITS? if 1+ then loop {: fit:n :}
   plan fit +CANDIDATES
   it ITEM-CHOICES @ fit VEC:RESERVE
   n 0 ?do plan it i TRIPLE-CHOICE loop ;

\ A joined derived table with its columns, the item's one choice.
: CHILD-ITEM ( ^plan ^VEC:vector<item> ^rel ^VEC:vector<binding> bool
      -- )
   {: plan items:^ t:^ cols:^ empty:bool :}
   plan items 0 NEW-ITEM {: it:^ :}
   t it ITEM-TABLE ! cols it ITEM-COLUMNS !
   empty 0= it -1 NEW-CHOICE CHOICE-ALIVE ! ;

: LIVE-COUNT ( ^item -- n )
   ITEM-CHOICES @ {: cs:^ :}
   0 cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if 1+ then
   loop ;

\ An index list is NULL-PTR until its first push, which makes it.
: INDEXES ( -- ^VEC:vector<n> ) NULL-PTR ;

: +INDEX-IN ( ^ALLOC:allocator ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: al:^ list:^ k:n :}
   list NULL-PTR = if al 0 [type] n VEC:NEW else list then
   {: out:^ :} k out VEC:PUSH ! out ;

: +INDEX ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan list:^ k:n :} plan AL list k +INDEX-IN ;

: +WORK-INDEX ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan list:^ k:n :} plan WORK-AL list k +INDEX-IN ;

: INDEXED? ( ^VEC:vector<n> n -- bool )
   {: list:^ k:n :}
   list LEN 0 ?do
      list i VEC:AT @ k = if true unloop exit then
   loop false ;

;package
