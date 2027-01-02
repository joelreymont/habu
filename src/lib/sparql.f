\ SPARQL:READ-STORE reads the description of a host's store into a
\ SPARQL:store in the arena it is given, which holds the store until the
\ host releases it; its scratch lies in an arena of its own, released
\ before it returns. Both are src/lib/sparql/store.f's, which states the
\ description's format and which a host calling READ-STORE or naming
\ SPARQL:store requires. The store borrows spans of the description,
\ which outlives it, and serves any number of compiles.
\ SPARQL:PARSE parses a read-only SPARQL query; SPARQL:COMPILE compiles
\ the parsed query to one PostgreSQL statement on a store. PARSE takes
\ the query text, of any size, a vector and two quotations. Nothing bounds
\ a parse but the process's memory; running out throws E-MEM-MAP and gives
\ back all it took. True: the first quotation is run on each constant's
\ name, an IRI's whole text or a plain xsd:string literal's lexical form,
\ a text perhaps twice, then the second on the parsed query, which lasts
\ until it returns. COMPILE
\ takes the parsed query, a store, the keys text (store.f), which lists
\ each key set's members for this compile, a vector and a vector of
\ PG:parameter. True: the statement is appended to the first and a
\ record of each of its parameters, its text and PostgreSQL type (a
\ pg_type OID), is pushed to the second, $1's first, each text a block
\ of that vector's allocator, not freed with the vector. A string of a
\ `rows` call is of type unknown, 705, which the call's argument decides
\ as it does a literal's. COMPILE rejects a query whose arena, its parse
\ included, would map more than 1 MiB while it compiles, at the part
\ being compiled. False from either: the query is rejected, the byte
\ vector holds the text `L:C: expected X, found Y; FIX`, the query's
\ line L and a caret under column C, and no record is pushed; PARSE has
\ run neither quotation unless the second rejected the query with
\ REJECT-PART. A description or keys text not in its format throws
\ JSON:E-MEMBER.
\ VIEW. Inside PARSE's second quotation, QUERY-ROOT answers the query as a
\ part and its highest variable ordinal. A part, a query-part of kind k,
\ is a query, pattern, expression, term, path, variable, alias, order key,
\ VALUES row or modifier; its kind's view word answers what stands there,
\ and NEXT steps a cursor along a list of parts of one kind. A part, a
\ cursor and every text a view answers borrow the parse and the query
\ text and last as the query does, until the second quotation returns. No
\ view word writes or allocates: several tasks may read one parse, and a
\ COMPILE after a walk compiles as without one. The view shows the query
\ as PARSE leaves it: SELECT DISTINCT is absent where the grouping of
\ the query, or of the one subquery it reads alone, already makes its
\ rows distinct, and DISTINCT of plain variables may otherwise arrive as
\ a GROUP BY of the projected names; REDUCED is absent; !EXISTS
\ arrives negated; paths are normalised; a subquery's ORDER BY with no
\ LIMIT or OFFSET is absent, the subquery still grouped; SELECT * has an
\ empty projection and its names hold the expansion; COUNT with no
\ argument is COUNT(*); a call's name is a builtin's upper-case spelling
\ or a function's IRI; an aggregate's separator is a space unless
\ written; each ORDER BY key is a modifier; an IRI, a function's and a
\ datatype's too, is a prefix then a suffix whose split means nothing; a
\ plain literal's datatype is empty in both; a blank node made for [ ]
\ or ( ) has a serial of 1 or more and no label, a written one serial 0
\ and its label; the triples of [ ... ] stand before the triple that uses
\ it; a collection is an RDF list from blank node head, ending at rdf:nil
\ when tail is 0, else continued by a later collection from tail; UNION
\ and binary chains lean left and are not bounded by the nesting limit, so
\ a walk loops on left; a part's rejection place is the token that makes
\ it: a term's first occurrence, an operator's symbol, a keyword form's
\ keyword, a bracketed form's opening bracket.
\ CONTRACT. The statement takes its parameters as text, of the types their
\ records hold, and answers one row of one text, the SPARQL Results
\ JSON document; once the document passes the description's `bytes` it
\ raises SQLSTATE 54000, and so does a value the statement builds once it
\ passes its share of them: all of them in a query with at most 16 calls
\ of CONCAT, REPLACE, UCASE, LCASE, ENCODE_FOR_URI, IRI, URI and
\ GROUP_CONCAT, else 16 times them over the calls, rounded down. The
\ statement raises SQLSTATE 0A000 with the fix for a pattern, flags or
\ replacement it cannot take, and 54000 for a value built from constants
\ past its share: while planning where PostgreSQL treats the arguments as
\ constants, wherever the call stands, and otherwise at a row that
\ evaluates the call. An LCASE or UCASE that CONTAINS, STRSTARTS or
\ STRENDS tests against a literal may pass its share and not raise. The
\ host runs it on PostgreSQL 18 or later, in a transaction where the
\ sources are scoped and schema sparql holds src/lib/sparql/runtime.sql
\ from this tree, planned for its parameters at each run: sent unnamed, as
\ PG:SEND does, or under plan_cache_mode force_custom_plan. A generic plan
\ treats no argument as constant. Each source row whose slot columns are
\ non-null, for a `cols` slot the entry holding its value, is one triple of
\ its graph, none twice within a graph.
\ A shape's `in` and `day` are strict and immutable, `in` NULL for every
\ term outside its `holds`, its `out` canonical, the two inverse, native
\ `=` term identity; a shape `within` another is a part of it, and
\ different shapes hold disjoint terms unless one is within the other, so
\ parts of one parent are disjoint. A term is a SPARQL Results JSON
\ object, its language tag lowercase, with no datatype for xsd:string. A
\ column slot with a `key` holds a constant, an IRI or a plain xsd:string
\ literal by its lexical form, exactly in the rows whose key column is one
\ of its keys in the key set, and a constant the set does not list in none.
\ The keys text lists in each key set at least the members whose constant
\ PARSE named. At most one of a `cols` slot's entries holds a value in a
\ row, its column non-null and, for a `guard`ed entry, its guard true, and
\ it holds the slot's value. `from`, `in`, `out`, `day`, every `col`, a
\ `guard` and a key set's `type` are host SQL, written for
\ standard_conforming_strings on and emitted as written; query text
\ reaches SQL only inside parameters.
\ STORAGE CLASS. CALLER-OWNED: the host owns the store's arena; PARSE
\ releases all it and COMPILE allocate, the records' texts aside, when its
\ second quotation returns.

require src/lib/sparql/emit-expression.f
require src/lib/sparql/syntax.f
require src/lib/reason.f
require src/lib/sparql/emit.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/parse.f
require src/lib/sparql/validate.f
require src/lib/sparql/terms.f
require src/lib/sparql/expression.f
require src/lib/sparql/pattern.f
require src/lib/sparql/iri.f
require src/lib/sparql/lex.f
require src/lib/sparql/store.f
require src/lib/sparql/results.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/pg-parameter.f

package SPARQL
public

STRUCTURE query OPAQUE FIELD syntax ^syntax ;STRUCTURE

STRUCTURE query-part<k> OPAQUE FIELD syntax ^syntax FIELD node n ;STRUCTURE
STRUCTURE cursor<k> OPAQUE FIELD syntax ^syntax FIELD cell n ;STRUCTURE

ENUM step<k>
   VARIANT end ;VARIANT
   VARIANT more FIELD first query-part<k> FIELD rest cursor<k> ;VARIANT
;ENUM

\ The kinds a part's k names, beside query.
NEWTYPE pattern
NEWTYPE expression
NEWTYPE rdf-term
NEWTYPE path
NEWTYPE var
NEWTYPE alias
NEWTYPE order
NEWTYPE row
NEWTYPE modifier

ENUM unary-op not plus minus ;ENUM
ENUM binary-op or and equal not-equal less less-equal greater greater-equal
   add subtract multiply divide ;ENUM

ENUM query-view
   VARIANT select
      FIELD distinct bool FIELD grouped bool FIELD names cursor<var>
      FIELD projection cursor<alias> FIELD where query-part<pattern>
      FIELD modifiers cursor<modifier>
      FIELD values option<query-part<pattern>>
   ;VARIANT
   VARIANT ask
      FIELD grouped bool FIELD where query-part<pattern>
      FIELD modifiers cursor<modifier>
      FIELD values option<query-part<pattern>>
   ;VARIANT
;ENUM

ENUM modifier-view
   VARIANT group-by FIELD keys cursor<alias> ;VARIANT
   VARIANT having FIELD conditions cursor<expression> ;VARIANT
   VARIANT order-by FIELD condition query-part<order> ;VARIANT
   VARIANT limit FIELD count n ;VARIANT
   VARIANT offset FIELD count n ;VARIANT
;ENUM

ENUM pattern-view
   VARIANT group FIELD members cursor<pattern> ;VARIANT
   VARIANT triple
      FIELD subject query-part<rdf-term> FIELD verb query-part<path>
      FIELD object query-part<rdf-term> FIELD more cursor<rdf-term>
   ;VARIANT
   VARIANT collection
      FIELD head n FIELD members cursor<rdf-term> FIELD tail n
   ;VARIANT
   VARIANT optional FIELD group query-part<pattern> ;VARIANT
   VARIANT union
      FIELD left query-part<pattern> FIELD right query-part<pattern>
   ;VARIANT
   VARIANT minus FIELD group query-part<pattern> ;VARIANT
   VARIANT graph
      FIELD name query-part<rdf-term> FIELD group query-part<pattern>
   ;VARIANT
   VARIANT filter FIELD condition query-part<expression> ;VARIANT
   VARIANT bind
      FIELD value query-part<expression> FIELD name query-part<var>
   ;VARIANT
   VARIANT values
      FIELD variables cursor<var> FIELD rows cursor<row>
   ;VARIANT
   VARIANT subquery FIELD query query-part<query> ;VARIANT
;ENUM

ENUM expression-view
   VARIANT var-ref FIELD ordinal n FIELD name str ;VARIANT
   VARIANT term FIELD value query-part<rdf-term> ;VARIANT
   VARIANT call FIELD name str FIELD arguments cursor<expression> ;VARIANT
   VARIANT function
      FIELD prefix str FIELD suffix str FIELD arguments cursor<expression>
   ;VARIANT
   VARIANT aggregate
      FIELD name str FIELD distinct bool
      FIELD arguments cursor<expression> FIELD separator str
      FIELD sort cursor<order>
   ;VARIANT
   VARIANT exists
      FIELD negated bool FIELD group query-part<pattern>
   ;VARIANT
   VARIANT unary
      FIELD operator unary-op FIELD value query-part<expression>
   ;VARIANT
   VARIANT binary
      FIELD operator binary-op FIELD left query-part<expression>
      FIELD right query-part<expression>
   ;VARIANT
   VARIANT in
      FIELD negated bool FIELD value query-part<expression>
      FIELD members cursor<expression>
   ;VARIANT
;ENUM

ENUM rdf-term-view
   VARIANT iri FIELD prefix str FIELD suffix str ;VARIANT
   VARIANT literal
      FIELD text str FIELD datatype-prefix str FIELD datatype-suffix str
      FIELD language str
   ;VARIANT
   VARIANT var-ref FIELD ordinal n FIELD name str ;VARIANT
   VARIANT blank FIELD serial n FIELD label str ;VARIANT
   VARIANT undef ;VARIANT
;ENUM

ENUM path-view
   VARIANT iri FIELD prefix str FIELD suffix str ;VARIANT
   VARIANT var-ref FIELD ordinal n FIELD name str ;VARIANT
   VARIANT inverse FIELD of query-part<path> ;VARIANT
   VARIANT sequence
      FIELD first query-part<path> FIELD then query-part<path>
   ;VARIANT
   VARIANT alternative
      FIELD left query-part<path> FIELD right query-part<path>
   ;VARIANT
   VARIANT zero-or-more FIELD of query-part<path> ;VARIANT
   VARIANT one-or-more FIELD of query-part<path> ;VARIANT
   VARIANT zero-or-one FIELD of query-part<path> ;VARIANT
   VARIANT negated FIELD members cursor<path> ;VARIANT
;ENUM

private

\ Runs the quotation: true, or false with a rejection's text appended to
\ sql; any other throw passes through.
: CATCH-REJECTION ( [ -- ] ^VEC:vector<u8> -- bool )
   {: run sql:^ :}
   run catch {: rc:n :}
   rc 0= if true exit then
   rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ sql VEC:APPEND false ;

: PARSE-WITH ( str ^VEC:vector<u8> [ str -- ] [ ^query -- ] ^ARENA:arena -- bool )
   {: text:str sql:^ named body arena:^ :}
   arena ARENA:ALLOCATOR [type] query ALLOC:NEW {: q:^ :}
   [: text arena PARSE-IN QUERY-MAKE q ! ;] sql CATCH-REJECTION
   0= if false exit then
   q @ QUERY-UNMAKE named TERM-NAMES
   [: q body execute ;] sql CATCH-REJECTION ;

\ The part or cursor at node n's field a, b, c or d; TWO-PARTS gives a's
\ and b's.
: A-PART ( ^syntax n -- query-part<k> ) over swap NODE-A@ QUERY-PART-MAKE ;
: B-PART ( ^syntax n -- query-part<k> ) over swap NODE-B@ QUERY-PART-MAKE ;
: C-PART ( ^syntax n -- query-part<k> ) over swap NODE-C@ QUERY-PART-MAKE ;
: A-CURSOR ( ^syntax n -- cursor<k> ) over swap NODE-A@ CURSOR-MAKE ;
: B-CURSOR ( ^syntax n -- cursor<k> ) over swap NODE-B@ CURSOR-MAKE ;
: C-CURSOR ( ^syntax n -- cursor<k> ) over swap NODE-C@ CURSOR-MAKE ;
: D-CURSOR ( ^syntax n -- cursor<k> ) over swap NODE-D@ CURSOR-MAKE ;

: TWO-PARTS ( ^syntax n -- query-part<j> query-part<k> )
   {: state node:n :}
   state node A-PART state node B-PART ;

\ Node n's text, empty for no node.
: TEXT-OF ( ^syntax n -- str )
   dup 0= if 2drop s" " exit then TEXT$ ;

\ Query n's trailing VALUES block.
: VALUES-PART ( ^syntax n -- option<query-part<pattern>> )
   {: state query:n :}
   state query QUERY-VALUES@ {: data:n :}
   data 0= if OPTION:NONE exit then
   state data QUERY-PART-MAKE OPTION:SOME ;

\ Whether query n groups, by aggregates or GROUP BY.
: GROUPED? ( ^syntax n -- bool )
   {: state query:n :}
   state query QUERY-AGGREGATES 0<> state query GROUP-BY-NODE 0<> or ;

: SELECT-VIEW ( ^syntax n -- query-view )
   {: state query:n :}
   state query NODE-FLAGS@ F-DISTINCT and 0<>  state query GROUPED?
   state state query QUERY-NAMES CURSOR-MAKE  state query A-CURSOR
   state query B-PART  state query D-CURSOR  state query VALUES-PART
   construct query-view select ;

: ASK-VIEW ( ^syntax n -- query-view )
   {: state query:n :}
   state query GROUPED?  state query B-PART  state query D-CURSOR
   state query VALUES-PART construct query-view ask ;

\ A triple's further objects are an N-OBJECTS node's d, which a triple
\ node holds as 0.
: TRIPLE-VIEW ( ^syntax n -- pattern-view )
   {: state node:n :}
   state node TWO-PARTS  state node C-PART
   state node D-CURSOR construct pattern-view triple ;

\ A collection run: its first member's blank node serial, its members and
\ the serial of the run continuing it, 0 when it ends at rdf:nil.
: COLLECTION-VIEW ( ^syntax n -- pattern-view )
   {: state run:n :}
   state run NODE-A@ {: first:n :}
   state state run NODE-VALUE@ NODE-D@ {: next:n :}
   state first NODE-VALUE@  state run A-CURSOR
   next 0= if 0 else state next NODE-VALUE@ then
   construct pattern-view collection ;

: GROUP-VIEW ( ^syntax n -- pattern-view )
   A-CURSOR construct pattern-view group ;

\ A FILTER, BIND or VALUES node of kind k, else a subquery.
: DATA-VIEW ( ^syntax n n -- pattern-view )
   {: state node:n kind:n :}
   kind N-FILTER = if
      state node A-PART construct pattern-view filter exit
   then
   kind N-BIND = if
      state node TWO-PARTS construct pattern-view bind exit
   then
   kind N-VALUES = if
      state node A-CURSOR state node B-CURSOR
      construct pattern-view values exit
   then state node QUERY-PART-MAKE construct pattern-view subquery ;

\ An OPTIONAL, MINUS, UNION or GRAPH node of kind k, else DATA-VIEW's.
: BRANCH-VIEW ( ^syntax n n -- pattern-view )
   {: state node:n kind:n :}
   kind N-OPTIONAL = if
      state node A-PART construct pattern-view optional exit
   then
   kind N-MINUS = if
      state node A-PART construct pattern-view minus exit
   then
   kind N-UNION = if
      state node TWO-PARTS construct pattern-view union exit
   then
   kind N-GRAPH = if
      state node TWO-PARTS construct pattern-view graph exit
   then state node kind DATA-VIEW ;

: PREFIX-SUFFIX ( ^syntax n -- str str )
   {: state node:n :}
   state node HEAD$ state node TEXT$ ;

: VAR-PARTS ( ^syntax n -- n str )
   {: state node:n :}
   state node NODE-VALUE@ state node TEXT$ ;

: LITERAL-PARTS ( ^syntax n -- str str str str )
   {: state node:n :}
   state node NODE-A@ {: datatype:n :}
   state node TEXT$
   datatype 0= if s" " s" " else state datatype PREFIX-SUFFIX then
   state state node NODE-B@ TEXT-OF ;

\ A variable, blank node or UNDEF node of kind k.
: NAME-VIEW ( ^syntax n n -- rdf-term-view )
   {: state node:n kind:n :}
   kind N-VAR = if
      state node VAR-PARTS construct rdf-term-view var-ref exit
   then
   kind N-BNODE = if
      state node NODE-NAME {: serial:n label:str :}
      serial negate label construct rdf-term-view blank exit
   then construct rdf-term-view undef ;

: WALK-VIEW ( ^syntax n n -- path-view )
   {: state node:n op:n :}
   state node A-PART {: inner:query-part<path> :}
   op OP-ZERO-OR-MORE = if
      inner construct path-view zero-or-more exit
   then
   op OP-ONE-OR-MORE = if
      inner construct path-view one-or-more exit
   then inner construct path-view zero-or-one ;

\ A path node of operator op.
: OPERATOR-VIEW ( ^syntax n n -- path-view )
   {: state node:n op:n :}
   op OP-INVERSE = if
      state node A-PART construct path-view inverse exit
   then
   op OP-SEQUENCE = if
      state node TWO-PARTS construct path-view sequence exit
   then
   op OP-ALTERNATIVE = if
      state node TWO-PARTS construct path-view alternative exit
   then
   op OP-NEGATED-SET = if
      state node A-CURSOR construct path-view negated exit
   then state node op WALK-VIEW ;

: UNARY-OF ( n -- unary-op )
   {: op:n :}
   op OP-NOT = if construct unary-op not exit then
   op OP-POSITIVE = if construct unary-op plus exit then
   construct unary-op minus ;

\ The operator of op, neither IN nor NOT IN.
: BINARY-OF ( n -- binary-op )
   {: op:n :}
   op OP-OR = if construct binary-op or exit then
   op OP-AND = if construct binary-op and exit then
   op OP-EQ = if construct binary-op equal exit then
   op OP-NE = if construct binary-op not-equal exit then
   op OP-LT = if construct binary-op less exit then
   op OP-LE = if construct binary-op less-equal exit then
   op OP-GT = if construct binary-op greater exit then
   op OP-GE = if construct binary-op greater-equal exit then
   op OP-ADD = if construct binary-op add exit then
   op OP-SUBTRACT = if construct binary-op subtract exit then
   op OP-MULTIPLY = if construct binary-op multiply exit then
   construct binary-op divide ;

\ An aggregate's separator: GROUP_CONCAT's as written, else a space.
: SEPARATOR-OF ( ^syntax n -- str )
   {: state call:n :}
   state call NODE-B@ {: given:n :}
   given 0= if s"  " exit then state given TEXT$ ;

\ A builtin's name is its text, its own spelling; a function's is the IRI at
\ b, and its op 0.
: CALL-VIEW ( ^syntax n -- expression-view )
   {: state call:n :}
   state call NODE-OP@ {: op:n :}
   op OP-EXISTS OP-NOT-EXISTS BETWEEN? if
      op OP-NOT-EXISTS =  state call A-PART
      construct expression-view exists exit
   then
   op 0= if
      state state call NODE-B@ PREFIX-SUFFIX  state call A-CURSOR
      construct expression-view function exit
   then
   state call TEXT$  {: name:str :}
   op OP-COUNT OP-GROUP-CONCAT BETWEEN? if
      name  state call NODE-FLAGS@ F-DISTINCT and 0<>
      state call A-CURSOR  state call SEPARATOR-OF  state call C-CURSOR
      construct expression-view aggregate exit
   then
   name state call A-CURSOR construct expression-view call ;

\ A unary or binary node of kind k; IN and NOT IN hold their list at b.
: OPERATION-VIEW ( ^syntax n n -- expression-view )
   {: state node:n kind:n :}
   state node NODE-OP@ {: op:n :}
   kind N-UNARY = if
      op UNARY-OF state node A-PART construct expression-view unary exit
   then
   op OP-IN OP-NOT-IN BETWEEN? if
      op OP-NOT-IN =  state node A-PART  state node B-CURSOR
      construct expression-view in exit
   then op BINARY-OF state node TWO-PARTS construct expression-view binary ;

public

: PARSE ( str ^VEC:vector<u8> [ &str -- ] [ &^query -- ] -- bool )
   [: PARSE-WITH ;] ARENA:WITH ;

: COMPILE ( ^query ^store str ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- bool )
   {: q:^ store:^ keys:str sql:^ params :}
   q @ QUERY-UNMAKE {: state:^ :}
   [: state store keys sql params COMPILE-IN ;] sql CATCH-REJECTION ;

\ The most bytes the query's arena and its children have mapped since
\ PARSE began, less the query's text and, for one with a \u escape, its
\ decoded copy and the list of its escapes; read inside PARSE's body, while
\ the query lasts.
: PEAK ( ^query -- n )
   @ QUERY-UNMAKE SYNTAX-ARENA @ ARENA:PEAK ;

: QUERY-ROOT ( ^query -- query-part<query> n )
   @ QUERY-UNMAKE {: state:^ :}
   state state SYNTAX-ROOT @ QUERY-PART-MAKE state SYNTAX-VARIABLES @ ;

: NEXT ( cursor<k> -- step<k> )
   CURSOR-UNMAKE {: state cell:n :}
   cell 0= if construct step end exit then
   state cell A-PART state cell B-CURSOR construct step more ;

: QUERY-VIEW ( query-part<query> -- query-view )
   QUERY-PART-UNMAKE {: state query:n :}
   state query NODE-K N-SELECT = if state query SELECT-VIEW exit then
   state query ASK-VIEW ;

: PATTERN-VIEW ( query-part<pattern> -- pattern-view )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if
      state node TRIPLE-VIEW exit
   then
   kind N-COLLECTION = if state node COLLECTION-VIEW exit then
   kind N-GROUP = if state node GROUP-VIEW exit then
   state node kind BRANCH-VIEW ;

\ A row's values, one per variable of its block.
: ROW-VIEW ( query-part<row> -- cursor<rdf-term> )
   QUERY-PART-UNMAKE {: state row:n :}
   state row NODE-A@ 0= if state 0 CURSOR-MAKE exit then
   state row CURSOR-MAKE ;

\ A variable's ordinal, from 1 in order of first use, and its name.
: VAR-VIEW ( query-part<var> -- n str ) QUERY-PART-UNMAKE VAR-PARTS ;

: RDF-TERM-VIEW ( query-part<rdf-term> -- rdf-term-view )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K {: kind:n :}
   kind N-IRI = if
      state node PREFIX-SUFFIX construct rdf-term-view iri exit
   then
   kind N-LITERAL = if
      state node LITERAL-PARTS construct rdf-term-view literal exit
   then state node kind NAME-VIEW ;

: PATH-VIEW ( query-part<path> -- path-view )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K {: kind:n :}
   kind N-IRI = if
      state node PREFIX-SUFFIX construct path-view iri exit
   then
   kind N-VAR = if
      state node VAR-PARTS construct path-view var-ref exit
   then state node state node NODE-OP@ OPERATOR-VIEW ;

: EXPRESSION-VIEW ( query-part<expression> -- expression-view )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K {: kind:n :}
   kind N-VAR = if
      state node VAR-PARTS construct expression-view var-ref exit
   then
   kind TERM-KIND? if
      state node QUERY-PART-MAKE construct expression-view term exit
   then
   kind N-CALL = if state node CALL-VIEW exit then
   state node kind OPERATION-VIEW ;

\ A GROUP BY, a HAVING, one ORDER BY key, a LIMIT or an OFFSET.
: MODIFIER-VIEW ( query-part<modifier> -- modifier-view )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K {: kind:n :}
   kind N-GROUPBY = if
      state node A-CURSOR construct modifier-view group-by exit
   then
   kind N-HAVING = if
      state node A-CURSOR construct modifier-view having exit
   then
   kind N-LIMIT = if
      state node NODE-VALUE@ construct modifier-view limit exit
   then
   kind N-OFFSET = if
      state node NODE-VALUE@ construct modifier-view offset exit
   then state node QUERY-PART-MAKE construct modifier-view order-by ;

\ A projected or grouping expression and the variable AS names, none
\ for an expression written alone.
: ALIAS-VIEW ( query-part<alias>
      -- query-part<expression> option<query-part<var>> )
   QUERY-PART-UNMAKE {: state node:n :}
   state node NODE-K N-ALIAS = if
      state node TWO-PARTS OPTION:SOME exit
   then state node QUERY-PART-MAKE OPTION:NONE ;

\ An order key's expression and whether it sorts descending.
: ORDER-VIEW ( query-part<order> -- query-part<expression> bool )
   QUERY-PART-UNMAKE {: state node:n :}
   state node A-PART  state node NODE-FLAGS@ F-DESC and 0<> ;

\ IRI() of the text as COMPILE's IRI() answers it, and true; false when a
\ byte is not an IRIREF's, a % starts no %XX, or with no scheme a colon
\ precedes the first /, ? or # or the query has no BASE. al gives the split
\ record and the resolved text's buffer; a text with a scheme is answered
\ as given. It writes nothing of the parse: any task may call it while
\ the query lasts.
: RESOLVE-IRI ( ^query str ^ALLOC:allocator -- str bool )
   {: q:^ text:str al:^ :} q @ QUERY-UNMAKE text al RESOLVE-TEXT ;

\ Rejects the query at the part, as the parser rejects: called on the
\ task running PARSE's second quotation, it makes PARSE answer false with
\ the text `L:C: expected X, found Y; FIX`, the line and a caret under the
\ part's place. It forks the parse's record in the parse's arena, so
\ placing the caret writes nothing another reader of the parse reads.
: REJECT-PART ( query-part<k> str str -- )
   {: part expected:str fix:str :}
   part QUERY-PART-UNMAKE {: state node:n :}
   state SYNTAX-FORK node expected fix REJECT-NODE ;

seal-package
;package
