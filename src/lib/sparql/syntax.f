\ Caller-owned syntax. Node zero is absent; lists are cons nodes so a
\ shared RDF term has no mutable sibling link. The caller owns the arena.
\ A rejection reads `L:C: expected X, found Y; FIX`, then `L | ` and line L
\ of the query as written, then a caret under column C. L and C count from 1,
\ C in bytes. A line over 80 bytes shows 40 bytes each side of C, `...` at
\ each cut end; the caret's padding is the visible width of what precedes it.
\ A fix removes the mistake it names: applied as written, the query parses
\ there or is rejected later for a mistake of its own. Later is, by a later
\ stage, anywhere; by the same stage or an earlier one (lexer, parser,
\ validator), past the found token the fix keeps, or at it when it ends a
\ construct (the end of the query, `}`, `)` or `]`) and the fix wrote only
\ before it, or at a closer the fix wrote when it wrote nothing else; not
\ before where it stood when the fix removes or replaces it. A
\ fix replaces, removes or moves the found token or tokens it names; writes
\ before it, or a variable into GROUP BY; writes the closer of a construct the
\ found token cannot continue, unless one of its own closers follows and the
\ found token starts no pattern, or moves a data block's } there when its own
\ } follows; or puts a condition or a row in parentheses, or the triples or
\ pattern before a UNION in braces. Found whole: a
\ malformed escape, blank node label or language tag, a nameless `?` or `$`,
\ a line break in a one-quote string and a prefixed name whose prefix ends
\ in `.`; an unclosed string, at its line's first `}`, `)` or `]` after its
\ quote or at its end.

require src/lib/adt/nullable.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/map.f
require src/lib/siphash.f
require src/lib/reason.f
require src/lib/utf8-scalar.f
require src/lib/unicode/visible.f
require src/core/rejection.f
require src/lib/fmt.f
require src/lib/sparql/segs.f

package SPARQL

private

-10000 constant E-FIRST
-10099 constant E-LAST
-10001 s" rejected SPARQL query" ERROR:CODE E-QUERY
\ A gated compile's reads passed MOST. Caught where the compile forks, which
\ compiles ungated; no caller sees the code.
-10003 s" a gated SPARQL compile past its reads" ERROR:CODE E-READS

\ The reads, items, aliases but those naming values, and variables up to
\ which a compile writes gate copies and per-branch forms.
512 constant MOST

\ What a rejection past MOST expects, and its fix.
: MOST-TEXT ( -- str str )
   s" at most 512 patterns, sources they match and variables"
   s" nest fewer EXISTS and MINUS groups in each other, split the query, or state predicates so that fewer sources match" ;

\ The bytes a query's arena may map while it compiles, its parse's included. It
\ bounds a compile's time, whose square terms come from walking a group's other
\ patterns for each of its patterns, OPTIONALs, MINUSes, BINDs and sub-SELECTs.
1048576 constant MOST-MAPPED

\ What a rejection past MOST-MAPPED expects.
: MAPPED-TEXT ( -- str ) s" a query that compiles in at most 1 MiB" ;

\ The entries PostgreSQL takes in one SELECT list or VALUES row, the hidden
\ ones its ORDER BY, GROUP BY and window keys add included; it rejects a
\ wider one at no position.
1664 constant MOST-COLUMNS

\ What a rejection past MOST-COLUMNS expects, and its fix.
: COLUMNS-TEXT ( -- str str )
   s" at most 1,664 columns in one SQL list"
   s" bind fewer variables in one group, or split the query" ;

\ Answers the first quotation's n, or the second's where an arena's limit
\ stops the first.
: UNDER-LIMIT ( [ -- n ] [ -- n ] -- n )
   {: body token :}
   body catch {: rc:n :}
   rc 0= if exit then
   drop rc ARENA:E-LIMIT <> if rc throw then
   token execute ;

1 constant N-IRI
2 constant N-LITERAL
3 constant N-VAR
4 constant N-BNODE
5 constant N-UNDEF
6 constant N-CALL
7 constant N-UNARY
8 constant N-BINARY
9 constant N-LIST
10 constant N-TRIPLE
11 constant N-GROUP
12 constant N-OPTIONAL
13 constant N-UNION
14 constant N-MINUS
15 constant N-GRAPH
16 constant N-PREFIX
17 constant N-FILTER
18 constant N-BIND
19 constant N-VALUES
20 constant N-SELECT
21 constant N-ASK
24 constant N-PATH
25 constant N-ALIAS
27 constant N-ORDER
28 constant N-GROUPBY
29 constant N-HAVING
30 constant N-LIMIT
31 constant N-OFFSET
32 constant N-QUERY-INFO

\ Every term kind, and no other, is numbered N-IRI through N-UNDEF.
: TERM-KIND? ( n -- bool ) dup N-IRI >= swap N-UNDEF <= and ;

1 constant F-DISTINCT
\ The node or one below it calls RAND, UUID or STRUUID.
2 constant F-VOLATILE
4 constant F-STAR
\ The node, evaluated in place, calls a function whose value can be
\ longer than any one of its arguments; set by PARSE.
8 constant F-BUILDS
32 constant F-DESC
\ A FILTER conjunct, or an `&&` of them, that a copy in its group tests at
\ least as early; set by PARSE, never on a term, whose node may be shared.
16 constant F-REPEATED
64 constant F-GENERATED
\ An N-SELECT at the node, or in a part of it other than its next, is sliced
\ or reads an aggregate whose value can depend on read order; set by PARSE.
128 constant F-ORDERED
\ An N-QUERY-INFO, whose only flag it is: solutions equal on the names its
\ SELECT DISTINCT selects may differ on ORDER BY's keys; set by PARSE.
1 constant F-ORDER-VARIES

\ A term (IRI, literal, variable, blank node, UNDEF) has no parts; its
\ fields hold its head, datatype, language and number. Any other node's
\ a, b, c and d hold node indexes or 0, and value its other number.
\ The packed cell holds, from bit 0, the decoded offset of the token the
\ node was read at (23 bits, FAR for one they do not hold), its operator's
\ or builtin's number (8, else 0), its text's length (11) and start less
\ that offset (6, signed), a bit for a side text, a bit for extra cells,
\ flags (8) and kind (6). A text that is no slice of the decoded source, or
\ does not fit, is a side text. A and b hold a kind's first two fields
\ below, each a node index or a count of nodes or bytes the compile holds,
\ so below 2^32; once a later field, a side text or a FAR offset is set, b
\ holds the index of the node's extra cells: the second field, the later
\ ones in order, the side text's index, then the offset.
\ LIMIT's and OFFSET's value, a number the query writes, is the second
\ extra cell. An IRI's value is, on a node a PREFIX declares that has a head,
\ how many bytes of its text names have copied, and on a node that is a head,
\ where its first step's id is in LONG-HEADS-IDS, 0 before it.
\   IRI: c d value              literal: a value b
\   variable, blank node, prefix: value
\   call, triple: a b c         list: a b value d
\   unary, binary, path: a b    SELECT, ASK: a b d
\   query info: a b c value     every other kind: a b c d value
STRUCTURE node DERIVE addr
   FIELD packed n
   FIELD a u32
   FIELD b u32
;STRUCTURE

\ Each packed field's first bit and width.
: OFFSET-BITS ( -- n n ) 0 23 ;
: OP-BITS ( -- n n ) 23 8 ;
: LENGTH-BITS ( -- n n ) 31 11 ;
: DELTA-BITS ( -- n n ) 42 6 ;
: SIDE-BITS ( -- n n ) 48 1 ;
: EXTRA-BITS ( -- n n ) 49 1 ;
: FLAGS-BITS ( -- n n ) 50 8 ;
\ The top field: NODE-K and PART@ read it with a shift alone.
: KIND-BITS ( -- n n ) 58 6 ;

0 constant PART-A
1 constant PART-B
2 constant PART-C
3 constant PART-D
4 constant PART-VALUE

\ Where a kind keeps a field: nowhere, a, b, or the second, third or
\ fourth extra cell.
0 constant IN-NONE
1 constant IN-A
2 constant IN-B
3 constant IN-X1
4 constant IN-X2
5 constant IN-X3

\ Per kind, the place of each field in 4 bits from field a's, and from
\ bit 20 how many extra cells its fields take.
N-QUERY-INFO 1+ TYPED-BUFFER LAYOUTS n

: LAYOUT! ( n n n n n n -- )
   {: kind:n a:n b:n c:n d:n value:n :}
   a b max c max d max value max 1- 0 max 20 lshift
   value 16 lshift or d 12 lshift or c 8 lshift or
   b 4 lshift or a or kind LAYOUTS ! ;

: VALUE-ONLY ( n -- )
   IN-NONE IN-NONE IN-NONE IN-NONE IN-A LAYOUT! ;

: INSTALL-LAYOUTS ( -- )
   N-QUERY-INFO 1+ 1 ?do i IN-A IN-B IN-X1 IN-X2 IN-X3 LAYOUT! loop
   N-IRI IN-NONE IN-NONE IN-A IN-B IN-X1 LAYOUT!
   N-LITERAL IN-A IN-X1 IN-NONE IN-NONE IN-B LAYOUT!
   N-VAR VALUE-ONLY N-BNODE VALUE-ONLY N-PREFIX VALUE-ONLY
   N-LIMIT IN-NONE IN-NONE IN-NONE IN-NONE IN-X1 LAYOUT!
   N-OFFSET IN-NONE IN-NONE IN-NONE IN-NONE IN-X1 LAYOUT!
   N-CALL IN-A IN-B IN-X1 IN-NONE IN-NONE LAYOUT!
   N-TRIPLE IN-A IN-B IN-X1 IN-NONE IN-NONE LAYOUT!
   N-LIST IN-A IN-B IN-NONE IN-X2 IN-X1 LAYOUT!
   N-UNARY IN-A IN-B IN-NONE IN-NONE IN-NONE LAYOUT!
   N-BINARY IN-A IN-B IN-NONE IN-NONE IN-NONE LAYOUT!
   N-PATH IN-A IN-B IN-NONE IN-NONE IN-NONE LAYOUT!
   N-SELECT IN-A IN-B IN-NONE IN-X1 IN-NONE LAYOUT!
   N-ASK IN-A IN-B IN-NONE IN-X1 IN-NONE LAYOUT!
   N-QUERY-INFO IN-A IN-B IN-X1 IN-NONE IN-X2 LAYOUT! ;

INSTALL-LAYOUTS

STRUCTURE token DERIVE addr
   FIELD kind n
   FIELD text str
   FIELD rejected bool
   FIELD id n
;STRUCTURE

\ Where an escape ends, in the decoded query and in the query as written.
STRUCTURE escape DERIVE addr
   FIELD decoded n
   FIELD original n
;STRUCTURE

STRUCTURE iri-parts DERIVE addr
   FIELD scheme str
   FIELD authority str
   FIELD path str
   FIELD query str
   FIELD fragment str
   FIELD flags n
;STRUCTURE

\ A text IRIs start with, and a head for them, an IRI node. A BASE without a
\ scheme overwrites the bytes from where its IRI leaves the base before it, so
\ a chain takes the room of its longest.
STRUCTURE base-text DERIVE addr
   FIELD buf ^VEC:vector<u8>
   FIELD head n
   FIELD kept n  \ how many of the bytes the head's text starts with
   FIELD grown ^VEC:vector<u8>  \ the head's text where GROW-HEAD made it
;STRUCTURE

\ What a reference resolves against, by offsets in two texts: the base's own,
\ and one that starts with its path's directory, dot segments removed.
STRUCTURE iri-base DERIVE addr
   FIELD text ^base-text
   FIELD scheme-end n  \ past the colon
   FIELD path n
   FIELD path-end n
   FIELD query-end n
   FIELD directory ^base-text  \ text, when that one starts so
   FIELD slashes ^VEC:vector<n>  \ the offsets of the directory's slashes
;STRUCTURE

STRUCTURE intern-table DERIVE addr
   FIELD older nullable<intern-table>
   FIELD indexes ^VEC:vector<u32>  \ the node indexes, by FIRST-SLOT
   FIELD hashes ^VEC:vector<n>  \ each index's key's hash, in its slot
   FIELD count n  \ the entries it holds
;STRUCTURE

\ Node indexes by key, in tables newest first, each made at its final size,
\ so no entry is copied.
STRUCTURE interns DERIVE addr
   FIELD newest nullable<intern-table>  \ none until the first entry
   FIELD slots n  \ the first table's slot count
   FIELD k0 n
   FIELD k1 n
   FIELD arena ^ARENA:arena
   FIELD sip SIPHASH:state
;STRUCTURE

\ HEAD-STEP bytes that follow another step of a head, or start one. Two heads
\ have one step where all their bytes through it are equal.
STRUCTURE head-step DERIVE addr
   FIELD before n  \ that step's id, 0 for none
   FIELD text str
   FIELD sip SIPHASH:state  \ the interns' hash of a head through this step
;STRUCTURE

STRUCTURE long-heads DERIVE addr
   FIELD ids ^segs<u32>  \ each long head's step ids, in order, from index 1
   FIELD steps ^segs<head-step>  \ by id, from 1
   FIELD interns interns  \ the ids by the step before and the text
;STRUCTURE

\ An IRI token's text by decoded offset and length, and its node; a token
\ that ends past what 32 bits hold is not kept.
STRUCTURE spelling DERIVE addr
   FIELD offset u32
   FIELD length u32
   FIELD node u32
;STRUCTURE

\ The fixed IRIs a parse makes one node each of, by number.
0 constant KNOWN-TYPE
1 constant KNOWN-FIRST
2 constant KNOWN-REST
3 constant KNOWN-NIL
4 constant KNOWN-LANG-STRING
5 constant KNOWN-STRING
6 constant KNOWN-INTEGER
7 constant KNOWN-DECIMAL
8 constant KNOWN-DOUBLE
9 constant KNOWN-BOOLEAN
10 constant KNOWN-IRIS

\ A variable added to a set: the cell of the places it set, and what that held.
STRUCTURE addition DERIVE addr
   FIELD older nullable<addition>
   FIELD slot u32
   FIELD before u32
;STRUCTURE

\ The parser reads the tokens before, at and after the cursor, which is the
\ current token's decoded offset; a token of kind 0 is the end.
\ Names holds the first variable, prefix and blank node label node of each
\ name. That node's value is a variable's number, from 1 in order of first
\ use, a prefix's IRI node, or the group a label was first used in. The
\ declared base is the BASE IRI's node, 0 for none; base is set with it. No
\ name from position to word-end has a colon.
STRUCTURE syntax DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD work ^ARENA:arena  \ a child of arena that frames cut back
   FIELD nodes ^segs<node>
   FIELD extras ^segs<n>  \ the nodes' extra cells
   FIELD side ^segs<str>  \ the side texts
   FIELD previous token
   FIELD current token
   FIELD next token
   FIELD source str
   FIELD original str
   FIELD pending str  \ what a read past an early end throws, else empty
   FIELD cut-token n  \ the start of the token lexed to an early end, else -1
   FIELD escapes ^VEC:vector<escape>
   FIELD position n
   FIELD word-end n
   FIELD cursor n
   FIELD root n
   FIELD variables n  \ how many variables there are
   FIELD places ^VEC:vector<u32>  \ the validator's, each variable's in each set
   FIELD addition nullable<addition>  \ the validator's newest
   FIELD additions n  \ how many the validator keeps
   FIELD declared-base n
   FIELD base ^iri-base
   FIELD reference iri-parts  \ the reference being resolved, refilled by each split
   FIELD serial n
   FIELD group n
   FIELD nesting n
   FIELD interns interns  \ the IRI and literal nodes by key
   FIELD heads nullable<long-heads>  \ none before the first long head
   FIELD names interns
   FIELD spelled n  \ how many spellings are kept
   \ The kept IRI texts by NAME-HASH, linearly probed: no slots until the
   \ first, then a power of two, at most half full, node 0 in an empty one.
   FIELD spellings ^VEC:vector<spelling>
   FIELD flag-calls bool  \ whether a call read is volatile or builds
   FIELD exists bool  \ whether an EXISTS call was read
   FIELD filtered ^VEC:vector<n>  \ the groups holding a FILTER, as closed
   FIELD known ^VEC:vector<n>  \ the fixed IRIs' nodes, 0 until made
;STRUCTURE

\ The offset in the query as written of decoded offset n: the last escape
\ ending at or before n fixes the distance between the two.
: WRITTEN ( ^syntax n -- n )
   {: state at:n :}
   state SYNTAX-ESCAPES @ {: shifts :}
   0 0 0 begin
      dup shifts VEC:COUNT < if
         shifts over VEC:AT ESCAPE-DECODED @ at <=
      else false then
   while
      {: index:n :} 2drop
      shifts index VEC:AT {: pair :}
      pair ESCAPE-DECODED @ pair ESCAPE-ORIGINAL @ index 1+
   repeat drop {: from:n to:n :}
   at from - to + ;

\ The end of the line from offset n, before its LF or CRLF.
: LINE-END ( str n -- n )
   {: line:str start:n :}
   line str> {: text size:n :}
   start begin
      dup size < if text over + c@ 10 <> else false then
   while 1+ repeat {: end:n :}
   end size < end start > and if
      text end 1- + c@ 13 = if end 1- exit then
   then end ;

\ The part of the line from start to end shown around offset n, cut at
\ character starts.
: WINDOW ( str n n n -- n n )
   {: line:str start:n end:n at:n :}
   line str> drop {: text :}
   end start - 80 <= if start end exit then
   at 40 - start max begin
      dup at < if text over + c@ $C0 and $80 = else false then
   while 1+ repeat {: from:n :}
   text from + end from - >str at 40 + end min from -
      UTF8:FIT from + from swap ;

\ Appends n spaces and a caret.
: CARET ( n -- )
   0 ?do s"  " REASON:APPEND loop s" ^" REASON:APPEND ;

\ Appends line L of the query as written, which starts at the first offset,
\ and a caret under the second.
: SHOW-LINE ( ^syntax n n n -- )
   {: state line:n start:n at:n :}
   state SYNTAX-ORIGINAL @ {: original:str :}
   original str> drop {: text :}
   original start LINE-END {: end:n :}
   original start end at WINDOW {: from:n to:n :}
   s\" \n" REASON:APPEND
   line FMT:INT$ dup str> nip 3 + {: lead:n :} REASON:APPEND
   s"  | " REASON:APPEND
   from start > if s" ..." REASON:APPEND then
   text from + to from - >str REASON:VISIBLE
   to end < if s" ..." REASON:APPEND then
   s\" \n" REASON:APPEND
   from start > if 3 else 0 then lead +
   text from + at from - >str UNICODE-VISIBLE:LEN + CARET ;

\ Appends what was found, quoted; empty is the end of the query.
: FOUND-TEXT ( str -- )
   {: found:str :}
   found str> nip 0= if
      s" the end of the query" REASON:APPEND exit
   then
   found REASON:SHOWN REASON:QUOTE ;

\ Throws E-QUERY at decoded offset n with what was expected, what was found
\ (empty for the end of the query) and the fix.
: REJECTED ( ^syntax n str str str -- )
   {: state at:n x:str y:str f:str :}
   state at WRITTEN {: spot:n :}
   state SYNTAX-ORIGINAL @ str> drop {: text :}
   text text spot + 1 1 0 REJECTION:POSITION drop
      {: line:n col:n :}
   REASON:OPEN line col REASON:AT
   REASON:EXPECTED x REASON:APPEND
   REASON:FOUND y FOUND-TEXT
   REASON:FIX f REASON:APPEND
   state line spot col 1- - spot SHOW-LINE
   E-QUERY REASON:STOP ;

\ The text of the token after the parser's current one, empty past the
\ last.
: NEXT-TOKEN$ ( ^syntax -- str )
   SYNTAX-NEXT TOKEN-TEXT @ ;

\ Rejects at the lexer's position, found the character there; the
\ position is then past it, as REJECT-SPAN leaves it past what it found.
: REJECT-BYTE ( ^syntax str str -- )
   {: state x:str f:str :}
   state SYNTAX-SOURCE @ {: source:str :}
   source str> {: text size:n :}
   state SYNTAX-POSITION @ {: at:n :}
   at size >= if 0 else source at UTF8:SUBPART-END at - then
      {: wide:n :}
   at wide + state SYNTAX-POSITION !
   state at x text at + wide >str f REJECTED ;

\ Rejects at byte n, found the bytes from n to the lexer's position.
: REJECT-SPAN ( ^syntax n str str -- )
   {: state at:n x:str f:str :}
   state SYNTAX-SOURCE @ str> drop {: text :}
   state SYNTAX-POSITION @ at - {: wide:n :}
   state at x text at + wide >str f REJECTED ;

\ Runs the quotation; when it rejects the query, keeps the rejection as
\ the one a read past the source's end throws, and answers true.
: KEEP-PENDING ( ^syntax [ -- ] -- bool )
   {: state reject :}
   reject catch {: code:n :}
   code 0= if false exit then
   code E-QUERY <> if code throw then
   code REASON:TEXT$ state SYNTAX-ARENA @ ARENA:COPY
   state SYNTAX-PENDING ! true ;

\ Throws the kept rejection, the lexer's position then at the source's end.
: THROW-PENDING ( ^syntax -- )
   {: state :}
   state SYNTAX-SOURCE @ STR:LEN state SYNTAX-POSITION !
   state SYNTAX-PENDING @ E-QUERY REASON:THROW ;

: ENDS-EARLY? ( ^syntax -- bool )
   SYNTAX-PENDING @ STR:LEN 0<> ;

: NODE ( ^syntax n -- ^node )
   swap SYNTAX-NODES @ swap [type] node SEG-AT ;

: PACKED@ ( ^node n n -- n )
   {: node at:n width:n :}
   node NODE-PACKED @ at rshift 1 width lshift 1- and ;

: PACKED! ( ^node n n n -- )
   {: node value:n at:n width:n :}
   1 width lshift 1- at lshift {: mask:n :}
   node NODE-PACKED @ mask invert and
   value at lshift mask and or node NODE-PACKED ! ;

\ What the offset's bits hold for one from this up, which an extra cell holds.
: FAR ( -- n ) 1 OFFSET-BITS nip lshift 1- ;

: FAR? ( ^node -- bool ) OFFSET-BITS PACKED@ FAR = ;
: SIDE? ( ^node -- bool ) SIDE-BITS PACKED@ 0<> ;
: EXTRA? ( ^node -- bool ) EXTRA-BITS PACKED@ 0<> ;

\ The text's start less the offset, sign extended.
: DELTA@ ( ^node -- n )
   DELTA-BITS PACKED@ dup 1 DELTA-BITS nip 1- lshift >= if
      1 DELTA-BITS nip lshift -
   then ;

: NODE-K ( ^syntax n -- n ) NODE NODE-PACKED @ KIND-BITS drop rshift ;

: LAYOUT ( ^syntax n -- n ) NODE-K LAYOUTS @ ;

\ Where the node's kind keeps the field.
: PLACE-OF ( ^node n -- n )
   {: node part:n :}
   node KIND-BITS PACKED@ LAYOUTS @ part 4 * rshift 15 and ;

\ How many extra cells node n's fields take.
: FIELD-CELLS ( ^syntax n -- n ) LAYOUT 20 rshift ;

\ Extra cell n of the node.
: EXTRA ( ^syntax ^node n -- ^n )
   {: state node slot:n :}
   state SYNTAX-EXTRAS @ node NODE-B @ slot + [type] n SEG-AT ;

: PART@ ( ^syntax n n -- n )
   {: state index:n part:n :}
   state index NODE {: node :}
   node NODE-PACKED @ {: packed:n :}
   packed KIND-BITS drop rshift LAYOUTS @ part 4 * rshift 15 and {: place:n :}
   place IN-NONE = if 0 exit then
   place IN-A = if node NODE-A @ exit then
   packed EXTRA-BITS drop rshift 1 and 0<> if
      state node place IN-B - EXTRA @ exit
   then
   place IN-B = if node NODE-B @ else 0 then ;

\ Gives node n n new extra cells holding its fields' extra cells and its side
\ text's index, or else its b.
: MOVE-EXTRAS ( ^syntax n n -- )
   {: state index:n size:n :}
   state index NODE {: node :}
   state SYNTAX-EXTRAS @ {: cells:^ :}
   cells SEG-COUNT {: at:n :}
   cells at size + [type] n SEG-ENSURE
   node EXTRA? if
      state index FIELD-CELLS node SIDE? if 1+ then 0 ?do
         state node i EXTRA @ cells at i + [type] n SEG-AT !
      loop
   else node NODE-B @ cells at [type] n SEG-AT ! then
   at >U32 node NODE-B ! node 1 EXTRA-BITS PACKED! ;

\ A kind keeps only the fields its row in INSTALL-LAYOUTS names: a write
\ to any other field is lost, so code that sets a new field of a kind
\ names it in that row first.
: PART! ( ^syntax n n n -- )
   {: state index:n part:n value:n :}
   state index NODE {: node :}
   node part PLACE-OF {: place:n :}
   place IN-NONE = if exit then
   place IN-A = if value >U32 node NODE-A ! exit then
   node EXTRA? 0= if
      place IN-B = if value >U32 node NODE-B ! exit then
      value 0= if exit then
      state index state index FIELD-CELLS MOVE-EXTRAS
   then value state node place IN-B - EXTRA ! ;

\ The node's side text's cell in the side array.
: SIDE ( ^syntax n -- ^str )
   {: state index:n :}
   state SYNTAX-SIDE @
   state state index NODE state index FIELD-CELLS EXTRA @
   [type] str SEG-AT ;

\ Where a FAR node keeps its decoded offset.
: FAR-CELL ( ^syntax n -- ^n )
   {: state index:n :}
   state state index NODE state index FIELD-CELLS 1+ EXTRA ;

: NODE-TOKEN@ ( ^syntax n -- n )
   {: state index:n :}
   state index NODE OFFSET-BITS PACKED@ {: at:n :}
   at FAR = if state index FAR-CELL @ else at then ;

: TEXT$ ( ^syntax n -- str )
   {: state index:n :}
   state index NODE {: node :}
   node SIDE? if state index SIDE @ exit then
   state SYNTAX-SOURCE @ str> drop
   state index NODE-TOKEN@ + node DELTA@ +
   node LENGTH-BITS PACKED@ >str ;

\ The text's start less node n's offset, and whether the node holds the
\ text as a slice of the decoded source.
: SLICE ( ^syntax n str -- n bool )
   {: state index:n text:str :}
   text str> {: start length:n :}
   length 0= if 0 true exit then
   state SYNTAX-SOURCE @ str> {: base size:n :}
   start base - {: at:n :}
   at state index NODE-TOKEN@ - {: delta:n :}
   1 DELTA-BITS nip 1- lshift {: reach:n :}
   delta at 0 >= at length + size <= and
   delta reach negate >= and delta reach < and
   length 1 LENGTH-BITS nip lshift < and ;

: TEXT! ( ^syntax n str -- )
   {: state index:n text:str :}
   state index NODE {: node :}
   state SYNTAX-SIDE @ {: side:^ :}
   node SIDE? 0= if
      state index text SLICE if
         node swap DELTA-BITS PACKED!
         node text str> nip LENGTH-BITS PACKED! exit
      then drop
      state index FIELD-CELLS {: slot:n :}
      node FAR? 0= if state index slot 1+ MOVE-EXTRAS then
      side SEG-COUNT state node slot EXTRA !
      side [type] str SEG-PUSH drop node 1 SIDE-BITS PACKED!
   then text state index SIDE ! ;

: NODE-A@ ( ^syntax n -- n ) PART-A PART@ ;
: NODE-B@ ( ^syntax n -- n ) PART-B PART@ ;
: NODE-C@ ( ^syntax n -- n ) PART-C PART@ ;
: NODE-D@ ( ^syntax n -- n ) PART-D PART@ ;
: NODE-VALUE@ ( ^syntax n -- n ) PART-VALUE PART@ ;
: NODE-FLAGS@ ( ^syntax n -- n ) NODE FLAGS-BITS PACKED@ ;
: NODE-OP@ ( ^syntax n -- n ) NODE OP-BITS PACKED@ ;

: NODE-A! ( ^syntax n n -- ) PART-A swap PART! ;
: NODE-B! ( ^syntax n n -- ) PART-B swap PART! ;
: NODE-C! ( ^syntax n n -- ) PART-C swap PART! ;
: NODE-D! ( ^syntax n n -- ) PART-D swap PART! ;
: NODE-VALUE! ( ^syntax n n -- ) PART-VALUE swap PART! ;
: NODE-FLAGS! ( ^syntax n n -- )
   rot rot NODE swap FLAGS-BITS PACKED! ;
: NODE-OP! ( ^syntax n n -- )
   rot rot NODE swap OP-BITS PACKED! ;

\ Sets node n's offset n, where a slice text no longer reads.
: NODE-OFFSET! ( ^syntax n n -- )
   {: state index:n at:n :}
   state index NODE {: node :}
   at FAR < if node at OFFSET-BITS PACKED! exit then
   node FAR? 0= if
      state index state index FIELD-CELLS 2 + MOVE-EXTRAS
      node FAR OFFSET-BITS PACKED!
   then
   at state index FAR-CELL ! ;

\ A slice text is held again from the new offset.
: NODE-TOKEN! ( ^syntax n n -- )
   {: state index:n at:n :}
   state index TEXT$ {: text:str :}
   state index at NODE-OFFSET!
   state index NODE SIDE? 0= if state index text TEXT! then ;

\ The node's fields and text are placed again as the kind keeps them.
: NODE-KIND! ( ^syntax n n -- )
   {: state index:n kind:n :}
   state index NODE {: node :}
   state index TEXT$ {: text:str :}
   state index NODE-A@ {: a:n :}
   state index NODE-B@ {: b:n :}
   state index NODE-C@ {: c:n :}
   state index NODE-D@ {: d:n :}
   state index NODE-VALUE@ {: value:n :}
   state index NODE-TOKEN@ {: at:n :}
   node FLAGS-BITS PACKED@ {: flags:n :}
   0 node NODE-PACKED ! 0 node NODE-A ! 0 node NODE-B !
   node kind KIND-BITS PACKED! state index at NODE-OFFSET!
   node flags FLAGS-BITS PACKED!
   state index a NODE-A! state index b NODE-B!
   state index c NODE-C! state index d NODE-D!
   state index value NODE-VALUE! state index text TEXT! ;

\ A node of the kind at decoded offset at, where a rejection at it points:
\ the token that makes it.
: PLACED-NODE ( ^syntax n n -- n )
   {: state kind:n at:n :}
   state SYNTAX-NODES @ SEG-COUNT {: index:n :}
   state SYNTAX-NODES @ [type] node SEG-PUSH {: node :}
   node kind KIND-BITS PACKED!
   state index at NODE-OFFSET! index ;

: ADD-NODE ( ^syntax n -- n ) over SYNTAX-CURSOR @ PLACED-NODE ;

\ Only query forms carry this node: trailing VALUES, aggregates and projected
\ names, read by validation and emission; the offset of a projection's `*`
\ token places its rejection.
: QUERY-INFO ( ^syntax n -- n ) nip 1+ ;

\ The info node is added right after the query, where QUERY-INFO finds it.
: NEW-QUERY ( ^syntax n -- n )
   {: state kind:n :}
   state kind ADD-NODE {: query:n :}
   state N-QUERY-INFO ADD-NODE drop query ;

: QUERY-VALUES@ ( ^syntax n -- n ) over swap QUERY-INFO NODE-A@ ;
: QUERY-AGGREGATES ( ^syntax n -- n ) over swap QUERY-INFO NODE-B@ ;
: QUERY-NAMES ( ^syntax n -- n ) over swap QUERY-INFO NODE-C@ ;
: QUERY-STAR ( ^syntax n -- n ) over swap QUERY-INFO NODE-VALUE@ ;

: QUERY-VALUES! ( ^syntax n n -- )
   {: state query:n x:n :} state state query QUERY-INFO x NODE-A! ;
: QUERY-AGGREGATES! ( ^syntax n n -- )
   {: state query:n x:n :} state state query QUERY-INFO x NODE-B! ;
: QUERY-NAMES! ( ^syntax n n -- )
   {: state query:n x:n :} state state query QUERY-INFO x NODE-C! ;
: QUERY-STAR! ( ^syntax n n -- )
   {: state query:n x:n :}
   state state query QUERY-INFO x NODE-VALUE! ;

: TEXT-NODE ( ^syntax n str -- n )
   {: state kind:n text:str :}
   state kind ADD-NODE {: index:n :}
   state index text TEXT! index ;

\ Hash h's first slot, its low bits, in a linearly probed table: a power of
\ two slots, 0 in an empty one, at most half of them full.
: FIRST-SLOT ( ^VEC:vector<u32> n -- n ) swap VEC:COUNT 1- and ;

: NEXT-SLOT ( ^VEC:vector<u32> n -- n ) 1+ FIRST-SLOT ;

\ The table's first empty slot from hash h's.
: EMPTY-SLOT ( ^VEC:vector<u32> n -- n )
   {: slots:^ h:n :}
   slots h FIRST-SLOT
   begin slots over VEC:AT @ 0<> while slots swap NEXT-SLOT repeat ;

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

\ The node index in the table under the hash that the quotation finds
\ equal, 0 for none.
: PROBE ( ^intern-table n [ n -- bool ] -- n )
   {: t:^ hash:n same :}
   t INTERN-TABLE-INDEXES @ {: slots:^ :}
   t INTERN-TABLE-HASHES @ {: hashes:^ :}
   slots hash FIRST-SLOT begin slots over VEC:AT @ dup 0<> while
      {: j:n index:n :}
      hashes j VEC:AT @ hash = if
         index same execute if index exit then
      then
      slots j NEXT-SLOT
   repeat drop drop 0 ;

\ The node index under the hash that the quotation finds equal, 0 for none.
: INTERNED ( ^interns n [ n -- bool ] -- n )
   {: interns:^ hash:n same :}
   interns INTERNS-NEWEST @ begin MATCH nullable
      none OF 0 exit ENDOF
      some OF {: t:^ :}
         t hash same PROBE dup 0<> if exit then drop
         t INTERN-TABLE-OLDER @
      ENDOF
   ;MATCH again ;

\ Puts node index n under the hash in the table, which has an empty slot.
: PLACE ( ^intern-table n n -- )
   {: t:^ hash:n index:n :}
   t INTERN-TABLE-INDEXES @ {: slots:^ :}
   slots hash EMPTY-SLOT {: j:n :}
   index >U32 slots j VEC:AT !  hash t INTERN-TABLE-HASHES @ j VEC:AT !
   1 t INTERN-TABLE-COUNT +! ;

: FULL? ( ^intern-table -- bool )
   {: t:^ :}
   t INTERN-TABLE-COUNT @ 2 * t INTERN-TABLE-INDEXES @ VEC:COUNT >= ;

\ The slots of the tables from this one to the oldest.
: SLOTS-FROM ( nullable<intern-table> -- n )
   0 swap begin MATCH nullable
      none OF exit ENDOF
      some OF {: total:n t:^ :}
         total t INTERN-TABLE-INDEXES @ VEC:COUNT +  t INTERN-TABLE-OLDER @
      ENDOF
   ;MATCH again ;

\ A new newest table, as many slots as all before it or the first slot count
\ if more; elements apart from headers, so a header adds no granule.
: ADD-TABLE ( ^interns -- ^intern-table )
   {: interns:^ :}
   interns INTERNS-NEWEST @ SLOTS-FROM interns INTERNS-SLOTS @ max {: size:n :}
   interns INTERNS-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] intern-table ALLOC:NEW {: t:^ :}
   al 0 [type] u32 VEC:NEW dup size VEC:RESIZE-N t INTERN-TABLE-INDEXES !
   al 0 [type] n VEC:NEW dup size VEC:RESIZE-N t INTERN-TABLE-HASHES !
   interns INTERNS-NEWEST @ t INTERN-TABLE-OLDER !
   t NULLABLE:SOME interns INTERNS-NEWEST ! t ;

\ Adds node index n under the hash.
: +INTERN ( ^interns n n -- )
   {: interns:^ hash:n index:n :}
   interns INTERNS-NEWEST @ MATCH nullable
      none OF interns ADD-TABLE ENDOF
      some OF ENDOF
   ;MATCH
   dup FULL? if drop interns ADD-TABLE then
   hash index PLACE ;

\ The interns' SipHash key, k0 then k1.
: INTERNS-KEY ( ^interns -- n n )
   {: table:^ :} table INTERNS-K0 @ table INTERNS-K1 @ ;

\ The SipHash state, keyed for the interns and reset.
: INTERNS-HASH ( ^interns -- ^SIPHASH:state )
   {: table:^ :}
   table INTERNS-SIP {: sip :}
   sip table INTERNS-KEY SIPHASH:INIT sip ;

\ Empty interns whose tables the arena holds, the first made with the slot
\ count, a power of two, at its first entry, and keyed k0 k1.
: INTERNS-INIT ( ^interns ^ARENA:arena n n n -- )
   {: interns:^ arena slots:n k0:n k1:n :}
   NULLABLE:NONE interns INTERNS-NEWEST !
   slots interns INTERNS-SLOTS !
   arena interns INTERNS-ARENA !
   k0 interns INTERNS-K0 !  k1 interns INTERNS-K1 ! ;

: COPY$ ( ^syntax str -- str )
   {: state source:str :}
   source str> {: text size:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR size
      ALLOC:BYTES {: out length:n :}
   text out size BYTE-COPY out length >str ;

: CONS ( ^syntax n n -- n )
   {: state item:n tail:n :}
   state N-LIST ADD-NODE {: index:n :}
   state index item NODE-A!
   state index tail NODE-B! index ;

: REVERSE ( ^syntax n -- n )
   {: state list:n :}
   0 list begin dup 0<> while
      {: result:n current:n :}
      state current NODE-B@ {: next:n :}
      state current result NODE-B!
      current next
   repeat drop ;

: LIST-LENGTH ( ^syntax n -- n )
   {: state list:n :}
   0 list begin dup 0<> while
      state swap NODE-B@ swap 1+ swap
   repeat drop ;

\ The list's elements that are not FILTERs.
: PATTERNS-LENGTH ( ^syntax n -- n )
   {: state list:n :}
   0 list begin dup 0<> while
      {: count:n l:n :}
      state state l NODE-A@ NODE-K N-FILTER <> if count 1+ else count then
      state l NODE-B@
   repeat drop ;

: UNARY-NODE ( ^syntax n n -- n )
   {: state kind:n operand:n :}
   state kind ADD-NODE {: index:n :}
   state index operand NODE-A! index ;

: BINARY-NODE ( ^syntax n n n -- n )
   {: state kind:n left:n right:n :}
   state kind left UNARY-NODE {: index:n :}
   state index right NODE-B! index ;

\ A parse's first terms table slot count for a source of n bytes: room for
\ an entry per 64 of its first 65,536 bytes before a second table.
: FIRST-SLOTS ( n -- n )
   65536 min 31 + 32 / {: least:n :}
   16 begin dup least < while 2 * repeat ;

: SYNTAX-NEW ( str ^ARENA:arena -- ^syntax )
   {: text:str arena :}
   text STR:LEN FIRST-SLOTS {: slots:n :}
   MAP:HASH-KEY {: k0:n k1:n :}
   arena ARENA:ALLOCATOR [type] syntax ALLOC:NEW
      {: state :}
   arena state SYNTAX-ARENA !
   arena ARENA:NEW-IN {: work:^ :}
   work state SYNTAX-WORK !
   state SYNTAX-INTERNS work slots k0 k1 INTERNS-INIT
   work ARENA:ALLOCATOR 0 [type] spelling VEC:NEW
      state SYNTAX-SPELLINGS !
   work ARENA:ALLOCATOR 0 [type] n VEC:NEW state SYNTAX-FILTERED !
   state SYNTAX-NAMES arena 16 k0 k1 INTERNS-INIT
   arena ARENA:ALLOCATOR KNOWN-IRIS [type] n VEC:NEW state SYNTAX-KNOWN !
   text state SYNTAX-SOURCE !
   text state SYNTAX-ORIGINAL !
   -1 state SYNTAX-CUT-TOKEN !
   arena ARENA:ALLOCATOR 0 [type] escape VEC:NEW
      state SYNTAX-ESCAPES !
   arena ARENA:ALLOCATOR SEG-NEW state SYNTAX-EXTRAS !
   arena ARENA:ALLOCATOR SEG-NEW state SYNTAX-SIDE !
   arena ARENA:ALLOCATOR SEG-NEW {: nodes:^ :}
   nodes 1 [type] node SEG-ENSURE  nodes state SYNTAX-NODES ! state ;

\ A copy of the record, made in its arena, whose pushes write no segment of
\ the original; the nodes parsed are shared, so a compile only reads them.
: SYNTAX-FORK ( ^syntax -- ^syntax )
   {: state:^ :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] syntax ALLOC:NEW {: fork:^ :}
   state BYTE-VIEW fork BYTE-VIEW [type] syntax width>n BYTE-COPY
   state SYNTAX-NODES @ al [type] node SEG-FORK fork SYNTAX-NODES !
   state SYNTAX-EXTRAS @ al [type] n SEG-FORK fork SYNTAX-EXTRAS !
   state SYNTAX-SIDE @ al [type] str SEG-FORK fork SYNTAX-SIDE ! fork ;

: VARIABLE? ( ^syntax n -- bool )
   NODE-K dup N-VAR = swap N-BNODE = or ;

\ A variable or blank node's name: a variable's number, at least 1, or minus
\ a made blank node's serial, with no label; else 0 and the blank's label.
: NODE-NAME ( ^syntax n -- n str )
   {: state node:n :}
   state node NODE-K N-VAR = if state node NODE-VALUE@ s" " exit then
   state node NODE-FLAGS@ F-GENERATED and 0<> if
      state node NODE-VALUE@ negate s" " exit
   then 0 state node TEXT$ ;

\ Whether nodes a and b are one variable or blank node's.
: ONE-NAME? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a NODE-K state b NODE-K <> if false exit then
   state a VARIABLE? 0= if false exit then
   state a NODE-NAME state b NODE-NAME {: ka:n la:str kb:n lb:str :}
   ka kb = la lb STR:= and ;

: ABSORB-TEXT ( ^SIPHASH:state str -- )
   {: sip text:str :}
   sip text STR:LEN SIPHASH:ABSORB-WORD sip text SIPHASH:ABSORB$ ;

;package
