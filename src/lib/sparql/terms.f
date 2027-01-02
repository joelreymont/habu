\ Grammar terminals and RDF terms. Decoding preserves a literal's lexical
\ value; numeric tokens are not round-tripped through machine numbers.

require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/siphash.f
require src/lib/reason.f
require src/lib/fmt.f

package SPARQL
private

: END? ( ^syntax -- bool )
   SYNTAX-CURRENT TOKEN-KIND @ 0= ;

: TOKEN$ ( ^syntax -- str )
   {: state :}
   state state SYNTAX-CURSOR @ THROW-CUT
   state SYNTAX-CURRENT TOKEN-TEXT @ ;

\ The current token's kind; a token rejected without one throws its
\ rejection.
: TOKEN-K ( ^syntax -- n )
   {: state :}
   state SYNTAX-CURRENT TOKEN-KIND @ {: kind:n :}
   kind T-REJECTED = if state THROW-REJECTED then kind ;

\ The current token's id; the token lexed to an early end throws its
\ rejection.
: CURRENT-ID ( ^syntax -- n )
   {: state :}
   state SYNTAX-CURRENT TOKEN-ID @ {: id:n :}
   id 0< if state state SYNTAX-CURSOR @ THROW-CUT then id ;

: IS? ( ^syntax n -- bool )
   swap CURRENT-ID = ;

: TAKE? ( ^syntax n -- bool )
   {: state id:n :}
   state id IS? if state NEXT-TOKEN true
   else false then ;

: EXPECT ( ^syntax n -- )
   {: state id:n :}
   state id TAKE? 0= if
      id ID$ {: text:str :}
      state s" write " text JOIN$ {: fix:str :}
      state text state fix s"  here" JOIN$ REJECT
   then ;

s" AS" ID-OF constant K-AS
s" ASC" ID-OF constant K-ASC
s" ASK" ID-OF constant K-ASK
s" BASE" ID-OF constant K-BASE
s" BIND" ID-OF constant K-BIND
s" BNODE" ID-OF constant K-BNODE
s" BY" ID-OF constant K-BY
s" CONSTRUCT" ID-OF constant K-CONSTRUCT
s" DESC" ID-OF constant K-DESC
s" DESCRIBE" ID-OF constant K-DESCRIBE
s" DISTINCT" ID-OF constant K-DISTINCT
s" EXISTS" ID-OF constant K-EXISTS
s" false" ID-OF constant K-FALSE
s" FILTER" ID-OF constant K-FILTER
s" FROM" ID-OF constant K-FROM
s" GRAPH" ID-OF constant K-GRAPH
s" GROUP" ID-OF constant K-GROUP
s" HAVING" ID-OF constant K-HAVING
s" IN" ID-OF constant K-IN
s" LIMIT" ID-OF constant K-LIMIT
s" MINUS" ID-OF constant K-MINUS
s" NOT" ID-OF constant K-NOT
s" OFFSET" ID-OF constant K-OFFSET
s" OPTIONAL" ID-OF constant K-OPTIONAL
s" ORDER" ID-OF constant K-ORDER
s" PREFIX" ID-OF constant K-PREFIX
s" REDUCED" ID-OF constant K-REDUCED
s" SELECT" ID-OF constant K-SELECT
s" SEPARATOR" ID-OF constant K-SEPARATOR
s" SERVICE" ID-OF constant K-SERVICE
s" SHA1" ID-OF constant K-SHA1
s" true" ID-OF constant K-TRUE
s" UNDEF" ID-OF constant K-UNDEF
s" UNION" ID-OF constant K-UNION
s" VALUES" ID-OF constant K-VALUES
s" WHERE" ID-OF constant K-WHERE

\ The sets each id and each token kind is in, one bit per set; a
\ predicate tests its own bit ORed with the bits of the sets it
\ extends, and each set is filled beside the predicate that tests it.
128 SPELLINGS + TYPED-BUFFER ID-SETS n
T-REJECTED TYPED-BUFFER KIND-SETS n  \ TOKEN-K throws on T-REJECTED

1 constant S-CLOSES
2 constant S-NONTRIPLE
4 constant S-PROLOGUE-NEXT
8 constant S-GRAPH-NODE
16 constant S-PATH-OPERATOR
32 constant S-MEMBER-FOLLOWS
64 constant S-MEMBER-START
128 constant S-VERB
256 constant S-VALUE-START
512 constant S-ROW-BREAK
1024 constant S-GROUP-END
2048 constant S-TERM
4096 constant S-EXPRESSION-START
8192 constant S-ORDER-START
16384 constant S-CLAUSE-WORD
32768 constant S-CONDITION-FOLLOWS
65536 constant S-TERM-FOLLOWS
131072 constant S-PROJECTION-FOLLOWS
262144 constant S-LIST-END
524288 constant S-MODIFIER

\ Puts id or kind n in set s.
: +ID-SET ( n n -- )
   ID-SETS {: s:n entry:^n :} entry @ s or entry ! ;

: +KIND-SET ( n n -- )
   KIND-SETS {: s:n entry:^n :} entry @ s or entry ! ;

\ Whether the current token's id, or its kind, is in one of the sets
\ the mask n holds.
: IS-ANY? ( ^syntax n -- bool )
   swap CURRENT-ID ID-SETS @ and 0<> ;

: KIND-ANY? ( ^syntax n -- bool )
   swap TOKEN-K KIND-SETS @ and 0<> ;

: FILL-CLOSES ( -- )
   S-CLOSES {: s:n :}
   s [char] . +ID-SET  s [char] ; +ID-SET  s [char] , +ID-SET
   s [char] } +ID-SET  s [char] ] +ID-SET ;
FILL-CLOSES

: FILL-NONTRIPLE ( -- )
   S-NONTRIPLE {: s:n :}
   s [char] { +ID-SET  s K-OPTIONAL +ID-SET  s K-MINUS +ID-SET
   s K-GRAPH +ID-SET  s K-SERVICE +ID-SET  s K-FILTER +ID-SET
   s K-BIND +ID-SET  s K-VALUES +ID-SET ;
FILL-NONTRIPLE

\ The token starts a pattern other than triples.
: NONTRIPLE? ( ^syntax -- bool )
   S-NONTRIPLE IS-ANY? ;

S-CLOSES S-NONTRIPLE or constant AFTER-OBJECT-SETS

\ Whether the token may follow an object: it ends a triple, a list or the
\ group, or starts a pattern other than triples.
: AFTER-OBJECT? ( ^syntax -- bool )
   {: state :}
   state END? state AFTER-OBJECT-SETS IS-ANY? or ;

\ Rejects the token expecting the first text; the fix replaces the token
\ with the second text, or at the end of the query writes it there.
: REPLACE-WITH ( ^syntax str str -- )
   {: state x:str what:str :}
   state END? if
      state s" write " what JOIN$ {: fix:str :}
      state x state fix s"  here" JOIN$ REJECT
   then
   state x state s" replace it with " what JOIN$ REJECT ;

\ How the token text moves bracket depth: 1 for an opener, -1 for a
\ closer, else 0.
: BRACKET ( str -- n )
   {: t:str :}
   t s" (" STR:=  t s" [" STR:= or  t s" {" STR:= or if 1 exit then
   t s" )" STR:=  t s" ]" STR:= or  t s" }" STR:= or if -1 exit then
   0 ;

\ Whether the opener and the closer make a pair.
: PAIR? ( str str -- bool )
   {: o:str c:str :}
   o s" (" STR:=  c s" )" STR:= and
   o s" {" STR:=  c s" }" STR:= and or
   o s" [" STR:=  c s" ]" STR:= and or ;

\ Steps a scan's count of unmatched brackets of one kind and its depth
\ over a bracket that moves depth b in the scan's direction, of that kind
\ when the flag holds; false where one of another kind ends the scan.
: UNMATCHED ( n n n bool -- n n bool )
   {: b:n same:bool :}
   b 1 = if 1+ true exit then
   b 0= if true exit then
   dup 0 > if 1- true exit then
   same 0= if false exit then
   swap 1+ swap true ;

: AFTER-STEP ( n n str str -- n n bool )
   {: t:str c:str :}
   t BRACKET  t c STR:=  UNMATCHED ;

\ The closers of the kind at depth 0 from the current token, up to a
\ closer of another kind at depth 0; a scan.
: CLOSERS-AFTER ( ^syntax str -- n )
   {: state c:str :}
   0 0 state SYNTAX-CURSOR @ begin
      state swap LEX-AT {: token :}
      token SCAN-END? if drop exit then
      token TOKEN-TEXT @ c AFTER-STEP
   while state SYNTAX-POSITION @ repeat drop ;

\ Adds the opener to the open ones; a closer closes the last one open.
: BRACKET-STEP ( ^VEC:vector<str> str -- )
   {: open:^ t:str :}
   t BRACKET {: b:n :}
   b 1 = if t open VEC:PUSH ! exit then
   b 0 <  open VEC:COUNT 0 >  and if
      open open VEC:COUNT 1- VEC:RESIZE-N
   then ;

\ The openers still open before the current token, the last one open last;
\ a scan from the query's start.
: OPENERS ( ^syntax -- ^VEC:vector<str> )
   {: state :}
   state SYNTAX-WORK @ ARENA:ALLOCATOR 0 [type] str VEC:NEW {: open:^ :}
   state FIRST-AT begin dup state SYNTAX-CURSOR @ < while
      {: at:n :} open state at LEX-AT TOKEN-TEXT @ BRACKET-STEP
      state SYNTAX-POSITION @
   repeat drop open ;

\ The openers of the closer's kind still open before the current token,
\ from the last, up to one of another kind; a scan.
: OPENERS-BEFORE ( ^syntax str -- n )
   {: state c:str :}
   state OPENERS {: open:^ :}
   0 open VEC:COUNT begin dup 0 > while
      1- open over VEC:AT @ c PAIR? 0= if drop exit then
      swap 1+ swap
   repeat drop ;

\ Whether the closer is ahead: at least one, and as many as the openers
\ of its kind still open, follow at depth 0.
: CLOSER-AHEAD? ( ^syntax str -- bool )
   {: state c:str :}
   state [: state c CLOSERS-AFTER
      state c OPENERS-BEFORE 1 max >= ;] SCANNING ;

\ Whether the closer is the token after the current one, which opens
\ nothing.
: CLOSER-NEXT? ( ^syntax str -- bool )
   {: state c:str :}
   state TOKEN$ BRACKET 1 = if false exit then
   state NEXT-TOKEN$ c STR:= ;

\ Rejects the token expecting x where the closer follows it: the fix
\ removes it when the closer is next or w is empty, else replaces it
\ with w.
: STRAY ( ^syntax str str str -- )
   {: state x:str c:str w:str :}
   state c CLOSER-NEXT?  w STR:LEN 0=  or if
      state x s" remove it" REJECT
   then state x w REPLACE-WITH ;

\ Whether a > is at or after offset n on its line.
: CLOSED-ON-LINE? ( ^syntax n -- bool )
   {: state at:n :}
   at begin state over AT-BYTE
      dup 62 = if 2drop true exit then
      dup -1 = over 10 = or swap 13 = or 0= while 1+
   repeat drop false ;

\ Rejects a current token < whose IRI stops at a byte other than >, with
\ a > after it on its line, at that byte.
: BROKEN-IRI ( ^syntax -- )
   {: state :}
   state TOKEN$ s" <" STR:= 0= if exit then
   state  state SYNTAX-CURSOR @ 1+  C-IRI CLASS-RUN {: at:n byte:n :}
   byte -1 =  byte 62 =  or if exit then
   state at CLOSED-ON-LINE? 0= if exit then
   state s" write it as %" byte 2 FMT:HEX-WIDTH$ JOIN$ {: fix:str :}
   state SYNTAX-SOURCE @ str> drop at + 1 >str {: found:str :}
   state at s" a character an IRI holds or the > that ends it" found fix
      REJECTED ;

\ Rejects the token expecting x, first rejecting a broken IRI there: the
\ fix writes w before it when the flag says it may follow, else replaces
\ it with w.
: MISSING ( ^syntax str str bool -- )
   {: state x:str w:str before:bool :}
   state BROKEN-IRI
   before if
      state s" write " w JOIN$ {: fix:str :}
      state x state fix s"  here" JOIN$ REJECT
   then state x w REPLACE-WITH ;

\ The ) of a call, a list, a parenthesized expression or a path's group;
\ w is what else the construct takes there, empty for nothing. The
\ quotation tests whether the current token may follow it or end what
\ holds it, and runs first: it rejects a token wrong wherever it stands.
: CLOSE-PAREN ( ^syntax str [ ^syntax -- bool ] -- )
   {: state w:str follows :}
   state [char] ) TAKE? if exit then
   state follows execute {: fits:bool :}
   state s" )" CLOSER-AHEAD? if state s" )" s" )" w STRAY then
   state s" )" s" )" fits MISSING ;

\ Rejects a token not of kind n, expecting the text: written before the
\ token when the quotation says it may follow, else in its place.
: REQUIRE-KIND ( ^syntax n str [ ^syntax -- bool ] -- )
   {: state kind:n x:str follows :}
   state TOKEN-K kind = if exit then
   state x x state follows execute MISSING ;

\ What a term may be, expected where none starts.
: ANY-TERM ( -- str )
   s" a variable, IRI, prefixed name, literal or blank node" ;

\ What a term in an expression may be.
: EXPRESSION-TERM ( -- str )
   s" a variable, IRI, prefixed name or literal" ;

: TERM-EXAMPLE ( -- str ) s" a term such as ?x or <iri>" ;

: COPY-TOKEN ( ^syntax n n n -- n )
   {: state kind:n front:n back:n :}
   state TOKEN$ str> {: text size:n :}
   state kind text front + size front - back - >str TEXT-NODE
   state NEXT-TOKEN ;

: ESCAPE-BYTE ( n -- u8 )
   case
      116 of 9 endof 98 of 8 endof 110 of 10 endof
      114 of 13 endof 102 of 12 endof dup
   endcase >U8 ;

\ A local-name escape and \" \' \\ stand for their character; an IRI has none.
: DECODE-ESCAPE ( str ^VEC:vector<u8> bool -- n )
   {: escape:str out:^ string:bool :}
   escape str> drop 1+ c@ {: char:n :}
   string if char ESCAPE-BYTE else char then out VEC:PUSH c! 2 ;

: DECODE$ ( ^syntax str bool -- str )
   {: state source:str string:bool :}
   source str> {: text size:n :}
   source 92 CHAR-OFF size = if source exit then
   state SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   out size VEC:RESERVE-N
   0 begin dup size < while
      {: offset:n :}
      text offset + c@ 92 = if
         text offset + size offset - >str out string DECODE-ESCAPE
         offset +
      else
         text offset + c@ out VEC:PUSH c!
         offset 1+
      then
   repeat drop out VEC:BYTES ;

\ A name's key is its node's kind and its text; it hashes by the text alone.
: NAME-HASH ( ^syntax str -- n )
   {: state text:str :}
   state SYNTAX-NAMES INTERNS-KEY text SIPHASH:BYTES ;

: SAME-NAME? ( n ^syntax n str -- bool )
   {: index state kind:n text:str :}
   state index NODE-K kind <> if false exit then
   state index TEXT$ text STR:= ;

\ The first node of the kind and text, whose NAME-HASH is n, 0 for none.
: HASHED-NAME ( ^syntax n str n -- n )
   {: state kind:n text:str hash:n :}
   state SYNTAX-NAMES hash
   [: state kind text SAME-NAME? ;] INTERNED ;

\ The first node of the kind and text, 0 for none.
: FIRST-NAME ( ^syntax n str -- n )
   {: state kind:n text:str :}
   state kind text state text NAME-HASH HASHED-NAME ;

\ Adds a node, under its text's NAME-HASH, as the first of its kind and text.
: +FIRST-NAME ( ^syntax n n -- )
   {: state hash:n index:n :}
   state SYNTAX-NAMES hash index +INTERN ;

\ The bytes of a head's step: a term hashes fewer than these of its head
\ again, and a shorter head, hashed at each term, has none. They hash in a
\ quarter of what a name takes to read; a step takes 72 bytes and its slots.
128 constant HEAD-STEP

\ The long heads, made at the first.
: LONG-HEADS ( ^syntax -- ^long-heads )
   {: state :}
   state SYNTAX-HEADS @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   state SYNTAX-WORK @ {: arena :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] long-heads ALLOC:NEW {: heads:^ :}
   al SEG-NEW {: ids:^ :}  ids 1 [type] u32 SEG-ENSURE
   ids heads LONG-HEADS-IDS !
   al SEG-NEW {: steps:^ :}  steps 1 [type] head-step SEG-ENSURE
   steps heads LONG-HEADS-STEPS !
   heads LONG-HEADS-INTERNS arena 16 state SYNTAX-INTERNS INTERNS-KEY INTERNS-INIT
   heads NULLABLE:SOME state SYNTAX-HEADS ! heads ;

: STEP-AT ( ^long-heads n -- ^head-step )
   swap LONG-HEADS-STEPS @ swap [type] head-step SEG-AT ;

: SAME-STEP? ( n ^long-heads n str -- bool )
   {: id:n heads before:n text:str :}
   heads id STEP-AT {: step :}
   step HEAD-STEP-BEFORE @ before = step HEAD-STEP-TEXT @ text STR:= and ;

\ The id of the step of the text after step n. The state has hashed a head
\ through step n, and then through this one.
: STEP-ID ( ^long-heads ^SIPHASH:state n str -- n )
   {: heads sip before:n text:str :}
   sip text SIPHASH:ABSORB$
   sip @ {: after:SIPHASH:state :}  sip SIPHASH:FINISH {: hash:n :}
   after sip !
   heads LONG-HEADS-INTERNS {: table:^ :}
   table hash [: heads before text SAME-STEP? ;] INTERNED
      dup 0<> if exit then drop
   heads LONG-HEADS-STEPS @ {: steps:^ :}
   steps SEG-COUNT {: id:n :}
   steps [type] head-step SEG-PUSH {: step :}
   before step HEAD-STEP-BEFORE !  text step HEAD-STEP-TEXT !
   after step HEAD-STEP-SIP !  table hash id +INTERN id ;

\ Keeps the head's step ids, in one pass of its text.
: +LONG-HEAD ( ^syntax n -- )
   {: state head:n :}
   state LONG-HEADS {: heads :}
   heads LONG-HEADS-IDS @ {: ids:^ :}
   state head ids SEG-COUNT NODE-VALUE!
   state head TEXT$ {: text:str :}
   state SYNTAX-INTERNS INTERNS-HASH {: sip :}
   0 text STR:LEN HEAD-STEP / 0 ?do
      {: before:n :}
      heads sip before text i HEAD-STEP * HEAD-STEP STR:SLICE STEP-ID
      dup >U32 ids [type] u32 SEG-PUSH !
   loop drop ;

\ The id of the last whole step of the head's first n bytes, 0 for none: two
\ heads with one id share those steps, and with two do not.
: LAST-STEP ( ^syntax n n -- n )
   {: state head:n keep:n :}
   keep HEAD-STEP < if 0 exit then
   state head NODE-VALUE@ 0= if state head +LONG-HEAD then
   state LONG-HEADS LONG-HEADS-IDS @
      state head NODE-VALUE@ keep HEAD-STEP / + 1- [type] u32 SEG-AT @ ;

\ How many of the first n bytes of a head are whole steps.
: STEPPED ( n -- n ) HEAD-STEP 1- invert and ;

\ The head's bytes from the first offset to the second.
: HEAD-PART ( ^syntax n n n -- str )
   {: state head:n from:n to:n :}
   state head to HEAD-BYTES from to from - STR:SLICE ;

\ The interns' hash of the head's first n bytes, to absorb more.
: HEAD-HASH ( ^syntax n n -- ^SIPHASH:state )
   {: state head:n keep:n :}
   keep 0= if state SYNTAX-INTERNS INTERNS-HASH exit then
   state head keep LAST-STEP {: id:n :}
   state SYNTAX-INTERNS INTERNS-HASH {: sip :}
   id 0<> if state LONG-HEADS id STEP-AT HEAD-STEP-SIP @ sip ! then
   sip state head keep STEPPED keep HEAD-PART SIPHASH:ABSORB$ sip ;

\ A term's key: its kind, its text after a head's first bytes, its datatype
\ node and its language tag, which compares and hashes as if lower case. Head
\ and text hash as one text, and first.
: TERM-HASH ( ^syntax n n n str n str -- n )
   {: state kind:n head:n keep:n text:str datatype:n language:str :}
   state head keep HEAD-HASH {: sip :}
   sip text SIPHASH:ABSORB$
   sip kind language str> nip 8 lshift or datatype 32 lshift or
      SIPHASH:ABSORB-WORD
   language str> {: tag size:n :}
   size 0 ?do sip tag i + c@ STR:ASCII-LOWER >U8 SIPHASH:ABSORB-BYTE loop
   sip SIPHASH:FINISH ;

\ Whether the text is the first part then the second.
: SPLIT-SAME? ( str str str -- bool )
   {: text:str first:str second:str :}
   text str> {: bytes size:n :}
   first str> nip {: length:n :}
   length second str> nip + size <> if false exit then
   bytes length >str first STR:= 0= if false exit then
   bytes length + size length - >str second STR:= ;

\ Whether two texts of two parts each are equal, the first's head no
\ longer than the second's.
: SHORTER-SAME? ( str str str str -- bool )
   {: a-head:str a-tail:str b-head:str b-tail:str :}
   b-head str> {: bytes size:n :}
   a-head str> nip {: length:n :}
   bytes length >str a-head STR:= 0= if false exit then
   a-tail bytes length + size length - >str b-tail SPLIT-SAME? ;

: SAME-PARTS? ( str str str str -- bool )
   {: a-head:str a-tail:str b-head:str b-tail:str :}
   a-head str> nip b-head str> nip <= if
      a-head a-tail b-head b-tail SHORTER-SAME? exit
   then b-head b-tail a-head a-tail SHORTER-SAME? ;

\ Whether node index's text is the head's first keep bytes then the text. What
\ both keep of one head, or the steps of two that share them, is not compared.
: SAME-TEXT? ( ^syntax n n n str -- bool )
   {: state index:n head:n keep:n text:str :}
   state index NODE-C@ state index NODE-D@ {: other:n kept:n :}
   keep kept min {: both:n :}
   other head <> both HEAD-STEP >= and if
      state other both LAST-STEP state head both LAST-STEP <> if false exit then
   then
   other head = if both else both STEPPED then {: same:n :}
   state other same kept HEAD-PART  state index TEXT$
      state head same keep HEAD-PART  text SAME-PARTS? ;

: SAME-TERM? ( n ^syntax n n n str n str -- bool )
   {: index state kind:n head:n keep:n text:str datatype:n language:str :}
   state index NODE-K kind <> if false exit then
   state index NODE-A@ datatype <> if false exit then
   state index head keep text SAME-TEXT? 0= if false exit then
   state index NODE-B@ {: tag:n :}
   tag 0= if language str> nip 0= exit then
   state tag TEXT$ language STR:=CI ;

\ A language node: the tag copied in lower case.
: LANGUAGE-NODE ( ^syntax str -- n )
   {: state language:str :}
   state language COPY$ {: tag:str :}
   tag str> {: text size:n :}
   size 0 ?do text i + dup c@ STR:ASCII-LOWER >U8 swap c! loop
   state N-LITERAL tag TEXT-NODE ;

\ A new IRI or literal node of the key, in no table; its text follows the
\ first keep bytes of the head, 0 for none.
: NEW-TERM ( ^syntax n n n str n str n -- n )
   {: state kind:n head:n keep:n text:str datatype:n language:str at:n :}
   state kind at PLACED-NODE {: term:n :}  state term text TEXT!
   state term datatype NODE-A!
   state term head NODE-C! state term keep NODE-D!
   language str> nip 0<> if
      state language LANGUAGE-NODE state term rot NODE-B!
   then term ;

\ Gives node index, whose text is the head's first keep bytes then the text,
\ that head where it keeps a step more than the node's, so later terms on it
\ compare less than that again. Only a parse makes terms, so this writes no node
\ a compile shares with SYNTAX-FORK.
: LONGER-HEAD ( ^syntax n n n str -- )
   {: state index:n head:n keep:n text:str :}
   keep state index NODE-D@ - HEAD-STEP < if exit then
   state index head NODE-C!  state index keep NODE-D!  state index text TEXT! ;

\ The IRI or literal node of the key, made when the query has none yet.
: SHARED-TERM ( ^syntax n n n str n str n -- n )
   {: state kind:n head:n keep:n text:str datatype:n language:str at:n :}
   state kind head keep text datatype language TERM-HASH {: hash:n :}
   state SYNTAX-INTERNS {: table:^ :}
   table hash [: state kind head keep text datatype language SAME-TERM? ;]
      INTERNED {: found:n :}
   found 0<> if state found head keep text LONGER-HEAD found exit then
   state kind head keep text datatype language at NEW-TERM {: term:n :}
   table hash term +INTERN term ;

\ The IRI that is the head's first n bytes then the text.
: HEADED-IRI ( ^syntax n n str n -- n )
   {: state head:n keep:n text:str at:n :}
   state N-IRI head keep text 0 s" " at SHARED-TERM ;

: IRI-NODE ( ^syntax str n -- n )
   {: state text:str at:n :}
   state 0 0 text at HEADED-IRI ;

: KNOWN$ ( n -- str )
   case
      KNOWN-TYPE of s" http://www.w3.org/1999/02/22-rdf-syntax-ns#type" endof
      KNOWN-FIRST of s" http://www.w3.org/1999/02/22-rdf-syntax-ns#first" endof
      KNOWN-REST of s" http://www.w3.org/1999/02/22-rdf-syntax-ns#rest" endof
      KNOWN-NIL of s" http://www.w3.org/1999/02/22-rdf-syntax-ns#nil" endof
      KNOWN-LANG-STRING of
         s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
      endof
      KNOWN-STRING of XSD-STRING$ endof
      KNOWN-INTEGER of XSD-INTEGER$ endof
      KNOWN-DECIMAL of XSD-DECIMAL$ endof
      KNOWN-DOUBLE of XSD-DOUBLE$ endof
      XSD-BOOLEAN$ swap  \ KNOWN-BOOLEAN
   endcase ;

\ The node of IRI KNOWN$ n, made by IRI-NODE at its first use, so it takes
\ its place in node order as any IRI does.
: KNOWN-AT ( ^syntax n n -- n )
   {: state known:n at:n :}
   state SYNTAX-KNOWN @ known VEC:AT {: cell:^ :}
   cell @ 0<> if cell @ exit then
   state known KNOWN$ at IRI-NODE dup cell ! ;

: KNOWN-IRI ( ^syntax n -- n ) over SYNTAX-CURSOR @ KNOWN-AT ;

\ The IRI node the prefix is declared as, 0 for none.
: PREFIX-NODE ( ^syntax str -- n )
   {: state prefix:str :}
   state N-PREFIX prefix FIRST-NAME {: node:n :}
   node 0= if 0 exit then
   state node NODE-VALUE@ ;

\ A name as a fix shows it.
: FIX-NAME ( ^syntax str -- str )
   {: state name:str :}
   name REASON:SHOWN if state swap s" ..." JOIN$ then ;

: PREFIX-IRI ( ^syntax str -- n )
   {: state prefix:str :}
   state prefix PREFIX-NODE dup 0<> if exit then drop
   state s" declare it with PREFIX " state prefix FIX-NAME JOIN$
      {: fix:str :}
   state fix s" : <...>" JOIN$ {: full:str :}
   state s" a declared prefix" full REJECT ;

\ Gives node index, whose head is a BASE's node that has a head, that one.
: REHEAD ( ^syntax n -- )
   {: state index:n :}
   state index NODE-C@ state index NODE-D@ {: base:n keep:n :}
   state base NODE-D@ {: kept:n :}
   state index state base NODE-C@ NODE-C!
   keep kept <= if exit then
   state index kept NODE-D!
   state index state state base TEXT$ 0 keep kept - STR:SLICE
      state index TEXT$ JOIN$ TEXT! ;

\ The head of a name whose prefix's IRI is node index, the bytes of it kept
\ and the text before the local part: index where it is whole, else its head,
\ until the copies of its text would pass the bytes that saves.
: NAME-HEAD ( ^syntax n -- n n str )
   {: state index:n :}
   state index NODE-C@ {: head:n :}
   head 0= if index state index TEXT$ STR:LEN s" " exit then
   state head NODE-C@ 0<> if state index REHEAD then
   state index TEXT$ state index NODE-D@ {: text:str keep:n :}
   state index NODE-VALUE@ text STR:LEN + {: copied:n :}
   copied keep > if
      state index 0 NODE-VALUE!  index state index IRI$ STR:LEN s" " exit
   then
   state index copied NODE-VALUE!  state index NODE-C@ keep text ;

\ The name as a head IRI node, the bytes of it kept and the rest, which
\ ends with the local part decoded.
: EXPAND-NAME ( ^syntax str -- n n str )
   {: state name:str :}
   name str> {: text size:n :}
   name 58 CHAR-OFF {: colon:n :}
   state text colon >str PREFIX-IRI {: prefix:n :}
   state THROW-REJECTED
   state prefix NAME-HEAD {: before:str :}
   state text colon 1+ + size colon - 1- >str false DECODE$
   before STR:LEN 0<> if {: local:str :} state before local JOIN$ then ;

\ The current token, an IRI or a prefixed name, as a head IRI node, the
\ bytes of it kept and the rest.
: IRI-PARTS ( ^syntax -- n n str )
   {: state :}
   state TOKEN$ str> {: text size:n :}
   state TOKEN-K T-IRI = if
      state text 1+ size 2 - >str RESOLVE-WRITTEN exit
   then state text size >str EXPAND-NAME ;

: SPELLING$ ( ^syntax ^spelling -- str )
   {: state e:^ :}
   state SYNTAX-SOURCE @ str> drop e SPELLING-OFFSET @ +
   e SPELLING-LENGTH @ >str ;

\ The table's slot holding the text, else the empty slot it would take.
: SPELLING-SLOT ( ^syntax ^VEC:vector<spelling> str -- ^spelling )
   {: state all:^ text:str :}
   all VEC:COUNT 1- {: mask:n :}
   state text NAME-HASH mask and begin
      all over VEC:AT {: e:^ :}
      e SPELLING-NODE @ 0<> if
         state e SPELLING$ text STR:= 0=
      else false then
   while 1+ mask and repeat all swap VEC:AT ;

\ The node a kept spelling reads as, 0 for none; no hash is computed
\ while none is kept.
: SPELLED ( ^syntax str -- n )
   {: state text:str :}
   state SYNTAX-SPELLINGS @ {: all:^ :}
   all VEC:COUNT 0= if 0 exit then
   state all text SPELLING-SLOT SPELLING-NODE @ ;

\ The spellings in a table of twice the slots, 16 at first; made empty,
\ so the slots take a block apart from the vector's header.
: GROW-SPELLINGS ( ^syntax -- )
   {: state :}
   state SYNTAX-SPELLINGS @ {: old:^ :}
   old VEC:ALLOCATOR 0 [type] spelling VEC:NEW
   dup old VEC:COUNT 2 * 16 max VEC:RESIZE-N {: new:^ :}
   old VEC:COUNT 0 ?do
      old i VEC:AT {: e:^ :}
      e SPELLING-NODE @ 0<> if
         e @ state new state e SPELLING$ SPELLING-SLOT !
      then
   loop
   old VEC:DELETE  new state SYNTAX-SPELLINGS ! ;

\ Keeps the current token's text as reading as node n, unless it ends past
\ what 32 bits hold.
: +SPELLED ( ^syntax str n -- )
   {: state text:str node:n :}
   state SYNTAX-CURSOR @ text STR:LEN + 32 rshift 0<> if exit then
   state SYNTAX-SPELLED @ 1+ 2 *
   state SYNTAX-SPELLINGS @ VEC:COUNT > if state GROW-SPELLINGS then
   1 state SYNTAX-SPELLED +!
   state state SYNTAX-SPELLINGS @ text SPELLING-SLOT {: e:^ :}
   state SYNTAX-CURSOR @ >U32 e SPELLING-OFFSET !
   text STR:LEN >U32 e SPELLING-LENGTH !  node >U32 e SPELLING-NODE ! ;

\ The current token, an IRI or a prefixed name, as an IRI node. Prefixes and
\ base are fixed before the first, so a text always reads as one node; it is
\ kept once a read finds its node made, so a text read once is kept only
\ when KNOWN-IRI or another spelling made its node.
: IRI-TERM ( ^syntax -- n )
   {: state :}
   state TOKEN$ {: text:str :}
   state text SPELLED dup 0<> if state NEXT-TOKEN exit then drop
   state SYNTAX-NODES @ SEG-COUNT {: made:n :}
   state state IRI-PARTS state SYNTAX-CURSOR @ HEADED-IRI {: term:n :}
   term made < if state text term +SPELLED then
   term state NEXT-TOKEN ;

\ An IRI or prefixed name; the quotation tests whether the current token
\ may follow one.
: READ-IRI ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state TOKEN-K T-IRI <> if
      state T-NAME s" an IRI or prefixed name" follows REQUIRE-KIND
   then state IRI-TERM ;

\ Whether the IRI node's text is the text; the node is left as it is.
: IRI-IS? ( ^syntax n str -- bool )
   {: state node:n text:str :}
   state node IRI-LEN text STR:LEN <> if false exit then
   text state node HEAD$ state node TEXT$ SPLIT-SAME? ;

\ Whether the IRI node is KNOWN$ n, whose one node KNOWN-AT keeps.
: KNOWN-IRI? ( ^syntax n n -- bool )
   {: state node:n known:n :}
   state SYNTAX-KNOWN @ known VEC:AT @ {: made:n :}
   made 0<> if node made = else state node known KNOWN$ IRI-IS? then ;

\ The literal of the text and the datatype's IRI node, 0 for a plain string.
: TYPED-NODE ( ^syntax str n n -- n )
   {: state text:str datatype:n at:n :}
   state N-LITERAL 0 0 text datatype s" " at SHARED-TERM ;

\ An xsd:string literal keeps no datatype, as RDF makes it the plain string's
\ term.
: LITERAL-NODE ( ^syntax str n n -- n )
   {: state text:str datatype:n at:n :}
   state datatype KNOWN-STRING KNOWN-IRI? if 0 else datatype then {: kept:n :}
   state text kept at TYPED-NODE ;

\ The literal of the text and the language tag at the cursor.
: READ-LANGUAGE ( ^syntax str n -- n )
   {: state value:str at:n :}
   state TOKEN$ str> {: token length:n :}
   token 1+ length 1- >str {: tag:str :}
   state NEXT-TOKEN
   state KNOWN-LANG-STRING KNOWN-IRI
      {: datatype:n :}
   state N-LITERAL 0 0 value datatype tag at SHARED-TERM ;

\ A string token's value, decoded; the token is read.
: STRING-VALUE ( ^syntax -- str )
   {: state :}
   state THROW-REJECTED
   state TOKEN$ str> {: text size:n :}
   size 6 >= if
      text c@ text 1+ c@ = text c@ text 2 + c@ = and
   else false then if 3 else 1 then {: edge:n :}
   state text edge + size edge 2 * - >str true DECODE$
   state NEXT-TOKEN ;

: XSD-STRING ( ^syntax -- n )
   KNOWN-STRING KNOWN-IRI ;

: STRING-TOKEN ( ^syntax -- n )
   {: state :}
   state SYNTAX-CURSOR @ {: at:n :}
   state STRING-VALUE {: value:str :}
   state value state XSD-STRING at LITERAL-NODE ;

\ A string literal. A missing datatype IRI is written before a token the
\ quotation says may follow the literal, else replaces the token.
: READ-STRING ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: at:n :}
   state STRING-VALUE {: value:str :}
   state K-^^ TAKE? if
      state value state follows READ-IRI at LITERAL-NODE exit
   then
   state TOKEN-K T-LANG = if state value at READ-LANGUAGE exit then
   state value state XSD-STRING at LITERAL-NODE ;

\ The datatype of a number token of kind n.
: NUMERIC-TYPE ( ^syntax n -- n )
   {: state kind:n :}
   kind T-INTEGER = if
      state KNOWN-INTEGER KNOWN-IRI exit
   then
   kind T-DECIMAL = if
      state KNOWN-DECIMAL KNOWN-IRI exit
   then
   state KNOWN-DOUBLE KNOWN-IRI ;

: NUMBER-TERM ( ^syntax -- n )
   {: state :}
   state state TOKEN-K NUMERIC-TYPE {: datatype:n :}
   state TOKEN$ {: text:str :}
   state text datatype state SYNTAX-CURSOR @ TYPED-NODE state NEXT-TOKEN ;

: SIGNED-NUMBER? ( ^syntax -- bool )
   {: state :}
   state [char] + IS? state [char] - IS? or 0= if false exit then
   state SYNTAX-NEXT {: token :}
   state TOKEN$ str> + token TOKEN-TEXT @ str> drop <> if false exit then
   state state token TOKEN-OFFSET THROW-CUT
   token TOKEN-KIND @ T-INTEGER T-DOUBLE BETWEEN? ;

: SIGNED-NUMBER ( ^syntax -- n )
   {: state :}
   state SIGNED-NUMBER? 0= if
      state s" a number after + or -"
         s" write the number right after the sign" REJECT
   then
   state SYNTAX-CURSOR @ {: at:n :}
   state TOKEN$ str> {: sign size:n :} state NEXT-TOKEN
   state state TOKEN-K NUMERIC-TYPE {: datatype:n :}
   state sign size state TOKEN$ str> nip + >str datatype at
      TYPED-NODE
   state NEXT-TOKEN ;

: BOOLEAN-TERM ( ^syntax -- n )
   {: state :}
   state K-TRUE IS? if s" true" else s" false" then
      {: text:str :}
   state text state KNOWN-BOOLEAN KNOWN-IRI state SYNTAX-CURSOR @
      TYPED-NODE
   state NEXT-TOKEN ;

\ The number of variable node n; a name not seen before takes the next.
: VAR-NUMBER ( ^syntax n -- n )
   {: state node:n :}
   state node TEXT$ {: name:str :}
   state name NAME-HASH {: hash:n :}
   state N-VAR name hash HASHED-NAME {: first:n :}
   first 0<> if state first NODE-VALUE@ exit then
   state hash node +FIRST-NAME
   1 state SYNTAX-VARIABLES +!
   state SYNTAX-VARIABLES @ ;

\ A variable node; its value is the variable's number.
: READ-VAR ( ^syntax -- n )
   {: state :}
   state N-VAR 1 0 COPY-TOKEN {: node:n :}
   state node state node VAR-NUMBER NODE-VALUE! node ;

\ A term, which starts at the current token; the quotation tests whether
\ the current token may follow it.
: READ-TERM ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state TOKEN-K case
      T-VAR of state READ-VAR endof
      T-IRI of state IRI-TERM endof
      T-NAME of state IRI-TERM endof
      T-BNODE of state N-BNODE 2 0 COPY-TOKEN endof
      T-STRING of state follows READ-STRING endof
      T-INTEGER of state NUMBER-TERM endof
      T-DECIMAL of state NUMBER-TERM endof
      T-DOUBLE of state NUMBER-TERM endof
      state BOOLEAN-TERM swap
   endcase ;

: FILL-PROLOGUE-NEXT ( -- )
   S-PROLOGUE-NEXT {: s:n :}
   s K-PREFIX +ID-SET  s K-BASE +ID-SET  s K-SELECT +ID-SET
   s K-ASK +ID-SET  s K-CONSTRUCT +ID-SET  s K-DESCRIBE +ID-SET ;
FILL-PROLOGUE-NEXT

\ Whether the current token may follow a PREFIX or BASE declaration.
: PROLOGUE-NEXT? ( ^syntax -- bool )
   S-PROLOGUE-NEXT IS-ANY? ;

\ The IRI a PREFIX or BASE declares is the current token.
: DECLARED-IRI ( ^syntax -- )
   {: state :}
   state T-IRI s" an IRI in <...>" [: PROLOGUE-NEXT? ;] REQUIRE-KIND ;

\ The IRI a PREFIX declares as a node in no table: the table's terms are the
\ constants named to the host.
: DECLARED-NODE ( ^syntax -- n )
   {: state :}
   state N-IRI state IRI-PARTS 0 s" " state SYNTAX-CURSOR @ NEW-TERM ;

: READ-PREFIX ( ^syntax -- )
   {: state :}
   state T-NAME s" a prefix such as ex:"
      [: TOKEN-K T-IRI = ;] REQUIRE-KIND
   state TOKEN$ str> {: text size:n :}
   text size >str 58 CHAR-OFF size 1- <> if
      state s" a prefix such as ex:"
         s" end the prefix name at its colon" REJECT
   then
   text size 1- >str {: name:str :}
   state name NAME-HASH {: hash:n :}
   state N-PREFIX name hash HASHED-NAME 0<> if
      state s" a prefix not declared before"
         s" remove this declaration" REJECT
   then
   state NEXT-TOKEN state DECLARED-IRI
   state DECLARED-NODE {: iri:n :}
   state NEXT-TOKEN
   state N-PREFIX name TEXT-NODE {: prefix:n :}
   state prefix iri NODE-VALUE!
   state hash prefix +FIRST-NAME ;

: BASE-SCHEME ( ^syntax -- )
   {: state :}
   state TOKEN$ str> {: text size:n :}
   text 1+ size 2 - >str {: iri:str :}
   iri str> {: first length:n :}
   iri 58 CHAR-OFF {: colon:n :}
   colon length = first colon >str URI-SCHEME? 0= or if
      state s" an absolute IRI with a scheme"
         s" start the IRI with a scheme such as http:" REJECT
   then ;

: READ-BASE ( ^syntax -- )
   {: state :}
   state DECLARED-IRI
   state SYNTAX-DECLARED-BASE @ 0= if state BASE-SCHEME then
   state TOKEN$ str> {: text size:n :}
   state state N-IRI ADD-NODE text 1+ size 2 - >str DECLARE-BASE
   state NEXT-TOKEN ;

: PROLOGUE ( ^syntax -- )
   {: state :}
   begin
      state K-PREFIX TAKE? if state READ-PREFIX true else
         state K-BASE TAKE? if state READ-BASE true
         else false then
      then
   while repeat
   state SYNTAX-DECLARED-BASE @ 0<> if state SETTLE-BASE then ;

;package
