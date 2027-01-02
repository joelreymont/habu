\ RFC 3986 section 5.2 resolution of a reference without a scheme; one with a
\ scheme is kept as written. Components remain byte spans: no case, percent
\ escape, or default port normalization. A reference resolves to the base's
\ first bytes then a rest at most a slash longer than the reference. A path
\ being written is the base's directory through its k-th slash then the rest's
\ own segments, either part maybe empty, and `..` cuts back to the slash
\ before: in the rest, then in the directory.
\
\ An IRI node holds a head, a node whose text is whole, how many of its bytes
\ it starts with, and a rest. What the head lacks is copied into a rest: of a
\ base into its BASE's node, of that into each prefix a name uses, and of a
\ prefix into each name. A base with more bytes past the k its head keeps than
\ the square root of k, all written since, gets a whole head, and a prefix is
\ made whole before its names copy more than k. So a query's copies are a
\ fixed share of it while those bytes are bounded, and at most about sqrt(k)
\ times it.

require src/lib/sparql/lex.f
require src/lib/sparql-term.f
require src/lib/sparql/syntax.f
require src/lib/vector.f

package SPARQL
public

\ The full IRIs of XML Schema datatypes.
: XSD-STRING$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#string" ;
: XSD-INTEGER$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#integer" ;
: XSD-DECIMAL$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#decimal" ;
: XSD-DOUBLE$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#double" ;
: XSD-FLOAT$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#float" ;
: XSD-BOOLEAN$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#boolean" ;
: XSD-DATE$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#date" ;
: XSD-DATETIME$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#dateTime" ;
: XSD-TIME$ ( -- str ) s" http://www.w3.org/2001/XMLSchema#time" ;

private

1 constant I-AUTHORITY
2 constant I-QUERY
4 constant I-FRAGMENT

: CHAR-OFF ( str n -- n )
   {: text:str char:n :}
   text char STR:INDEX-OF MATCH option
      none OF text str> nip ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

: URI-SCHEME? ( str -- bool )
   str> {: text size:n :}
   size 0= if false exit then
   text c@ LETTER? 0= if false exit then
   size 1 ?do
      text i + c@ {: char:n :}
      char LETTER? char DIGIT? or char 43 = or
      char 45 = or char 46 = or 0= if
         false unloop exit
      then
   loop true ;

: IRI-SPLIT ( str ^iri-parts -- )
   {: source:str parts :}
   source str> {: text size:n :}
   s" " parts IRI-PARTS-SCHEME !  s" " parts IRI-PARTS-AUTHORITY !
   s" " parts IRI-PARTS-QUERY !  s" " parts IRI-PARTS-FRAGMENT !  0 parts IRI-PARTS-FLAGS !
   source 35 CHAR-OFF {: fragment:n :}
   fragment size < if
      text fragment + 1+ size fragment - 1- >str
         parts IRI-PARTS-FRAGMENT !
      I-FRAGMENT parts IRI-PARTS-FLAGS +!
   then
   text fragment >str 63 CHAR-OFF {: query:n :}
   query fragment < if
      text query + 1+ fragment query - 1- >str
         parts IRI-PARTS-QUERY !
      I-QUERY parts IRI-PARTS-FLAGS +!
   then
   text query >str 58 CHAR-OFF {: colon:n :}
   colon query < text colon >str URI-SCHEME? and if
      text colon >str parts IRI-PARTS-SCHEME !
      colon 1+
   else 0 then {: start:n :}
   text start + query start - >str s" //" STR:STARTS-WITH? if
      start 2 + {: auth:n :}
      text auth + query auth - >str 47 CHAR-OFF {: length:n :}
      text auth + length >str parts IRI-PARTS-AUTHORITY !
      I-AUTHORITY parts IRI-PARTS-FLAGS +!
      auth length +
   else start then {: path:n :}
   text path + query path - >str parts IRI-PARTS-PATH ! ;

: JOIN-IN$ ( ^ALLOC:allocator str str -- str )
   {: al:^ left:str right:str :}
   left str> {: from ln:n :}
   right str> {: tail rn:n :}
   al ln rn + ALLOC:BYTES {: out size:n :}
   from out ln BYTE-COPY tail out ln + rn BYTE-COPY
   out size >str ;

: JOIN$ ( ^syntax str str -- str )
   {: state left:str right:str :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR left right JOIN-IN$ ;

\ An IRI node's text follows the first d bytes of IRI node c, its head, 0 for
\ none. Only a prefix's, until a name uses it, may have a head itself.
: HEAD-BYTES ( ^syntax n n -- str )
   {: state head:n keep:n :}
   head 0= if s" " exit then
   state head TEXT$ str> drop keep >str ;

\ The head's bytes of node n, empty for none.
: HEAD$ ( ^syntax n -- str )
   {: state index:n :}
   state state index NODE-C@ state index NODE-D@ HEAD-BYTES ;

: IRI-LEN ( ^syntax n -- n )
   {: state index:n :}
   state index NODE-D@ state index TEXT$ STR:LEN + ;

\ The whole text of a term's or the last BASE's IRI node n, the node left as
\ it is: a compile reads a parse it shares with SYNTAX-FORK, so it must not
\ write a node.
: WHOLE-IRI$ ( ^syntax n -- str )
   {: state index:n :}
   state index NODE-C@ 0= if state index TEXT$ exit then
   state state index HEAD$ state index TEXT$ JOIN$ ;

\ IRI node n's whole text; a headed node is made whole, once.
: IRI$ ( ^syntax n -- str )
   {: state index:n :}
   state index NODE-C@ 0= if state index TEXT$ exit then
   state index WHOLE-IRI$ {: whole:str :}
   state index whole TEXT!
   state index 0 NODE-C! state index 0 NODE-D! whole ;

\ The path through its last slash, empty for none.
: PATH-DIRECTORY ( str -- str )
   str> {: text size:n :}
   size begin dup 0 > while
      dup 1- text + c@ 47 = if text swap >str exit then
      1-
   repeat text swap >str ;

\ Where the directory ends that the base's first k slashes leave.
: SLASHES-END ( ^iri-base n -- n )
   {: base k:n :}
   k 0= if base IRI-BASE-PATH @ exit then
   base IRI-BASE-SLASHES @ k 1- VEC:AT @ 1+ ;

: DIRECTORY-END ( ^iri-base -- n )
   {: base :}
   base base IRI-BASE-SLASHES @ VEC:COUNT SLASHES-END ;

\ The directory of k slashes less its last segment. The path's first segment
\ leaves a slash, which out takes when the directory starts with none.
: PARENT ( ^VEC:vector<u8> ^iri-base n -- n )
   {: out base k:n :}
   k 1 > if k 1- exit then
   k 0= if 0 exit then
   base IRI-BASE-SLASHES @ 0 VEC:AT @ base IRI-BASE-PATH @ = if 1 exit then
   s" /" out VEC:APPEND 0 ;

\ Cuts the last segment of the path that is the directory of k slashes, then
\ out from n; the slashes left.
: POP-SEGMENT ( ^VEC:vector<u8> ^iri-base n n -- n )
   {: out base from:n k:n :}
   out VEC:BYTES str> from - {: text size:n :}
   size 0= if out base k PARENT exit then
   text from + size 1- >str PATH-DIRECTORY STR:LEN {: kept:n :}
   out from kept + VEC:RESIZE-N
   kept 0= k 0= and if s" /" out VEC:APPEND then k ;

: SEGMENT+ ( ^VEC:vector<u8> ^iri-base n n str -- n )
   {: out base from:n k:n segment:str :}
   segment s" ." STR:= segment s" ./" STR:= or if k exit then
   segment s" .." STR:= segment s" ../" STR:= or if
      out base from k POP-SEGMENT exit
   then
   segment out VEC:APPEND k ;

\ The length of the path's first segment, its slash included.
: SEGMENT-LEN ( str -- n )
   {: path:str :}
   path 47 CHAR-OFF 1+ path STR:LEN min ;

\ Appends the path, dot segments applied, to the path that is the directory of
\ k slashes, then out from n; the slashes left.
: PATH+ ( ^VEC:vector<u8> ^iri-base n n str -- n )
   {: out base from:n k:n path:str :}
   path str> {: text size:n :}
   k 0 begin dup size < while
      {: left:n start:n :}
      text start + size start - >str SEGMENT-LEN {: length:n :}
      out base from left text start + length >str SEGMENT+
      start length +
   repeat drop ;

: DOT-SEGMENT? ( str -- bool )
   {: segment:str :}
   segment s" ." STR:= segment s" ./" STR:= or
   segment s" .." STR:= or segment s" ../" STR:= or ;

\ Whether PATH+ appends the path as it is.
: DOT-FREE? ( str -- bool )
   {: path:str :}
   path str> {: text size:n :}
   0 begin dup size < while
      {: start:n :}
      text start + size start - >str SEGMENT-LEN {: length:n :}
      text start + length >str DOT-SEGMENT? if false exit then
      start length +
   repeat drop true ;

: IRI-HAS? ( ^iri-parts n -- bool )
   swap IRI-PARTS-FLAGS @ and 0<> ;

\ The text's bytes from offset n to n.
: TEXT-PART ( ^VEC:vector<u8> n n -- str )
   {: text:^ from:n end:n :}
   text VEC:BYTES from end from - STR:SLICE ;

\ Sets where the path starts, past the authority when there is one. A path
\ resolved to start with // reads as an authority, so the slashes kept of the
\ base before may lie outside the path and are dropped.
: FIND-PATH ( ^iri-base -- )
   {: base :}
   base IRI-BASE-SCHEME-END @ base IRI-BASE-PATH-END @ {: from:n end:n :}
   base IRI-BASE-TEXT @ BASE-TEXT-BUF @ {: text:^ :}
   text from end TEXT-PART s" //" STR:STARTS-WITH? 0= if
      from base IRI-BASE-PATH ! exit
   then
   base IRI-BASE-SLASHES @ 0 VEC:RESIZE-N
   text from 2 + end TEXT-PART 47 CHAR-OFF from + 2 + base IRI-BASE-PATH ! ;

\ Gives the text a head, node n, that holds its first k bytes, and an empty
\ `grown`.
: NEW-HEAD ( ^syntax ^base-text n n -- )
   {: state text node:n k:n :}
   node text BASE-TEXT-HEAD !  k text BASE-TEXT-KEPT !
   state SYNTAX-ARENA @ ARENA:ALLOCATOR VEC:NEW-BYTES text BASE-TEXT-GROWN ! ;

\ A text of no bytes yet, which NEW-HEAD gives its head.
: NEW-TEXT ( ^syntax -- ^base-text )
   {: state :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] base-text ALLOC:NEW {: text :}
   al VEC:NEW-BYTES text BASE-TEXT-BUF ! text ;

\ Puts after the base's slashes those of the text from offset n to n.
: +SLASHES ( ^iri-base ^base-text n n -- )
   {: base text from:n end:n :}
   text BASE-TEXT-BUF @ from end TEXT-PART STR:DATA {: at:^ :}
   end from - 0 ?do
      at i + c@ 47 = if from i + base IRI-BASE-SLASHES @ VEC:PUSH ! then
   loop ;

\ Drops the base's slashes at offset n or after.
: CUT-SLASHES ( ^iri-base n -- )
   {: base from:n :}
   base IRI-BASE-SLASHES @ {: all:^ :}
   all VEC:COUNT begin
      dup 0 > if all over 1- VEC:AT @ from >= else false then
   while 1- repeat all swap VEC:RESIZE-N ;

\ Gives the base a text of its own that starts with its directory: its bytes
\ before the path, then the path, dot segments applied.
: OWN-DIRECTORY ( ^syntax str -- )
   {: state path:str :}
   state SYNTAX-BASE @ {: base :}
   state NEW-TEXT {: text :}
   text BASE-TEXT-BUF @ {: out:^ :}
   base IRI-BASE-PATH @ {: from:n :}
   base IRI-BASE-TEXT @ BASE-TEXT-BUF @ 0 from TEXT-PART out VEC:APPEND
   out base from 0 path PATH+ drop
   state N-IRI ADD-NODE {: node:n :}
   state node out VEC:BYTES state SYNTAX-ARENA @ ARENA:COPY TEXT!
   state text node out VEC:COUNT NEW-HEAD
   text base IRI-BASE-DIRECTORY !
   base from CUT-SLASHES  base text from out VEC:COUNT +SLASHES ;

\ Sets what section 5.2.3 merges before a reference's path, when the base's
\ bytes from offset n are new. Only a base written with a scheme may hold dot
\ segments.
: SET-DIRECTORY ( ^syntax n bool -- )
   {: state from:n absolute:bool :}
   state SYNTAX-BASE @ {: base :}
   base IRI-BASE-TEXT @ {: text :}
   text base IRI-BASE-DIRECTORY !
   base from CUT-SLASHES
   base text
      base IRI-BASE-SLASHES @ VEC:COUNT 0= if base IRI-BASE-PATH @ else from then
      base IRI-BASE-PATH-END @ +SLASHES
   absolute 0= if exit then
   text BASE-TEXT-BUF @
      base IRI-BASE-PATH @ base DIRECTORY-END TEXT-PART {: path:str :}
   path DOT-FREE? 0= if state path OWN-DIRECTORY then ;

\ Whether section 5.2.3 merges the reference's path with the base's.
: MERGED-PATH? ( ^iri-parts -- bool )
   {: ref :}
   ref I-AUTHORITY IRI-HAS? if false exit then
   ref IRI-PARTS-PATH @ {: path:str :}
   path STR:LEN 0= if false exit then
   path STR:DATA c@ 47 <> ;

\ How many of the base's bytes the reference's resolution starts with, before
\ its dot segments cut any.
: BASE-KEPT ( ^iri-base ^iri-parts -- n )
   {: base ref :}
   ref I-AUTHORITY IRI-HAS? if base IRI-BASE-SCHEME-END @ exit then
   ref MERGED-PATH? if base DIRECTORY-END exit then
   ref IRI-PARTS-PATH @ STR:LEN 0<> if base IRI-BASE-PATH @ exit then
   ref I-QUERY IRI-HAS? if base IRI-BASE-PATH-END @
   else base IRI-BASE-QUERY-END @ then ;

\ The slash section 5.2.3 puts before a path merged with a base that has an
\ authority and no path; else empty.
: MERGED-SLASH ( ^iri-base ^iri-parts -- str )
   {: base ref :}
   base IRI-BASE-PATH @ {: from:n :}
   from base IRI-BASE-PATH-END @ = from base IRI-BASE-SCHEME-END @ > and if
      ref MERGED-PATH? if s" /" exit then
   then s" " ;

\ BASE-REST of a reference whose path has dot segments; the text before and
\ after its path stays as written.
: DOTTED-REST ( ^iri-base str ^iri-parts ^ALLOC:allocator -- n str )
   {: base text:str ref al:^ :}
   al VEC:NEW-BYTES {: out:^ :}
   out text STR:LEN 1+ VEC:RESERVE-N
   ref IRI-PARTS-PATH @ {: path:str :}
   path STR:DATA text STR:DATA - {: from:n :}
   text 0 from STR:SLICE out VEC:APPEND  base ref MERGED-SLASH out VEC:APPEND
   ref MERGED-PATH? {: merged:bool :}
   merged if base IRI-BASE-SLASHES @ VEC:COUNT else 0 then {: k:n :}
   out base from k path PATH+ {: left:n :}
   from path STR:LEN + {: after:n :}
   text after text STR:LEN after - STR:SLICE out VEC:APPEND
   merged if base left SLASHES-END else base ref BASE-KEPT then  out VEC:BYTES ;

\ The reference resolved: how many bytes of KEPT-FROM are kept, and the rest.
: BASE-REST ( ^iri-base str ^iri-parts ^ALLOC:allocator -- n str )
   {: base text:str ref al:^ :}
   ref IRI-PARTS-PATH @ DOT-FREE? 0= if
      base text ref al DOTTED-REST exit
   then
   base ref MERGED-SLASH {: slash:str :}
   base ref BASE-KEPT
   slash STR:LEN 0= if text else al slash text JOIN-IN$ then ;

\ The text whose first bytes the reference's resolution keeps.
: KEPT-FROM ( ^iri-base ^iri-parts -- ^base-text )
   MERGED-PATH? if IRI-BASE-DIRECTORY @ else IRI-BASE-TEXT @ then ;

: HAS-SCHEME? ( ^iri-parts -- bool )
   IRI-PARTS-SCHEME @ str> nip 0<> ;

\ Starts a base whose scheme will end at n, in the record of the one before.
: NEW-BASE ( ^syntax n -- )
   {: state end:n :}
   state SYNTAX-DECLARED-BASE @ 0= if
      state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
      al [type] iri-base ALLOC:NEW {: made :}
      state NEW-TEXT dup made IRI-BASE-TEXT ! made IRI-BASE-DIRECTORY !
      al 0 [type] n VEC:NEW made IRI-BASE-SLASHES !
      made state SYNTAX-BASE !
   then
   state SYNTAX-BASE @ {: base :}
   end base IRI-BASE-SCHEME-END !  end base IRI-BASE-PATH ! ;

\ Makes the base's text that of the reference, resolved to the kept bytes
\ and the rest.
: BASE-TEXT! ( ^iri-base ^iri-parts n str -- )
   {: base ref keep:n rest:str :}
   base ref KEPT-FROM {: text :}
   text BASE-TEXT-BUF @ {: bytes:^ :}
   bytes keep VEC:RESIZE-N rest bytes VEC:APPEND
   text BASE-TEXT-KEPT @ keep min text BASE-TEXT-KEPT !
   text base IRI-BASE-TEXT ! ;

\ Sets the base's offsets and directory; its text, just set, has the
\ reference's rest from offset keep. A reference with no scheme, authority or
\ path keeps the directory of the base before.
: BASE-PARTS! ( ^syntax ^iri-parts n str -- )
   {: state ref keep:n rest:str :}
   state SYNTAX-BASE @ {: base :}
   rest 35 CHAR-OFF keep + {: end:n :}
   end base IRI-BASE-QUERY-END !
   ref HAS-SCHEME? ref I-AUTHORITY IRI-HAS? or
      ref IRI-PARTS-PATH @ STR:LEN 0<> or 0= if exit then
   rest 63 CHAR-OFF keep + end min base IRI-BASE-PATH-END !
   ref I-AUTHORITY IRI-HAS?
      base IRI-BASE-PATH @ base IRI-BASE-SCHEME-END @ = or if
      base FIND-PATH
   then
   state keep ref HAS-SCHEME? SET-DIRECTORY ;

\ Whether a colon stands before any /, ? or #, which RFC 3986 section 4.2
\ forbids in a reference without a scheme.
: COLON-FIRST? ( str -- bool )
   str> {: at size:n :}
   size 0 ?do
      at i + c@ {: byte:n :}
      byte 58 = if true unloop exit then
      byte 47 = byte 63 = or byte 35 = or if false unloop exit then
   loop false ;

\ BASE-REST of the text, split as the reference and with no scheme; one that
\ no base resolves is rejected.
: RELATIVE-REST ( ^syntax str -- n str )
   {: state text:str :}
   text COLON-FIRST? if
      state s" an IRI reference"
         s" start it with ./ or write its scheme" REJECT
   then
   state SYNTAX-DECLARED-BASE @ 0= if
      state s" an absolute IRI"
         s" write the full IRI or declare BASE <...>" REJECT
   then
   state SYNTAX-BASE @ text state SYNTAX-REFERENCE
      state SYNTAX-ARENA @ ARENA:ALLOCATOR BASE-REST ;

\ IRI node n, a BASE with a scheme, holds its text and heads the base's.
: HEAD-BASE ( ^syntax n str -- )
   {: state node:n text:str :}
   state node text TEXT!
   state state SYNTAX-BASE @ IRI-BASE-TEXT @ node text STR:LEN NEW-HEAD ;

\ The base becomes the IRI of IRI node n. One with no scheme gets its text from
\ BASE-HEAD, if an IRI starts past the text's head, and the last from
\ SETTLE-BASE.
: DECLARE-BASE ( ^syntax n str -- )
   {: state node:n text:str :}
   state SYNTAX-REFERENCE {: ref :}
   text ref IRI-SPLIT
   ref HAS-SCHEME? if
      state ref IRI-PARTS-SCHEME @ STR:LEN 1+ NEW-BASE 0 text
   else state text RELATIVE-REST then {: keep:n rest:str :}
   state SYNTAX-BASE @ ref keep rest BASE-TEXT!
   node state SYNTAX-DECLARED-BASE !
   ref HAS-SCHEME? if state node text HEAD-BASE then
   state ref keep rest BASE-PARTS! ;

\ Whether the head's text is GROW-HEAD's and ends where the bytes kept do.
: HEAD-GROWS? ( ^base-text -- bool )
   {: text :}
   text BASE-TEXT-GROWN @ VEC:COUNT text BASE-TEXT-KEPT @ = ;

\ Makes the head's text all of the text: adds to it where HEAD-GROWS?, else
\ makes the last BASE's node the head, of a text of its own.
: GROW-HEAD ( ^syntax ^base-text -- )
   {: state text :}
   text HEAD-GROWS? 0= if
      state SYNTAX-DECLARED-BASE @ {: node:n :}
      state text node 0 NEW-HEAD
      state node 0 NODE-C!  state node 0 NODE-D!
   then
   text BASE-TEXT-BUF @ VEC:COUNT {: size:n :}
   text BASE-TEXT-GROWN @ {: grown:^ :}
   text BASE-TEXT-BUF @ text BASE-TEXT-KEPT @ size TEXT-PART grown VEC:APPEND
   state text BASE-TEXT-HEAD @ grown VEC:BYTES TEXT!
   size text BASE-TEXT-KEPT ! ;

\ An IRI node that starts with the text's first n bytes: its head, or the last
\ BASE's node, given the text past the head once. A text longer than the
\ square root of what the head keeps goes to a head instead.
: BASE-HEAD ( ^syntax ^base-text n -- n )
   {: state text n:n :}
   text BASE-TEXT-KEPT @ {: kept:n :}
   n kept <= if text BASE-TEXT-HEAD @ exit then
   state SYNTAX-DECLARED-BASE @ {: node:n :}
   state node NODE-C@ 0<> if node exit then
   text BASE-TEXT-BUF @ kept over VEC:COUNT TEXT-PART {: own:str :}
   text HEAD-GROWS? own STR:LEN dup * kept > or if
      state text GROW-HEAD text BASE-TEXT-HEAD @ exit
   then
   state node state own COPY$ TEXT!
   state node text BASE-TEXT-HEAD @ NODE-C!  state node kept NODE-D! node ;

\ Ends the prologue: the base's text has a head that keeps all of it, so no
\ term moves a text, and the last BASE's node holds it whole.
: SETTLE-BASE ( ^syntax -- )
   {: state :}
   state SYNTAX-BASE @ IRI-BASE-TEXT @ {: text :}
   text BASE-TEXT-BUF @ VEC:COUNT {: size:n :}
   text BASE-TEXT-KEPT @ size < if state text GROW-HEAD then
   state state SYNTAX-DECLARED-BASE @
      state text BASE-TEXT-HEAD @ size HEAD-BYTES TEXT! ;

\ The resolved IRI as an IRI node, the bytes of it kept and the rest: no node
\ for one with a scheme, and after the prologue a whole one.
: RESOLVE-WRITTEN ( ^syntax str -- n n str )
   {: state text:str :}
   state SYNTAX-REFERENCE {: ref :}
   text ref IRI-SPLIT
   ref IRI-PARTS-SCHEME @ STR:LEN 0<> if 0 0 text exit then
   state text RELATIVE-REST {: keep:n rest:str :}
   state state SYNTAX-BASE @ ref KEPT-FROM keep BASE-HEAD keep rest ;

\ Whether the string holds only bytes an IRI may hold.
: IRI-TEXT? ( str -- bool ) {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ SPARQL-TERM:IRI-BYTE? 0= if false unloop exit then
   loop true ;

: RESOLVE-TEXT ( ^syntax str ^ALLOC:allocator -- str bool )
   {: state text:str al:^ :}
   text IRI-TEXT? text PERCENTS? and 0= if s" " false exit then
   al [type] iri-parts ALLOC:NEW {: ref :}
   text ref IRI-SPLIT
   ref HAS-SCHEME? if text true exit then
   text COLON-FIRST? state SYNTAX-DECLARED-BASE @ 0= or if
      s" " false exit
   then
   state SYNTAX-BASE @ {: base :}
   base text ref al BASE-REST {: keep:n rest:str :}
   al base ref KEPT-FROM BASE-TEXT-BUF @ VEC:BYTES STR:DATA keep >str rest JOIN-IN$ true ;

;package
