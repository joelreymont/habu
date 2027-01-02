\ RFC 3986 section 5.2 resolution of a reference without a scheme; one with a
\ scheme is kept as written. Components remain byte spans: no case, percent
\ escape, or default port normalization. A reference resolves to the base's
\ first bytes then a rest at most a slash longer than the reference. A path
\ being written is part of the base's directory then the rest's own segments,
\ each part empty or ending at a slash, and `..` cuts back to the slash before:
\ in the rest, then in the directory.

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
\ none. A term's head is whole; one of a node a BASE or PREFIX declares may
\ have a head itself.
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

\ Writes the IRI node's bytes from the first offset to the second: each
\ node's own, then its head's.
: COPY-IRI ( ^syntax n ^u8 n n -- )
   {: state node:n out:^ from:n to:n :}
   node to begin dup from > while
      {: index:n end:n :}
      state index NODE-D@ end min {: keep:n :}
      keep from max {: at:n :}
      state index TEXT$ STR:DATA at keep - +
         out at from - + end at - BYTE-COPY
      state index NODE-C@ keep
   repeat 2drop ;

\ A copy of the IRI node's bytes from offset n on.
: IRI-AFTER$ ( ^syntax n n -- str )
   {: state index:n from:n :}
   state index IRI-LEN {: to:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR to from - ALLOC:BYTES {: out size:n :}
   state index out from to COPY-IRI  out size >str ;

\ IRI node n's whole text, the node left as it is: a compile reads a parse it
\ shares with SYNTAX-FORK, so it must not write a node.
: WHOLE-IRI$ ( ^syntax n -- str )
   {: state index:n :}
   state index NODE-C@ 0= if state index TEXT$ exit then
   state index 0 IRI-AFTER$ ;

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

\ The directory less its last segment. The path's first segment leaves a
\ slash, which out takes when the directory starts with none.
: PARENT ( ^VEC:vector<u8> str -- str )
   {: out directory:str :}
   directory str> {: text size:n :}
   size 0= if directory exit then
   text size 1- >str PATH-DIRECTORY {: parent:str :}
   parent STR:LEN 0<> if parent exit then
   text c@ 47 = if text 1 >str exit then
   s" /" out VEC:APPEND parent ;

\ Cuts the last segment of the path that is the directory, then out from n;
\ the directory left.
: POP-SEGMENT ( ^VEC:vector<u8> n str -- str )
   {: out from:n directory:str :}
   out VEC:BYTES str> from - {: text size:n :}
   size 0= if out directory PARENT exit then
   text from + size 1- >str PATH-DIRECTORY STR:LEN {: kept:n :}
   out from kept + VEC:RESIZE-N
   kept 0= directory STR:LEN 0= and if s" /" out VEC:APPEND then
   directory ;

: SEGMENT+ ( ^VEC:vector<u8> n str str -- str )
   {: out from:n directory:str segment:str :}
   segment s" ." STR:= segment s" ./" STR:= or if directory exit then
   segment s" .." STR:= segment s" ../" STR:= or if
      out from directory POP-SEGMENT exit
   then
   segment out VEC:APPEND directory ;

\ The length of the path's first segment, its slash included.
: SEGMENT-LEN ( str -- n )
   {: path:str :}
   path 47 CHAR-OFF 1+ path STR:LEN min ;

\ Appends the path, dot segments applied, to the path that is the directory,
\ then out from n; the directory left.
: PATH+ ( ^VEC:vector<u8> n str str -- str )
   {: out from:n directory:str path:str :}
   path str> {: text size:n :}
   directory 0 begin dup size < while
      {: kept:str start:n :}
      text start + size start - >str SEGMENT-LEN {: length:n :}
      out from kept text start + length >str SEGMENT+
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

\ Sets where the path starts, past the authority when there is one.
: FIND-PATH ( ^iri-base -- )
   {: base :}
   base IRI-BASE-SCHEME-END @ base IRI-BASE-PATH-END @ {: from:n end:n :}
   base IRI-BASE-TEXT @ {: text:^ :}
   text from end TEXT-PART s" //" STR:STARTS-WITH? 0= if
      from base IRI-BASE-PATH ! exit
   then
   text from 2 + end TEXT-PART 47 CHAR-OFF from + 2 + base IRI-BASE-PATH ! ;

\ Gives the base a text of its own that starts with its directory: its bytes
\ before the path, then the path, dot segments applied.
: OWN-DIRECTORY ( ^syntax str -- )
   {: state path:str :}
   state SYNTAX-BASE @ {: base :}
   state SYNTAX-ARENA @ {: arena:^ :}
   arena ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   base IRI-BASE-TEXT @ 0 base IRI-BASE-PATH @ TEXT-PART out VEC:APPEND
   out out VEC:COUNT s" " path PATH+ out VEC:APPEND
   out base IRI-BASE-DIRECTORY-TEXT !
   out VEC:COUNT base IRI-BASE-DIRECTORY-END !
   state N-IRI ADD-NODE {: node:n :}
   state node out VEC:BYTES arena ARENA:COPY TEXT!
   node base IRI-BASE-DIRECTORY-NODE ! ;

\ Sets what section 5.2.3 merges before a reference's path. Only a base
\ written with a scheme may hold dot segments.
: SET-DIRECTORY ( ^syntax bool -- )
   {: state absolute:bool :}
   state SYNTAX-BASE @ {: base :}
   base IRI-BASE-PATH @ {: from:n :}
   base IRI-BASE-TEXT @ from base IRI-BASE-PATH-END @ TEXT-PART {: path:str :}
   path PATH-DIRECTORY {: directory:str :}
   absolute if directory DOT-FREE? 0= else false then if
      state directory OWN-DIRECTORY exit
   then
   base IRI-BASE-TEXT @ base IRI-BASE-DIRECTORY-TEXT !
   from directory STR:LEN + base IRI-BASE-DIRECTORY-END !
   state SYNTAX-DECLARED-BASE @ base IRI-BASE-DIRECTORY-NODE ! ;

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
   ref MERGED-PATH? if base IRI-BASE-DIRECTORY-END @ exit then
   ref IRI-PARTS-PATH @ STR:LEN 0<> if base IRI-BASE-PATH @ exit then
   ref I-QUERY IRI-HAS? if base IRI-BASE-PATH-END @
   else base IRI-BASE-QUERY-END @ then ;

\ The directory the reference's path is merged with, empty for none.
: MERGED-DIRECTORY ( ^iri-base ^iri-parts -- str )
   {: base ref :}
   ref MERGED-PATH? 0= if s" " exit then
   base IRI-BASE-DIRECTORY-TEXT @
      base IRI-BASE-PATH @ base IRI-BASE-DIRECTORY-END @ TEXT-PART ;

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
   base ref MERGED-DIRECTORY {: directory:str :}
   out from directory path PATH+ STR:LEN directory STR:LEN - {: cut:n :}
   from path STR:LEN + {: after:n :}
   text after text STR:LEN after - STR:SLICE out VEC:APPEND
   base ref BASE-KEPT cut +  out VEC:BYTES ;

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
: KEPT-FROM ( ^iri-base ^iri-parts -- ^VEC:vector<u8> )
   MERGED-PATH? if IRI-BASE-DIRECTORY-TEXT @ else IRI-BASE-TEXT @ then ;

: HAS-SCHEME? ( ^iri-parts -- bool )
   IRI-PARTS-SCHEME @ str> nip 0<> ;

\ Starts a base with no text yet, whose scheme will end at n.
: NEW-BASE ( ^syntax n -- )
   {: state end:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] iri-base ALLOC:NEW {: base :}
   end base IRI-BASE-SCHEME-END !  end base IRI-BASE-PATH !
   al VEC:NEW-BYTES dup base IRI-BASE-TEXT ! base IRI-BASE-DIRECTORY-TEXT !
   base state SYNTAX-BASE ! ;

\ Makes the base's text that of the reference, resolved to the kept bytes
\ and the rest.
: BASE-TEXT! ( ^syntax ^iri-parts n str -- )
   {: state ref keep:n rest:str :}
   ref HAS-SCHEME? if state ref IRI-PARTS-SCHEME @ STR:LEN 1+ NEW-BASE then
   state SYNTAX-BASE @ {: base :}
   base ref KEPT-FROM {: text:^ :}
   text keep VEC:RESIZE-N rest text VEC:APPEND
   text base IRI-BASE-TEXT ! ;

\ The base becomes the IRI node's, to which RESOLVE-WRITTEN has just resolved
\ SYNTAX-REFERENCE. One with no scheme, authority or path keeps the directory
\ of the base before.
: DECLARE-BASE ( ^syntax n -- )
   {: state node:n :}
   state node NODE-D@ state node TEXT$ {: keep:n rest:str :}
   state SYNTAX-REFERENCE {: ref :}
   node state SYNTAX-DECLARED-BASE !
   state ref keep rest BASE-TEXT!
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
   state ref HAS-SCHEME? SET-DIRECTORY ;

\ Whether a colon stands before any /, ? or #, which RFC 3986 section 4.2
\ forbids in a reference without a scheme.
: COLON-FIRST? ( str -- bool )
   str> {: at size:n :}
   size 0 ?do
      at i + c@ {: byte:n :}
      byte 58 = if true unloop exit then
      byte 47 = byte 63 = or byte 35 = or if false unloop exit then
   loop false ;

\ The reference resolved against the base, as RESOLVE-WRITTEN answers it.
: HEADED-PARTS ( ^syntax str ^iri-parts -- n n str )
   {: state text:str ref :}
   state SYNTAX-BASE @ {: base :}
   ref MERGED-PATH? if base IRI-BASE-DIRECTORY-NODE
   else state SYNTAX-DECLARED-BASE then @
   base text ref state SYNTAX-ARENA @ ARENA:ALLOCATOR BASE-REST ;

\ The resolved IRI as a head IRI node, the bytes of it kept and the rest: no
\ head for one with a scheme.
: RESOLVE-WRITTEN ( ^syntax str -- n n str )
   {: state text:str :}
   state SYNTAX-REFERENCE {: ref :}
   text ref IRI-SPLIT
   ref IRI-PARTS-SCHEME @ str> nip 0<> if
      0 0 text exit
   then
   text COLON-FIRST? if
      state s" an IRI reference"
         s" start it with ./ or write its scheme" REJECT
   then
   state SYNTAX-DECLARED-BASE @ 0= if
      state s" an absolute IRI"
         s" write the full IRI or declare BASE <...>" REJECT
   then
   state text ref HEADED-PARTS ;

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
   al base ref KEPT-FROM VEC:BYTES STR:DATA keep >str rest JOIN-IN$ true ;

;package
