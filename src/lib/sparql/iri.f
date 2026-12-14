\ RFC 3986 section 5.2 resolution of a reference without a scheme; one with a
\ scheme is kept as written. Components remain byte spans: no case, percent
\ escape, or default port normalization. The base's directory, its dot segments
\ removed, is kept, so a reference adds only its own segments after it: a path
\ being written is empty or ends at a slash, and `..` cuts back to the slash
\ before.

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

\ An IRI node's text follows the first d bytes of IRI node c, 0 for none.
\ A head is whole: it is made whole before it becomes one.
: HEAD-BYTES ( ^syntax n n -- str )
   {: state head:n keep:n :}
   head 0= if s" " exit then
   state head TEXT$ str> drop keep >str ;

\ The head's bytes of node n, empty for none.
: HEAD$ ( ^syntax n -- str )
   {: state index:n :}
   state state index NODE-C@ state index NODE-D@ HEAD-BYTES ;

\ IRI node n's whole text, the node left as it is: a compile reads a parse it
\ shares with SYNTAX-FORK, so it must not write a node.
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

\ Cuts the last segment of the path that starts at n.
: POP-SEGMENT ( ^VEC:vector<u8> n -- )
   {: out from:n :}
   out VEC:COUNT from = if exit then
   out VEC:COUNT 1- begin
      dup from > if out over 1- VEC:AT c@ 47 <> else false then
   while 1- repeat
   dup out swap VEC:RESIZE-N
   from = if s" /" out VEC:APPEND then ;

: SEGMENT+ ( ^VEC:vector<u8> n str -- )
   {: out from:n segment:str :}
   segment s" ." STR:= segment s" ./" STR:= or if exit then
   segment s" .." STR:= segment s" ../" STR:= or if
      out from POP-SEGMENT exit
   then
   segment out VEC:APPEND ;

\ The length of the path's first segment, its slash included.
: SEGMENT-LEN ( str -- n )
   {: path:str :}
   path 47 CHAR-OFF 1+ path str> nip min ;

\ Appends the path, dot segments applied, to the path that starts at n.
: PATH+ ( ^VEC:vector<u8> n str -- )
   {: out from:n path:str :}
   path str> {: text size:n :}
   0 begin dup size < while
      {: start:n :}
      text start + size start - >str SEGMENT-LEN {: length:n :}
      out from text start + length >str SEGMENT+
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

: PATH-DIRECTORY ( str -- str )
   str> {: text size:n :}
   size begin dup 0 > while
      dup 1- text + c@ 47 = if text swap >str exit then
      1-
   repeat text swap >str ;

: IRI-HAS? ( ^iri-parts n -- bool )
   swap IRI-PARTS-FLAGS @ and 0<> ;

\ What section 5.2.3 merges before a reference's path, from a base without
\ dot segments.
: RESOLVED-DIRECTORY ( ^iri-parts -- str )
   {: base :}
   base IRI-PARTS-PATH @ str> nip 0= base I-AUTHORITY IRI-HAS? and if
      s" /" exit
   then
   base IRI-PARTS-PATH @ PATH-DIRECTORY ;

\ The same from any base.
: DIRECTORY ( ^syntax ^iri-parts -- str )
   {: state base :}
   base RESOLVED-DIRECTORY {: raw:str :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out :}
   out raw str> nip VEC:RESERVE-N
   out 0 raw PATH+ out VEC:BYTES ;

\ The node is the resolved base, the text the base as written: without a
\ scheme, its dot segments are gone or its path is the base's before.
: DECLARE-BASE ( ^syntax n str -- )
   {: state node:n written:str :}
   node state SYNTAX-DECLARED-BASE !
   state node IRI$ {: whole:str :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR [type] iri-parts ALLOC:NEW {: base :}
   whole base IRI-SPLIT
   state SYNTAX-REFERENCE {: ref :}
   written ref IRI-SPLIT
   base state SYNTAX-BASE !
   ref IRI-PARTS-SCHEME @ str> nip 0<> if
      state base DIRECTORY state SYNTAX-DIRECTORY ! exit
   then
   ref I-AUTHORITY IRI-HAS? ref IRI-PARTS-PATH @ str> nip 0<> or if
      base RESOLVED-DIRECTORY state SYNTAX-DIRECTORY !
   then ;

: AUTHORITY+ ( ^VEC:vector<u8> ^iri-parts -- )
   {: out parts :}
   parts I-AUTHORITY IRI-HAS? if
      s" //" out VEC:APPEND parts IRI-PARTS-AUTHORITY @ out VEC:APPEND
   then ;

: QUERY+ ( ^VEC:vector<u8> ^iri-parts -- )
   {: out parts :}
   parts I-QUERY IRI-HAS? if
      s" ?" out VEC:APPEND parts IRI-PARTS-QUERY @ out VEC:APPEND
   then ;

: FRAGMENT+ ( ^VEC:vector<u8> ^iri-parts -- )
   {: out parts :}
   parts I-FRAGMENT IRI-HAS? if
      s" #" out VEC:APPEND parts IRI-PARTS-FRAGMENT @ out VEC:APPEND
   then ;

: MERGED-PATH+ ( ^syntax ^VEC:vector<u8> ^iri-parts -- )
   {: state out ref :}
   out VEC:COUNT {: from:n :}
   ref IRI-PARTS-PATH @ s" /" STR:STARTS-WITH? 0= if
      state SYNTAX-DIRECTORY @ out VEC:APPEND
   then
   out from ref IRI-PARTS-PATH @ PATH+ ;

: RESOLVED+ ( ^syntax ^VEC:vector<u8> ^iri-parts -- )
   {: state out ref :}
   state SYNTAX-BASE @ {: base :}
   base IRI-PARTS-SCHEME @ out VEC:APPEND s" :" out VEC:APPEND
   ref I-AUTHORITY IRI-HAS? if
      out ref AUTHORITY+
      out out VEC:COUNT ref IRI-PARTS-PATH @ PATH+
      out ref QUERY+ exit
   then
   out base AUTHORITY+
   ref IRI-PARTS-PATH @ str> nip 0<> if
      state out ref MERGED-PATH+ out ref QUERY+ exit
   then
   base IRI-PARTS-PATH @ out VEC:APPEND
   out ref I-QUERY IRI-HAS? if ref else base then QUERY+ ;

\ One byte is the slash of a base with an authority and no path.
: RESOLVED-MOST ( ^syntax str -- n )
   {: state text:str :}
   state state SYNTAX-DECLARED-BASE @ IRI$ str> nip
      text str> nip + 1+ ;

: RESOLVED$ ( ^syntax str ^iri-parts -- str )
   {: state text:str ref :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out :}
   out state text RESOLVED-MOST VEC:RESERVE-N
   state out ref RESOLVED+ out ref FRAGMENT+
   out 0 VEC:TRIM out VEC:BYTES ;

\ Where the part of the base's text starts in it.
: BASE-AT ( ^syntax str -- n )
   {: state part:str :}
   state state SYNTAX-DECLARED-BASE @ IRI$ str> drop {: base :}
   part str> drop base - ;

\ The base's bytes up to the directory after the path start n, or -1 when
\ they are not the directory.
: DIRECTORY-KEPT ( ^syntax n -- n )
   {: state start:n :}
   state state SYNTAX-DECLARED-BASE @ IRI$ str> {: text size:n :}
   state SYNTAX-DIRECTORY @ {: directory:str :}
   start directory str> nip + {: end:n :}
   end size > if -1 exit then
   text start + end start - >str directory STR:= if end else -1 then ;

\ The base's bytes an empty path keeps: through its path, or its query
\ when the reference has none.
: QUERY-KEPT ( ^syntax ^iri-parts -- n )
   {: state ref :}
   state SYNTAX-BASE @ {: base :}
   ref I-QUERY IRI-HAS? base I-QUERY IRI-HAS? 0= or if
      state base IRI-PARTS-PATH @ BASE-AT base IRI-PARTS-PATH @ str> nip + exit
   then
   state base IRI-PARTS-QUERY @ BASE-AT base IRI-PARTS-QUERY @ str> nip + ;

\ How many of the base's bytes the reference's resolution starts with, the
\ reference as written following them; -1 when RESOLVED+ changes its path.
: BASE-KEPT ( ^syntax ^iri-parts -- n )
   {: state ref :}
   state SYNTAX-BASE @ {: base :}
   ref IRI-PARTS-PATH @ {: path:str :}
   path DOT-FREE? 0= if -1 exit then
   ref I-AUTHORITY IRI-HAS? if base IRI-PARTS-SCHEME @ str> nip 1+ exit then
   path str> nip 0= if state ref QUERY-KEPT exit then
   state base IRI-PARTS-PATH @ BASE-AT {: start:n :}
   path s" /" STR:STARTS-WITH? if start exit then
   state start DIRECTORY-KEPT ;

\ The resolved IRI as a head IRI node, the bytes of it kept and the rest:
\ no head for one with a scheme or a path RESOLVED+ changes.
: RESOLVE-WRITTEN ( ^syntax str -- n n str )
   {: state text:str :}
   state SYNTAX-REFERENCE {: ref :}
   text ref IRI-SPLIT
   ref IRI-PARTS-SCHEME @ str> nip 0<> if
      0 0 text exit
   then
   state SYNTAX-DECLARED-BASE @ 0= if
      state s" an absolute IRI"
         s" write the full IRI or declare BASE <...>" REJECT
   then
   state ref BASE-KEPT {: keep:n :}
   keep 0< if 0 0 state text ref RESOLVED$ exit then
   state SYNTAX-DECLARED-BASE @ keep text ;

\ Whether the string holds only bytes an IRI may hold.
: IRI-TEXT? ( str -- bool ) {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ SPARQL-TERM:IRI-BYTE? 0= if false unloop exit then
   loop true ;

\ Whether every % in the text starts a %XX escape.
: PERCENTS? ( str -- bool )
   str> {: at size:n :}
   size 0 ?do
      at i + c@ 37 = if
         i 2 + size >= if false unloop exit then
         at i + 1+ c@ HEX?  at i + 2 + c@ HEX?  and 0= if
            false unloop exit
         then
      then
   loop true ;

\ Whether a colon stands before any /, ? or #: in a reference without a
\ scheme, a first segment RFC 3986 section 4.2 forbids.
: COLON-FIRST? ( str -- bool )
   str> {: at size:n :}
   size 0 ?do
      at i + c@ {: byte:n :}
      byte 58 = if true unloop exit then
      byte 47 = byte 63 = or byte 35 = or if false unloop exit then
   loop false ;

\ The text resolved against the declared base as RESOLVE-WRITTEN resolves
\ a written IRI, the text itself when it has a scheme, and true; false
\ for no IRI reference, or one without a scheme and no base. The answer
\ and the split come from the allocator: no field of the parse is written.
: RESOLVE-TEXT ( ^syntax str ^ALLOC:allocator -- str bool )
   {: state text:str al:^ :}
   text IRI-TEXT? text PERCENTS? and 0= if s" " false exit then
   al [type] iri-parts ALLOC:NEW {: ref :}
   text ref IRI-SPLIT
   ref IRI-PARTS-SCHEME @ str> nip 0<> if text true exit then
   text COLON-FIRST? state SYNTAX-DECLARED-BASE @ 0= or if
      s" " false exit
   then
   al 0 [type] u8 VEC:NEW {: out :}
   state out ref RESOLVED+  out ref FRAGMENT+  out VEC:BYTES true ;

;package
