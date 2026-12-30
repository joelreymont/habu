\ names.f - XML names, namespace scopes and PREFIX-URI; part of package XML
\ (src/lib/xml.f). Name spans keep their prefix; URI and ATTR-URI answer the
\ resolved, decoded namespace URI. A default namespace applies to elements, not
\ to unprefixed attributes. Duplicate expanded attribute names and invalid
\ bindings are rejected before the start event is returned.
\ PREFIX-URI resolves against the current scope, the start tag's own
\ declarations included: `xml` to its implicit URI, the empty prefix to the
\ default, no bytes when there is none.

require src/lib/xml/state.f
require src/lib/siphash.f
require src/lib/vector.f
require src/lib/xml/reject.f
require src/lib/xml/scalar.f

package XML
private
\ XML 1.0 Fifth Edition NameStartChar ranges, excluding ':' for NCNames: pairs
\ of first and last scalar.
create NAME-RANGES
   $41 ,     $5A ,
   $5F ,     $5F ,
   $61 ,     $7A ,
   $C0 ,     $D6 ,
   $D8 ,     $F6 ,
   $F8 ,     $2FF ,
   $370 ,    $37D ,
   $37F ,    $1FFF ,
   $200C ,   $200D ,
   $2070 ,   $218F ,
   $2C00 ,   $2FEF ,
   $3001 ,   $D7FF ,
   $F900 ,   $FDCF ,
   $FDF0 ,   $FFFD ,
   $10000 ,  $EFFFF ,
here NAME-RANGES - 2 cells / constant NAME-RANGES#

: NC-INITIAL? ( n -- bool )
   {: scalar:n :}
   NAME-RANGES# 0 ?do
      scalar NAME-RANGES i 2 * cells + @ >=
      scalar NAME-RANGES i 2 * 1+ cells + @ <= and if
         true unloop exit
      then
   loop
   false ;

: NAME-CHAR? ( n -- bool )
   {: scalar:n :}
   scalar NC-INITIAL? scalar $3A = or
   scalar $2D = or scalar $2E = or
   scalar $30 >= scalar $39 <= and or
   scalar $B7 = or
   scalar $300 >= scalar $36F <= and or
   scalar $203F >= scalar $2040 <= and or ;

\ Whether a name goes on at the position; rejects a byte no document may hold.
: NAME-CONTINUES? ( ^cursor -- bool )
   {: state :}
   state BYTE-HERE {: byte:n :}
   byte ENDS-NAME IS? if false exit then
   byte IN-NAME IS? if true exit then
   state INPUT? if state INPUT-SCALAR-ENSURE then
   state SOURCE$ state WINDOW-PLACE state CURSOR-POSITION @ SCALAR-AT
   drop NAME-CHAR? ;

\ Passes a name's first character, or rejects what starts none.
: NAME-START ( ^cursor -- )
   {: state :}
   state CURSOR-POSITION @ {: start:n :}
   state SCAN-SCALAR dup NC-INITIAL? swap $3A = or 0= if
      state start s" a name" s" start the name with a letter, `_` or `:`"
      E-MALFORMED REJECT
   then ;

: SCAN-NAME ( ^cursor -- n n )
   {: state :}
   state CURSOR-POSITION @ {: start:n :}
   state BYTE-HERE NAME-FIRST IS? if state ADVANCE else state NAME-START then
   begin
      state SOURCE$ state CURSOR-POSITION @ IN-NAME RUN-PAST
      state CURSOR-POSITION !
      state NAME-CONTINUES?
   while state SCAN-SCALAR drop repeat
   start state CURSOR-POSITION @ start - ;

\ Passes a reference to a name that only the DTD the document names can declare:
\ no reader reads that DTD, so the reference stands for its own letters.
\ Answers false, nothing passed, at anything else.
: PASS-UNDECLARED ( ^cursor -- bool )
   {: state :}
   state CURSOR-DTD @ 0= if false exit then
   state PEEK $26 <> if false exit then
   state CURSOR-POSITION @ {: amp:n :}
   state ADVANCE
   state NAME-CONTINUES? if
      state SCAN-NAME 2drop
      state PEEK $3B = state SOURCE$ amp REF? 0= and if state ADVANCE true exit then
   then
   amp state CURSOR-POSITION !
   false ;

\ The offset of the first `:` of the span from at on, its length for none.
: COLON-FROM ( str n -- n )
   {: name:str at:n :}
   at begin dup name STR:LEN < while
      dup name STR:DATA + c@ $3A = if exit then
      1+
   repeat ;

: COLONS-REJECT ( ^cursor n -- )
   {: state start:n :}
   state start s" a name with at most one `:`, between a prefix and a local name"
   s" write the name as `prefix:local` or `local`" E-NAMESPACE REJECT ;

\ Whether the character at off, read as one of a name, may start a local name.
: LOCAL-START? ( ^cursor n -- bool )
   {: state off:n :}
   state CURSOR-SOURCE @ off + c@ NAME-FIRST IS? if true exit then
   state SOURCE$ state WINDOW-PLACE off SCALAR-AT drop NC-INITIAL? ;

\ Checks a name whose first `:` is at its byte at.
: COLON-CHECK ( ^cursor n n n -- )
   {: state start:n size:n at:n :}
   at 0= if
      state start s" a name that starts with a letter or `_`"
      s" write a prefix before the leading `:`, or remove it" E-NAMESPACE REJECT
   then
   at size 1- = if state start COLONS-REJECT then
   state start at + 1+ LOCAL-START? 0= if
      state start s" a local name after `:` that starts with a letter or `_`"
      s" start the part after `:` with a letter or `_`" E-NAMESPACE REJECT
   then
   state CURSOR-SOURCE @ start + size >str at 1+ COLON-FROM size <> if
      state start COLONS-REJECT
   then ;

\ Checks a name SCAN-NAME read as a qualified one and answers its prefix's
\ length, 0 for none.
: QNAME-CHECK ( ^cursor n n -- n )
   {: state start:n size:n :}
   state CURSOR-SOURCE @ start + size >str 0 COLON-FROM {: at:n :}
   at size = if 0 exit then
   state start size at COLON-CHECK
   at ;

\ One tag's attributes, when they are more than FEW, and the bindings, once their
\ table has grown past FEW, are hashed into buckets, so the duplicate checks and
\ each prefix lookup compare only within one bucket. The hash is SipHash-2-4 under
\ the reader's secret key, drawn per reader at INIT, so a document cannot aim its
\ names at one bucket: an element is expected to cost time linear in its attributes
\ and bindings. That is an expectation over the key, not a worst-case guarantee. A
\ collision costs only time: a full-hash match is confirmed by comparing the names.
\ A shorter table is walked instead: for attributes, and for the nearest bindings,
\ that costs less than the keyed hash of a name.
16 constant FEW

: KEYED-HASH ( ^cursor str -- n )
   {: state source:str :}
   state CURSOR-HASH-K0 @ state CURSOR-HASH-K1 @ source SIPHASH:BYTES ;

\ The hash of one of count names; for at most FEW, its length and end bytes.
: NAME-HASH ( ^cursor str n -- n )
   {: state name:str count:n :}
   count FEW > if state name KEYED-HASH exit then
   name STR:LEN {: size:n :}
   name STR:DATA dup c@ 8 lshift swap size 1- + c@ or size 16 lshift or ;

: BUCKET ( n n -- n ) {: hash:n count:n :} hash 1 rshift count mod ;

: QUOTE? ( n -- bool )
   dup $22 = swap $27 = or ;

\ Passes the character of a value at the position, byte its first.
: VALUE-CHARACTER ( ^cursor n -- )
   {: state byte:n :}
   byte $3C = if
      state state CURSOR-POSITION @ s" the attribute value's closing quote"
      s" close the value with its quote, or write `&lt;` for a literal `<`"
      E-MALFORMED REJECT
   then
   state PASS-UNDECLARED if exit then
   state DECODE-ATTR SCAN-DECODE state CURSOR-POSITION ! drop ;

: VALUE-REJECT ( ^cursor -- )
   {: state :}
   state PEEK drop
   state state CURSOR-POSITION @ s\" a value in `\"` or `'` quotes"
   s\" write the value between `\"` or `'` quotes" E-MALFORMED REJECT ;

\ Reads a value whose first byte, at the position, is quote.
: SCAN-VALUE ( ^cursor n -- n n )
   {: state quote:n :}
   quote QUOTE? 0= if state VALUE-REJECT then
   state ADVANCE
   state CURSOR-POSITION @ {: start:n :}
   begin state IN-VALUE PASS state PEEK dup quote <> while
      state swap VALUE-CHARACTER
   repeat drop
   start state CURSOR-POSITION @ start -
   state ADVANCE ;

\ The end of a value whose `=` is the span's byte at, when the span holds both
\ quotes, the first right after the `=`, and each byte between stands for
\ itself; at itself for anything else.
: VALUE-RUN ( str n -- n )
   {: s:str at:n :}
   at 2 + s STR:LEN >= if at exit then
   s STR:DATA at + {: from:^ :}
   from c@ $3D <> if at exit then
   from 1+ c@ {: quote:n :}
   quote QUOTE? 0= if at exit then
   s at 2 + IN-VALUE PLAIN-PAST {: end:n :}
   end s STR:LEN >= if at exit then
   s STR:DATA end + c@ quote = if end else at then ;

\ Reads the `=` and the value after an attribute's name.
: SCAN-ASSIGNED ( ^cursor -- n n )
   {: state :}
   state CURSOR-POSITION @ {: at:n :}
   state SOURCE$ at VALUE-RUN {: end:n :}
   end at > if
      end 1+ state CURSOR-POSITION !
      at 2 + end over - exit
   then
   state $3D REQUIRE-AFTER-WHITE
   state state AFTER-WHITE SCAN-VALUE ;

\ The record after the last attribute's, with no namespace.
: NEXT-ATTRIBUTE ( ^cursor -- ^attribute )
   {: state :}
   state ATTRS {: table :}
   state CURSOR-ATTR-COUNT @ {: count:n :}
   table count 1+ GROW
   table count VEC:AT {: attr :}
   NO-NS attr ATTRIBUTE-NS !
   attr ;

: SCAN-ATTRIBUTE ( ^cursor -- )
   {: state :}
   state NEXT-ATTRIBUTE {: attr :}
   state SCAN-NAME {: name:n size:n :}
   name attr ATTRIBUTE-NAME !
   size attr ATTRIBUTE-NAME-U !
   state name size QNAME-CHECK attr ATTRIBUTE-PREFIX-U !
   state SCAN-ASSIGNED attr ATTRIBUTE-VALUE-U ! attr ATTRIBUTE-VALUE !
   state CURSOR-POSITION @ name - attr ATTRIBUTE-RAW-U !
   1 state CURSOR-ATTR-COUNT +! ;

: ATTRIBUTE-NAME$ ( ^cursor ^attribute -- str )
   {: state attr :}
   state attr ATTRIBUTE-NAME @ attr ATTRIBUTE-NAME-U @ SPAN$ ;

: ATTRIBUTE-VALUE$ ( ^cursor ^attribute -- str )
   {: state attr :}
   state attr ATTRIBUTE-VALUE @ attr ATTRIBUTE-VALUE-U @ SPAN$ ;

: NAME-MATCH? ( ^cursor ^attribute str -- bool )
   {: state attr expected:str :}
   state attr ATTRIBUTE-NAME$ expected BYTES= ;

\ Whether the attribute is `xmlns` or `xmlns:` and a prefix.
: NS-ATTRIBUTE? ( ^cursor ^attribute -- bool )
   {: state attr :}
   attr ATTRIBUTE-PREFIX-U @ {: prefix:n :}
   prefix 0= if attr ATTRIBUTE-NAME-U @ else prefix then 5 <> if
      false exit
   then
   state attr ATTRIBUTE-NAME @ 5 SPAN$ s" xmlns" BYTES= ;

: NS-PREFIX ( ^attribute -- n n )
   {: attr :}
   attr ATTRIBUTE-PREFIX-U @ 0= if 0 0 exit then
   attr ATTRIBUTE-NAME @ 6 + attr ATTRIBUTE-NAME-U @ 6 - ;

: XMLNS-CHECK ( ^cursor ^attribute str str -- )
   {: state attr prefix:str uri:str :}
   attr ATTRIBUTE-NAME @ {: at:n :}
   prefix s" xmlns" BYTES= if
      state at s" a prefix other than `xmlns`"
      s" remove the declaration: XML binds `xmlns` itself"
      E-NAMESPACE REJECT
   then
   uri state XMLNS-NS URI$ BYTES= if
      state at
      s" a namespace other than `http://www.w3.org/2000/xmlns/`"
      s" declare another namespace URI, or remove the declaration"
      E-NAMESPACE REJECT
   then ;

: XML-PREFIX-CHECK ( ^cursor ^attribute str str -- )
   {: state attr prefix:str uri:str :}
   attr ATTRIBUTE-NAME @ {: at:n :}
   uri state XML-NS URI$ BYTES= {: reserved:bool :}
   prefix s" xml" BYTES= if
      reserved 0= if
         state at
         s" `xml` bound to `http://www.w3.org/XML/1998/namespace`"
         s" remove the declaration: XML binds `xml` itself"
         E-NAMESPACE REJECT
      then
   else
      reserved if
         state at
         s" a namespace other than `http://www.w3.org/XML/1998/namespace`"
         s" write the `xml` prefix for that namespace, and remove this declaration"
         E-NAMESPACE REJECT
      then
   then ;

\ Checks a declaration of the prefix for the decoded uri.
: NS-BINDING-CHECK ( ^cursor ^attribute str str -- )
   {: state attr prefix:str uri:str :}
   state attr prefix uri XMLNS-CHECK
   state attr prefix uri XML-PREFIX-CHECK
   prefix STR:LEN 0 > uri STR:LEN 0= and if
      state attr ATTRIBUTE-NAME @ s" a prefix declaration with a URI"
      s" write the prefix's URI: XML 1.0 cannot undeclare a prefix"
      E-NAMESPACE REJECT
   then ;

: PREFIX-HEAD ( ^cursor str -- ^n )
   {: state prefix:str :}
   state NAMESPACES {: table :}
   table VEC:COUNT {: count:n :}
   table state prefix KEYED-HASH count BUCKET VEC:AT BINDING-HEAD ;

: BINDING-PREFIX$ ( ^cursor ^binding -- str )
   {: state binding :}
   state binding BINDING-PREFIX @ binding BINDING-PREFIX-U @ SPAN$ ;

\ Whether the bindings are in buckets.
: NS-BUCKETS? ( ^cursor -- bool ) NAMESPACES VEC:COUNT FEW > ;

: LINK-BINDING ( ^cursor n -- )
   {: state index:n :}
   state NS-BUCKETS? 0= if exit then
   state index NAMESPACE {: binding :}
   state state binding BINDING-PREFIX$ PREFIX-HEAD {: head :}
   head @ binding BINDING-LINK !
   index head ! ;

\ Make room for one more binding. The bucket count is the table's capacity, so
\ a growth relinks every live binding oldest first, keeping the newest of each
\ prefix its bucket's head as POP-BINDINGS requires.
: NS-ENSURE ( ^cursor -- )
   {: state :}
   state CURSOR-NS-COUNT @ 1+
   state NAMESPACES VEC:COUNT <= if exit then
   state state CURSOR-NS-COUNT @ 1+ NS-GROW
   state NS-HEADS-CLEAR
   state CURSOR-NS-COUNT @ 0 ?do state i LINK-BINDING loop ;

\ The bindings last found may no longer be those in scope.
: NS-FORGET ( ^cursor -- )
   {: state :}
   UNSOUGHT state CURSOR-DEFAULT-NS !
   NO-NS state CURSOR-PREFIX-NS ! ;

\ Gives a binding a URI that decodes to other bytes than its own. What was
\ declared before it goes into the scope storage first, as KEEP-SCOPE orders.
: BIND-DECODED ( ^cursor ^attribute ^binding -- )
   {: state attr binding :}
   state KEEP-SCOPE
   state attr NS-PREFIX SCOPE-COPY binding BINDING-PREFIX !
   state SCOPE {: scope :}
   scope VEC:COUNT {: at:n :}
   state attr ATTRIBUTE-VALUE$ DECODE-ATTR scope DECODE-INTO
   at invert binding BINDING-URI !
   scope VEC:COUNT at - binding BINDING-URI-U !
   1 state CURSOR-KEPT-NS +! ;

: SAVE-NAMESPACE ( ^cursor ^attribute -- )
   {: state attr :}
   state NS-ENSURE
   state CURSOR-NS-COUNT @ {: index:n :}
   state index NAMESPACE {: binding :}
   attr NS-PREFIX binding BINDING-PREFIX-U ! binding BINDING-PREFIX !
   attr ATTRIBUTE-VALUE @ binding BINDING-URI !
   attr ATTRIBUTE-VALUE-U @ binding BINDING-URI-U !
   state index URI$ 0 KEPT-ATTR RUN-PAST binding BINDING-URI-U @ <> if
      state attr binding BIND-DECODED
   then
   state index URI$ {: uri:str :}
   state attr state binding BINDING-PREFIX$ uri NS-BINDING-CHECK
   0 binding BINDING-URI-HASH !
   state index LINK-BINDING
   1 state CURSOR-NS-COUNT +!
   state NS-FORGET ;

\ Takes the newest binding, its bucket's head, out of its bucket.
: UNLINK-BINDING ( ^cursor -- )
   {: state :}
   state state CURSOR-NS-COUNT @ 1- NAMESPACE {: binding :}
   binding BINDING-LINK @ state state binding BINDING-PREFIX$ PREFIX-HEAD ! ;

: POP-BINDINGS ( ^cursor n -- )
   {: state count:n :}
   state CURSOR-NS-COUNT @ count = if exit then
   state NS-FORGET
   begin state CURSOR-NS-COUNT @ count > while
      state NS-BUCKETS? if state UNLINK-BINDING then
      -1 state CURSOR-NS-COUNT +!
   repeat ;

: CLEAR-ATTR-HEADS ( ^cursor -- )
   {: state :}
   state CURSOR-ATTR-COUNT @ {: count:n :}
   count FEW <= if exit then
   count 0 ?do -1 state i ATTRIBUTE ATTRIBUTE-HEAD ! loop ;

: REPEAT-REJECT ( ^cursor ^attribute -- )
   {: state attr :}
   state attr ATTRIBUTE-NAME @
   s" an attribute the element does not already have"
   s" remove the repeated attribute, or give it another name or namespace"
   E-NAMESPACE REJECT ;

\ Rejects the attribute at index when an older one has its hash and is the same.
: ATTR-WALK ( ^cursor n [ ^cursor ^attribute ^attribute -- bool ] -- )
   {: state index:n same :}
   state ATTRS {: table :}
   table index VEC:AT {: attr :}
   attr ATTRIBUTE-NAME-HASH @ {: hash:n :}
   0 begin dup index < while
      table over VEC:AT {: other :}
      other ATTRIBUTE-NAME-HASH @ hash = if
         state attr other same execute if state attr REPEAT-REJECT then
      then
      1+
   repeat drop ;

\ ATTR-WALK within the attribute's bucket, which it then heads.
: ATTR-LINK ( ^cursor n [ ^cursor ^attribute ^attribute -- bool ] -- )
   {: state index:n same :}
   state index ATTRIBUTE {: attr :}
   attr ATTRIBUTE-NAME-HASH @ {: hash:n :}
   state hash state CURSOR-ATTR-COUNT @ BUCKET ATTRIBUTE ATTRIBUTE-HEAD {: head :}
   head @
   begin dup 0 >= while
      state swap ATTRIBUTE {: other :}
      other ATTRIBUTE-NAME-HASH @ hash = if
         state attr other same execute if state attr REPEAT-REJECT then
      then
      other ATTRIBUTE-LINK @
   repeat drop
   head @ attr ATTRIBUTE-LINK !
   index head ! ;

: ATTR-ENTER ( ^cursor n [ ^cursor ^attribute ^attribute -- bool ] -- )
   {: state index:n same :}
   state index same
   state CURSOR-ATTR-COUNT @ FEW <= if ATTR-WALK else ATTR-LINK then ;

: SAME-RAW-NAME? ( ^cursor ^attribute ^attribute -- bool )
   {: state first second :}
   state first ATTRIBUTE-NAME$ state second ATTRIBUTE-NAME$ BYTES= ;

\ Files the attributes under their names, binds the namespaces they declare and
\ counts the others that have a prefix.
: COLLECT-NAMESPACES ( ^cursor -- n )
   {: state :}
   state CLEAR-ATTR-HEADS
   state CURSOR-ATTR-COUNT @ {: count:n :}
   0 count 0 ?do
      state i ATTRIBUTE {: attr :}
      state state attr ATTRIBUTE-NAME$ count NAME-HASH
      attr ATTRIBUTE-NAME-HASH !
      state i [: SAME-RAW-NAME? ;] ATTR-ENTER
      state attr NS-ATTRIBUTE? if
         XMLNS-NS attr ATTRIBUTE-NS !
         state attr SAVE-NAMESPACE
      else
         attr ATTRIBUTE-PREFIX-U @ 0<> if 1+ then
      then
   loop ;

\ The index of the newest binding of the prefix, or NO-NS.
: NS-WALK ( ^cursor str -- n )
   {: state prefix:str :}
   state CURSOR-NS-COUNT @
   begin 1- dup 0 >= while
      state over state swap NAMESPACE BINDING-PREFIX$ prefix BYTES= if exit then
   repeat ;

: NS-SEEK ( ^cursor str -- n )
   {: state prefix:str :}
   state NS-BUCKETS? 0= if state prefix NS-WALK exit then
   state prefix PREFIX-HEAD @
   begin dup 0 >= while
      state over NAMESPACE {: binding :}
      prefix state binding BINDING-PREFIX$ BYTES= if exit then
      drop binding BINDING-LINK @
   repeat ;

: DEFAULT-INDEX ( ^cursor -- n )
   {: state :}
   state CURSOR-DEFAULT-NS @ {: found:n :}
   found UNSOUGHT <> if found exit then
   state s" " NS-SEEK dup state CURSOR-DEFAULT-NS ! ;

\ Whether the binding last found is the prefix's.
: PREFIX-FOUND? ( ^cursor str -- bool )
   {: state prefix:str :}
   state CURSOR-PREFIX-NS @ {: found:n :}
   found 0 < if false exit then
   state state found NAMESPACE BINDING-PREFIX$ prefix BYTES= ;

: PREFIX-INDEX ( ^cursor str -- n )
   {: state prefix:str :}
   state prefix PREFIX-FOUND? 0= if
      state prefix NS-SEEK state CURSOR-PREFIX-NS !
   then
   state CURSOR-PREFIX-NS @ ;

: BINDING-INDEX ( ^cursor str -- n )
   {: state prefix:str :}
   prefix STR:LEN 0= if state DEFAULT-INDEX else state prefix PREFIX-INDEX then ;

\ The binding of a prefix and whether it has one, which no prefix always does.
: PREFIX-NS ( ^cursor str -- n bool )
   {: state prefix:str :}
   prefix s" xml" BYTES= if XML-NS true exit then
   prefix s" xmlns" BYTES= if NO-NS false exit then
   state prefix BINDING-INDEX dup NO-NS <> prefix STR:LEN 0= or ;

: LOOKUP-NS ( ^cursor n n -- n )
   {: state prefix:n size:n :}
   state state prefix size SPAN$ PREFIX-NS if exit then
   state prefix s" a prefix an `xmlns:` declaration binds in scope"
   s" declare it with `xmlns:` on this element or an enclosing one"
   E-NAMESPACE REJECT ;

: ATTRIBUTE-LOCAL$ ( ^cursor ^attribute -- str )
   {: state attr :}
   attr ATTRIBUTE-PREFIX-U @ dup 0<> if 1+ then {: skip:n :}
   state attr ATTRIBUTE-NAME @ skip + attr ATTRIBUTE-NAME-U @ skip - SPAN$ ;

: SAME-EXPANDED-NAME? ( ^cursor ^attribute ^attribute -- bool )
   {: state first second :}
   state first ATTRIBUTE-LOCAL$ state second ATTRIBUTE-LOCAL$ BYTES= 0= if
      false exit
   then
   state first ATTRIBUTE-NS @ URI$ state second ATTRIBUTE-NS @ URI$ BYTES= ;

\ Only the prefix `xml` has XML's own URI, whose hash is so any constant.
: URI-HASH ( ^cursor n -- n )
   {: state ns:n :}
   ns 0 < if 0 exit then
   state ns NAMESPACE BINDING-URI-HASH {: kept :}
   kept @ 0= if state state ns URI$ KEYED-HASH kept ! then
   kept @ ;

\ A binding keeps its URI's hash, so an attribute costs its local name, not its
\ URI.
: EXPANDED-HASH ( ^cursor ^attribute -- n )
   {: state attr :}
   state attr ATTRIBUTE-NS @ URI-HASH 3 *
   state state attr ATTRIBUTE-LOCAL$ state CURSOR-ATTR-COUNT @ NAME-HASH + ;

: RESOLVE-ATTRIBUTE ( ^cursor n -- )
   {: state index:n :}
   state index ATTRIBUTE {: attr :}
   state attr ATTRIBUTE-NAME @ attr ATTRIBUTE-PREFIX-U @ LOOKUP-NS
   attr ATTRIBUTE-NS !
   state attr EXPANDED-HASH attr ATTRIBUTE-NAME-HASH !
   state index [: SAME-EXPANDED-NAME? ;] ATTR-ENTER ;

\ Resolves each attribute that has a prefix and is no declaration. No other
\ can repeat an expanded name without repeating a raw one.
: RESOLVE-ATTRIBUTES ( ^cursor -- )
   {: state :}
   state CLEAR-ATTR-HEADS
   state CURSOR-ATTR-COUNT @ 0 ?do
      state i ATTRIBUTE {: attr :}
      attr ATTRIBUTE-PREFIX-U @ 0<> attr ATTRIBUTE-NS @ XMLNS-NS <> and if
         state i RESOLVE-ATTRIBUTE
      then
   loop ;

: RESOLVE-NAME ( ^cursor -- )
   {: state :}
   state CURSOR-NAME-OFF @ {: name:n :}
   state CURSOR-PREFIX-LEN @ {: size:n :}
   state name size SPAN$ s" xmlns" BYTES= if
      state name s" an element name without the `xmlns` prefix"
      s" rename the element: `xmlns` marks only namespace declarations"
      E-NAMESPACE REJECT
   then
   state name size LOOKUP-NS state CURSOR-NS ! ;

: RESOLVE-ELEMENT ( ^cursor -- )
   {: state :}
   state CURSOR-ATTR-COUNT @ 0= if state RESOLVE-NAME exit then
   state COLLECT-NAMESPACES {: prefixed:n :}
   state RESOLVE-NAME
   prefixed 0<> if state RESOLVE-ATTRIBUTES then ;

: PREFIX-URI-ARGS ( XML:reader str ^VEC:vector<u8> -- XML:reader ^cursor str ^VEC:vector<u8> )
   {: prefix:str v:^ :}
   STATE prefix v ;

: PREFIX-URI-STATE ( ^cursor str ^VEC:vector<u8> -- bool )
   {: state prefix:str v:^ :}
   state LIVE
   state CURSOR-OPEN-DEPTH @ 0= if E-STATE throw then
   state prefix PREFIX-NS {: ns:n bound:bool :}
   bound if state ns URI$ v VEC:APPEND then
   bound ;

public
\ An unknown nonempty prefix, xmlns included, answers false and appends
\ nothing; before the root, past its end, at EOF or failed it is E-STATE.
: PREFIX-URI ( XML:reader str ^VEC:vector<u8> -- XML:reader bool )
   PREFIX-URI-ARGS PREFIX-URI-STATE ;

;package
