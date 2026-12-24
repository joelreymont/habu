\ json-schema.f - JSON Schema, package JSON-SCHEMA: COMPILE and
\ COMPILE-ASSERTING read a schema, a JSON:value, into nodes that state what a
\ JSON value must be; VALID? checks a value against them, and ADMIT also
\ gives the value's text with its integers written as digits.
\
\ CONTRACT. COMPILE takes one schema object of the 2020-12 dialect. Its
\ keywords with a rule are type, enum, minimum, maximum, minLength,
\ maxLength, pattern, properties, required, additionalProperties,
\ maxProperties, items, minItems, maxItems, uniqueItems, anyOf, oneOf, $ref
\ and $defs; description, title, default, examples, deprecated, readOnly,
\ writeOnly, $comment and format are read past, format as 2020-12's
\ format-annotation vocabulary reads it by default. COMPILE-ASSERTING reads
\ the same keywords and asserts format: date, RFC 3339's full-date, is the
\ one format it judges, a string holding only when it is exactly YYYY-MM-DD
\ naming a day that exists; it reads any other format past, as 2020-12 lets
\ a checker that asserts format do, and a `format` that is no string as
\ COMPILE does. `$schema` stands only at the root and names
\ https://json-schema.org/draft/2020-12/schema. `$defs` stands only at the
\ root, an object mapping each definition's name to its schema. `$ref` may
\ stand in any schema, beside no keyword that states a rule, as `#/$defs/`
\ and the name of a definition, the name holding no `/`, `~` or `%`; a value
\ at it is judged against that definition, which may refer to itself or
\ another below `properties`, `additionalProperties` or `items`. A `$ref`
\ leading to a definition that comes back to itself through `$ref`, `anyOf`
\ and `oneOf` alone is rejected, since a value would be judged against it
\ without end: COMPILE drops, until none drops, each definition whose own
\ value no `$ref` judges by a live one, and rejects a `$ref` between two
\ left live.
\ A sub-schema is an object; additionalProperties may also be true or
\ false. uniqueItems is true only beside an `items` whose `type` names
\ scalar types only. Another
\ keyword, a value its keyword does not take, or a bound or enum number whose
\ exponent a signed cell does not hold throws E-SCHEMA through REASON:THROW
\ with the text `L:C: expected X, found Y; fix`, line and byte column in the
\ text the schema lies in. COMPILE makes no nested call per sub-schema:
\ JSON:WALK gives the schema's events in one pass, and each open schema
\ object is a level on a stack in the scratch arena, so memory, not the
\ machine stack, bounds a schema's depth.
\ VALID? answers whether the value satisfies the schema, and false appends
\ the first violation, `P: expected X, found Y; fix` with P `.name` per
\ member and `[i]` per array element below the root, to the vector; memory
\ that cannot be had throws its code, leaving the vector as it was. Type
\ integer takes a whole number a signed cell holds, whatever its spelling; a
\ larger one is of type number only. A failed anyOf or oneOf lists each
\ alternative's violation on a line of its own, `[i]` and the violation, its
\ place below the value's.
\ ADMIT judges as VALID? does, and when the value satisfies the schema it
\ also gives the value's text with each whole number that a schema judging
\ it types integer, and none types number, written as its digits, `-` and
\ digits only: 56265.0, 5.62650e4 and 1e3 as 56265, 56265 and 1000, -0.0 as
\ 0. An anyOf or a oneOf types a number integer when each alternative the
\ value satisfies does, and number when one does. Every other byte is as
\ sent, a number no schema types or one typed number included. False gives
\ an empty text.
\ VALID? makes no nested call per value: JSON:WALK gives the value's events
\ in one pass, and each value being judged is a place on a lane, a stack in
\ the scratch arena with its own violation text, so memory, not the machine
\ stack, bounds a value's depth. A place judges a scalar at its event. A
\ container's members or elements are judged as their events come, a place
\ pushed for each one a schema judges; its type, enum, count and
\ uniqueItems are written at its close, where its text is whole, and an
\ enum violation replaces what its members or elements wrote. A place that
\ fails before its container's close reads past the events up to it. Each
\ event goes to every live lane. A place whose value has a type it takes
\ opens a lane for each anyOf and oneOf alternative, rooted at the value;
\ the lanes take the value's events beside it and end at its last, before
\ the place reads their verdicts. A failed anyOf or oneOf takes each
\ failed lane's text into its own, the lane's pieces linked, not copied.
\ A schema node is live once per value for each way `$ref`, `anyOf` and
\ `oneOf` lead to it from the value's node, which COMPILE keeps finite, so
\ memory bounds the live lanes. A place notes on its lane, at its scalar, a
\ whole number its node types integer or number and that is written other
\ than as its digits. A place that passes merges into its lane's notes
\ those of its passing alternatives' lanes, met: integer where each of
\ those lanes notes it integer, number where one notes it number. ADMIT
\ writes the root lane's notes after the walk.
\ STORAGE CLASS. CALLER-OWNED: the nodes, their name maps, the decoded names
\ and each pattern's decoded text and program lie in the arena COMPILE or
\ COMPILE-ASSERTING was given, read-only after it; they borrow the schema
\ text, which must outlive the schema. ADMIT gives the value's own text when
\ it rewrites no number, valid as long as the value's text, and leaves the
\ caller's vector as it was; else it appends its text to the vector, after
\ what it held, and gives it there: it stays valid until the vector changes.
\ VALID?'s and ADMIT's scratch is one ARENA:WITH, so calls on several
\ threads at once are safe.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/adt/option.f
require src/lib/adt/nullable.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/json.f
require src/lib/sort.f
require src/lib/map.f
require src/lib/regex.f
require src/lib/vector.f
require src/lib/utf8-scalar.f
require src/core/rejection.f
require src/lib/unicode/visible.f
require src/lib/map-core.f
require src/lib/json/value.f
require src/lib/json/read.f
require src/lib/json/equal.f
require src/lib/date.f

package JSON-SCHEMA
private

-9910 constant E-FIRST
-9919 constant E-LAST

public

-9910 s" a JSON Schema the checker does not take: correct it where its reason text says"
ERROR:CODE E-SCHEMA

private

\ How a node takes the members its properties do not name: any, none, or
\ each judged by the node `additional`.
ENUM extras open closed ruled ;ENUM

STRUCTURE entry DERIVE addr
   FIELD next nullable<entry>
   FIELD name str
;STRUCTURE

\ types: bit i for TYPE-NAMES$'s i-th name, 0 for none; type-order: each i + 1
\ in the schema's order, 4 bits apiece. An empty string or value, -1 or null is
\ no rule.
\ property-map: each property's name to its address; required-map: each
\ required name to its index in required. A map is null until its first name.
MUTUAL node property branch
STRUCTURE node DERIVE addr
   FIELD types n
   FIELD type-order n
   FIELD values JSON:value
   FIELD minimum str
   FIELD maximum str
   FIELD min-length n
   FIELD max-length n
   FIELD max-properties n
   FIELD min-items n
   FIELD max-items n
   FIELD patterned bool
   FIELD dated bool
   FIELD pattern REGEX:regex
   FIELD pattern-text str
   FIELD properties nullable<property>
   FIELD property-map ^n
   FIELD required nullable<entry>
   FIELD required-map ^n
   FIELD extras extras
   FIELD additional ^node
   FIELD items nullable<node>
   FIELD unique bool
   FIELD any-of nullable<branch>
   FIELD one-of nullable<branch>
   FIELD ref nullable<node>         \ the definition its `$ref` names
;STRUCTURE
STRUCTURE property DERIVE addr
   FIELD next nullable<property>
   FIELD name str
   FIELD node ^node
;STRUCTURE
STRUCTURE branch DERIVE addr
   FIELD next nullable<branch>
   FIELD node ^node
;STRUCTURE
;MUTUAL

public

STRUCTURE schema OPAQUE
   FIELD root ^node
;STRUCTURE

private

\ What a level reads next: a keyword's name or value, a `properties` or
\ `$defs` member's name or schema, or an element of its anyOf or oneOf array.
ENUM reading keywords value properties member choice ;ENUM

\ definition: one member of the root's `$defs`. live and held serve PRUNE.
STRUCTURE definition DERIVE addr
   FIELD next nullable<definition>
   FIELD node ^node
   FIELD live bool
   FIELD held bool
;STRUCTURE

\ reference: one `$ref`, its value, name and node; from is the definition
\ whose own value the node judges, if any, and to the one it names.
STRUCTURE reference DERIVE addr
   FIELD next nullable<reference>
   FIELD value JSON:value
   FIELD name str
   FIELD node ^node
   FIELD from nullable<definition>
   FIELD to nullable<definition>
;STRUCTURE

\ build: one compile. top is the innermost open level, null outside the
\ root; skip counts the containers open in a value judged whole at its close.
\ definitions and references are listed, the references in the text's
\ order; definition-map maps each definition's name to its address.
\ level: one open schema object. Root indexes: base of names' first name,
\ keyword of the keyword or choice being read. name's schema is read next.
\ definition: the definition whose own value the object judges, below no
\ `properties`, `additionalProperties` or `items`. ruled: a keyword that
\ states a rule was read; referred: a `$ref`.
MUTUAL build level
STRUCTURE build DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD scratch ^ARENA:arena
   FIELD root ^node
   FIELD top nullable<level>
   FIELD skip n
   FIELD asserts bool               \ whether format is asserted
   FIELD definitions nullable<definition>
   FIELD definition-map ^n
   FIELD references nullable<reference>
   FIELD reference-tail ^nullable<reference>
;STRUCTURE
STRUCTURE level DERIVE addr
   FIELD build ^build
   FIELD outer nullable<level>
   FIELD node ^node
   FIELD property-tail ^nullable<property>
   FIELD entry-tail ^nullable<entry>
   FIELD branch-tail ^nullable<branch>
   FIELD phase reading
   FIELD names str
   FIELD base n
   FIELD keyword n
   FIELD name str
   FIELD definition nullable<definition>
   FIELD ruled bool
   FIELD referred bool
;STRUCTURE
;MUTUAL

ARENA NODES node
ARENA PROPERTIES property
ARENA BRANCHES branch
ARENA ENTRIES entry
ARENA BUILDS build
ARENA LEVELS level
ARENA DEFINITIONS definition
ARENA REFERENCES reference

\ ---- rejections ------------------------------------------------------------

\ Rejects the value at its first byte: JSON:REJECT's E-MEMBER text leaves as
\ E-SCHEMA.
: REJECT ( JSON:value str str -- )
   {: v es:str fs:str :}
   [: v es fs JSON:REJECT ;] catch {: code:n :}
   code JSON:E-MEMBER = if
      JSON:E-MEMBER REASON:TEXT$ E-SCHEMA REASON:THROW
   then
   code throw ;

: PUT ( ^u8 str -- ^u8 ) {: dst:^ s:str :}
   s STR:DATA dst s STR:LEN BYTE-COPY  dst s STR:LEN + ;

: JOIN ( str str ^ARENA:arena -- str ) {: a:str b:str s:^ :}
   a STR:LEN b STR:LEN + {: len:n :}
   s len 1 max ARENA:ALLOC drop {: dst:^ :}
   dst a PUT b PUT drop
   dst len >str ;

\ Puts the blank-separated list's name at start in backticks, after a
\ comma unless it is the first; answers the next name's start.
: PUT-NAME ( ^u8 n str -- ^u8 n ) {: dst:^ start:n s:str :}
   s STR:SPACE start STR:SPLIT-NEXT drop {: name:str next:n :}
   dst  start 0<> if s" , " PUT then
   s" `" PUT name PUT s" `" PUT  next ;

\ "one of `a`, `b`" for the list's names, in the arena.
: ONE-OF ( str ^ARENA:arena -- str ) {: list:str s:^ :}
   s list STR:LEN 3 * 16 + ARENA:ALLOC drop {: dst:^ :}
   dst s" one of " PUT
   0 begin dup list STR:LEN < while list PUT-NAME repeat drop
   dst - dst swap >str ;

\ found, or idx when the list's name at start is w; the next start and idx.
: NAME-STEP ( n n n str str -- n n n )
   {: found:n start:n idx:n w:str s:str :}
   s STR:SPACE start STR:SPLIT-NEXT drop {: name:str next:n :}
   found 0<  w name STR:=  and if idx else found then
   next idx 1+ ;

\ The index of name w in the blank-separated list, or -1.
: NAME-INDEX ( str str -- n ) {: w:str s:str :}
   -1 0 0 begin over s STR:LEN < while w s NAME-STEP repeat
   2drop ;

\ ---- values ----------------------------------------------------------------

: COPIED ( ^ARENA:arena str -- str ) {: a:^ s:str :}
   a s STR:LEN 1 max ARENA:ALLOC drop {: dst:^ :}
   dst s PUT drop  dst s STR:LEN >str ;

\ The string's decoded text, in the build's arena.
: DECODED ( JSON:value ^build -- str ) {: v b:^ :}
   b BUILD-ARENA @ v [: COPIED ;] JSON:WITH-STRING ;

\ The number's lexeme; e is the expected text for another value.
: LEXEME ( JSON:value str -- str ) {: v e:str :}
   v JSON:NUMBER? 0= if
      v e s" write a number, with no quotes" REJECT
   then
   v JSON:TEXT$ ;

\ A bound's lexeme, as LEXEME; ex is the expected text for one whose
\ exponent NUMBER-COMPARE cannot order.
: BOUND-LEXEME ( JSON:value str str -- str )
   {: v e:str ex:str :}
   v e LEXEME {: b :}
   b dup JSON:NUMBER-COMPARE MATCH option
      none OF
         v ex s" write the bound with a smaller exponent" REJECT
      ENDOF
      some OF drop ENDOF
   ;MATCH b ;

\ The integer, from 0 to the largest a cell holds, written with no fraction
\ or exponent; e is the expected text for another value.
: LIMIT ( JSON:value str -- n ) {: v e:str :}
   v JSON:NUMBER? if
      v JSON:TEXT$ STR:>NUMBER? MATCH option
         none OF -1 ENDOF
         some OF ENDOF
      ;MATCH
   else -1 then
   dup 0 >= if exit then
   drop v e s" write an integer in that range" REJECT ;

: DIALECT$ ( -- str ) s" https://json-schema.org/draft/2020-12/schema" ;

: DIALECT ( JSON:value -- ) {: v :}
   v DIALECT$ JSON:STRING= if exit then
   v s" `$schema` as `https://json-schema.org/draft/2020-12/schema`"
   s" name the 2020-12 dialect, or remove `$schema`" REJECT ;

: TYPE-NAMES$ ( -- str )
   s" null boolean object array number string integer" ;
\ The bits of null, boolean, number, string and integer.
$73 constant SCALARS

\ The bit of the type the name names, 0 for none.
: TYPE-BIT ( str -- n )
   TYPE-NAMES$ NAME-INDEX dup 0< if drop 0 exit then
   1 swap lshift ;

\ The bit of the type the value names.
: NAMED-TYPE ( JSON:value -- n ) {: v :}
   v JSON:STRING? if v [: TYPE-BIT ;] JSON:WITH-STRING else 0 then
   dup 0<> if exit then
   drop v
   s" `type` as one of `null`, `boolean`, `object`, `array`, `number`, `string` and `integer`"
   s" write one of those type names" REJECT ;

: BIT-INDEX ( n -- n )
   0 begin over 1 and 0= while 1+ swap 1 rshift swap repeat nip ;

: ADD-ORDER ( n ^node -- ) {: bit:n nd:^ :}
   nd NODE-TYPE-ORDER @ {: o:n :}
   0 begin o over rshift 0<> while 4 + repeat {: at:n :}
   bit BIT-INDEX 1+ at lshift o or nd NODE-TYPE-ORDER ! ;

: ADD-TYPE ( JSON:value ^node -- ) {: v nd:^ :}
   v NAMED-TYPE {: bit:n :}
   nd NODE-TYPES @ bit and 0<> if
      v s" `type` naming each type once" s" remove the repeated type name"
      REJECT
   then
   nd NODE-TYPES @ bit or nd NODE-TYPES !
   bit nd ADD-ORDER ;

: TYPE-RULE ( JSON:value ^node -- ) {: v nd:^ :}
   v JSON:ARRAY? 0= if v nd ADD-TYPE exit then
   v [: nd ADD-TYPE ;] JSON:EACH
   nd NODE-TYPES @ 0<> if exit then
   v s" `type` as an array of one type name or more"
   s" name a type, or remove `type`" REJECT ;

\ Whether an array's text holds only white space between its brackets.
: EMPTY? ( str -- bool ) {: s:str :}
   s STR:LEN 1- 1 ?do
      s STR:DATA i + c@ STR:SPACE > if unloop false exit then
   loop true ;

: ENUM-FIX$ ( -- str ) s" list the values allowed in an array" ;

\ Rejects a number whose exponent NUMBER-COMPARE cannot order.
: ENUM-NUMBER ( JSON:value -- ) {: v :}
   v JSON:NUMBER? 0= if exit then
   v JSON:TEXT$ dup JSON:NUMBER-COMPARE MATCH option
      none OF
         v s" `enum` values whose exponents a signed 64-bit cell holds"
         s" write each number with a smaller exponent" REJECT
      ENDOF
      some OF drop ENDOF
   ;MATCH ;

: DROP-VALUE ( JSON:value -- ) {: v :} ;

: ENUM-EVENT ( JSON:event -- bool ) {: e :}
   e MATCH JSON:event
      open-object OF ENDOF
      open-array OF ENDOF
      name OF DROP-VALUE ENDOF
      scalar OF ENUM-NUMBER ENDOF
      close OF DROP-VALUE ENDOF
   ;MATCH true ;

: ENUM-EXPECTED$ ( -- str ) s" `enum` as an array of one value or more" ;

: ENUM-RULE ( JSON:value ^node -- ) {: v nd:^ :}
   v JSON:ARRAY? 0= if v ENUM-EXPECTED$ ENUM-FIX$ REJECT then
   v [: ENUM-EVENT ;] JSON:WALK
   v JSON:TEXT$ EMPTY? if v ENUM-EXPECTED$ ENUM-FIX$ REJECT then
   v nd NODE-VALUES ! ;

\ Rejects the pattern with REGEX's text before the fix.
: BAD-PATTERN ( JSON:value ^build -- ) {: v b:^ :}
   b BUILD-SCRATCH @ {: s:^ :}
   s" pattern column " REGEX:E-PATTERN REASON:TEXT$ s JOIN
   s" ; rewrite the pattern as its text says" s JOIN {: fx:str :}
   v s" a pattern the dialect takes" fx REJECT ;

: PATTERN-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   v JSON:STRING? 0= if
      v s" `pattern` as a string" s" write the pattern as a JSON string"
      REJECT
   then
   lv LEVEL-BUILD @ {: b:^ :}  lv LEVEL-NODE @ {: nd:^ :}
   v b DECODED {: p:str :}
   p nd NODE-PATTERN-TEXT !  true nd NODE-PATTERNED !
   [: p b BUILD-ARENA @ REGEX:COMPILE nd NODE-PATTERN ! ;] catch
   {: code:n :}
   code REGEX:E-PATTERN = if v b BAD-PATTERN then
   code 0<> if code throw then ;

\ Keyword idx's whole value; idx 0 is `$schema`.
: VALUE-KEYWORD ( JSON:value n ^level -- ) {: v idx:n lv:^ :}
   lv LEVEL-NODE @ {: nd:^ :}
   idx case
      0 of v DIALECT endof
      1 of v nd TYPE-RULE endof
      2 of v nd ENUM-RULE endof
      3 of v s" `minimum` as a number"
         s" `minimum` as a number whose exponent a signed 64-bit cell holds"
         BOUND-LEXEME nd NODE-MINIMUM ! endof
      4 of v s" `maximum` as a number"
         s" `maximum` as a number whose exponent a signed 64-bit cell holds"
         BOUND-LEXEME nd NODE-MAXIMUM ! endof
      5 of v s" `minLength` as an integer from 0 to 9223372036854775807"
         LIMIT nd NODE-MIN-LENGTH ! endof
      6 of v s" `maxLength` as an integer from 0 to 9223372036854775807"
         LIMIT nd NODE-MAX-LENGTH ! endof
      7 of v lv PATTERN-RULE endof
   endcase ;

\ ---- objects ---------------------------------------------------------------

\ The keywords a root schema takes; KEYWORD reads by the index in this list.
\ A sub-schema takes the list past `$schema ` and before ` $defs`.
: ROOT-KEYWORDS$ ( -- str )
   s" $schema type enum minimum maximum minLength maxLength pattern properties required additionalProperties maxProperties items minItems maxItems uniqueItems anyOf oneOf description title default examples deprecated readOnly writeOnly $comment format $ref $defs" ;

: KEYWORDS$ ( -- str )
   ROOT-KEYWORDS$ {: all:str :}  s" $schema " STR:LEN {: k:n :}
   all STR:DATA k +  all STR:LEN k - s"  $defs" STR:LEN - >str ;

: NEW-NODE ( ^build -- ^node )
   BUILD-ARENA @ NODES-NEW {: nd:^ :}
   -1 nd NODE-MIN-LENGTH !  -1 nd NODE-MAX-LENGTH !
   -1 nd NODE-MAX-PROPERTIES !
   -1 nd NODE-MIN-ITEMS !  -1 nd NODE-MAX-ITEMS !
   nd ;

\ The schema object the walk just opened: its level, in its outer's
\ definition, read over the list whose first name has root index base.
: OPEN-LEVEL ( ^build str n -- ^level ) {: b:^ list:str base:n :}
   b BUILD-SCRATCH @ LEVELS-NEW {: lv:^ :}
   b lv LEVEL-BUILD !  b BUILD-TOP @ lv LEVEL-OUTER !
   b NEW-NODE {: nd:^ :}  nd lv LEVEL-NODE !
   nd NODE-PROPERTIES lv LEVEL-PROPERTY-TAIL !
   nd NODE-REQUIRED lv LEVEL-ENTRY-TAIL !  READING-KEYWORDS lv LEVEL-PHASE !
   list lv LEVEL-NAMES !  base lv LEVEL-BASE !
   false lv LEVEL-RULED !  false lv LEVEL-REFERRED !
   b BUILD-TOP @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF LEVEL-DEFINITION @ ENDOF
   ;MATCH lv LEVEL-DEFINITION !
   lv NULLABLE:SOME b BUILD-TOP !
   lv ;

: SUB-LEVEL ( ^build -- ^level ) KEYWORDS$ 1 OPEN-LEVEL ;

\ A sub-schema that judges a value inside its outer level's.
: DEEPER ( ^build -- ^node )
   SUB-LEVEL {: lv:^ :}  NULLABLE:NONE lv LEVEL-DEFINITION !  lv LEVEL-NODE @ ;

: SUB-FIX$ ( -- str ) s" write a schema object, `{}` for any value" ;

\ A property's address a map holds.
CAST: >PROPERTY ( n -- ^property )

: NAME-GET ( str ^n -- option<n> ) {: ns:str m:^ :}
   m NULL-PTR = if OPTION:NONE exit then
   m ns MAP:GET ;

: NAME-COUNT ( ^n -- n ) {: m:^ :}
   m NULL-PTR = if 0 exit then
   m MAP:COUNT@ COUNT>N ;

\ ns must live as long as arena a, which holds the map.
: NAME-PUT ( n str ^^n ^ARENA:arena -- )
   {: v:n ns:str mp:^ a:^ :}
   mp a ARENA:ALLOCATOR MAP:ROOM
   v mp @ ns MAP:SET ;

: APPEND-PROPERTY ( ^property ^level -- ) {: p:^ lv:^ :}
   p NULLABLE:SOME lv LEVEL-PROPERTY-TAIL @ !
   p PROPERTY-NEXT lv LEVEL-PROPERTY-TAIL ! ;

\ A definition's address the map holds.
CAST: >DEFINITION ( n -- ^definition )

\ The `{` of the schema of the `$defs` member named last; its level, which
\ judges the definition's own value, is pushed.
: OPEN-DEFINITION ( ^level -- ) {: lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}  b BUILD-SCRATCH @ {: s:^ :}
   b SUB-LEVEL {: in:^ :}
   s DEFINITIONS-NEW {: d:^ :}
   in LEVEL-NODE @ d DEFINITION-NODE !
   true d DEFINITION-LIVE !  false d DEFINITION-HELD !
   b BUILD-DEFINITIONS @ d DEFINITION-NEXT !
   d NULLABLE:SOME b BUILD-DEFINITIONS !
   d NULLABLE:SOME in LEVEL-DEFINITION !
   d PTR>N  lv LEVEL-NAME @  b BUILD-DEFINITION-MAP  s NAME-PUT ;

\ The `{` of the schema of the member named last; its level is pushed.
: OPEN-MEMBER ( ^level -- ) {: lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}
   READING-PROPERTIES lv LEVEL-PHASE !
   lv LEVEL-KEYWORD @ 28 = if lv OPEN-DEFINITION exit then
   b DEEPER {: child:^ :}
   b BUILD-ARENA @ PROPERTIES-NEW {: p:^ :}
   lv LEVEL-NAME @ p PROPERTY-NAME !  child p PROPERTY-NODE !
   p lv APPEND-PROPERTY
   p PTR>N  lv LEVEL-NAME @
   lv LEVEL-NODE @ NODE-PROPERTY-MAP  b BUILD-ARENA @ NAME-PUT ;

: APPEND-ENTRY ( ^entry ^level -- ) {: en:^ lv:^ :}
   en NULLABLE:SOME lv LEVEL-ENTRY-TAIL @ !
   en ENTRY-NEXT lv LEVEL-ENTRY-TAIL ! ;

: REQUIRED-EXPECTED$ ( -- str )
   s" `required` as an array of property names" ;
: REQUIRED-FIX$ ( -- str ) s" write the names as strings in an array" ;

: REQUIRED-NAME ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-NODE @ {: nd:^ :}  lv LEVEL-BUILD @ {: b:^ :}
   v JSON:STRING? 0= if
      v REQUIRED-EXPECTED$ REQUIRED-FIX$ REJECT
   then
   v b DECODED {: ns:str :}
   ns nd NODE-REQUIRED-MAP @ NAME-GET
   MATCH option
      none OF ENDOF
      some OF
         drop v s" `required` naming each property once"
         s" remove the repeated name" REJECT
      ENDOF
   ;MATCH
   b BUILD-ARENA @ ENTRIES-NEW {: en:^ :}
   ns en ENTRY-NAME !
   en lv APPEND-ENTRY
   nd NODE-REQUIRED-MAP @ NAME-COUNT  ns
   nd NODE-REQUIRED-MAP b BUILD-ARENA @ NAME-PUT ;

: REQUIRED-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   v JSON:ARRAY? 0= if
      v REQUIRED-EXPECTED$ REQUIRED-FIX$ REJECT
   then
   v [: lv REQUIRED-NAME ;] JSON:EACH ;

\ A schema object opens a level of its own.
: EXTRAS-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   v JSON:BOOL? if
      v JSON:>BOOL if EXTRAS-OPEN else EXTRAS-CLOSED then
      lv LEVEL-NODE @ NODE-EXTRAS ! exit
   then
   v s" `additionalProperties` as `true`, `false` or a schema object"
   SUB-FIX$ REJECT ;

\ Keywords 8 to 11 whose value opens no schema or `properties` object.
: OBJECT-KEYWORD ( JSON:value n ^level -- ) {: v idx:n lv:^ :}
   idx case
      8 of v s" `properties` as an object of schema objects"
         s" write an object mapping each property name to its schema"
         REJECT endof
      9 of v lv REQUIRED-RULE endof
      10 of v lv EXTRAS-RULE endof
      11 of v s" `maxProperties` as an integer from 0 to 9223372036854775807"
         LIMIT lv LEVEL-NODE @ NODE-MAX-PROPERTIES ! endof
   endcase ;

\ ---- arrays and choices ----------------------------------------------------

: UNIQUE-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   v JSON:BOOL? if v JSON:>BOOL lv LEVEL-NODE @ NODE-UNIQUE ! exit then
   v s" `uniqueItems` as `true` or `false`" s" write `true` or `false`"
   REJECT ;

\ Keywords 12 to 15 whose value opens no schema.
: ARRAY-KEYWORD ( JSON:value n ^level -- ) {: v idx:n lv:^ :}
   lv LEVEL-NODE @ {: nd:^ :}
   idx case
      12 of v s" `items` as a schema object" SUB-FIX$ REJECT endof
      13 of v s" `minItems` as an integer from 0 to 9223372036854775807"
         LIMIT nd NODE-MIN-ITEMS ! endof
      14 of v s" `maxItems` as an integer from 0 to 9223372036854775807"
         LIMIT nd NODE-MAX-ITEMS ! endof
      15 of v lv UNIQUE-RULE endof
   endcase ;

: APPEND-BRANCH ( ^branch ^level -- ) {: br:^ lv:^ :}
   br NULLABLE:SOME lv LEVEL-BRANCH-TAIL @ !
   br BRANCH-NEXT lv LEVEL-BRANCH-TAIL ! ;

\ The `{` of an alternative; its level is pushed and its branch appended.
: OPEN-BRANCH ( ^level -- ) {: lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}
   b SUB-LEVEL LEVEL-NODE @ {: child:^ :}
   b BUILD-ARENA @ BRANCHES-NEW {: br:^ :}
   child br BRANCH-NODE !
   br lv APPEND-BRANCH ;

: CHOICE-FIX$ ( -- str ) s" list the alternatives' schemas in an array" ;

\ The expected text for the value of choice keyword idx, 16 anyOf or 17
\ oneOf.
: CHOICE-EXPECTED$ ( n -- str )
   16 = if s" `anyOf` as an array of one schema object or more" exit then
   s" `oneOf` as an array of one schema object or more" ;

: ELEMENT-EXPECTED$ ( n -- str )
   16 = if s" an `anyOf` element as a schema object" exit then
   s" a `oneOf` element as a schema object" ;

: CHOICE-LIST ( ^level -- ^nullable<branch> ) {: lv:^ :}
   lv LEVEL-NODE @ {: nd:^ :}
   lv LEVEL-KEYWORD @ 16 = if nd NODE-ANY-OF exit then
   nd NODE-ONE-OF ;

: OPEN-CHOICE ( ^level -- ) {: lv:^ :}
   lv CHOICE-LIST lv LEVEL-BRANCH-TAIL !
   READING-CHOICE lv LEVEL-PHASE ! ;

\ At the choice array's `]`, the whole array.
: CLOSE-CHOICE ( JSON:value ^level -- ) {: v lv:^ :}
   lv CHOICE-LIST @ NULLABLE:SOME? 0= if
      v lv LEVEL-KEYWORD @ CHOICE-EXPECTED$ CHOICE-FIX$ REJECT
   then
   READING-KEYWORDS lv LEVEL-PHASE ! ;

\ ---- references ------------------------------------------------------------

: REF-PREFIX$ ( -- str ) s" #/$defs/" ;

: REF-EXPECTED$ ( -- str )
   s" `$ref` as `#/$defs/` and a definition's name holding no `/`, `~` or `%`" ;

: REF-FIX$ ( -- str )
   s" refer to a definition in the root's `$defs` by its name" ;

\ The name of the definition the reference text names, empty when the text
\ is of another form.
: REF-NAME ( str -- str ) {: t:str :}
   t REF-PREFIX$ STR:STARTS-WITH? 0= if s" " exit then
   REF-PREFIX$ STR:LEN {: k:n :}
   t k  t STR:LEN k -  STR:SLICE {: ns:str :}
   ns [char] / STR:COUNT-CHAR  ns [char] ~ STR:COUNT-CHAR +
   ns [char] % STR:COUNT-CHAR +  0<> if s" " exit then
   ns ;

\ The level's `$ref`, listed to bind once the walk has read every
\ definition; from is the level's definition.
: REF-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   v JSON:STRING? 0= if v REF-EXPECTED$ REF-FIX$ REJECT then
   lv LEVEL-BUILD @ {: b:^ :}  b BUILD-SCRATCH @ {: s:^ :}
   s v [: COPIED ;] JSON:WITH-STRING REF-NAME {: ns:str :}
   ns STR:LEN 0= if v REF-EXPECTED$ REF-FIX$ REJECT then
   s REFERENCES-NEW {: r:^ :}
   v r REFERENCE-VALUE !  ns r REFERENCE-NAME !
   lv LEVEL-NODE @ r REFERENCE-NODE !
   lv LEVEL-DEFINITION @ r REFERENCE-FROM !  NULLABLE:NONE r REFERENCE-TO !
   NULLABLE:NONE r REFERENCE-NEXT !
   r NULLABLE:SOME b BUILD-REFERENCE-TAIL @ !
   r REFERENCE-NEXT b BUILD-REFERENCE-TAIL !
   true lv LEVEL-REFERRED ! ;

: FIND-DEFINITION ( str ^build -- nullable<definition> ) {: ns:str b:^ :}
   ns b BUILD-DEFINITION-MAP @ NAME-GET MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF >DEFINITION NULLABLE:SOME ENDOF
   ;MATCH ;

\ The reference's node judges by the definition it names.
: BIND ( ^reference ^build -- ) {: r:^ b:^ :}
   r REFERENCE-NAME @ b FIND-DEFINITION {: d :}
   d MATCH nullable
      none OF
         r REFERENCE-VALUE @
         s" `$ref` naming a definition in the root's `$defs`"
         s" add the definition it names to `$defs`, or name one `$defs` holds"
         REJECT
      ENDOF
      some OF
         DEFINITION-NODE @ NULLABLE:SOME r REFERENCE-NODE @ NODE-REF !
      ENDOF
   ;MATCH
   d r REFERENCE-TO ! ;

\ Reference nx bound; the next and true, or false after the last.
: BIND-NEXT ( nullable<reference> ^build -- nullable<reference> bool )
   {: nx b:^ :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: r:^ :} r b BIND  r REFERENCE-NEXT @ true ENDOF
   ;MATCH ;

: LIVE? ( nullable<definition> -- bool )
   MATCH nullable
      none OF false ENDOF
      some OF DEFINITION-LIVE @ ENDOF
   ;MATCH ;

\ Whether the reference judges a live definition's own value by a live one.
: LOOPED? ( ^reference -- bool ) {: r:^ :}
   r REFERENCE-FROM @ LIVE?  r REFERENCE-TO @ LIVE?  and ;

: UNHOLD-NEXT ( nullable<definition> -- nullable<definition> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip {: d:^ :}
         false d DEFINITION-HELD !  d DEFINITION-NEXT @ true
      ENDOF
   ;MATCH ;

\ Reference nx's definition held when the reference is looped; the next
\ and true, or false after the last.
: HOLD-NEXT ( nullable<reference> -- nullable<reference> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip {: r:^ :}
         r LOOPED? if
            r REFERENCE-FROM @ MATCH nullable
               none OF ENDOF
               some OF true swap DEFINITION-HELD ! ENDOF
            ;MATCH
         then
         r REFERENCE-NEXT @ true
      ENDOF
   ;MATCH ;

\ Definition nx, when live and unheld, no longer live, counted on k; the
\ next and true, or false after the last.
: DROP-NEXT ( n nullable<definition> -- n nullable<definition> bool )
   {: k:n nx :}
   nx MATCH nullable
      none OF k nx false ENDOF
      some OF {: d:^ :}
         d DEFINITION-LIVE @  d DEFINITION-HELD @ 0=  and if
            false d DEFINITION-LIVE !  k 1+
         else k then
         d DEFINITION-NEXT @ true
      ENDOF
   ;MATCH ;

\ The live definitions no looped reference holds, no longer live; answers
\ how many.
: PRUNE ( ^build -- n ) {: b:^ :}
   b BUILD-DEFINITIONS @ begin UNHOLD-NEXT 0= until drop
   b BUILD-REFERENCES @ begin HOLD-NEXT 0= until drop
   0 b BUILD-DEFINITIONS @ begin DROP-NEXT 0= until drop ;

\ Rejects reference nx when it is looped; the next and true, or false
\ after the last.
: LOOP-NEXT ( nullable<reference> -- nullable<reference> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip {: r:^ :}
         r LOOPED? if
            r REFERENCE-VALUE @
            s" `$ref` leading to no definition that comes back to itself through `$ref`, `anyOf` and `oneOf` alone"
            s" move that definition's `$ref` below `properties`, `additionalProperties` or `items`, or name another definition"
            REJECT
         then
         r REFERENCE-NEXT @ true
      ENDOF
   ;MATCH ;

\ Each reference bound, in the text's order, then PRUNE run until it
\ drops none and each looped reference left rejected.
: RESOLVE ( ^build -- ) {: b:^ :}
   b BUILD-REFERENCES @ begin b BIND-NEXT 0= until drop
   begin b PRUNE 0= until
   b BUILD-REFERENCES @ begin LOOP-NEXT 0= until drop ;

\ ---- schemas ---------------------------------------------------------------

\ `format`'s value. A date it asserts states a rule, which CHECK-REF
\ refuses beside `$ref`; any other format it reads past.
: FORMAT-RULE ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-BUILD @ BUILD-ASSERTS @ 0= if exit then
   v s" date" JSON:STRING= if
      true lv LEVEL-NODE @ NODE-DATED !  true lv LEVEL-RULED !
   then ;

\ Keyword idx's value when it opens no level, `properties` or `$defs`
\ object or choice array; of the keywords from 18 on only format, 26, and
\ $ref, 27, state a rule, and $defs, 28, takes only an object.
: KEYWORD ( JSON:value n ^level -- ) {: v idx:n lv:^ :}
   idx 8 < if v idx lv VALUE-KEYWORD exit then
   idx 12 < if v idx lv OBJECT-KEYWORD exit then
   idx 16 < if v idx lv ARRAY-KEYWORD exit then
   idx 18 < if v idx CHOICE-EXPECTED$ CHOICE-FIX$ REJECT then
   idx 26 = if v lv FORMAT-RULE then
   idx 27 = if v lv REF-RULE then
   idx 28 = if
      v s" `$defs` as an object of schema objects"
      s" write an object mapping each definition's name to its schema"
      REJECT
   then ;

\ Whether the type bits name scalar types only.
: SCALARS? ( n -- bool ) {: t:n :}
   t 0= if false exit then
   t SCALARS invert and 0= ;

\ Whether the node's items state scalar types only.
: SCALAR-ITEMS? ( ^node -- bool )
   NODE-ITEMS @ MATCH nullable
      none OF false ENDOF
      some OF NODE-TYPES @ SCALARS? ENDOF
   ;MATCH ;

\ At the schema's `}`, the whole schema: uniqueItems true needs items of
\ scalar types.
: CHECK-UNIQUE ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-NODE @ {: nd:^ :}
   nd NODE-UNIQUE @ 0= if exit then
   nd SCALAR-ITEMS? if exit then
   v s" uniqueItems" JSON:GET
   s" `uniqueItems` beside `items` whose `type` names scalar types only"
   s" remove `uniqueItems`, or give `items` a `type` of scalars only"
   REJECT ;

: SKIP ( ^build -- ) 1 swap BUILD-SKIP ! ;

\ The `{` of keyword idx's value.
: OPEN-VALUE-OBJECT ( ^level -- ) {: lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}  lv LEVEL-NODE @ {: nd:^ :}
   lv LEVEL-KEYWORD @ {: idx:n :}
   idx 8 = idx 28 = or if READING-PROPERTIES lv LEVEL-PHASE ! exit then
   idx 10 <> idx 12 <> and if b SKIP exit then
   READING-KEYWORDS lv LEVEL-PHASE !
   b DEEPER {: child:^ :}
   idx 10 = if
      child nd NODE-ADDITIONAL !  EXTRAS-RULED nd NODE-EXTRAS ! exit
   then
   child NULLABLE:SOME nd NODE-ITEMS ! ;

: OPEN-VALUE-ARRAY ( ^level -- ) {: lv:^ :}
   lv LEVEL-KEYWORD @ {: idx:n :}
   idx 16 = idx 17 = or if lv OPEN-CHOICE exit then
   lv LEVEL-BUILD @ SKIP ;

\ A `{` comes only after a name or in an array: never in the keywords or
\ properties phase.
: OPENED-OBJECT ( ^level -- ) {: lv:^ :}
   lv LEVEL-PHASE @ MATCH reading
      keywords OF ENDOF
      value OF lv OPEN-VALUE-OBJECT ENDOF
      properties OF ENDOF
      member OF lv OPEN-MEMBER ENDOF
      choice OF lv OPEN-BRANCH ENDOF
   ;MATCH ;

: OPENED-ARRAY ( ^level -- ) {: lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}
   lv LEVEL-PHASE @ MATCH reading
      keywords OF ENDOF
      value OF lv OPEN-VALUE-ARRAY ENDOF
      properties OF ENDOF
      member OF b SKIP ENDOF
      choice OF b SKIP ENDOF
   ;MATCH ;

\ The index in the level's list of the name, or -1.
: LISTED-INDEX ( ^level str -- n ) {: lv:^ w:str :}
   w lv LEVEL-NAMES @ NAME-INDEX ;

: KEYWORD-NAME ( JSON:value ^level -- ) {: v lv:^ :}
   lv v [: LISTED-INDEX ;] JSON:WITH-STRING {: idx:n :}
   idx 0< if
      v lv LEVEL-NAMES @ lv LEVEL-BUILD @ BUILD-SCRATCH @ ONE-OF
      s" rename the member to one of those, or remove it" REJECT
   then
   idx lv LEVEL-BASE @ + {: k:n :}
   k lv LEVEL-KEYWORD !
   k 1 >= k 18 < and if true lv LEVEL-RULED ! then
   READING-VALUE lv LEVEL-PHASE ! ;

: MEMBER-NAME ( JSON:value ^level -- ) {: v lv:^ :}
   v lv LEVEL-BUILD @ DECODED lv LEVEL-NAME !
   READING-MEMBER lv LEVEL-PHASE ! ;

\ Names come only in the keywords and properties phases.
: NAMED ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-PHASE @ MATCH reading
      keywords OF v lv KEYWORD-NAME ENDOF
      value OF ENDOF
      properties OF v lv MEMBER-NAME ENDOF
      member OF ENDOF
      choice OF ENDOF
   ;MATCH ;

\ The expected text for a `properties` or `$defs` member that is no object.
: MEMBER-EXPECTED$ ( ^level -- str )
   LEVEL-KEYWORD @ 28 = if s" a definition as a schema object" exit then
   s" a property's schema as an object" ;

\ A scalar, or a container closed while skipped, in the phase that reads a
\ value; names come in the others.
: WHOLE ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-PHASE @ MATCH reading
      keywords OF ENDOF
      value OF
         v lv LEVEL-KEYWORD @ lv KEYWORD
         READING-KEYWORDS lv LEVEL-PHASE !
      ENDOF
      properties OF ENDOF
      member OF v lv MEMBER-EXPECTED$ SUB-FIX$ REJECT ENDOF
      choice OF
         v lv LEVEL-KEYWORD @ ELEMENT-EXPECTED$ SUB-FIX$ REJECT
      ENDOF
   ;MATCH ;

\ At the schema's `}`: a `$ref` stands beside no keyword that states a
\ rule, since a value at it is judged by its definition alone.
: CHECK-REF ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-REFERRED @ 0= if exit then
   lv LEVEL-RULED @ 0= if exit then
   v s" $ref" JSON:GET s" `$ref` beside no keyword that states a rule"
   s" move the keywords beside it into the definition it names, or remove `$ref`"
   REJECT ;

: POP ( JSON:value ^level -- ) {: v lv:^ :}
   v lv CHECK-UNIQUE  v lv CHECK-REF
   lv LEVEL-OUTER @ lv LEVEL-BUILD @ BUILD-TOP ! ;

\ A close never ends a value or a member's schema before it began.
: CLOSED ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-PHASE @ MATCH reading
      keywords OF v lv POP ENDOF
      value OF ENDOF
      properties OF READING-KEYWORDS lv LEVEL-PHASE ! ENDOF
      member OF ENDOF
      choice OF v lv CLOSE-CHOICE ENDOF
   ;MATCH ;

: SKIPPED ( JSON:value ^level -- ) {: v lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}
   -1 b BUILD-SKIP +!
   b BUILD-SKIP @ 0= if v lv WHOLE then ;

: SKIP-STEP ( JSON:event ^level -- ) {: e lv:^ :}
   lv LEVEL-BUILD @ {: b:^ :}
   e MATCH JSON:event
      open-object OF 1 b BUILD-SKIP +! ENDOF
      open-array OF 1 b BUILD-SKIP +! ENDOF
      name OF DROP-VALUE ENDOF
      scalar OF DROP-VALUE ENDOF
      close OF lv SKIPPED ENDOF
   ;MATCH ;

\ One event at the innermost open level.
: EVENT ( JSON:event ^level -- ) {: e lv:^ :}
   lv LEVEL-BUILD @ BUILD-SKIP @ 0<> if e lv SKIP-STEP exit then
   e MATCH JSON:event
      open-object OF lv OPENED-OBJECT ENDOF
      open-array OF lv OPENED-ARRAY ENDOF
      name OF lv NAMED ENDOF
      scalar OF lv WHOLE ENDOF
      close OF lv CLOSED ENDOF
   ;MATCH ;

\ Takes one event of the walk; false once the root's `}` is read. The root
\ is an object, so the first event opens it.
: STEP ( JSON:event ^build -- bool ) {: e b:^ :}
   b BUILD-TOP @ MATCH nullable
      none OF b ROOT-KEYWORDS$ 0 OPEN-LEVEL LEVEL-NODE @ b BUILD-ROOT ! ENDOF
      some OF {: lv:^ :} e lv EVENT ENDOF
   ;MATCH
   b BUILD-TOP @ NULLABLE:SOME? ;

\ s is the scratch arena.
: READ-ROOT ( JSON:value bool ^ARENA:arena ^ARENA:arena -- schema )
   {: root asserts:bool a:^ s:^ :}
   root JSON:OBJECT? 0= if
      root s" a schema object" s" write the schema as a JSON object" REJECT
   then
   s BUILDS-NEW {: b:^ :}
   a b BUILD-ARENA !  s b BUILD-SCRATCH !  asserts b BUILD-ASSERTS !
   NULLABLE:NONE b BUILD-DEFINITIONS !  NULL-PTR b BUILD-DEFINITION-MAP !
   NULLABLE:NONE b BUILD-REFERENCES !
   b BUILD-REFERENCES b BUILD-REFERENCE-TAIL !
   root [: b STEP ;] JSON:WALK
   b RESOLVE
   b BUILD-ROOT @ SCHEMA-MAKE ;

\ ---- checking values -------------------------------------------------------

\ What a place takes next. member and element await the pushed place's
\ verdict; pass reads an unjudged value; skip and mistyped read to the close.
ENUM judging value members member elements element pass skip mistyped
   any-of one-of close ;ENUM

\ walk: one JUDGE call. lanes to last chains the live lanes by next, each
\ after the lane whose place opened it; spare chains closed places by outer.
\ idle chains ended lanes to reuse by next.
\ lane: a stack of places and the text its pieces hold, first to last; before
\ counts the bytes before last. verdict is the last closed place's.
\ piece: the first of lane's pieces, which ADD-LANE may link after another's.
\ place: one value judged against node; a container's value and text are set
\ at its close. Text counts: mark at the push, path-end after its path.
\ note: a whole number a lane's place types integer or number, written other
\ than as its digits: text as sent, whole its value; integer unless a judge
\ of it types it number. A lane's notes come the latest in the text first.
STRUCTURE note DERIVE addr
   FIELD next nullable<note>
   FIELD text str
   FIELD whole n
   FIELD integer bool
;STRUCTURE

MUTUAL walk lane piece place
STRUCTURE walk DERIVE addr
   FIELD scratch ^ARENA:arena
   FIELD lanes nullable<lane>
   FIELD last nullable<lane>
   FIELD spare nullable<place>
   FIELD idle nullable<lane>
;STRUCTURE
STRUCTURE lane DERIVE addr
   FIELD walk ^walk
   FIELD top nullable<place>
   FIELD verdict bool
   FIELD first ^piece
   FIELD last ^piece
   FIELD before n
   FIELD next nullable<lane>
   FIELD prev nullable<lane>
   FIELD sibling nullable<lane>
   FIELD notes nullable<note>
;STRUCTURE
STRUCTURE piece DERIVE addr
   FIELD next nullable<piece>
   FIELD prev nullable<piece>
   FIELD text ^VEC:vector<u8>
   FIELD lane ^lane
;STRUCTURE
STRUCTURE place DERIVE addr
   FIELD walk ^walk
   FIELD lane ^lane
   FIELD outer nullable<place>
   FIELD inner nullable<place>
   FIELD name str
   FIELD index n
   FIELD node ^node
   FIELD phase judging
   FIELD kind n
   FIELD value JSON:value
   FIELD text str
   FIELD mark n
   FIELD path-end n
   FIELD count n
   FIELD depth n
   FIELD marks ^u8
   FIELD any-of nullable<lane>
   FIELD one-of nullable<lane>
;STRUCTURE
;MUTUAL

ARENA WALKS walk
ARENA LANES lane
ARENA PIECES piece
ARENA PLACES place
ARENA NOTES note

\ The vector the place's lane writes its text to.
: OUT ( ^place -- ^VEC:vector<u8> ) PLACE-LANE @ LANE-LAST @ PIECE-TEXT @ ;

: LANE-SIZE ( ^lane -- n ) {: ln:^ :}
   ln LANE-BEFORE @  ln LANE-LAST @ PIECE-TEXT @ VEC:COUNT + ;

: MARK ( ^place -- n ) PLACE-LANE @ LANE-SIZE ;

\ The lane first of the idle lanes.
: IDLE ( ^lane -- ) {: ln:^ :}
   ln LANE-WALK @ {: w:^ :}
   w WALK-IDLE @ ln LANE-NEXT !  ln NULLABLE:SOME w WALK-IDLE ! ;

\ A piece cut from another lane idles its own. Left set, its next leads
\ EMPTY-LANE into a live lane, and its prev keeps UNLINK from idling the lane.
: IDLE-PIECE ( ^piece -- ) {: p:^ :}
   NULLABLE:NONE p PIECE-PREV !  NULLABLE:NONE p PIECE-NEXT !
   p PIECE-LANE @ IDLE ;

: CUT-PIECE ( ^piece ^piece ^lane -- ) {: p:^ q:^ ln:^ :}
   p ln LANE-LAST !  NULLABLE:NONE p PIECE-NEXT !
   p PIECE-TEXT @ VEC:COUNT negate ln LANE-BEFORE +!
   q IDLE-PIECE ;

\ The lane's last piece dropped when the text before it is longer than k
\ bytes; false when none is.
: DROP-PIECE ( n ^lane -- bool ) {: k:n ln:^ :}
   ln LANE-BEFORE @ k <= if false exit then
   ln LANE-LAST @ {: q:^ :}
   q PIECE-PREV @ MATCH nullable
      none OF false ENDOF
      some OF q ln CUT-PIECE true ENDOF
   ;MATCH ;

\ The text cut to its first n bytes.
: BACK ( n ^place -- ) {: k:n pl:^ :}
   pl PLACE-LANE @ {: ln:^ :}
   begin k ln DROP-PIECE 0= until
   pl OUT  k ln LANE-BEFORE @ - VEC:RESIZE-N ;

\ The lane's text after the place's lane's, its pieces moved.
: ADD-LANE ( ^lane ^place -- ) {: ln:^ pl:^ :}
   pl PLACE-LANE @ {: to:^ :}
   to LANE-LAST @ {: p:^ :}  ln LANE-FIRST @ {: q:^ :}
   to LANE-SIZE ln LANE-BEFORE @ + to LANE-BEFORE !
   q NULLABLE:SOME p PIECE-NEXT !  p NULLABLE:SOME q PIECE-PREV !
   ln LANE-LAST @ to LANE-LAST ! ;

\ The lane last of the live lanes.
: LINK ( ^lane ^walk -- ) {: ln:^ w:^ :}
   w WALK-LAST @ {: up :}  ln NULLABLE:SOME {: it :}
   up ln LANE-PREV !  NULLABLE:NONE ln LANE-NEXT !
   up MATCH nullable
      none OF it w WALK-LANES ! ENDOF
      some OF it swap LANE-NEXT ! ENDOF
   ;MATCH
   it w WALK-LAST ! ;

\ A lane whose text goes on in the vector, last of the live lanes.
: NEW-LANE ( ^VEC:vector<u8> ^walk -- ^lane ) {: v:^ w:^ :}
   w WALK-SCRATCH @ {: s:^ :}
   s PIECES-NEW {: p:^ :}  v p PIECE-TEXT !
   s LANES-NEW {: ln:^ :}  ln p PIECE-LANE !
   w ln LANE-WALK !  p ln LANE-FIRST !  p ln LANE-LAST !
   ln w LINK  ln ;

\ The lane's text and places emptied, its first piece kept.
: IDLE-NEXT ( nullable<piece> -- nullable<piece> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip dup PIECE-NEXT @ swap IDLE-PIECE true ENDOF
   ;MATCH ;

: EMPTY-LANE ( ^lane -- ) {: ln:^ :}
   ln LANE-FIRST @ {: p:^ :}
   p PIECE-NEXT @ begin IDLE-NEXT 0= until drop
   p PIECE-TEXT @ 0 VEC:RESIZE  NULLABLE:NONE p PIECE-NEXT !
   p ln LANE-LAST !  0 ln LANE-BEFORE !  false ln LANE-VERDICT !
   NULLABLE:NONE ln LANE-TOP !  NULLABLE:NONE ln LANE-SIBLING !
   NULLABLE:NONE ln LANE-NOTES ! ;

: REUSE-LANE ( ^lane ^walk -- ^lane ) {: ln:^ w:^ :}
   ln LANE-NEXT @ w WALK-IDLE !
   ln EMPTY-LANE  ln w LINK  ln ;

\ An idle lane emptied, else a new one; last of the live lanes.
: SPARE-LANE ( ^walk -- ^lane ) {: w:^ :}
   w WALK-IDLE @ MATCH nullable
      none OF
         w WALK-SCRATCH @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW
         w NEW-LANE
      ENDOF
      some OF w REUSE-LANE ENDOF
   ;MATCH ;

\ The lane leaves the live lanes, idle unless ADD-LANE moved its text. Only a
\ step pops a place that opened lanes, so FEED's walk by next meets no idle one.
: UNLINK ( ^lane -- ) {: ln:^ :}
   ln LANE-WALK @ {: w:^ :}
   ln LANE-PREV @ {: up :}  ln LANE-NEXT @ {: dn :}
   up MATCH nullable
      none OF dn w WALK-LANES ! ENDOF
      some OF dn swap LANE-NEXT ! ENDOF
   ;MATCH
   dn MATCH nullable
      none OF up w WALK-LAST ! ENDOF
      some OF up swap LANE-PREV ! ENDOF
   ;MATCH
   ln LANE-FIRST @ PIECE-PREV @ NULLABLE:SOME? if exit then
   ln IDLE ;

: UNLINK-NEXT ( nullable<lane> -- nullable<lane> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip dup UNLINK LANE-SIBLING @ true ENDOF
   ;MATCH ;

\ The lanes from ln on, chained by sibling, leave the live lanes.
: UNLINK-ALL ( nullable<lane> -- ) begin UNLINK-NEXT 0= until drop ;

: SPARE-PLACE ( ^walk -- ^place ) {: w:^ :}
   w WALK-SPARE @ MATCH nullable
      none OF w WALK-SCRATCH @ PLACES-NEW ENDOF
      some OF dup PLACE-OUTER @ w WALK-SPARE ! ENDOF
   ;MATCH ;

\ The node a value at nd is judged against: nd, or the definition at the
\ end of its `$ref`s, which COMPILE keeps from coming back to nd.
: TARGET ( ^node -- ^node )
   begin
      dup NODE-REF @ MATCH nullable
         none OF true ENDOF
         some OF nip false ENDOF
      ;MATCH
   until ;

\ A place for the value whose first event comes next, judged against nd's
\ TARGET, pushed on the lane.
: OPEN-PLACE ( ^node ^lane -- ^place ) {: nd:^ ln:^ :}
   ln LANE-WALK @ {: w:^ :}
   w SPARE-PLACE {: pl:^ :}
   ln LANE-TOP @ {: up :}
   w pl PLACE-WALK !  ln pl PLACE-LANE !
   up pl PLACE-OUTER !  NULLABLE:NONE pl PLACE-INNER !
   s" " pl PLACE-NAME !  -1 pl PLACE-INDEX !
   nd TARGET pl PLACE-NODE !  JUDGING-VALUE pl PLACE-PHASE !
   pl MARK pl PLACE-MARK !  0 pl PLACE-COUNT !  0 pl PLACE-DEPTH !
   NULLABLE:NONE pl PLACE-ANY-OF !  NULLABLE:NONE pl PLACE-ONE-OF !
   pl NULLABLE:SOME {: it :}
   up MATCH nullable
      none OF ENDOF
      some OF it swap PLACE-INNER ! ENDOF
   ;MATCH
   it ln LANE-TOP !  pl ;

\ The place, its lane's top, popped; the lanes it opened end with it.
: POP-PLACE ( ^place -- ) {: pl:^ :}
   pl PLACE-ANY-OF @ UNLINK-ALL  pl PLACE-ONE-OF @ UNLINK-ALL
   pl PLACE-OUTER @ {: up :}
   up pl PLACE-LANE @ LANE-TOP !
   up MATCH nullable
      none OF ENDOF
      some OF NULLABLE:NONE swap PLACE-INNER ! ENDOF
   ;MATCH
   pl PLACE-WALK @ {: w:^ :}
   w WALK-SPARE @ pl PLACE-OUTER !  pl NULLABLE:SOME w WALK-SPARE ! ;

\ The place's verdict; its next step pops it.
: DECIDE ( bool ^place -- ) {: ok:bool pl:^ :}
   ok pl PLACE-LANE @ LANE-VERDICT !  JUDGING-CLOSE pl PLACE-PHASE ! ;

: DECIDED ( ^place -- bool ) PLACE-LANE @ LANE-VERDICT @ ;

: TEXT$ ( ^place -- str ) PLACE-TEXT @ ;

: KEEP ( JSON:value ^place -- ) {: v pl:^ :}
   v pl PLACE-VALUE !  v JSON:TEXT$ pl PLACE-TEXT ! ;

\ The member name, decoded into the scratch arena.
: DECODE ( JSON:value ^place -- str ) {: v pl:^ :}
   pl PLACE-WALK @ WALK-SCRATCH @ v [: COPIED ;] JSON:WITH-STRING ;

: ADD ( str ^place -- ) {: s:str pl:^ :}
   s pl OUT VEC:APPEND ;

\ Text quoted from the value or the schema is cut at CUT bytes.
32 constant CUT

: ADD-CUT ( str ^place -- ) {: s:str pl:^ :}
   s CUT UTF8:FIT {: k:n :}
   s STR:DATA k >str pl OUT UNICODE-VISIBLE:APPEND
   k s STR:LEN < if s" ..." pl ADD then ;

: QUOTE ( str ^place -- ) {: s:str pl:^ :}
   s" `" pl ADD  s pl ADD-CUT  s" `" pl ADD ;

\ `n things`, word naming one thing with a leading space.
: COUNTED ( n str ^place -- ) {: k:n w:str pl:^ :}
   k FMT:INT$ pl ADD  w pl ADD  k 1 <> if s" s" pl ADD then ;

: SAY-INDEX ( n ^place -- ) {: idx:n pl:^ :}
   s" [" pl ADD  idx FMT:INT$ pl ADD  s" ]" pl ADD ;

: SAY-STEP ( ^place -- ) {: pl:^ :}
   pl PLACE-INDEX @ {: idx:n :}
   idx 0 >= if idx pl SAY-INDEX exit then
   s" ." pl ADD  pl PLACE-NAME @ pl ADD-CUT ;

\ The lane's bottom place, under which the place stands.
: BOTTOM ( ^place -- ^place )
   begin
      dup PLACE-OUTER @ MATCH nullable
         none OF true ENDOF
         some OF nip false ENDOF
      ;MATCH
   until ;

\ The place inside up, its step said and its path's end marked; pl when
\ there is none.
: STEP-IN ( ^place ^place -- ^place ) {: up:^ pl:^ :}
   up PLACE-INNER @ MATCH nullable
      none OF pl ENDOF
      some OF dup SAY-STEP  dup MARK over PLACE-PATH-END ! ENDOF
   ;MATCH ;

\ `.name` for each member and `[i]` for each element from the lane's bottom
\ place down to this one.
: PATH ( ^place -- ) {: pl:^ :}
   pl BOTTOM  dup MARK over PLACE-PATH-END !
   begin dup pl <> while pl STEP-IN repeat drop ;

: EXPECTED ( ^place -- ) {: pl:^ :}
   pl PATH  s" : expected " pl ADD ;

: FOUND ( ^place -- ) {: pl:^ :}
   s" , found " pl ADD  pl TEXT$ pl QUOTE ;

: FIX ( str ^place -- ) {: s:str pl:^ :}
   s" ; " pl ADD  s pl ADD ;

\ ---- types -----------------------------------------------------------------

4 constant OBJECT-BIT
8 constant ARRAY-BIT
$10 constant NUMBER-BIT
$20 constant STRING-BIT
$40 constant INTEGER-BIT

\ The bits of the types the scalar has.
: SCALAR-TYPES ( JSON:value -- n ) {: v :}
   v JSON:NULL? if 1 exit then
   v JSON:BOOL? if 2 exit then
   v JSON:STRING? if STRING-BIT exit then
   v JSON:INTEGER? if NUMBER-BIT INTEGER-BIT or exit then
   NUMBER-BIT ;

\ Whether a value with the type bits has a type the node names.
: TYPED? ( n ^node -- bool ) {: bits:n nd:^ :}
   nd NODE-TYPES @ {: t:n :}
   t 0= t bits and 0<> or ;

: NAME-AT ( n -- str n ) {: start:n :}
   TYPE-NAMES$ STR:SPACE start STR:SPLIT-NEXT drop ;

: TYPE-NAME ( n -- str ) {: idx:n :}
   0 idx 0 ?do NAME-AT nip loop  NAME-AT drop ;

: ORDER-LENGTH ( n -- n )
   0 begin over 0<> while 1+ swap 4 rshift swap repeat nip ;

\ The node's type names in the schema's order: `a`, `b` or `c`.
: SAY-TYPES ( ^node ^place -- ) {: nd:^ pl:^ :}
   nd NODE-TYPE-ORDER @ {: o:n :}
   o ORDER-LENGTH {: k:n :}
   k 0 ?do
      i 0 > if i k 1- = if s"  or " else s" , " then pl ADD then
      o i 4 * rshift 15 and 1- TYPE-NAME pl QUOTE
   loop ;

\ The fix for a number that is not of type integer.
: WHOLE-FIX$ ( ^place -- str )
   PLACE-VALUE @ JSON:INTEGRAL? if
      s" send a whole number from -9223372036854775808 to 9223372036854775807" exit
   then
   s" send a whole number" ;

\ The text before a listed name, given the name after it: `, ` when there
\ is one, else ` and `.
: JOINER ( nullable<a> -- str ) NULLABLE:SOME? if s" , " else s"  and " then ;

\ The entry's name quoted, and the joiner when another follows; the next.
: SAY-ENTRY ( nullable<entry> ^place -- nullable<entry> bool )
   {: nx pl:^ :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: en:^ :}
         en ENTRY-NAME @ pl QUOTE  en ENTRY-NEXT @ {: up :}
         up MATCH nullable
            none OF ENDOF
            some OF ENTRY-NEXT @ JOINER pl ADD ENDOF
         ;MATCH
         up true
      ENDOF
   ;MATCH ;

\ The quoted names the node requires, in the schema's order: `a`, `b` and `c`.
: SAY-REQUIRED ( ^node ^place -- ) {: nd:^ pl:^ :}
   nd NODE-REQUIRED @ begin pl SAY-ENTRY 0= until drop ;

\ The fix for an object without the members the node requires.
: SEND-MEMBERS ( ^node ^place -- ) {: nd:^ pl:^ :}
   s" ; send an object with member" pl ADD
   nd NODE-REQUIRED @ MATCH nullable
      none OF ENDOF
      some OF ENTRY-NEXT @ NULLABLE:SOME? if s" s" pl ADD then ENDOF
   ;MATCH
   s"  " pl ADD  nd pl SAY-REQUIRED ;

\ The fix for a value not of the node's type; a node whose one type is
\ `object` and which requires names says the members to send.
: TYPE-FIX ( ^node ^place -- ) {: nd:^ pl:^ :}
   nd NODE-TYPES @ {: t:n :}
   pl PLACE-KIND @ NUMBER-BIT and 0<> t INTEGER-BIT and 0<> and if
      pl WHOLE-FIX$ pl FIX exit
   then
   t OBJECT-BIT = nd NODE-REQUIRED @ NULLABLE:SOME? and if
      nd pl SEND-MEMBERS exit
   then
   t dup 1- and 0= if s" send a value of that type" pl FIX exit then
   s" send a value of one of those types" pl FIX ;

: WRONG-TYPE ( ^node ^place -- ) {: nd:^ pl:^ :}
   pl EXPECTED  s" a value of type " pl ADD  nd pl SAY-TYPES
   pl FOUND  nd pl TYPE-FIX ;

\ ---- enum and numbers ------------------------------------------------------

: HUGE ( ^place -- ) {: pl:^ :}
   pl EXPECTED
   s" a number whose exponent a signed 64-bit cell holds" pl ADD
   pl FOUND  s" write the number with a smaller exponent" pl FIX ;

\ Whether an element of the enum e equals the value v.
: LISTED? ( JSON:value JSON:value -- bool ) {: v e :}
   v JSON:TEXT$ {: t:str :}
   false e [: JSON:TEXT$ t JSON:VALUE= nip dup 0= ;] JSON:EACH-WHILE ;

: UNLISTED ( ^node ^place -- ) {: nd:^ pl:^ :}
   pl EXPECTED  s" one of " pl ADD  nd NODE-VALUES @ JSON:TEXT$ pl QUOTE
   pl FOUND  s" send one of those values" pl FIX ;

: ENUM? ( ^node -- bool ) NODE-VALUES @ JSON:TEXT$ STR:LEN 0<> ;

\ The value against the node's enum; a violation replaces the place's text.
\ COMPILE read the enum's numbers, so one VALUE= cannot read is the value's.
: ENUM-OK? ( ^node ^place -- bool ) {: nd:^ pl:^ :}
   nd ENUM? 0= if true exit then
   [: pl PLACE-VALUE @ nd NODE-VALUES @ LISTED? ;] catch {: in code:n :}
   code 0= if
      in if true exit then
      pl PLACE-MARK @ pl BACK  nd pl UNLISTED false exit
   then
   code E-JSON-READ-NUMBER <> if code throw then
   pl PLACE-MARK @ pl BACK  pl HUGE false ;

\ A bound's lexeme is quoted in the text: `at least` for a minimum.
: OUTSIDE ( str bool ^place -- ) {: b most:bool pl:^ :}
   pl EXPECTED
   most if s" a number of at most " else s" a number of at least " then
   pl ADD  b pl QUOTE
   pl FOUND  s" send a number in that range" pl FIX ;

\ Whether the number keeps to the bound b, a maximum when most; an empty b
\ states none.
: BOUND? ( str bool ^place -- bool ) {: b most:bool pl:^ :}
   b STR:LEN 0= if true exit then
   most if 1 else -1 then {: wrong:n :}
   pl TEXT$ b JSON:NUMBER-COMPARE MATCH option
      none OF pl HUGE false ENDOF
      some OF wrong = if b most pl OUTSIDE false else true then ENDOF
   ;MATCH ;

: NUMBER-OK? ( ^node ^place -- bool ) {: nd:^ pl:^ :}
   nd NODE-MINIMUM @ false pl BOUND? 0= if false exit then
   nd NODE-MAXIMUM @ true pl BOUND? ;

\ ---- strings ---------------------------------------------------------------

\ The text's Unicode characters; a byte that starts none counts one.
: CHARACTERS ( str -- n ) {: s:str :}
   0 0 begin dup s STR:LEN < while
      s swap UTF8:NEXT MATCH UTF8:scalar-step
         scalar OF nip ENDOF
         raw-byte OF nip ENDOF
      ;MATCH
      swap 1+ swap
   repeat drop ;

\ A string of k characters breaks the length n, a most when most.
: BAD-LENGTH ( n bool ^place -- ) {: k:n most:bool pl:^ :}
   pl EXPECTED
   most if s" a string of at most " else s" a string of at least " then
   pl ADD  k s"  character" pl COUNTED
   pl FOUND
   most if s" send a shorter string" else s" send a longer string" then
   pl FIX ;

: UNMATCHED ( ^node ^place -- ) {: nd:^ pl:^ :}
   pl EXPECTED  s" a string the pattern " pl ADD
   nd NODE-PATTERN-TEXT @ pl QUOTE  s"  matches" pl ADD
   pl FOUND  s" send a string it matches" pl FIX ;

: UNDATED ( ^place -- ) {: pl:^ :}
   pl EXPECTED  s" a date as YYYY-MM-DD" pl ADD
   pl FOUND  s" send a day that exists as YYYY-MM-DD" pl FIX ;

: PATTERN-OK? ( str ^node ^place -- bool ) {: s:str nd:^ pl:^ :}
   nd NODE-PATTERNED @ 0= if true exit then
   s nd NODE-PATTERN @ REGEX:MATCH? if true exit then
   nd pl UNMATCHED false ;

: DATE-OK? ( str ^node ^place -- bool ) {: s:str nd:^ pl:^ :}
   nd NODE-DATED @ 0= if true exit then
   s DATE:PARSE-YMD MATCH option
      none OF pl UNDATED false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ The decoded string against the node's lengths, pattern and date.
: TEXT-OK? ( str ^node ^place -- bool ) {: s:str nd:^ pl:^ :}
   nd NODE-MIN-LENGTH @ {: least:n :}  nd NODE-MAX-LENGTH @ {: most:n :}
   s CHARACTERS {: k:n :}
   k least < if least false pl BAD-LENGTH false exit then
   most 0 >= k most > and if most true pl BAD-LENGTH false exit then
   s nd pl PATTERN-OK? 0= if false exit then
   s nd pl DATE-OK? ;

: STRING-OK? ( ^node ^place -- bool ) {: nd:^ pl:^ :}
   nd NODE-MIN-LENGTH @ 0<  nd NODE-MAX-LENGTH @ 0< and
   nd NODE-PATTERNED @ 0= and  nd NODE-DATED @ 0= and
   if true exit then
   pl PLACE-VALUE @ [: nd pl TEXT-OK? ;] JSON:WITH-STRING ;

\ ---- objects ---------------------------------------------------------------

\ The property's name quoted, and the joiner when another follows; the
\ next.
: SAY-PROPERTY ( nullable<property> ^place -- nullable<property> bool )
   {: nx pl:^ :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: p:^ :}
         p PROPERTY-NAME @ pl QUOTE  p PROPERTY-NEXT @ {: up :}
         up MATCH nullable
            none OF ENDOF
            some OF PROPERTY-NEXT @ JOINER pl ADD ENDOF
         ;MATCH
         up true
      ENDOF
   ;MATCH ;

\ The quoted names of the properties from p on: `a`, `b` and `c`.
: SAY-NAMES ( ^property ^place -- ) {: p:^ pl:^ :}
   p NULLABLE:SOME begin pl SAY-PROPERTY 0= until drop ;

: FOUND-NAME ( str ^place -- ) {: ns:str pl:^ :}
   s" , found " pl ADD  ns pl QUOTE ;

\ The member named ns where only the properties from p on are taken.
: NOT-NAMED ( ^property str ^place -- ) {: p:^ ns:str pl:^ :}
   p PROPERTY-NEXT @ NULLABLE:SOME? {: many:bool :}
   s" only the member" pl ADD  many if s" s" pl ADD then
   s"  " pl ADD  p pl SAY-NAMES  ns pl FOUND-NAME
   many if s" rename it to one of those or remove it" pl FIX exit then
   s" ; rename it to " pl ADD  p PROPERTY-NAME @ pl QUOTE
   s"  or remove it" pl ADD ;

\ The member named ns that additionalProperties false rejects in the object
\ at pl.
: EXTRA ( str ^node ^place -- ) {: ns:str nd:^ pl:^ :}
   pl EXPECTED
   nd NODE-PROPERTIES @ MATCH nullable
      none OF
         s" no members" pl ADD  ns pl FOUND-NAME  s" remove it" pl FIX
      ENDOF
      some OF ns pl NOT-NAMED ENDOF
   ;MATCH ;

: ABSENT ( ^entry ^place -- ) {: en:^ pl:^ :}
   pl EXPECTED  s" a member " pl ADD  en ENTRY-NAME @ pl QUOTE
   s" , found none; add " pl ADD  en ENTRY-NAME @ pl QUOTE ;

: TOO-MANY ( n n ^place -- ) {: most:n k:n pl:^ :}
   pl EXPECTED  s" at most " pl ADD  most s"  member" pl COUNTED
   s" , found " pl ADD  k s"  member" pl COUNTED
   s" remove a member" pl FIX ;

: OPEN-OBJECT ( ^place -- ) {: pl:^ :}
   pl PLACE-NODE @ NODE-REQUIRED-MAP @ NAME-COUNT {: k:n :}
   pl PLACE-WALK @ WALK-SCRATCH @ k 1 max ARENA:ALLOC drop
   pl PLACE-MARKS !
   JUDGING-MEMBERS pl PLACE-PHASE ! ;

\ Marks the name, when it is required.
: MARK-REQUIRED ( str ^place -- ) {: ns:str pl:^ :}
   pl PLACE-NODE @ {: nd:^ :}
   ns nd NODE-REQUIRED-MAP @ NAME-GET
   MATCH option
      none OF ENDOF
      some OF pl PLACE-MARKS @ swap + 1 swap c! ENDOF
   ;MATCH ;

\ nx and false when it is none or its name, required name idx, is not
\ marked; else the next entry, idx + 1 and true.
: UNREAD-STEP ( nullable<entry> n ^u8 -- nullable<entry> n bool )
   {: nx idx:n marks:^ :}
   nx MATCH nullable
      none OF nx idx false ENDOF
      some OF {: en:^ :}
         marks idx + c@ 0= if nx idx false
         else en ENTRY-NEXT @ idx 1+ true then
      ENDOF
   ;MATCH ;

\ The first required name no member held, if any.
: UNREAD-REQUIRED ( ^place -- nullable<entry> ) {: pl:^ :}
   pl PLACE-MARKS @ {: marks:^ :}
   pl PLACE-NODE @ NODE-REQUIRED @ 0
   begin marks UNREAD-STEP 0= until drop ;

\ A violation is written: the place reads past its container's events to
\ its close.
: FAIL ( ^place -- ) {: pl:^ :}
   JUDGING-SKIP pl PLACE-PHASE ! ;

: PUSH-MEMBER ( ^node str ^place -- ) {: nd:^ ns:str pl:^ :}
   JUDGING-MEMBER pl PLACE-PHASE !
   nd pl PLACE-LANE @ OPEN-PLACE {: kid:^ :}
   ns kid PLACE-NAME ! ;

: FIND-PROPERTY ( str ^node -- nullable<property> ) {: ns:str nd:^ :}
   ns nd NODE-PROPERTY-MAP @ NAME-GET
   MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF >PROPERTY NULLABLE:SOME ENDOF
   ;MATCH ;

\ A member no property names: read past, rejected, or pushed against
\ additionalProperties' schema.
: EXTRA-STEP ( str ^place -- ) {: ns:str pl:^ :}
   pl PLACE-NODE @ {: nd:^ :}
   nd NODE-EXTRAS @ MATCH extras
      open OF JUDGING-PASS pl PLACE-PHASE ! ENDOF
      closed OF ns nd pl EXTRA  pl FAIL ENDOF
      ruled OF nd NODE-ADDITIONAL @ ns pl PUSH-MEMBER ENDOF
   ;MATCH ;

\ A member's name: its value is pushed against its property's or
\ additionalProperties' schema, read past, or rejected.
: KEY-STEP ( JSON:value ^place -- ) {: v pl:^ :}
   v pl DECODE {: ns:str :}
   ns pl PLACE-NODE @ FIND-PROPERTY {: p :}
   ns pl MARK-REQUIRED
   p MATCH nullable
      none OF ns pl EXTRA-STEP ENDOF
      some OF PROPERTY-NODE @ ns pl PUSH-MEMBER ENDOF
   ;MATCH ;

\ Whether the object keeps to maxProperties.
: FEW-ENOUGH? ( ^place -- bool ) {: pl:^ :}
   pl PLACE-NODE @ NODE-MAX-PROPERTIES @ {: most:n :}
   pl PLACE-COUNT @ {: k:n :}
   most 0 >= k most > and if most k pl TOO-MANY false exit then
   true ;

\ At the `}`: the first required name unread, then maxProperties.
: OBJECT-END ( ^place -- bool ) {: pl:^ :}
   pl UNREAD-REQUIRED MATCH nullable
      none OF pl FEW-ENOUGH? ENDOF
      some OF pl ABSENT false ENDOF
   ;MATCH ;

\ A member that fails fails its object.
: MEMBER-DONE ( ^place -- ) {: pl:^ :}
   pl DECIDED if
      1 pl PLACE-COUNT +!  JUDGING-MEMBERS pl PLACE-PHASE ! exit
   then
   pl FAIL ;

\ ---- arrays ----------------------------------------------------------------

\ One array under uniqueItems. An element's entry is its rank, its offset in
\ text and length, and its decoded string's offset in decoded and length.
STRUCTURE table DERIVE addr
   FIELD text ^u8
   FIELD elements ^n
   FIELD decoded ^u8
   FIELD used n
;STRUCTURE

ARENA TABLES table

5 constant ELEMENT-CELLS
3 constant NUMBER-RANK
4 constant STRING-RANK

\ decoded is as long as the array text, and no string decodes longer than
\ it is written.
: NEW-TABLE ( str n ^place -- ^table ) {: v:str k:n pl:^ :}
   pl PLACE-WALK @ WALK-SCRATCH @ {: s:^ :}
   s TABLES-NEW {: tb:^ :}
   v STR:DATA tb TABLE-TEXT !
   s k ELEMENT-CELLS * cells 1 max ARENA:ALLOC drop CELL-VIEW
   tb TABLE-ELEMENTS !
   s v STR:LEN 1 max ARENA:ALLOC drop tb TABLE-DECODED !
   tb ;

: ELEMENT ( n ^table -- ^n ) {: idx:n tb:^ :}
   tb TABLE-ELEMENTS @  idx ELEMENT-CELLS * cells + ;

: RANK ( n ^table -- n ) ELEMENT @ ;

\ The element's text as written.
: ELEMENT$ ( n ^table -- str ) {: idx:n tb:^ :}
   idx tb ELEMENT {: r:^ :}
   tb TABLE-TEXT @ r 1 cells + @ +  r 2 cells + @ >str ;

: DECODED$ ( n ^table -- str ) {: idx:n tb:^ :}
   idx tb ELEMENT {: r:^ :}
   tb TABLE-DECODED @ r 3 cells + @ +  r 4 cells + @ >str ;

\ The rank uniqueItems sorts a scalar's kind by.
: KIND-RANK ( JSON:value -- n ) {: v :}
   v JSON:NULL? if 0 exit then
   v JSON:BOOL? if v JSON:>BOOL if 2 else 1 then exit then
   v JSON:STRING? if STRING-RANK exit then
   NUMBER-RANK ;

\ The string's decoded text after the decoded texts element r's table holds.
: DECODE-ELEMENT ( JSON:value ^n ^table -- ) {: e r:^ tb:^ :}
   tb TABLE-USED @ {: at:n :}
   tb TABLE-DECODED @ at + {: dst:^ :}
   dst e [: PUT ;] JSON:WITH-STRING dst - {: du:n :}
   at r 3 cells + !  du r 4 cells + !
   at du + tb TABLE-USED ! ;

\ The element e as entry idx.
: RECORD ( ^table n JSON:value -- ^table n ) {: tb:^ idx:n e :}
   idx tb ELEMENT {: r:^ :}
   e KIND-RANK r !
   e JSON:TEXT$ {: t:str :}
   t STR:DATA tb TABLE-TEXT @ - r 1 cells + !
   t STR:LEN r 2 cells + !
   e JSON:STRING? if e r tb DECODE-ELEMENT then
   tb idx 1+ ;

: INT-ORDER ( n n -- n )
   2dup < if 2drop -1 exit then
   > if 1 else 0 then ;

: BYTE-ORDER ( str str -- n ) {: a:str b:str :}
   a b STR:< if -1 exit then
   b a STR:< if 1 else 0 then ;

\ -1, 0 or 1 as element i's value is below, equal to or above element j's.
\ NUMBER-COMPARE answers some: ORDERABLE? has rejected what it cannot order.
: VALUE-ORDER ( n n ^table -- n ) {: i:n j:n tb:^ :}
   i tb RANK {: r:n :}
   j tb RANK {: s:n :}
   r s <> if r s INT-ORDER exit then
   r NUMBER-RANK = if
      i tb ELEMENT$ j tb ELEMENT$ JSON:NUMBER-COMPARE MATCH option
         none OF 0 ENDOF
         some OF ENDOF
      ;MATCH exit
   then
   r STRING-RANK = if i tb DECODED$ j tb DECODED$ BYTE-ORDER exit then
   0 ;

\ By value, then by index.
: BEFORE? ( n n ^table -- bool ) {: i:n j:n tb:^ :}
   i j tb VALUE-ORDER {: o:n :}
   o 0<> if o 0< exit then
   i j < ;

: HUGE? ( n ^table -- bool ) {: idx:n tb:^ :}
   idx tb RANK NUMBER-RANK <> if false exit then
   idx tb ELEMENT$ dup JSON:NUMBER-COMPARE MATCH option
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH ;

\ Element idx rejected at a place pushed for it against items and popped.
: HUGE-AT ( n ^table ^node ^place -- ) {: idx:n tb:^ items:^ pl:^ :}
   items pl PLACE-LANE @ OPEN-PLACE {: kid:^ :}
   idx kid PLACE-INDEX !  idx tb ELEMENT$ kid PLACE-TEXT !
   kid HUGE  kid POP-PLACE ;

\ The first number NUMBER-COMPARE cannot order, if any, rejected at its
\ place.
: ORDERABLE? ( n ^table ^node ^place -- bool )
   {: k:n tb:^ items:^ pl:^ :}
   k 0 ?do
      i tb HUGE? if i tb items pl HUGE-AT unloop false exit then
   loop true ;

\ Whether the elements at positions p - 1 and p of order are equal and
\ the first of them starts its run.
: RUN-START? ( ^n n ^table -- bool ) {: order:^ p:n tb:^ :}
   order p 1- SORT:FX@ {: a:n :}
   a order p SORT:FX@ tb VALUE-ORDER 0<> if false exit then
   p 1 = if true exit then
   order p 2 - SORT:FX@ a tb VALUE-ORDER 0<> ;

\ The pair (bi, bj) or (a, b), whichever's second index is less; bj is -1
\ for no pair.
: LESSER ( n n n n -- n n ) {: bi:n bj:n a:n b:n :}
   bj 0< b bj < or if a b else bi bj then ;

\ Of each run of equal elements in order, its first two indexes: the pair
\ whose second is least, -1 -1 when no two are equal.
: REPEATED ( ^n n ^table -- n n ) {: order:^ k:n tb:^ :}
   -1 -1  k 1 ?do
      order i tb RUN-START? if
         order i 1- SORT:FX@ order i SORT:FX@ LESSER
      then
   loop ;

: DUPLICATE ( n n ^table ^place -- ) {: a:n b:n tb:^ pl:^ :}
   pl EXPECTED  s" items that differ, found " pl ADD
   b tb ELEMENT$ pl QUOTE
   s"  at " pl ADD  a pl SAY-INDEX  s"  and " pl ADD  b pl SAY-INDEX
   s" remove one of the two" pl FIX ;

\ uniqueItems over the k recorded elements: sorted by kind, value and
\ index, equal elements are neighbours.
: DISTINCT? ( n ^table ^node ^place -- bool )
   {: k:n tb:^ items:^ pl:^ :}
   k tb items pl ORDERABLE? 0= if false exit then
   pl PLACE-WALK @ WALK-SCRATCH @ k cells 1 max ARENA:ALLOC drop
   CELL-VIEW {: order:^ :}
   k 0 ?do i order i cells + ! loop
   order k [: tb BEFORE? ;] SORT:SORT!
   order k tb REPEATED {: a:n b:n :}
   b 0< if true exit then
   a b tb pl DUPLICATE false ;

\ Each element of the array recorded; items took them all, so they are
\ scalars.
: UNIQUE? ( ^node ^place -- bool ) {: items:^ pl:^ :}
   pl PLACE-COUNT @ {: k:n :}
   pl TEXT$ k pl NEW-TABLE {: tb:^ :}
   tb 0 pl PLACE-VALUE @ [: RECORD ;] JSON:EACH drop drop
   k tb items pl DISTINCT? ;

\ k elements break the count lim, a most when most: the text after the path.
: COUNT-SAYS ( n n bool ^place -- ) {: lim:n k:n most:bool pl:^ :}
   s" : expected " pl ADD
   most if s" at most " else s" at least " then pl ADD
   lim s"  item" pl COUNTED
   s" , found " pl ADD  k s"  item" pl COUNTED
   most if s" remove an item" else s" add an item" then pl FIX ;

\ The bound lim k elements break, a most when most; bad when they break one.
: BROKEN-BOUND ( n ^node -- n bool bool ) {: k:n nd:^ :}
   nd NODE-MIN-ITEMS @ {: least:n :}  nd NODE-MAX-ITEMS @ {: most:n :}
   k least < if least false true exit then
   most 0 >= k most > and if most true true exit then
   0 false false ;

: COUNT-OK? ( n ^node ^place -- bool ) {: k:n nd:^ pl:^ :}
   k nd BROKEN-BOUND {: lim:n most:bool bad:bool :}
   bad if pl PATH  lim k most pl COUNT-SAYS then  bad 0= ;

\ At the `]`: the count, then uniqueItems.
: ARRAY-END ( ^place -- bool ) {: pl:^ :}
   pl PLACE-NODE @ {: nd:^ :}
   pl PLACE-COUNT @ nd pl COUNT-OK? 0= if false exit then
   nd NODE-UNIQUE @ 0= if true exit then
   nd NODE-ITEMS @ MATCH nullable
      none OF true ENDOF
      some OF pl UNIQUE? ENDOF
   ;MATCH ;

: PUSH-ELEMENT ( ^node ^place -- ) {: items:^ pl:^ :}
   JUDGING-ELEMENT pl PLACE-PHASE !
   items pl PLACE-LANE @ OPEN-PLACE {: kid:^ :}
   pl PLACE-COUNT @ kid PLACE-INDEX ! ;

\ The next element is pushed against items, or read past and counted.
: START-ELEMENT ( ^place -- ) {: pl:^ :}
   pl PLACE-NODE @ NODE-ITEMS @ MATCH nullable
      none OF JUDGING-PASS pl PLACE-PHASE ! ENDOF
      some OF pl PUSH-ELEMENT ENDOF
   ;MATCH ;

\ A failing element fails its array.
: ELEMENT-DONE ( ^place -- ) {: pl:^ :}
   1 pl PLACE-COUNT +!
   pl DECIDED if JUDGING-ELEMENTS pl PLACE-PHASE ! exit then
   pl FAIL ;

\ At the `]` of an array an element failed: a broken count's text replaces
\ the element's after the array's path, which the element's began with.
: RECOUNT ( ^place -- ) {: pl:^ :}
   pl PLACE-COUNT @ {: k:n :}
   k pl PLACE-NODE @ BROKEN-BOUND {: lim:n most:bool bad:bool :}
   bad if pl PLACE-PATH-END @ pl BACK  lim k most pl COUNT-SAYS then ;

\ ---- digits ----------------------------------------------------------------

\ A whole number the node types integer or number, written other than as
\ its digits, noted on the place's lane.
: TAKE-NOTE ( JSON:value n ^node ^place -- ) {: v bits:n nd:^ pl:^ :}
   bits INTEGER-BIT and 0= if exit then
   nd NODE-TYPES @ INTEGER-BIT NUMBER-BIT or and {: t:n :}
   t 0= if exit then
   v JSON:>N {: k:n :}  v JSON:TEXT$ {: sent:str :}
   sent k FMT:INT$ STR:= if exit then
   pl PLACE-WALK @ WALK-SCRATCH @ NOTES-NEW {: r:^ :}
   sent r NOTE-TEXT !  k r NOTE-WHOLE !
   t INTEGER-BIT = r NOTE-INTEGER !
   pl PLACE-LANE @ {: ln:^ :}
   ln LANE-NOTES @ r NOTE-NEXT !  r NULLABLE:SOME ln LANE-NOTES ! ;

\ merge: lists a and b, each the latest number first, joined into one after
\ the tail, its last note. Under meet a number only one list notes is
\ dropped when it is integer: meet keeps integer what each list does.
STRUCTURE merge DERIVE addr
   FIELD tail ^note
   FIELD a nullable<note>
   FIELD b nullable<note>
   FIELD meet bool
;STRUCTURE

ARENA MERGES merge

: LINK-TAIL ( ^note ^merge -- ) {: r:^ m:^ :}
   r NULLABLE:SOME m MERGE-TAIL @ NOTE-NEXT !  r m MERGE-TAIL ! ;

: SWAP-LISTS ( ^merge -- ) {: m:^ :}
   m MERGE-A @  m MERGE-B @  m MERGE-A !  m MERGE-B ! ;

\ b's head r, a number a does not note, taken.
: TAKE-B ( ^note ^merge -- ) {: r:^ m:^ :}
   r NOTE-NEXT @ m MERGE-B !
   m MERGE-MEET @ r NOTE-INTEGER @ and if exit then
   r m LINK-TAIL ;

\ a's head r and b's q, one number: integer when both are.
: TAKE-BOTH ( ^note ^note ^merge -- ) {: r:^ q:^ m:^ :}
   r NOTE-NEXT @ m MERGE-A !  q NOTE-NEXT @ m MERGE-B !
   r NOTE-INTEGER @ q NOTE-INTEGER @ and r NOTE-INTEGER !
   r m LINK-TAIL ;

\ a's head r and b's q: the later number taken, or both as one.
: TAKE-LATER ( ^note ^note ^merge -- ) {: r:^ q:^ m:^ :}
   r NOTE-TEXT @ STR:DATA  q NOTE-TEXT @ STR:DATA - {: d:n :}
   d 0= if r q m TAKE-BOTH exit then
   d 0 > if m SWAP-LISTS r m TAKE-B exit then
   q m TAKE-B ;

\ With a done, b linked whole, or taken note by note under meet; false
\ once the merge is done.
: B-ALONE ( ^merge -- bool ) {: m:^ :}
   m MERGE-B @ {: rest :}
   m MERGE-TAIL @ {: tail:^ :}
   m MERGE-MEET @ 0= if rest tail NOTE-NEXT ! false exit then
   rest MATCH nullable
      none OF NULLABLE:NONE tail NOTE-NEXT ! false ENDOF
      some OF m TAKE-B true ENDOF
   ;MATCH ;

: MERGE-STEP ( ^merge -- bool ) {: m:^ :}
   m MERGE-A @ MATCH nullable
      none OF m B-ALONE ENDOF
      some OF {: r:^ :}
         m MERGE-B @ MATCH nullable
            none OF m SWAP-LISTS m B-ALONE ENDOF
            some OF r swap m TAKE-LATER true ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Lists a and b merged, s the scratch arena.
: MERGE ( nullable<note> nullable<note> bool ^ARENA:arena -- nullable<note> )
   {: a b meet:bool s:^ :}
   s NOTES-NEW {: head:^ :}  s MERGES-NEW {: m:^ :}
   head m MERGE-TAIL !  a m MERGE-A !  b m MERGE-B !
   meet m MERGE-MEET !
   begin m MERGE-STEP 0= until
   head NOTE-NEXT @ ;

\ Lane nx's notes met with acc when it passed, started once acc holds a
\ passing lane's; the next lane and true, or false after the last.
: MEET-NEXT ( nullable<note> bool nullable<lane> ^ARENA:arena
   -- nullable<note> bool nullable<lane> bool )
   {: acc started:bool nx s:^ :}
   nx MATCH nullable
      none OF acc started nx false ENDOF
      some OF {: ln:^ :}
         ln LANE-NOTES @ {: own :}  ln LANE-SIBLING @ {: up :}
         ln LANE-VERDICT @ 0= if acc started up true exit then
         NULLABLE:NONE ln LANE-NOTES !
         started if acc own true s MERGE else own then  true up true
      ENDOF
   ;MATCH ;

\ The notes of the lanes from ln on that passed, met.
: MET ( ^lane ^ARENA:arena -- nullable<note> ) {: ln:^ s:^ :}
   NULLABLE:NONE false ln NULLABLE:SOME
   begin s MEET-NEXT 0= until drop drop ;

\ The passing lanes' notes from nx on joined to the place's lane's.
: JOIN-LANES ( nullable<lane> ^place -- ) {: nx pl:^ :}
   nx MATCH nullable
      none OF ENDOF
      some OF {: ln:^ :}
         pl PLACE-LANE @ {: own:^ :}
         pl PLACE-WALK @ WALK-SCRATCH @ {: s:^ :}
         own LANE-NOTES @  ln s MET  false s MERGE  own LANE-NOTES !
      ENDOF
   ;MATCH ;

\ The place passes, its alternatives' notes on its lane.
: PASS ( ^place -- ) {: pl:^ :}
   pl PLACE-ANY-OF @ pl JOIN-LANES  pl PLACE-ONE-OF @ pl JOIN-LANES
   true pl DECIDE ;

\ ---- anyOf and oneOf --------------------------------------------------------

: ANY-OF$ ( -- str ) s" one schema of `anyOf` takes" ;
: ONE-OF$ ( -- str ) s" exactly one schema of `oneOf` takes" ;

\ `P: expected a value s, found `v``.
: CHOICE-HEAD ( str ^place -- ) {: s:str pl:^ :}
   pl EXPECTED  s" a value " pl ADD  s pl ADD  pl FOUND ;

\ A lane rooted at the place's value, judging it against the alternative.
: ALTERNATIVE ( ^branch ^place -- ^lane ) {: br:^ pl:^ :}
   pl PLACE-WALK @ SPARE-LANE {: ln:^ :}
   br BRANCH-NODE @ ln OPEN-PLACE drop  ln ;

\ The lane up's sibling a lane for the alternative nx, if any: that lane,
\ the branch after nx and true; else up, nx and false.
: SIBLING ( ^lane nullable<branch> ^place -- ^lane nullable<branch> bool )
   {: up:^ nx pl:^ :}
   nx MATCH nullable
      none OF up nx false ENDOF
      some OF {: br:^ :}
         br pl ALTERNATIVE {: ln:^ :}
         ln NULLABLE:SOME up LANE-SIBLING !
         ln br BRANCH-NEXT @ true
      ENDOF
   ;MATCH ;

\ A lane for each alternative from br on, chained by sibling.
: CHAIN ( ^branch ^place -- ^lane ) {: br:^ pl:^ :}
   br pl ALTERNATIVE {: head:^ :}
   head br BRANCH-NEXT @ begin pl SIBLING 0= until 2drop head ;

: ALTERNATIVES ( nullable<branch> ^place -- nullable<lane> ) {: br pl:^ :}
   br MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF pl CHAIN NULLABLE:SOME ENDOF
   ;MATCH ;

\ At the value's first event, once its type holds: the lanes of its
\ anyOf's and oneOf's alternatives, which take the event next.
: OPEN-LANES ( ^place -- ) {: pl:^ :}
   pl PLACE-NODE @ {: nd:^ :}
   nd NODE-ANY-OF @ pl ALTERNATIVES pl PLACE-ANY-OF !
   nd NODE-ONE-OF @ pl ALTERNATIVES pl PLACE-ONE-OF ! ;

\ k counted on when the lane nx passes; the next lane and true, or false
\ after the last.
: PASS-STEP ( n nullable<lane> -- n nullable<lane> bool ) {: k:n nx :}
   nx MATCH nullable
      none OF k nx false ENDOF
      some OF {: ln:^ :}
         ln LANE-VERDICT @ if k 1+ else k then  ln LANE-SIBLING @ true
      ENDOF
   ;MATCH ;

\ The lanes from ln on whose verdict is true.
: PASSING ( ^lane -- n )
   0 swap NULLABLE:SOME begin PASS-STEP 0= until drop ;

\ `[k]` on a line of its own, then lane k's violation.
: SAY-ALTERNATIVE ( ^lane n ^place -- ) {: ln:^ k:n pl:^ :}
   s\" \n  " pl ADD  k pl SAY-INDEX  ln pl ADD-LANE ;

\ Lane nx's violation as alternative k; the next lane, k + 1 and true, or
\ false after the last.
: SAY-NEXT ( nullable<lane> n ^place -- nullable<lane> n bool )
   {: nx k:n pl:^ :}
   nx MATCH nullable
      none OF nx k false ENDOF
      some OF {: ln:^ :}
         ln k pl SAY-ALTERNATIVE  ln LANE-SIBLING @ k 1+ true
      ENDOF
   ;MATCH ;

\ Each lane's from ln on, all of which failed.
: SAY-ALTERNATIVES ( ^lane ^place -- ) {: ln:^ pl:^ :}
   s" meet one of them:" pl FIX
   ln NULLABLE:SOME 0 begin pl SAY-NEXT 0= until 2drop ;

\ The anyOf's lanes, from ln on, all failing fails the place.
: ANY-OF-LANES ( ^lane ^place -- ) {: ln:^ pl:^ :}
   ln PASSING 0<> if JUDGING-ONE-OF pl PLACE-PHASE ! exit then
   ANY-OF$ pl CHOICE-HEAD  ln pl SAY-ALTERNATIVES  false pl DECIDE ;

: ANY-OF-STEP ( ^place -- ) {: pl:^ :}
   pl PLACE-ANY-OF @ MATCH nullable
      none OF JUDGING-ONE-OF pl PLACE-PHASE ! ENDOF
      some OF pl ANY-OF-LANES ENDOF
   ;MATCH ;

\ `[i]` for lane i when it passes, then `, ` or ` and ` when more pass
\ after it, r passing from lane i on; the next lane, its index and r.
: SAY-LANE ( ^lane n n ^place -- nullable<lane> n n )
   {: ln:^ idx:n r:n pl:^ :}
   ln LANE-SIBLING @  idx 1+
   ln LANE-VERDICT @ 0= if r exit then
   idx pl SAY-INDEX  r 1- {: left:n :}
   left 1 = if s"  and " pl ADD then
   left 1 > if s" , " pl ADD then  left ;

\ SAY-LANE of lane nx; none passes after the last.
: SAY-PASS ( nullable<lane> n n ^place -- nullable<lane> n n )
   {: nx idx:n r:n pl:^ :}
   nx MATCH nullable
      none OF nx idx 0 ENDOF
      some OF idx r pl SAY-LANE ENDOF
   ;MATCH ;

\ The indexes of the lanes from ln on that pass: `[0], [1] and [2]`.
: SAY-PASSES ( ^lane ^place -- ) {: ln:^ pl:^ :}
   ln NULLABLE:SOME 0 ln PASSING begin dup 0<> while pl SAY-PASS repeat
   drop 2drop ;

: AMBIGUOUS ( ^lane ^place -- ) {: ln:^ pl:^ :}
   ONE-OF$ pl CHOICE-HEAD
   s" , which schemas " pl ADD  ln pl SAY-PASSES  s"  take" pl ADD
   s" send a value only one of them takes" pl FIX ;

\ Exactly one of the oneOf's lanes, from ln on, passing passes the place;
\ none lists their violations, more names them.
: ONE-OF-LANES ( ^lane ^place -- ) {: ln:^ pl:^ :}
   ln PASSING {: k:n :}
   k 1 = if pl PASS exit then
   k 0= if ONE-OF$ pl CHOICE-HEAD  ln pl SAY-ALTERNATIVES
   else ln pl AMBIGUOUS then
   false pl DECIDE ;

: ONE-OF-STEP ( ^place -- ) {: pl:^ :}
   pl PLACE-ONE-OF @ MATCH nullable
      none OF pl PASS ENDOF
      some OF pl ONE-OF-LANES ENDOF
   ;MATCH ;

\ ---- judging ---------------------------------------------------------------

\ A number's bounds, or a string's lengths, pattern and date.
: KIND-OK? ( n ^node ^place -- bool ) {: bits:n nd:^ pl:^ :}
   bits NUMBER-BIT and 0<> if nd pl NUMBER-OK? exit then
   bits STRING-BIT = if nd pl STRING-OK? exit then
   true ;

\ A scalar's type, enum, then its kind's rules; then its note.
: SCALAR-STEP ( JSON:value ^place -- ) {: v pl:^ :}
   pl PLACE-NODE @ {: nd:^ :}
   v pl KEEP  v SCALAR-TYPES {: bits:n :}  bits pl PLACE-KIND !
   bits nd TYPED? 0= if nd pl WRONG-TYPE false pl DECIDE exit then
   nd pl ENUM-OK? 0= if false pl DECIDE exit then
   bits nd pl KIND-OK? 0= if false pl DECIDE exit then
   v bits nd pl TAKE-NOTE
   pl OPEN-LANES  JUDGING-ANY-OF pl PLACE-PHASE ! ;

\ A container's `{` or `[`: a type the node does not name is written at
\ the close, where the container's text is whole.
: OPENED ( n ^place -- ) {: bits:n pl:^ :}
   bits pl PLACE-KIND !
   bits pl PLACE-NODE @ TYPED? 0= if
      JUDGING-MISTYPED pl PLACE-PHASE ! exit
   then
   pl OPEN-LANES
   bits OBJECT-BIT = if pl OPEN-OBJECT exit then
   JUDGING-ELEMENTS pl PLACE-PHASE ! ;

\ A container's close, ok when its members' or elements' rules held: enum,
\ then anyOf and oneOf.
: FINISH ( bool ^place -- ) {: ok:bool pl:^ :}
   pl PLACE-NODE @ pl ENUM-OK? 0= if false pl DECIDE exit then
   ok 0= if false pl DECIDE exit then
   JUDGING-ANY-OF pl PLACE-PHASE ! ;

\ An event in what the place reads past: 1 when a value at depth 0 ends, 2
\ at the place's own close, whose value is kept, else 0.
: INNER ( JSON:event ^place -- n ) {: e pl:^ :}
   pl PLACE-DEPTH {: d:^ :}
   e MATCH JSON:event
      open-object OF 1 d +! 0 ENDOF
      open-array OF 1 d +! 0 ENDOF
      name OF DROP-VALUE 0 ENDOF
      scalar OF DROP-VALUE d @ 0= if 1 else 0 then ENDOF
      close OF
         d @ 0= if pl KEEP 2 else
            DROP-VALUE -1 d +!  d @ 0= if 1 else 0 then
         then
      ENDOF
   ;MATCH ;

\ A value's first event opens it or is a scalar, and an object gives a
\ member's name or its close; the walk gives no other event there.
: VALUE-EVENT ( JSON:event ^place -- ) {: e pl:^ :}
   e MATCH JSON:event
      open-object OF OBJECT-BIT pl OPENED ENDOF
      open-array OF ARRAY-BIT pl OPENED ENDOF
      name OF DROP-VALUE ENDOF
      scalar OF pl SCALAR-STEP ENDOF
      close OF DROP-VALUE ENDOF
   ;MATCH ;

: MEMBERS-EVENT ( JSON:event ^place -- ) {: e pl:^ :}
   e MATCH JSON:event
      open-object OF ENDOF
      open-array OF ENDOF
      name OF pl KEY-STEP ENDOF
      scalar OF DROP-VALUE ENDOF
      close OF pl KEEP  pl OBJECT-END pl FINISH ENDOF
   ;MATCH ;

\ True when the place takes the event; an element's first event is left
\ for the place pushed for it, or for the pass over it.
: ELEMENTS-EVENT ( JSON:event ^place -- bool ) {: e pl:^ :}
   e MATCH JSON:event
      open-object OF false ENDOF
      open-array OF false ENDOF
      name OF DROP-VALUE true ENDOF
      scalar OF DROP-VALUE false ENDOF
      close OF pl KEEP  pl ARRAY-END pl FINISH  true ENDOF
   ;MATCH
   dup if exit then  pl START-ELEMENT ;

\ A member's or element's value no schema judges, counted at its end.
: PASS-EVENT ( JSON:event ^place -- ) {: e pl:^ :}
   e pl INNER 1 <> if exit then
   1 pl PLACE-COUNT +!
   pl PLACE-KIND @ OBJECT-BIT = if JUDGING-MEMBERS else JUDGING-ELEMENTS then
   pl PLACE-PHASE ! ;

\ After a violation each value at depth 0 is counted, for an array's
\ count at its close.
: SKIP-EVENT ( JSON:event ^place -- ) {: e pl:^ :}
   e pl INNER {: r:n :}
   r 1 = if 1 pl PLACE-COUNT +! exit then
   r 2 <> if exit then
   pl PLACE-KIND @ ARRAY-BIT = if pl RECOUNT then
   false pl FINISH ;

: MISTYPED-EVENT ( JSON:event ^place -- ) {: e pl:^ :}
   e pl INNER 2 <> if exit then
   pl PLACE-NODE @ pl WRONG-TYPE  false pl DECIDE ;

\ True when the place takes the event; a place that waits for none never
\ meets one.
: TAKE ( JSON:event ^place -- bool ) {: e pl:^ :}
   pl PLACE-PHASE @ MATCH judging
      value OF e pl VALUE-EVENT true ENDOF
      members OF e pl MEMBERS-EVENT true ENDOF
      member OF true ENDOF
      elements OF e pl ELEMENTS-EVENT ENDOF
      element OF true ENDOF
      pass OF e pl PASS-EVENT true ENDOF
      skip OF e pl SKIP-EVENT true ENDOF
      mistyped OF e pl MISTYPED-EVENT true ENDOF
      any-of OF true ENDOF
      one-of OF true ENDOF
      close OF true ENDOF
   ;MATCH ;

\ Steps the place, its lane's top; false when it waits for an event.
: JUDGE-STEP ( ^place -- bool ) {: pl:^ :}
   pl PLACE-PHASE @ MATCH judging
      value OF false ENDOF
      members OF false ENDOF
      member OF pl MEMBER-DONE true ENDOF
      elements OF false ENDOF
      element OF pl ELEMENT-DONE true ENDOF
      pass OF false ENDOF
      skip OF false ENDOF
      mistyped OF false ENDOF
      any-of OF pl ANY-OF-STEP true ENDOF
      one-of OF pl ONE-OF-STEP true ENDOF
      close OF pl POP-PLACE true ENDOF
   ;MATCH ;

\ Steps the lane's places until one waits for an event or the last pops.
: SETTLE ( ^lane -- ) {: ln:^ :}
   begin
      ln LANE-TOP @ MATCH nullable
         none OF false ENDOF
         some OF JUDGE-STEP ENDOF
      ;MATCH
   0= until ;

\ The event taken by the lane's top place or the place it pushes for it.
: HAND ( JSON:event ^lane -- ) {: e ln:^ :}
   begin
      ln LANE-TOP @ MATCH nullable
         none OF true ENDOF
         some OF {: pl:^ :} e pl TAKE ENDOF
      ;MATCH
   until ;

\ The event handed to lane nx; the next lane and true, or false after the
\ last.
: HAND-NEXT ( nullable<lane> JSON:event -- nullable<lane> bool ) {: nx e :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: ln:^ :} e ln HAND  ln LANE-NEXT @ true ENDOF
   ;MATCH ;

\ Lane nx settled; the lane before it and true, or false before the first.
: SETTLE-PREV ( nullable<lane> -- nullable<lane> bool )
   dup MATCH nullable
      none OF false ENDOF
      some OF nip dup SETTLE  LANE-PREV @ true ENDOF
   ;MATCH ;

\ Each live lane takes the event, first to last, a lane opened at it too;
\ then each steps, last to first, a place's lanes before the place.
: FEED ( ^walk JSON:event -- ^walk bool ) {: w:^ e :}
   w WALK-LANES @ begin e HAND-NEXT 0= until drop
   w WALK-LAST @ begin SETTLE-PREV 0= until drop
   w true ;

\ Piece nx's text appended to the vector; the next piece and true, or
\ false after the last.
: APPEND-NEXT ( nullable<piece> ^VEC:vector<u8> -- nullable<piece> bool )
   {: nx v:^ :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: p:^ :}
         p PIECE-TEXT @ VEC:BYTES v VEC:APPEND  p PIECE-NEXT @ true
      ENDOF
   ;MATCH ;

\ The pieces after the lane's first appended to it.
: FLATTEN ( ^lane -- ) {: ln:^ :}
   ln LANE-FIRST @ {: p:^ :}
   p PIECE-NEXT @ begin p PIECE-TEXT @ APPEND-NEXT 0= until drop ;

\ Note nx first of the notes done, its next and true, or false after the
\ last.
: REVERSE-STEP ( nullable<note> nullable<note>
   -- nullable<note> nullable<note> bool )
   {: done nx :}
   nx MATCH nullable
      none OF done nx false ENDOF
      some OF {: r:^ :}
         r NOTE-NEXT @ {: up :}
         done r NOTE-NEXT !  r NULLABLE:SOME up true
      ENDOF
   ;MATCH ;

\ The notes the other way round: the earliest number first.
: REVERSED ( nullable<note> -- nullable<note> )
   NULLABLE:NONE swap begin REVERSE-STEP 0= until drop ;

\ The bytes from p to q appended.
: BETWEEN ( ^u8 ^u8 ^VEC:vector<u8> -- ) {: p:^ q:^ buf:^ :}
   p  q p -  >str buf VEC:APPEND ;

\ From p, the text up to note nx's number and, when integer, its digits;
\ where the text goes on, the next note and true, or false after the last.
: WRITE-NEXT ( ^u8 nullable<note> ^VEC:vector<u8>
   -- ^u8 nullable<note> bool )
   {: p:^ nx buf:^ :}
   nx MATCH nullable
      none OF p nx false ENDOF
      some OF {: r:^ :}
         r NOTE-NEXT @ {: up :}  r NOTE-TEXT @ {: t:str :}
         r NOTE-INTEGER @ 0= if p up true exit then
         p t STR:DATA buf BETWEEN
         r NOTE-WHOLE @ FMT:INT$ buf VEC:APPEND
         t STR:DATA t STR:LEN +  up true
      ENDOF
   ;MATCH ;

\ The first note from nx on noted integer, or none when no note is, and
\ false; else the note after nx and true.
: INTEGER-STEP ( nullable<note> -- nullable<note> bool ) {: nx :}
   nx MATCH nullable
      none OF nx false ENDOF
      some OF {: r:^ :}
         r NOTE-INTEGER @ if nx false exit then
         r NOTE-NEXT @ true
      ENDOF
   ;MATCH ;

\ The value's text appended, each number noted integer as its digits; nothing
\ when no number is noted integer, the value's own text then being that text.
: WRITE ( JSON:value nullable<note> ^VEC:vector<u8> -- ) {: v nx buf:^ :}
   nx begin INTEGER-STEP 0= until NULLABLE:SOME? 0= if exit then
   v JSON:TEXT$ {: t:str :}
   t STR:DATA nx REVERSED begin buf WRITE-NEXT 0= until drop {: p:^ :}
   p  t STR:DATA t STR:LEN +  buf BETWEEN ;

\ s is the scratch arena; admit appends the text ADMIT gives when it differs
\ from the value's.
: WALK-ROOT ( JSON:value schema ^VEC:vector<u8> bool ^ARENA:arena -- bool )
   {: v sc buf:^ admit:bool s:^ :}
   s WALKS-NEW {: w:^ :}
   s w WALK-SCRATCH !
   buf w NEW-LANE {: ln:^ :}
   sc SCHEMA-UNMAKE ln OPEN-PLACE drop
   w v [: FEED ;] JSON:WALK drop
   ln FLATTEN  ln LANE-VERDICT @ {: ok:bool :}
   ok admit and if v ln LANE-NOTES @ buf WRITE then  ok ;

: JUDGE ( JSON:value schema ^VEC:vector<u8> bool -- bool )
   {: v sc buf:^ admit:bool :}
   buf VEC:COUNT {: at:n :}
   false [: drop v sc buf admit [: WALK-ROOT ;] ARENA:WITH ;] catch
   {: ok code:n :}
   code 0= if ok exit then
   buf at VEC:RESIZE-N  code throw ;

: BUILT ( JSON:value ^ARENA:arena bool -- schema )
   {: v a:^ asserts:bool :}
   v asserts a [: READ-ROOT ;] ARENA:WITH ;

public

: COMPILE ( JSON:value ^ARENA:arena -- schema ) false BUILT ;

: COMPILE-ASSERTING ( JSON:value ^ARENA:arena -- schema ) true BUILT ;

: VALID? ( JSON:value schema ^VEC:vector<u8> -- bool ) false JUDGE ;

\ The text answered is the value's own when no number in it is rewritten, the
\ vector left as it was, and lives as long as the value's text; else it is
\ appended to the vector and lives until the vector changes. A value's text
\ is never empty, so the vector grew exactly when the text was appended.
: ADMIT ( JSON:value schema ^VEC:vector<u8> -- str bool ) {: v sc buf:^ :}
   buf VEC:COUNT {: at:n :}
   v sc buf true JUDGE 0= if s" " false exit then
   buf VEC:COUNT at = if v JSON:TEXT$ true exit then
   buf VEC:BYTES at  buf VEC:COUNT at -  STR:SLICE true ;

;package
