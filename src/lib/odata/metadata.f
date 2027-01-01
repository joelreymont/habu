\ metadata.f - METADATA, METADATA-INPUT and the model's accessors; part of
\ package ODATA (src/lib/odata.f), which states the contract. The two differ
\ in the XML reader they open; one pass of phases then reads either's events:
\ an element it does not read is skipped whole, counting the open elements,
\ and reading resumes in the phase it left. The pass reads the document's bytes
\ beside the events through `window`, METADATA's text or what the fill has
\ given from about the last event on. A record keeps its element's offset, and
\ `lines` each line that holds a kept offset, for PLACE: lines are counted in
\ the window, a DOCTYPE's among them, which gives no event, and only before a
\ fill's bytes leave it or for a rejection.
\ While METADATA reads, every name it looks up or checks for a duplicate is
\ found in one MAP of keys, each the name's kind as one byte and what makes
\ the name unique (a record's address, a namespace, the name). Where several
\ records answer one key, the map holds a binding's first two, and a term's
\ copy with the least offset seen on one target: a target's annotations are in
\ no order, so each repeat makes the later of it and the held copy a candidate,
\ and the least candidate, where some term's count first reaches two, is
\ rejected. A set's restriction records of one term and navigation combine so
\ per member, a record's own repeat a candidate too. One walk of the base
\ types, depth first without a stack, numbers the types from 1 and gives each
\ type the last number of the types under it: U is T or a base type of T
\ exactly when U's rank <= T's rank <= U's rank-end. A member is redeclared
\ when a type the walk is in already holds its name. The model's index lists
\ each name's members in their owners' rank order, so T's member of a name is
\ the last whose owner's rank is at most T's, when T's rank is within that
\ owner's.
\ A set's navigation leads where the model's `targets` map says, under the
\ set and the navigation (V4) or its from end (V2), when the navigation's
\ owner is the set's type or a base of it.
\ A type or set declared again in its Schema or container is read as the
\ first when it contradicts nothing: each attribute the reader keeps has the
\ first's text, a type's or set's annotation attributes agree with the
\ first's of their names or join them, and its content has the first's bytes:
\ their SHA-256, taken as they pass, is all that is kept of a first's. An
\ XML fault inside a repeat's content is thrown only where the content goes on
\ as the first's does to its end tag; elsewhere the repeat differs.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/arena.f
require src/lib/fmt.f
require src/lib/reason.f
require src/core/rejection.f
require src/lib/xml.f
require src/lib/map.f
require src/lib/adt/option.f
require src/lib/adt/nullable.f
require src/lib/sort.f
require src/lib/vector.f
require src/lib/map-core.f
require src/lib/xml/scalar.f
require src/lib/xml/source.f
require src/lib/xml/read.f
require src/lib/xml/state.f
require src/lib/span.f

package ODATA
public

-9930 s" a $metadata document the library rejects: correct it where its reason text says"
   ERROR:CODE E-METADATA
-9931 s" a response body the library rejects: correct it where its reason text says"
   ERROR:CODE E-RESPONSE
-9932 s" a key value that does not fit its property's type: correct it as its reason text says"
   ERROR:CODE E-KEY
-9933 s" a $filter the library cannot read: correct it as its reason text says"
   ERROR:CODE E-FILTER
-9934 s" a request body the library cannot write: correct it as its reason text says"
   ERROR:CODE E-BODY

private
-9930 constant E-FIRST
-9939 constant E-LAST

ENUM version v2 v4 ;ENUM

\ An annotation's namespace and name, and its value's text.
STRUCTURE annotation DERIVE addr
   FIELD namespace str
   FIELD name str
   FIELD text str
   FIELD offset n
   FIELD next nullable<annotation>
;STRUCTURE

STRUCTURE path DERIVE addr
   FIELD text str
   FIELD next nullable<path>
;STRUCTURE

\ The capability a V4 Capabilities restriction term restricts: $filter's,
\ $orderby's, a read's, an update's or a create's.
ENUM capability DERIVE eq filter sort read update insert ;ENUM

\ The member of a restriction a PropertyValue fills.
ENUM member allowed required excluded required-paths ;ENUM

\ A V4 Capabilities restriction term, its namespace an alias resolved when
\ read; an `-at` is a PropertyValue's offset, 0 for none: none starts at 0.
\ `navigation` is the NavigationProperty of the NavigationRestrictions entry
\ an InsertRestrictions is read in, empty for a set's own term; `kept`
\ chains a set's `inserts`.
STRUCTURE restriction DERIVE addr
   FIELD capability capability
   FIELD namespace str
   FIELD allowed bool
   FIELD paths nullable<path>
   FIELD required bool
   FIELD required-paths nullable<path>
   FIELD allowed-at n
   FIELD paths-at n
   FIELD required-at n
   FIELD required-paths-at n
   FIELD twice-at n     \ the first PropertyValue giving a member again
   FIELD twice member   \ the member it gives
   FIELD navigation str
   FIELD kept nullable<restriction>
   FIELD next nullable<restriction>
;STRUCTURE

\ A V2 Association End: many when its Multiplicity is `*`.
STRUCTURE association-end DERIVE addr
   FIELD role str
   FIELD type str
   FIELD many bool
   FIELD offset n
   FIELD next nullable<association-end>
;STRUCTURE

STRUCTURE association DERIVE addr
   FIELD name str
   FIELD namespace str
   FIELD ends nullable<association-end>
   FIELD offset n
   FIELD next nullable<association>
;STRUCTURE

\ The kind of a property's values, a key's included: an Edm type V2, V4 or
\ both have, a V4 enumeration type, or `undeclared`, a type the document does
\ not declare.
ENUM key-kind DERIVE eq
   string boolean guid binary byte sbyte int16 int32 int64 decimal double
   single date-time date-time-offset time date time-of-day duration
   enumeration undeclared
;ENUM

\ The content of a type or set, from its start tag to its end tag: the count
\ of its bytes and their SHA-256.
STRUCTURE body DERIVE addr
   FIELD len n
   FIELD sha str
;STRUCTURE

STRUCTURE enum-member DERIVE addr
   FIELD name str
   FIELD next nullable<enum-member>
;STRUCTURE

\ A V4 EnumType; a value of a `flags` one names one or more members.
STRUCTURE enum-type DERIVE addr
   FIELD name str
   FIELD namespace str
   FIELD flags bool
   FIELD members nullable<enum-member>
;STRUCTURE

\ A V4 TypeDefinition's UnderlyingType and MaxLength.
STRUCTURE type-definition DERIVE addr
   FIELD underlying str
   FIELD max-length option<n>
;STRUCTURE

\ A V4 ActionImport or FunctionImport: its Name and its Action or Function,
\ a qualified name as written.
STRUCTURE operation-import DERIVE addr
   FIELD name str
   FIELD target str
   FIELD next nullable<operation-import>
;STRUCTURE

\ `names` maps the name of a set or a type's member to its
\ `named`; `targets` maps to a binding's target (V4) or an association set (V2).
\ A key-ref's `enum-type` is set when its `kind` is `enumeration`.
\ An entity type's `rank-end` is 0 until the walk of the base types leaves it.
\ `types` heads the ENTITY-TYPE-NEXT chain of every type.
\ A property's `many` is set when its Type is `Collection(...)`, and
\ `complex-type` is the complex type its Type names, alone or in
\ `Collection(...)`, none for any other. Any other type's values are of
\ `kind`: an Edm type's or a type definition's underlying Edm type's kind,
\ `enumeration` with `enum-type` set, `undeclared` for a name the document
\ does not declare, none for an entity type or an Edm type the version has
\ no kind for. A property's `fixed` is set when its ConcurrencyMode is
\ `Fixed`, a parameter's never.
\ An operation is a V2 FunctionImport or a V4 Action or Function; its
\ `holder` is a complex type no Schema declares and no walk ranks, named
\ after it, which owns its parameters' properties, so a parameter's value
\ is typed as a property of its type is, with `parameter` set. A V4 bound
\ operation's first Parameter is its binding parameter: its Type is
\ `binding-type`, and `binding` the entity type it names, alone or in
\ `Collection(...)`, `many` set for a collection, none for a complex type
\ or a type the document does not declare; `parameters` holds the others,
\ in order.
public
MUTUAL metadata entity-set entity-type property navigation key-ref operation parameter
STRUCTURE metadata OPAQUE DERIVE addr
   FIELD version version
   FIELD sets nullable<entity-set>
   FIELD names ^n
   FIELD targets ^n
   FIELD types nullable<entity-type>
   FIELD operations nullable<operation>
   FIELD imports nullable<operation-import>
;STRUCTURE
\ `filter` to `insert` are `restrictions`' terms of each capability combined,
\ none without one; `inserts` are each navigation's InsertRestrictions combined.
STRUCTURE entity-set OPAQUE DERIVE addr
   FIELD name str
   FIELD type-name str
   FIELD type ^entity-type
   FIELD annotations nullable<annotation>
   FIELD restrictions nullable<restriction>
   FIELD filter nullable<restriction>
   FIELD sort nullable<restriction>
   FIELD read nullable<restriction>
   FIELD update nullable<restriction>
   FIELD insert nullable<restriction>
   FIELD inserts nullable<restriction>
   FIELD body ^body
   FIELD offset n
   FIELD next nullable<entity-set>
;STRUCTURE
STRUCTURE entity-type OPAQUE DERIVE addr
   FIELD name str
   FIELD namespace str
   FIELD complex bool
   FIELD version version
   FIELD base-name str
   FIELD base nullable<entity-type>
   FIELD derived nullable<entity-type>
   FIELD sibling nullable<entity-type>
   FIELD rank n
   FIELD rank-end n
   FIELD depth n
   FIELD key-holder ^entity-type
   FIELD property-base nullable<entity-type>
   FIELD navigation-base nullable<entity-type>
   FIELD model ^metadata
   FIELD properties nullable<property>
   FIELD navigations nullable<navigation>
   FIELD key nullable<key-ref>
   FIELD annotations nullable<annotation>
   FIELD body ^body
   FIELD offset n
   FIELD next nullable<entity-type>
;STRUCTURE
STRUCTURE property OPAQUE DERIVE addr
   FIELD name str
   FIELD type str
   FIELD nullable bool
   FIELD max-length option<n>
   FIELD complex-type nullable<entity-type>
   FIELD many bool
   FIELD kind option<key-kind>
   FIELD enum-type nullable<enum-type>
   FIELD owner ^entity-type
   FIELD parameter bool
   FIELD fixed bool
   FIELD annotations nullable<annotation>
   FIELD offset n
   FIELD next nullable<property>
;STRUCTURE
STRUCTURE navigation OPAQUE DERIVE addr
   FIELD name str
   FIELD type str
   FIELD relationship str
   FIELD from-role str
   FIELD to-role str
   FIELD association ^association
   FIELD from ^association-end
   FIELD to ^association-end
   FIELD target-type ^entity-type
   FIELD many bool
   FIELD owner ^entity-type
   FIELD offset n
   FIELD next nullable<navigation>
;STRUCTURE
STRUCTURE key-ref OPAQUE DERIVE addr
   FIELD name str
   FIELD property ^property
   FIELD kind key-kind
   FIELD enum-type ^enum-type
   FIELD offset n
   FIELD next nullable<key-ref>
;STRUCTURE
\ `alias` is its Schema's Alias, empty for none; `method` and
\ `action-for-name` V2's m:HttpMethod and sap:action-for, empty when absent.
STRUCTURE operation OPAQUE DERIVE addr
   FIELD name str
   FIELD namespace str
   FIELD alias str
   FIELD action bool
   FIELD bound bool
   FIELD method str
   FIELD binding-type str
   FIELD binding nullable<entity-type>
   FIELD many bool
   FIELD action-for-name str
   FIELD action-for nullable<entity-type>
   FIELD parameters nullable<parameter>
   FIELD holder ^entity-type
   FIELD offset n
   FIELD next nullable<operation>
;STRUCTURE
STRUCTURE parameter OPAQUE DERIVE addr
   FIELD property ^property
   FIELD next nullable<parameter>
;STRUCTURE
;MUTUAL

private

STRUCTURE named DERIVE addr
   FIELD set nullable<entity-set>
   FIELD properties nullable<^property>
   FIELD property-count n
   FIELD navigations nullable<^navigation>
   FIELD navigation-count n
;STRUCTURE

STRUCTURE set-end DERIVE addr
   FIELD role str
   FIELD set-name str
   FIELD end ^association-end
   FIELD set ^entity-set
   FIELD offset n
   FIELD next nullable<set-end>
;STRUCTURE

STRUCTURE association-set DERIVE addr
   FIELD name str
   FIELD association-name str
   FIELD association ^association
   FIELD ends nullable<set-end>
   FIELD offset n
   FIELD next nullable<association-set>
;STRUCTURE

\ A singleton as read, until its type resolves.
STRUCTURE singleton DERIVE addr
   FIELD name str
   FIELD type-name str
   FIELD offset n
   FIELD next nullable<singleton>
;STRUCTURE

STRUCTURE binding DERIVE addr
   FIELD set ^entity-set
   FIELD path str
   FIELD target-name str
   FIELD target nullable<entity-set>
   FIELD offset n
   FIELD next nullable<binding>
;STRUCTURE

\ An `<Annotations Target>` block, attached at the end of the read;
\ `optional` holds its Annotations of a term named OptionalParameter.
STRUCTURE block DERIVE addr
   FIELD target str
   FIELD annotations nullable<annotation>
   FIELD optional nullable<annotation>
   FIELD restrictions nullable<restriction>
   FIELD next nullable<block>
;STRUCTURE

\ The namespace an edmx:Include's or a Schema's Alias names.
STRUCTURE alias DERIVE addr
   FIELD namespace str
;STRUCTURE

\ Keys of the names map. `member-name`: a container child but an entity set;
\ `visible`: a member's name alone, held by the last type the walk entered with it.
ENUM kind DERIVE tag
   type-name association-name property-name navigation-name end-role
   set-name member-name alias-name visible keyed term binding-path
   binding-second link-second singleton-name enum-name definition-name
;ENUM

\ The open CSDL element; `skip` is any element the table does not name, and
\ `repeated` a type or set declared again, read past but for its bytes.
ENUM phase DERIVE eq
   document edmx reference data-services schema type-body key property-body
   container set-body association-body set-pairs annotations enum-body
   restriction-body record paths-value paths path-text bool-value bool-text
   navigation-body navigation-record restricted-value restricted
   restricted-record navigation-value navigation-text
   operation-body parameter-body annotation-body repeated skip
;ENUM

\ The fill: `open` may give more, `ended` has answered 0, or is none, and
\ `broken` threw or answered a count it may not.
ENUM supply DERIVE eq open ended broken ;ENUM

\ A line of the document: its first byte's offset and its number, from 1.
STRUCTURE text-line DERIVE addr
   FIELD start n
   FIELD number n
;STRUCTURE

\ An element's namespace: EDMX of V2 or V4, CSDL of V2 (1.0, 1.1, 2.0) or
\ V4, or another, V3's CSDL among them.
ENUM space DERIVE eq edmx2 edmx4 edm2 edm4 other ;ENUM

\ One METADATA call's state: names holds the map, keys, arrays, scratch, the
\ cursor and START-CHECK's `start-cursor`; `home` is the phase a
\ restriction's or valueless Annotation's end returns to; `held` is that
\ Annotation until its end, kept onto
\ `held-list` there unless an element inside it dropped it. `outer` is the
\ phase a NavigationRestrictions' end returns to, `nested` the list its
\ entries' InsertRestrictions go onto, `mark` that list's head when the open
\ entry began, and `nested-path` the entry's NavigationProperty.
\ `offset` and `event-len` are the last event's place and length. `window` is
\ the document's bytes from the offset `window-at` on, in `ahead` for a fill.
\ `line-start` and `line-number` are of the line the byte at `counted` is on,
\ and `unplaced` holds the kept offsets whose lines `lines` lacks, rising.
\ While `hashing`, a type's or set's content from `body-start` on is open, and
\ `sha`, a SHA-256 context with a digest's room after it, holds it up to
\ `hashed`. The `first-` fields are of the declaration `repeated` repeats and
\ `repeat-at` is the repeat's offset.
STRUCTURE doc DERIVE addr
   FIELD model ^metadata
   FIELD arena ^ARENA:arena
   FIELD cursor ^XML:cursor
   FIELD start-cursor ^XML:cursor
   FIELD scratch ^VEC:vector<u8>
   FIELD phase phase
   FIELD space space
   FIELD depth n
   FIELD resume phase
   FIELD offset n
   FIELD event-len n
   FIELD window str
   FIELD window-at n
   FIELD ahead ^VEC:vector<u8>
   FIELD supply supply
   FIELD fill [ ^n SPAN:span<u8> -- n ]
   FIELD fill-ctx ^n
   FIELD counted n
   FIELD line-start n
   FIELD line-number n
   FIELD lines ^VEC:vector<text-line>
   FIELD unplaced ^VEC:vector<n>
   FIELD hashing bool
   FIELD body-start n
   FIELD hashed n
   FIELD sha ^u8
   FIELD first-body ^body
   FIELD first-element str
   FIELD first-name str
   FIELD repeat-at n
   FIELD namespace str
   FIELD alias str
   FIELD container str
   FIELD container-namespace str
   FIELD containers n
   FIELD type ^entity-type
   FIELD property ^property
   FIELD association ^association
   FIELD set ^entity-set
   FIELD association-set ^association-set
   FIELD block ^block
   FIELD restriction ^restriction
   FIELD home phase
   FIELD held nullable<annotation>
   FIELD held-list ^nullable<annotation>
   FIELD outer phase
   FIELD nested ^nullable<restriction>
   FIELD nested-namespace str
   FIELD mark nullable<restriction>
   FIELD nested-path str
   FIELD member member
   FIELD enum-type ^enum-type
   FIELD operation ^operation
   FIELD operation-last nullable<operation>
   FIELD parameter-last nullable<parameter>
   FIELD parameter-count n
   FIELD set-last nullable<entity-set>
   FIELD property-last nullable<property>
   FIELD navigation-last nullable<navigation>
   FIELD types nullable<entity-type>
   FIELD type-count n
   FIELD ranked ^^entity-type
   FIELD associations nullable<association>
   FIELD association-sets nullable<association-set>
   FIELD singletons nullable<singleton>
   FIELD bindings nullable<binding>
   FIELD blocks nullable<block>
   FIELD key-ref-last nullable<key-ref>
   FIELD names ^ARENA:arena
   FIELD map ^n
   FIELD key ^u8
   FIELD key-room n
   FIELD key-len n
   FIELD seconds ^^set-end
   FIELD second-count n
;STRUCTURE

ARENA DOCS doc
ARENA MODELS metadata
ARENA SETS entity-set
ARENA TYPES entity-type
ARENA PROPERTIES property
ARENA NAVIGATIONS navigation
ARENA ANNOTATIONS annotation
ARENA RESTRICTIONS restriction
ARENA PATHS path
ARENA ENDS association-end
ARENA ASSOCIATIONS association
ARENA KEY-REFS key-ref
ARENA SET-ENDS set-end
ARENA ASSOCIATION-SETS association-set
ARENA SINGLETONS singleton
ARENA BINDINGS binding
ARENA BLOCKS block
ARENA ALIASES alias
ARENA ENUM-TYPES enum-type
ARENA ENUM-MEMBERS enum-member
ARENA DEFINITIONS type-definition
ARENA NAMEDS named
ARENA OPERATIONS operation
ARENA PARAMETERS parameter
ARENA IMPORTS operation-import
ARENA BODIES body

CAST: >PROPS ( ^u8 -- ^^property )
CAST: >NAVS ( ^u8 -- ^^navigation )
CAST: >SET-ENDS ( ^u8 -- ^^set-end )
CAST: >TYPES ( ^u8 -- ^^entity-type )
\ A record's address a map holds.
CAST: >RECORD ( n -- ^t )
\ The record as the XML reader's fill context.
CAST: DOC>CTX ( ^doc -- ^n )
CAST: CTX>DOC ( ^n -- ^doc )

\ Each WALK- word runs its action on each record of a list, from the first,
\ reading a record's next after the action ran on it.
: WALK-TYPES ( R nullable<entity-type> [ R ^entity-type -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ENTITY-TYPE-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-PROPERTIES ( R nullable<property> [ R ^property -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x PROPERTY-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-NAVIGATIONS ( R nullable<navigation> [ R ^navigation -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x NAVIGATION-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-SETS ( R nullable<entity-set> [ R ^entity-set -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ENTITY-SET-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-KEY-REFS ( R nullable<key-ref> [ R ^key-ref -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x KEY-REF-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-ANNOTATIONS ( R nullable<annotation> [ R ^annotation -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ANNOTATION-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-RESTRICTIONS ( R nullable<restriction> [ R ^restriction -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x RESTRICTION-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-ASSOCIATIONS ( R nullable<association> [ R ^association -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ASSOCIATION-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-ENDS ( R nullable<association-end> [ R ^association-end -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ASSOCIATION-END-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-ASSOCIATION-SETS ( R nullable<association-set> [ R ^association-set -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x ASSOCIATION-SET-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-SET-ENDS ( R nullable<set-end> [ R ^set-end -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x SET-END-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-SINGLETONS ( R nullable<singleton> [ R ^singleton -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x SINGLETON-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-BINDINGS ( R nullable<binding> [ R ^binding -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x BINDING-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-BLOCKS ( R nullable<block> [ R ^block -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x BLOCK-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-OPERATIONS ( R nullable<operation> [ R ^operation -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x OPERATION-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: WALK-PARAMETERS ( R nullable<parameter> [ R ^parameter -- R ] -- R )
   {: q :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF dup {: x:^ :} q execute x PARAMETER-NEXT @ true ENDOF
      ;MATCH
   while repeat drop ;

: EDMX2$ ( -- str ) s" http://schemas.microsoft.com/ado/2007/06/edmx" ;
: EDMX4$ ( -- str ) s" http://docs.oasis-open.org/odata/ns/edmx" ;
: EDM4$ ( -- str ) s" http://docs.oasis-open.org/odata/ns/edm" ;

: EDM2? ( str -- bool )
   {: uri:str :}
   uri s" http://schemas.microsoft.com/ado/2008/09/edm" STR:=
   uri s" http://schemas.microsoft.com/ado/2007/05/edm" STR:= or
   uri s" http://schemas.microsoft.com/ado/2006/04/edm" STR:= or ;

: SPACE-OF ( str -- space )
   {: uri:str :}
   uri EDMX2$ STR:= if SPACE-EDMX2 exit then
   uri EDMX4$ STR:= if SPACE-EDMX4 exit then
   uri EDM4$ STR:= if SPACE-EDM4 exit then
   uri EDM2? if SPACE-EDM2 exit then
   SPACE-OTHER ;

: V2-VERSION? ( version -- bool )
   MATCH version
      v2 OF true ENDOF
      v4 OF false ENDOF
   ;MATCH ;

: TYPE-V2? ( ^entity-type -- bool ) ENTITY-TYPE-VERSION @ V2-VERSION? ;
: DOC-V2? ( ^doc -- bool ) DOC-MODEL @ METADATA-VERSION @ V2-VERSION? ;

: CSDL ( ^doc -- space ) DOC-V2? if SPACE-EDM2 else SPACE-EDM4 then ;
: EDMX ( ^doc -- space ) DOC-V2? if SPACE-EDMX2 else SPACE-EDMX4 then ;
: ENTER ( ^doc phase -- ) swap DOC-PHASE ! ;

\ The text before the last dot and the text after it; all and none without one.
: QUALIFIER ( str -- str str )
   {: text:str :}
   text STR:LEN begin dup 0 > while
      1- dup text STR:DATA + c@ [char] . = if
         {: dot:n :} text STR:DATA dot >str text STR:DATA dot + 1+ text STR:LEN dot - 1- >str exit
      then
   repeat drop
   text text STR:DATA 0 >str ;

\ The index of the first slash, -1 for none.
: SLASH ( str -- n )
   {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ [char] / = if i unloop exit then
   loop
   -1 ;

\ The text before index I and the text after it.
: SPLIT ( str n -- str str )
   {: text:str i:n :}
   text STR:DATA i >str text STR:DATA i + 1+ text STR:LEN i - 1- >str ;

: HAS-SLASH? ( str -- bool ) SLASH 0 >= ;

\ CUT keeps the part of a name or value from the document a rejection shows:
\ REASON:QUOTE-MOST bytes back to a character's first byte, and true for `...`
\ after it.
: CUT ( str -- str bool )
   {: text:str :}
   text STR:LEN REASON:QUOTE-MOST <= if text false exit then
   REASON:QUOTE-MOST begin
      dup 0 > if dup text STR:DATA + c@ $C0 and $80 = else false then
   while 1- repeat
   text STR:DATA swap >str true ;

: QUOTE ( str -- )  CUT REASON:QUOTE ;

\ The last index below COUNT whose rank, as Q answers it, is at most RANK,
\ -1 for none; the ranks rise with the index.
: AT-OR-BELOW ( n n [ n -- n ] -- n )
   {: rank:n count:n q :}
   -1 count begin 2dup swap 1+ > while
      {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :}
      mid q execute rank <= if mid hi else lo mid then
   repeat drop ;

\ The document's bytes from the offset FROM to the offset TO, in the window.
: WINDOW-PART ( ^doc n n -- str )
   {: d:^ from:n to:n :}
   d DOC-WINDOW @ STR:DATA from d DOC-WINDOW-AT @ - + to from - >str ;

: WINDOW-END ( ^doc -- n )
   {: d:^ :}
   d DOC-WINDOW-AT @ d DOC-WINDOW @ STR:LEN + ;

\ Counts the lines up to the offset TO.
: COUNT-TO ( ^doc n -- )
   {: d:^ to:n :}
   d DOC-COUNTED @ {: from:n :}
   d from to WINDOW-PART {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ STR:LF = if
         from i + 1+ d DOC-LINE-START !  1 d DOC-LINE-NUMBER +!
      then
   loop
   to d DOC-COUNTED ! ;

\ The last event's offset, for a record or PLACE.
: HERE-AT ( ^doc -- n )
   {: d:^ :}
   d DOC-OFFSET @ {: at:n :}
   d DOC-UNPLACED @ {: v:^ :}
   v VEC:COUNT {: k:n :}
   k 0= if true else v k 1- VEC:AT @ at <> then if at v VEC:PUSH ! then
   at ;

\ The line of the offset AT onto `lines`, once.
: LINE-OF ( ^doc n -- )
   {: d:^ at:n :}
   d at COUNT-TO
   d DOC-LINES @ {: v:^ :}
   v VEC:COUNT {: k:n :}
   k 0= if true
   else v k 1- VEC:AT TEXT-LINE-START @ d DOC-LINE-START @ < then if
      d DOC-LINE-START @ d DOC-LINE-NUMBER @ v VEC:PUSH {: l:^ :}
      l TEXT-LINE-NUMBER ! l TEXT-LINE-START !
   then ;

\ The lines of the offsets HERE-AT has answered, while the window holds them.
: LINES-OF ( ^doc -- )
   {: d:^ :}
   d DOC-UNPLACED @ {: v:^ :}
   v VEC:COUNT 0 ?do d v i VEC:AT @ LINE-OF loop
   v 0 VEC:RESIZE ;

\ PLACE opens a rejection at an offset HERE-AT answered, the caller adds what
\ was expected, and FOUND or FOUND-QUOTED adds what was found and the fix and
\ throws.
: PLACE ( ^doc n -- )
   {: d:^ at:n :}
   d LINES-OF
   d DOC-LINES @ {: v:^ :}
   at v VEC:COUNT [: v swap VEC:AT TEXT-LINE-START @ ;] AT-OR-BELOW
   v swap VEC:AT {: l:^ :}
   REASON:OPEN
   l TEXT-LINE-NUMBER @ at l TEXT-LINE-START @ - 1+ REASON:AT
   REASON:EXPECTED ;

: FIX ( str -- )  REASON:FIX REASON:APPEND E-METADATA REASON:STOP ;

\ Found text as given: none, a count, a description.
: FOUND ( str str -- )
   {: found:str fix:str :}
   REASON:FOUND found REASON:APPEND fix FIX ;

: FOUND-QUOTED ( str str -- )
   {: found:str fix:str :}
   REASON:FOUND found QUOTE fix FIX ;

: PLACE-HERE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d HERE-AT PLACE ;

: NONE$ ( -- str ) s" none" ;

\ Attributes. Each answer is a view of scratch, overwritten by the next.
: SCRATCH$ ( ^doc -- str ) DOC-SCRATCH @ VEC:BYTES ;

: CLEARED ( ^doc -- ^VEC:vector<u8> ) DOC-SCRATCH @ dup 0 VEC:RESIZE ;

: FIND-ATTR ( XML:reader str -- XML:reader bool )
   {: name:str :}
   XML:ATTR-RESET
   begin XML:ATTR-NEXT while
      XML:ATTR-NAME$ name STR:= if true exit then
   repeat
   false ;

: ATTR-TEXT$ ( XML:reader ^doc -- XML:reader str )
   {: d:^ :}
   d CLEARED XML:ATTR-TEXT
   d SCRATCH$ ;

: ATTR$ ( XML:reader ^doc str -- XML:reader str bool )
   {: d:^ name:str :}
   name FIND-ATTR if d ATTR-TEXT$ true exit then
   d SCRATCH$ STR:DATA 0 >str false ;

: NEED$ ( XML:reader ^doc str -- XML:reader str )
   {: d:^ name:str :}
   d name ATTR$ if exit then drop
   d PLACE-HERE XML:LOCAL$ {: el:str :}
   s" attribute `" REASON:APPEND name REASON:APPEND
   s" ` of `" REASON:APPEND el REASON:APPEND
   s" `" REASON:APPEND NONE$ s" add the attribute" FOUND ;

: KEEP ( ^doc str -- str )
   {: d:^ src:str :}
   d DOC-ARENA @ src STR:LEN ARENA:ALLOC {: dst:^ got:n :}
   src STR:DATA dst src STR:LEN BYTE-COPY
   dst got >str ;

: NEED ( XML:reader ^doc str -- XML:reader str )
   {: d:^ name:str :}
   d name NEED$ {: v:str :} d v KEEP ;

: OPTIONAL ( XML:reader ^doc str -- XML:reader str )
   {: d:^ name:str :}
   d name ATTR$ drop {: v:str :} d v KEEP ;

\ Whether the current start tag is NAME in the namespace SPACE.
: IS? ( XML:reader ^doc space str -- XML:reader bool )
   {: d:^ sp:space name:str :}
   d DOC-SPACE @ sp SPACE-EQ 0= if false exit then
   XML:LOCAL$ name STR:= ;

\ Skipping: `skip` counts the elements it enters until the one it began at
\ ends.
: SKIP-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-PHASE @ d DOC-RESUME !
   1 d DOC-DEPTH !
   d PHASE-SKIP ENTER ;

: DEEPER ( XML:reader ^doc -- XML:reader ) 1 swap DOC-DEPTH +! ;

: SHALLOWER ( ^doc -- )
   {: d:^ :}
   -1 d DOC-DEPTH +!
   d DOC-DEPTH @ 0= if d d DOC-RESUME @ ENTER then ;

\ The phase an element's end returns to.
: PARENT ( ^doc phase -- phase )
   {: d:^ p:phase :}
   p MATCH phase
      document OF PHASE-DOCUMENT ENDOF
      edmx OF PHASE-DOCUMENT ENDOF
      reference OF PHASE-EDMX ENDOF
      data-services OF PHASE-EDMX ENDOF
      schema OF PHASE-DATA-SERVICES ENDOF
      type-body OF PHASE-SCHEMA ENDOF
      key OF PHASE-TYPE-BODY ENDOF
      property-body OF PHASE-TYPE-BODY ENDOF
      container OF PHASE-SCHEMA ENDOF
      set-body OF PHASE-CONTAINER ENDOF
      association-body OF PHASE-SCHEMA ENDOF
      set-pairs OF PHASE-CONTAINER ENDOF
      annotations OF PHASE-SCHEMA ENDOF
      enum-body OF PHASE-SCHEMA ENDOF
      restriction-body OF d DOC-HOME @ ENDOF
      annotation-body OF d DOC-HOME @ ENDOF
      record OF PHASE-RESTRICTION-BODY ENDOF
      navigation-body OF d DOC-OUTER @ ENDOF
      navigation-record OF PHASE-NAVIGATION-BODY ENDOF
      restricted-value OF PHASE-NAVIGATION-RECORD ENDOF
      restricted OF PHASE-RESTRICTED-VALUE ENDOF
      restricted-record OF PHASE-RESTRICTED ENDOF
      navigation-value OF PHASE-RESTRICTED-RECORD ENDOF
      navigation-text OF PHASE-NAVIGATION-VALUE ENDOF
      paths-value OF PHASE-RECORD ENDOF
      paths OF PHASE-PATHS-VALUE ENDOF
      path-text OF PHASE-PATHS ENDOF
      bool-value OF PHASE-RECORD ENDOF
      bool-text OF PHASE-BOOL-VALUE ENDOF
      operation-body OF
         d DOC-V2? if PHASE-CONTAINER else PHASE-SCHEMA then
      ENDOF
      parameter-body OF PHASE-OPERATION-BODY ENDOF
      repeated OF d DOC-RESUME @ ENDOF
      skip OF PHASE-SKIP ENDOF
   ;MATCH ;

\ Keys: each is built in the doc's key buffer, which grows by doubling.
: KEY-ROOM ( ^doc n -- )
   {: d:^ more:n :}
   d DOC-KEY-LEN @ more + {: need:n :}
   need d DOC-KEY-ROOM @ <= if exit then
   need d DOC-KEY-ROOM @ 2 * max {: room:n :}
   d DOC-NAMES @ room ARENA:ALLOC drop {: buf:^ :}
   d DOC-KEY @ buf d DOC-KEY-LEN @ BYTE-COPY
   buf d DOC-KEY !
   room d DOC-KEY-ROOM ! ;

: KEY+ ( ^doc str -- )
   {: d:^ src:str :}
   d src STR:LEN KEY-ROOM
   src STR:DATA d DOC-KEY @ d DOC-KEY-LEN @ + src STR:LEN BYTE-COPY
   src STR:LEN d DOC-KEY-LEN +! ;

: KEY-CELL+ ( ^doc n -- )
   {: d:^ v:n :}
   d 1 cells KEY-ROOM
   v d DOC-KEY @ d DOC-KEY-LEN @ + CELL-VIEW !
   1 cells d DOC-KEY-LEN +! ;

: KEY-AT+ ( ^doc ^t -- ) PTR>N KEY-CELL+ ;

: KEY-NEW ( ^doc kind -- )
   {: d:^ k:kind :}
   0 d DOC-KEY-LEN !
   d 1 KEY-ROOM
   k KIND-TAG >U8 d DOC-KEY @ c!
   1 d DOC-KEY-LEN ! ;

: KEY$ ( ^doc -- str ) dup DOC-KEY @ swap DOC-KEY-LEN @ >str ;

\ A name in a namespace.
: QUALIFIED-KEY ( ^doc kind str str -- )
   {: d:^ k:kind ns:str name:str :}
   d k KEY-NEW d ns STR:LEN KEY-CELL+ d ns KEY+ d name KEY+ ;

\ A name of the record at an address.
: OWNED-KEY ( ^doc kind ^t str -- )
   {: d:^ k:kind at:^ name:str :}
   d k KEY-NEW d at KEY-AT+ d name KEY+ ;

: NAME-KEY ( ^doc kind str -- )
   {: d:^ k:kind name:str :}
   d k KEY-NEW d name KEY+ ;

\ Two records' addresses.
: PAIR-KEY ( ^doc kind ^a ^b -- )
   {: d:^ k:kind a:^ b:^ :}
   d k KEY-NEW d a KEY-AT+ d b KEY-AT+ ;

\ The names map.
: MAP-OF ( ^doc -- ^n ) DOC-MAP @ ;

: MAP-NEW ( ^doc n -- )
   {: d:^ cap:n :}
   d DOC-NAMES @ ARENA:ALLOCATOR cap >COUNT MAP:IN
   d DOC-MAP ! ;

: HELD? ( ^doc -- bool )
   {: d:^ :}
   d MAP-OF d KEY$ MAP:HAS? ;

\ The record KEY names in the map.
: MAP-RECORD ( ^n str -- nullable<t> )
   MAP:GET MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF >RECORD NULLABLE:SOME ENDOF
   ;MATCH ;

: FIND ( ^doc -- nullable<t> ) dup MAP-OF swap KEY$ MAP-RECORD ;

\ Sets the key to V; a new key is copied into the names arena.
: REMEMBER ( ^doc n -- )
   {: d:^ v:n :}
   d HELD? if v d MAP-OF d KEY$ MAP:SET exit then
   d DOC-MAP d DOC-NAMES @ ARENA:ALLOCATOR MAP:ROOM
   d DOC-NAMES @ d DOC-KEY-LEN @ ARENA:ALLOC {: copy:^ len:n :}
   d DOC-KEY @ copy len BYTE-COPY
   v d MAP-OF copy len >str MAP:SET ;

: REMEMBER-AT ( ^doc ^t -- ) PTR>N REMEMBER ;

\ Names.
: ALIAS ( ^doc str -- str )
   {: d:^ name:str :}
   d KIND-ALIAS-NAME name NAME-KEY
   d FIND MATCH nullable
      none OF name ENDOF
      some OF ALIAS-NAMESPACE @ ENDOF
   ;MATCH ;

\ A qualified name, its qualifier an alias or a namespace, as a key of K.
: REFERENCE-KEY ( ^doc kind str -- )
   {: d:^ k:kind name:str :}
   name QUALIFIER {: q:str tail:str :}
   d q ALIAS {: ns:str :}
   d k ns tail QUALIFIED-KEY ;

: FIND-TYPE ( ^doc str -- nullable<entity-type> )
   {: d:^ name:str :}
   d KIND-TYPE-NAME name REFERENCE-KEY d FIND ;

: FIND-ENUM ( ^doc str -- nullable<enum-type> )
   {: d:^ name:str :}
   d KIND-ENUM-NAME name REFERENCE-KEY d FIND ;

: FIND-DEFINITION ( ^doc str -- nullable<type-definition> )
   {: d:^ name:str :}
   d KIND-DEFINITION-NAME name REFERENCE-KEY d FIND ;

: FIND-ASSOCIATION ( ^doc str -- nullable<association> )
   {: d:^ name:str :}
   d KIND-ASSOCIATION-NAME name REFERENCE-KEY d FIND ;

: FIND-END ( ^doc ^association str -- nullable<association-end> )
   {: d:^ a:^ role:str :}
   d KIND-END-ROLE a role OWNED-KEY d FIND ;

: FIND-SET ( ^doc str -- nullable<entity-set> )
   {: d:^ name:str :}
   d KIND-SET-NAME name NAME-KEY d FIND ;

: MEMBER? ( ^doc str -- bool )
   {: d:^ name:str :}
   d KIND-MEMBER-NAME name NAME-KEY d HELD? ;

: SINGLETON? ( ^doc str -- bool )
   {: d:^ name:str :}
   d KIND-SINGLETON-NAME name NAME-KEY d HELD? ;

\ The model's index of names.
: NAMES-OF ( ^metadata -- ^n ) METADATA-NAMES @ ;

\ The `named` of NAME.
: INDEXED ( ^metadata str -- nullable<named> ) swap NAMES-OF swap MAP-RECORD ;

\ The set NAME.
: INDEXED-SET ( ^metadata str -- nullable<entity-set> )
   INDEXED MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF NAMED-SET @ ENDOF
   ;MATCH ;

\ T's member in the array PS of COUNT members of one name.
: PROPERTY-IN ( ^entity-type ^^property n -- nullable<property> )
   {: t:^ ps:^ count:n :}
   t ENTITY-TYPE-RANK @ count
   [: cells ps + @ PROPERTY-OWNER @ ENTITY-TYPE-RANK @ ;]
   AT-OR-BELOW {: i:n :}
   i 0< if NULLABLE:NONE exit then
   ps i cells + @ {: p:^ :}
   t ENTITY-TYPE-RANK @ p PROPERTY-OWNER @ ENTITY-TYPE-RANK-END @ > if
      NULLABLE:NONE exit
   then
   p NULLABLE:SOME ;

\ T's or a base type's member NAME.
: FIND-PROPERTY ( ^entity-type str -- nullable<property> )
   {: t:^ name:str :}
   t ENTITY-TYPE-MODEL @ name INDEXED MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         {: x:^named :}
         x NAMED-PROPERTIES @ MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF t swap x NAMED-PROPERTY-COUNT @ PROPERTY-IN ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: NAVIGATION-IN ( ^entity-type ^^navigation n -- nullable<navigation> )
   {: t:^ ns:^ count:n :}
   t ENTITY-TYPE-RANK @ count
   [: cells ns + @ NAVIGATION-OWNER @ ENTITY-TYPE-RANK @ ;]
   AT-OR-BELOW {: i:n :}
   i 0< if NULLABLE:NONE exit then
   ns i cells + @ {: n:^ :}
   t ENTITY-TYPE-RANK @ n NAVIGATION-OWNER @ ENTITY-TYPE-RANK-END @ > if
      NULLABLE:NONE exit
   then
   n NULLABLE:SOME ;

: FIND-NAVIGATION ( ^entity-type str -- nullable<navigation> )
   {: t:^ name:str :}
   t ENTITY-TYPE-MODEL @ name INDEXED MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         {: x:^named :}
         x NAMED-NAVIGATIONS @ MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF t swap x NAMED-NAVIGATION-COUNT @ NAVIGATION-IN ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Annotations: a V2 attribute outside the CSDL, XML and xmlns namespaces, or
\ a V4 Annotation whose value is one constant or path attribute.
: XMLNS? ( str -- bool )
   {: name:str :}
   name s" xmlns" STR:=
   name s" xmlns:" STR:STARTS-WITH? or
   name s" xml:" STR:STARTS-WITH? or ;

: PREFIXED? ( str -- bool )
   {: name:str :}
   name STR:LEN 0 ?do name STR:DATA i + c@ [char] : = if true unloop exit then loop
   false ;

: NEW-ANNOTATION ( ^doc str str str -- ^annotation )
   {: d:^ ns:str nm:str tx:str :}
   d DOC-ARENA @ ANNOTATIONS-NEW {: a:^ :}
   ns a ANNOTATION-NAMESPACE !
   nm a ANNOTATION-NAME !
   tx a ANNOTATION-TEXT !
   d HERE-AT a ANNOTATION-OFFSET !
   a ;

\ A onto LIST.
: ANNOTATION+ ( ^annotation ^nullable<annotation> -- )
   {: a:^ list:^ :}
   list @ a ANNOTATION-NEXT !
   a NULLABLE:SOME list ! ;

: ADD-ANNOTATION ( ^doc ^nullable<annotation> str str str -- )
   {: d:^ list:^ ns:str nm:str tx:str :}
   d ns nm tx NEW-ANNOTATION list ANNOTATION+ ;

\ The annotation of the term NS, NAME from A on.
: ANNOTATION-OF ( nullable<annotation> str str -- nullable<annotation> )
   {: ns:str name:str :}
   begin dup MATCH nullable
      none OF false ENDOF
      some OF
         dup ANNOTATION-NAME @ name STR:=
         over ANNOTATION-NAMESPACE @ ns STR:= and if drop false
         else nip ANNOTATION-NEXT @ true then
      ENDOF
   ;MATCH while repeat ;

: ANNOTATION ( nullable<annotation> str str -- str bool )
   {: ns:str name:str :}
   ns name ANNOTATION-OF MATCH nullable
      none OF name STR:DATA 0 >str false ENDOF
      some OF ANNOTATION-TEXT @ true ENDOF
   ;MATCH ;

: FOREIGN? ( str -- bool )
   SPACE-OF {: sp:space :}
   sp SPACE-OTHER SPACE-EQ ;

\ Whether the current attribute is an annotation; scratch then holds its
\ namespace.
: ANNOTATION-ATTR? ( XML:reader ^doc -- XML:reader bool )
   {: d:^ :}
   XML:ATTR-NAME$ {: name:str :}
   name PREFIXED? 0= name XMLNS? or if false exit then
   d CLEARED XML:ATTR-URI
   d SCRATCH$ FOREIGN? ;

\ The current attribute, an annotation, onto LIST.
: ADD-ATTR-ANNOTATION ( XML:reader ^doc ^nullable<annotation> -- XML:reader )
   {: d:^ list:^ :}
   d d SCRATCH$ KEEP {: ns:str :}
   XML:ATTR-LOCAL$ {: local:str :}
   d local KEEP {: nm:str :}
   d ATTR-TEXT$ {: v:str :}
   d list ns nm d v KEEP ADD-ANNOTATION ;

\ The current attribute, when it is an annotation, onto LIST.
: ATTR-ANNOTATION ( XML:reader ^doc ^nullable<annotation> -- XML:reader )
   {: d:^ list:^ :}
   d ANNOTATION-ATTR? if d list ADD-ATTR-ANNOTATION then ;

: ATTR-ANNOTATIONS ( XML:reader ^doc ^nullable<annotation> -- XML:reader )
   {: d:^ list:^ :}
   d DOC-V2? 0= if exit then
   XML:ATTR-RESET
   begin XML:ATTR-NEXT while
      d list ATTR-ANNOTATION
   repeat ;

: VALUE-NAME? ( str -- bool )
   {: name:str :}
   name s" String" STR:= name s" Bool" STR:= or
   name s" Int" STR:= or name s" Decimal" STR:= or
   name s" Float" STR:= or name s" Date" STR:= or
   name s" DateTimeOffset" STR:= or name s" TimeOfDay" STR:= or
   name s" Duration" STR:= or name s" Guid" STR:= or
   name s" Binary" STR:= or name s" EnumMember" STR:= or
   name s" Path" STR:= or name s" PropertyPath" STR:= or
   name s" NavigationPropertyPath" STR:= or
   name s" AnnotationPath" STR:= or
   name s" ModelElementPath" STR:= or ;

: FIND-VALUE ( XML:reader -- XML:reader bool )
   XML:ATTR-RESET
   begin XML:ATTR-NEXT while
      XML:ATTR-NAME$ VALUE-NAME? if true exit then
   repeat
   false ;

\ The Annotation's Term, kept, as its qualifier and its name; rejected
\ unless qualified.
: TERM-OF ( XML:reader ^doc -- XML:reader str str )
   {: d:^ :}
   d s" Term" NEED {: term:str :}
   term QUALIFIER {: q:str tail:str :}
   tail STR:LEN 0= if
      d PLACE-HERE s" `Term` of `Annotation` to be a qualified name" REASON:APPEND
      term s" write the term's namespace or alias, a dot and its name"
      FOUND-QUOTED
   then
   q tail ;

\ A V4 Annotation onto LIST; one with a Qualifier is not kept, and one with
\ no value attribute is held until its end.
: ANNOTATION-START ( XML:reader ^doc ^nullable<annotation> -- XML:reader )
   {: d:^ list:^ :}
   s" Qualifier" FIND-ATTR if d SKIP-START exit then
   d TERM-OF {: q:str tail:str :}
   FIND-VALUE if
      d ATTR-TEXT$ {: v:str :}
      d list q tail d v KEEP ADD-ANNOTATION
      d SKIP-START exit
   then
   d q tail s" " NEW-ANNOTATION NULLABLE:SOME d DOC-HELD !
   list d DOC-HELD-LIST !
   d DOC-PHASE @ d DOC-HOME !
   d PHASE-ANNOTATION-BODY ENTER ;

\ An element inside a held Annotation is its value, a Record or Collection
\ among them, which no text holds: the Annotation is not kept.
: IN-ANNOTATION ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   NULLABLE:NONE d DOC-HELD !
   d SKIP-START ;

\ A held Annotation that holds no element is kept with empty text.
: HELD-END ( ^doc -- )
   {: d:^ :}
   d DOC-HELD @ MATCH nullable
      none OF ENDOF
      some OF d DOC-HELD-LIST @ ANNOTATION+ ENDOF
   ;MATCH ;

\ Whether the Annotation is of a term named OptionalParameter, with no
\ Qualifier and no value attribute: Core's term is of a structured type.
: OPTIONAL-TERM? ( XML:reader ^doc -- XML:reader bool )
   {: d:^ :}
   s" Qualifier" FIND-ATTR if false exit then
   FIND-VALUE if false exit then
   d s" Term" ATTR$ 0= if drop false exit then
   QUALIFIER nip s" OptionalParameter" STR:= ;

\ An Annotation OPTIONAL-TERM? accepts onto LIST, its term's alias resolved
\ at the end of the read and its value read past; any other is read past.
: OPTIONAL-START ( XML:reader ^doc ^nullable<annotation> -- XML:reader )
   {: d:^ list:^ :}
   d OPTIONAL-TERM? if
      d TERM-OF {: q:str tail:str :}
      d list q tail s" " ADD-ANNOTATION
   then
   d SKIP-START ;

\ The document's root fixes the version.
: VERSION-OK? ( ^doc str -- bool )
   {: d:^ s:str :}
   d DOC-V2? if s s" 1.0" STR:= exit then
   s s" 4.0" STR:= s s" 4.01" STR:= or ;

: EDMX-START ( XML:reader ^doc version -- XML:reader )
   {: d:^ ver:version :}
   ver d DOC-MODEL @ METADATA-VERSION !
   d s" Version" NEED$ {: v:str :}
   d v VERSION-OK? 0= if
      d PLACE-HERE
      d DOC-V2? if
         s" `Version` of `Edmx` to be 1.0 for OData V2" REASON:APPEND
         v s" set `Version` to 1.0" FOUND-QUOTED
      then
      s" `Version` of `Edmx` to be 4.0 or 4.01 for OData V4" REASON:APPEND
      v s" set `Version` to 4.0 or 4.01" FOUND-QUOTED
   then
   d PHASE-EDMX ENTER ;

\ A namespace URI in backticks, whole and made visible, as CUT would make
\ V2's and V3's the same; or no namespace.
: NAMESPACE+ ( str -- )
   {: uri:str :}
   uri STR:LEN 0= if s" no namespace" REASON:APPEND exit then
   uri false REASON:QUOTE ;

\ The element's namespace as found.
: NAMESPACE-FOUND ( str str -- )
   {: uri:str fix:str :}
   REASON:FOUND uri NAMESPACE+ fix FIX ;

: IN-DOCUMENT ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDMX2 s" Edmx" IS? if d VERSION-V2 EDMX-START exit then
   d SPACE-EDMX4 s" Edmx" IS? if d VERSION-V4 EDMX-START exit then
   d PLACE-HERE
   s" `edmx:Edmx` in the EDMX namespace of OData V2 or V4" REASON:APPEND
   XML:LOCAL$ {: el:str :}
   REASON:FOUND el QUOTE s"  in " REASON:APPEND d SCRATCH$ NAMESPACE+
   s" make the root element `edmx:Edmx` in that namespace" FIX ;

\ The element's Alias, when it has one, for the namespace NS.
: ADD-ALIAS ( XML:reader ^doc str -- XML:reader )
   {: d:^ ns:str :}
   d s" Alias" ATTR$ 0= if drop exit then
   {: nm:str :}
   d DOC-NAMES @ ALIASES-NEW {: a:^ :}
   ns a ALIAS-NAMESPACE !
   d KIND-ALIAS-NAME nm NAME-KEY d a REMEMBER-AT ;

: INCLUDE-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Namespace" NEED {: ns:str :}
   d ns ADD-ALIAS
   d SKIP-START ;

: IN-EDMX ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d EDMX s" DataServices" IS? if d PHASE-DATA-SERVICES ENTER exit then
   d SPACE-EDMX4 s" Reference" IS? if d PHASE-REFERENCE ENTER exit then
   d SKIP-START ;

: IN-REFERENCE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDMX4 s" Include" IS? if d INCLUDE-START exit then
   d SKIP-START ;

: SCHEMA-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Namespace" NEED {: ns:str :}
   ns d DOC-NAMESPACE !
   d s" Alias" OPTIONAL d DOC-ALIAS !
   d ns ADD-ALIAS
   d PHASE-SCHEMA ENTER ;

: IN-DATA-SERVICES ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   XML:LOCAL$ s" Schema" STR:= 0= if d SKIP-START exit then
   d d CSDL s" Schema" IS? if d SCHEMA-START exit then
   d PLACE-HERE
   d DOC-V2? if
      s" `Schema` in a CSDL namespace of OData V2 (1.0, 1.1 or 2.0)"
   else
      s" `Schema` in the CSDL namespace of OData V4"
   then
   REASON:APPEND
   d SCRATCH$ s" put the `Schema` in that namespace" NAMESPACE-FOUND ;

\ Duplicate names are rejected where the second is read.
: NOT-NEW ( str str -- )
   {: el:str name:str :}
   s" `" REASON:APPEND el REASON:APPEND
   s" ` to have a name not declared before" REASON:APPEND
   name s" rename or remove it" FOUND-QUOTED ;

: REPEATED ( XML:reader ^doc str -- XML:reader )
   {: d:^ name:str :}
   d PLACE-HERE XML:LOCAL$ {: el:str :} el name NOT-NEW ;

\ Opens the rejection of the repeat of the element EL named NAME at AT, which
\ differs from its first declaration.
: REPEAT-AT ( ^doc n str str -- )
   {: d:^ at:n el:str name:str :}
   d at PLACE
   s" the repeated `" REASON:APPEND el REASON:APPEND s" ` " REASON:APPEND
   name QUOTE s"  to repeat its first declaration" REASON:APPEND ;

: REPEAT-PLACE ( XML:reader ^doc str -- XML:reader )
   {: d:^ name:str :}
   XML:LOCAL$ {: el:str :}
   d d HERE-AT el name REPEAT-AT ;

: SAME$ ( -- str ) s" make the two the same or remove one" ;

\ A kept attribute's text, none when it is empty: OPTIONAL keeps an absent
\ attribute as an empty one.
: KEPT-TEXT ( str -- )
   {: text:str :}
   text STR:LEN 0= if NONE$ REASON:APPEND exit then
   text QUOTE ;

\ Rejects the repeat's ATTR text NOW against WAS, the text WHERE names, each
\ text as SHOW appends it.
: ATTR-DIFFERS ( XML:reader ^doc str str str str str [ str -- ] -- XML:reader )
   {: d:^ name:str attr:str now:str was:str where:str show :}
   d name REPEAT-PLACE
   REASON:FOUND attr QUOTE s"  " REASON:APPEND now show execute
   where REASON:APPEND was show execute SAME$ FIX ;

\ The repeat's attribute ATTR has the text the first's record keeps, WAS.
: SAME-ATTR ( XML:reader ^doc str str str -- XML:reader )
   {: d:^ name:str attr:str was:str :}
   d attr ATTR$ drop {: now:str :}
   now was STR:= if exit then
   d name attr now was s"  where the first has "
   [: KEPT-TEXT ;] ATTR-DIFFERS ;

\ The repeat's annotation attribute has the text of the first's of its name,
\ or joins LIST when the first has none.
: REPEAT-ANNOTATION ( XML:reader ^doc str ^nullable<annotation> -- XML:reader )
   {: d:^ name:str list:^ :}
   d ANNOTATION-ATTR? 0= if exit then
   XML:ATTR-LOCAL$ {: local:str :}
   list @ d SCRATCH$ local ANNOTATION {: was:str has:bool :}
   has 0= if d list ADD-ATTR-ANNOTATION exit then
   d ATTR-TEXT$ {: now:str :}
   now was STR:= if exit then
   XML:ATTR-NAME$ {: attr:str :}
   d name attr now was s"  where an earlier declaration has "
   [: QUOTE ;] ATTR-DIFFERS ;

: REPEAT-ANNOTATIONS ( XML:reader ^doc str ^nullable<annotation> -- XML:reader )
   {: d:^ name:str list:^ :}
   d DOC-V2? 0= if exit then
   XML:ATTR-RESET
   begin XML:ATTR-NEXT while
      d name list REPEAT-ANNOTATION
   repeat ;

32 constant SHA-BYTES

\ The content of the type or set whose start tag was just read opens.
: BODY-OPEN ( ^doc -- )
   {: d:^ :}
   d DOC-OFFSET @ d DOC-EVENT-LEN @ + {: at:n :}
   at d DOC-BODY-START !
   at d DOC-HASHED !
   d DOC-SHA @ SHA256-BEGIN
   true d DOC-HASHING ! ;

\ The open content, if any, up to the offset TO goes into its SHA-256.
: HASH-TO ( ^doc n -- )
   {: d:^ to:n :}
   d DOC-HASHED @ {: from:n :}
   d DOC-HASHING @ from to < and 0= if exit then
   d DOC-SHA @ d from to WINDOW-PART SHA256-FEED
   to d DOC-HASHED ! ;

\ The open content closes at the offset TO: its SHA-256, a view of its room.
: BODY-CLOSE ( ^doc n -- str )
   {: d:^ to:n :}
   d to HASH-TO
   false d DOC-HASHING !
   d DOC-SHA @ SHA256-CTX-BYTES + {: out:^ :}
   d DOC-SHA @ out SHA256-END
   out SHA-BYTES >str ;

\ The repeat of the element EL named NAME, whose first content is B, read past
\ until its end.
: REPEAT-START ( XML:reader ^doc str str ^body -- XML:reader )
   {: d:^ el:str name:str b:^ :}
   d SKIP-START
   d PHASE-REPEATED ENTER
   el d DOC-FIRST-ELEMENT !
   name d DOC-FIRST-NAME !
   b d DOC-FIRST-BODY !
   d HERE-AT d DOC-REPEAT-AT !
   d BODY-OPEN ;

: REPEAT-DIFFERS ( ^doc -- )
   {: d:^ :}
   d d DOC-REPEAT-AT @ d DOC-FIRST-ELEMENT @ d DOC-FIRST-NAME @ REPEAT-AT
   s" a different body" SAME$ FOUND ;

\ An element inside the repeat ends, or the repeat itself, whose content must
\ then be the first's.
: REPEAT-END ( ^doc -- )
   {: d:^ :}
   d SHALLOWER
   d DOC-DEPTH @ 0<> if exit then
   d d DOC-OFFSET @ BODY-CLOSE d DOC-FIRST-BODY @ BODY-SHA @ STR:= 0= if
      d REPEAT-DIFFERS
   then ;

: NAME-BYTE? ( n -- bool )
   dup 127 > if drop true exit then
   dup [char] _ = if drop true exit then
   STR:ALNUM? ;

\ The index after the name bytes from I on in TEXT.
: RUN-END ( str n -- n )
   {: text:str i:n :}
   i begin
      dup text STR:LEN < if dup text STR:DATA + c@ NAME-BYTE? else false then
   while 1+ repeat ;

\ A name a query can spell is one run of name bytes.
: IDENTIFIER ( XML:reader ^doc str -- XML:reader )
   {: d:^ text:str :}
   text STR:LEN 0 > text 0 RUN-END text STR:LEN = and if exit then
   d PLACE-HERE XML:LOCAL$ {: el:str :}
   s" `" REASON:APPEND el REASON:APPEND
   s" ` to have a name of letters, digits, `_` or bytes above 127"
   REASON:APPEND
   text s" rename it to an OData identifier" FOUND-QUOTED ;

: DECLARED-KEY ( ^doc kind str -- )
   {: d:^ k:kind name:str :}
   d k d DOC-NAMESPACE @ name QUALIFIED-KEY ;

\ Whether T is this Schema's ComplexType when COMPLEX, else its EntityType;
\ each Schema holds its own copy of its namespace.
: SCHEMA-TYPE? ( ^doc ^entity-type bool -- bool )
   {: d:^ t:^ complex:bool :}
   t ENTITY-TYPE-COMPLEX @ complex xor if false exit then
   t ENTITY-TYPE-NAMESPACE @ STR:DATA d DOC-NAMESPACE @ STR:DATA = ;

\ This Schema's earlier EntityType NAME, or ComplexType when COMPLEX.
: FIRST-TYPE ( ^doc str bool -- nullable<entity-type> )
   {: d:^ name:str complex:bool :}
   d KIND-TYPE-NAME name DECLARED-KEY d FIND MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         {: t:^entity-type :}
         d t complex SCHEMA-TYPE? if t NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;

: TYPE-ELEMENT$ ( ^entity-type -- str )
   ENTITY-TYPE-COMPLEX @ if s" ComplexType" exit then s" EntityType" ;

: TYPE-REPEAT ( XML:reader ^doc ^entity-type -- XML:reader )
   {: d:^ t:^ :}
   t ENTITY-TYPE-NAME @ {: name:str :}
   d name s" BaseType" t ENTITY-TYPE-BASE-NAME @ SAME-ATTR
   d name t ENTITY-TYPE-ANNOTATIONS REPEAT-ANNOTATIONS
   d t TYPE-ELEMENT$ name t ENTITY-TYPE-BODY @ REPEAT-START ;

\ A schema's entity, complex, enumeration and defined types share one name
\ space.
: TYPE-TAKEN? ( ^doc str -- bool )
   {: d:^ name:str :}
   d KIND-TYPE-NAME name DECLARED-KEY d HELD?
   d KIND-ENUM-NAME name DECLARED-KEY d HELD? or
   d KIND-DEFINITION-NAME name DECLARED-KEY d HELD? or ;

: NEW-TYPE ( XML:reader ^doc str bool -- XML:reader )
   {: d:^ name:str complex:bool :}
   d name TYPE-TAKEN? if d name REPEATED then
   d DOC-ARENA @ TYPES-NEW {: t:^ :}
   name t ENTITY-TYPE-NAME !
   d DOC-NAMESPACE @ t ENTITY-TYPE-NAMESPACE !
   complex t ENTITY-TYPE-COMPLEX !
   d DOC-MODEL @ METADATA-VERSION @ t ENTITY-TYPE-VERSION !
   d HERE-AT t ENTITY-TYPE-OFFSET !
   d s" BaseType" OPTIONAL t ENTITY-TYPE-BASE-NAME !
   d t ENTITY-TYPE-ANNOTATIONS ATTR-ANNOTATIONS
   d DOC-TYPES @ t ENTITY-TYPE-NEXT !  t NULLABLE:SOME d DOC-TYPES !
   d KIND-TYPE-NAME name DECLARED-KEY d t REMEMBER-AT
   d DOC-MODEL @ t ENTITY-TYPE-MODEL !
   1 d DOC-TYPE-COUNT +!
   t d DOC-TYPE !
   NULLABLE:NONE d DOC-PROPERTY-LAST !
   NULLABLE:NONE d DOC-NAVIGATION-LAST !
   NULLABLE:NONE d DOC-KEY-REF-LAST !
   d BODY-OPEN
   d PHASE-TYPE-BODY ENTER ;

: TYPE-START ( XML:reader ^doc bool -- XML:reader )
   {: d:^ complex:bool :}
   d s" Name" NEED {: name:str :}
   d name complex FIRST-TYPE MATCH nullable
      none OF d name complex NEW-TYPE ENDOF
      some OF d swap TYPE-REPEAT ENDOF
   ;MATCH ;

\ T's own members only: a base type's are checked when the walk holds them.
: MEMBER-TAKEN? ( ^doc ^entity-type str -- bool )
   {: d:^ t:^ name:str :}
   d KIND-PROPERTY-NAME t name OWNED-KEY d HELD?
   d KIND-NAVIGATION-NAME t name OWNED-KEY d HELD? or ;

\ V, the value of NAME on the element EL at AT, as a boolean; rejected unless
\ true or false.
: BOOL-OF ( ^doc n str str str -- bool )
   {: d:^ at:n name:str el:str s:str :}
   s s" true" STR:= if true exit then
   s s" false" STR:= if false exit then
   d at PLACE
   s" `" REASON:APPEND name REASON:APPEND
   s" ` of `" REASON:APPEND el REASON:APPEND
   s" ` to be true or false" REASON:APPEND
   REASON:FOUND s QUOTE
   REASON:FIX s" set `" REASON:APPEND name REASON:APPEND
   s" ` to true or false" REASON:APPEND E-METADATA REASON:STOP ;

\ The boolean attribute NAME of the current element, DEFAULT when absent.
: BOOL-ATTR ( XML:reader ^doc str bool -- XML:reader bool )
   {: d:^ name:str default:bool :}
   d name ATTR$ 0= if drop default exit then
   {: v:str :}
   XML:LOCAL$ {: el:str :}
   d d HERE-AT name el v BOOL-OF ;

: NULLABLE ( XML:reader ^doc -- XML:reader bool )
   s" Nullable" true BOOL-ATTR ;

\ S's digits as a number, none for other text or a number past a cell.
: WHOLE-NUMBER ( str -- option<n> )
   {: s:str :}
   s STR:LEN 0= if OPTION:NONE exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ STR:DIGIT? 0= if drop OPTION:NONE exit then
      1+
   repeat drop
   s STR:>NUMBER? ;

\ The current element's MaxLength, none when absent or `max` in any case:
\ V4 spells it `max`, V2 `Max`.
: MAX-LENGTH ( XML:reader ^doc -- XML:reader option<n> )
   {: d:^ :}
   d s" MaxLength" ATTR$ 0= if drop OPTION:NONE exit then
   {: v:str :}
   v s" max" STR:=CI if OPTION:NONE exit then
   v WHOLE-NUMBER MATCH option
      none OF
         XML:LOCAL$ {: el:str :}
         d d HERE-AT PLACE
         s" `MaxLength` of `" REASON:APPEND el REASON:APPEND
         s" ` to be a whole number or `max`" REASON:APPEND
         REASON:FOUND v QUOTE
         REASON:FIX s" set `MaxLength` to a whole number or `max`" REASON:APPEND
         E-METADATA REASON:STOP
      ENDOF
      some OF OPTION:SOME ENDOF
   ;MATCH ;

: ADD-PROPERTY ( ^doc ^property -- )
   {: d:^ p:^ :}
   p NULLABLE:SOME {: it :}
   d DOC-PROPERTY-LAST @ MATCH nullable
      none OF it d DOC-TYPE @ ENTITY-TYPE-PROPERTIES ! ENDOF
      some OF it swap PROPERTY-NEXT ! ENDOF
   ;MATCH
   it d DOC-PROPERTY-LAST !
   d KIND-PROPERTY-NAME d DOC-TYPE @ p PROPERTY-NAME @ OWNED-KEY
   d p REMEMBER-AT ;

: PROPERTY-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name IDENTIFIER
   d d DOC-TYPE @ name MEMBER-TAKEN? if d name REPEATED then
   d DOC-ARENA @ PROPERTIES-NEW {: p:^ :}
   name p PROPERTY-NAME !
   d DOC-TYPE @ p PROPERTY-OWNER !
   d HERE-AT p PROPERTY-OFFSET !
   d s" Type" NEED p PROPERTY-TYPE !
   d NULLABLE p PROPERTY-NULLABLE !
   d MAX-LENGTH p PROPERTY-MAX-LENGTH !
   d s" ConcurrencyMode" ATTR$ if s" Fixed" STR:= else drop false then
   p PROPERTY-FIXED !
   d p PROPERTY-ANNOTATIONS ATTR-ANNOTATIONS
   d p ADD-PROPERTY
   p d DOC-PROPERTY !
   d PHASE-PROPERTY-BODY ENTER ;

: ADD-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   n NULLABLE:SOME {: it :}
   d DOC-NAVIGATION-LAST @ MATCH nullable
      none OF it d DOC-TYPE @ ENTITY-TYPE-NAVIGATIONS ! ENDOF
      some OF it swap NAVIGATION-NEXT ! ENDOF
   ;MATCH
   it d DOC-NAVIGATION-LAST !
   d KIND-NAVIGATION-NAME d DOC-TYPE @ n NAVIGATION-NAME @ OWNED-KEY
   d n REMEMBER-AT ;

: NAVIGATION-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name IDENTIFIER
   d d DOC-TYPE @ name MEMBER-TAKEN? if d name REPEATED then
   d DOC-ARENA @ NAVIGATIONS-NEW {: n:^ :}
   name n NAVIGATION-NAME !
   d DOC-TYPE @ n NAVIGATION-OWNER !
   d HERE-AT n NAVIGATION-OFFSET !
   d DOC-V2? if
      d s" Relationship" NEED n NAVIGATION-RELATIONSHIP !
      d s" FromRole" NEED n NAVIGATION-FROM-ROLE !
      d s" ToRole" NEED n NAVIGATION-TO-ROLE !
   else
      d s" Type" NEED n NAVIGATION-TYPE !
   then
   d n ADD-NAVIGATION
   d SKIP-START ;

: KEY-REF-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-ARENA @ KEY-REFS-NEW {: k:^ :}
   d s" Name" NEED k KEY-REF-NAME !
   d HERE-AT k KEY-REF-OFFSET !
   k NULLABLE:SOME {: it :}
   d DOC-KEY-REF-LAST @ MATCH nullable
      none OF it d DOC-TYPE @ ENTITY-TYPE-KEY ! ENDOF
      some OF it swap KEY-REF-NEXT ! ENDOF
   ;MATCH
   it d DOC-KEY-REF-LAST !
   d SKIP-START ;

: IN-TYPE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" Key" IS? if d PHASE-KEY ENTER exit then
   d d CSDL s" Property" IS? if d PROPERTY-START exit then
   d d CSDL s" NavigationProperty" IS? if d NAVIGATION-START exit then
   d SPACE-EDM4 s" Annotation" IS? if
      d d DOC-TYPE @ ENTITY-TYPE-ANNOTATIONS ANNOTATION-START exit
   then
   d SKIP-START ;

: IN-KEY ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" PropertyRef" IS? if d KEY-REF-START exit then
   d SKIP-START ;

: IN-PROPERTY ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Annotation" IS? if
      d d DOC-PROPERTY @ PROPERTY-ANNOTATIONS ANNOTATION-START exit
   then
   d SKIP-START ;

: ASSOCIATION-TAKEN? ( ^doc str -- bool )
   {: d:^ name:str :}
   d KIND-ASSOCIATION-NAME name DECLARED-KEY d HELD? ;

: ASSOCIATION-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name ASSOCIATION-TAKEN? if d name REPEATED then
   d DOC-ARENA @ ASSOCIATIONS-NEW {: a:^ :}
   name a ASSOCIATION-NAME !
   d DOC-NAMESPACE @ a ASSOCIATION-NAMESPACE !
   d HERE-AT a ASSOCIATION-OFFSET !
   d DOC-ASSOCIATIONS @ a ASSOCIATION-NEXT !  a NULLABLE:SOME d DOC-ASSOCIATIONS !
   d KIND-ASSOCIATION-NAME name DECLARED-KEY d a REMEMBER-AT
   a d DOC-ASSOCIATION !
   d PHASE-ASSOCIATION-BODY ENTER ;

: MULTIPLICITY ( XML:reader ^doc -- XML:reader bool )
   {: d:^ :}
   d s" Multiplicity" NEED$ {: v:str :}
   v s" *" STR:= if true exit then
   v s" 1" STR:= v s" 0..1" STR:= or if false exit then
   d PLACE-HERE s" `Multiplicity` of `End` to be 1, 0..1 or *" REASON:APPEND
   v s" set `Multiplicity` to 1, 0..1 or *" FOUND-QUOTED ;

\ The two `End` elements of EL NAME share ROLE.
: ROLE-TWICE ( str str str -- )
   {: el:str name:str role:str :}
   s" the two `End` elements of `" REASON:APPEND el REASON:APPEND s" ` " REASON:APPEND
   name QUOTE s"  to have different roles" REASON:APPEND
   role s" give one `End` the other role" FOUND-QUOTED ;

: END-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Role" NEED {: role:str :}
   d DOC-ASSOCIATION @ {: a:^ :}
   d a role FIND-END NULLABLE:SOME? if
      d PLACE-HERE
      s" Association" a ASSOCIATION-NAME @ role ROLE-TWICE
   then
   d DOC-ARENA @ ENDS-NEW {: e:^ :}
   role e ASSOCIATION-END-ROLE !
   d s" Type" NEED e ASSOCIATION-END-TYPE !
   d MULTIPLICITY e ASSOCIATION-END-MANY !
   d HERE-AT e ASSOCIATION-END-OFFSET !
   a ASSOCIATION-ENDS @ e ASSOCIATION-END-NEXT !  e NULLABLE:SOME a ASSOCIATION-ENDS !
   d KIND-END-ROLE a role OWNED-KEY d e REMEMBER-AT
   d SKIP-START ;

: IN-ASSOCIATION ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" End" IS? if d END-START exit then
   d SKIP-START ;

: CONTAINER-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d DOC-CONTAINERS @ 0<> if
      d PLACE-HERE s" no `EntityContainer` after the first" REASON:APPEND
      name s" move its contents into the first and remove it" FOUND-QUOTED
   then
   1 d DOC-CONTAINERS !
   name d DOC-CONTAINER !
   d DOC-NAMESPACE @ d DOC-CONTAINER-NAMESPACE !
   d PHASE-CONTAINER ENTER ;

: NAME-TAKEN? ( ^doc str -- bool )
   {: d:^ name:str :}
   d name FIND-SET NULLABLE:SOME?
   d name MEMBER? or ;

: ADD-MEMBER ( ^doc str -- )
   {: d:^ name:str :}
   d KIND-MEMBER-NAME name NAME-KEY d 0 REMEMBER ;

: ADD-SINGLETON ( XML:reader ^doc str -- XML:reader )
   {: d:^ name:str :}
   d KIND-SINGLETON-NAME name NAME-KEY d 0 REMEMBER
   d DOC-ARENA @ SINGLETONS-NEW {: s:^ :}
   name s SINGLETON-NAME !
   d s" Type" NEED s SINGLETON-TYPE-NAME !
   d HERE-AT s SINGLETON-OFFSET !
   d DOC-SINGLETONS @ s SINGLETON-NEXT !
   s NULLABLE:SOME d DOC-SINGLETONS ! ;

\ Indexes NAME, a container child's but a set's, rejecting it when a set or
\ another child holds it.
: ADD-NAMED ( XML:reader ^doc str -- XML:reader )
   {: d:^ name:str :}
   d name NAME-TAKEN? if d name REPEATED then
   d name ADD-MEMBER ;

: SINGLETON-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name IDENTIFIER
   d name ADD-NAMED
   d name ADD-SINGLETON
   d SKIP-START ;

\ A V4 import's target is its attribute ATTR, Action or Function.
: IMPORT-START ( XML:reader ^doc str -- XML:reader )
   {: d:^ attr:str :}
   d s" Name" NEED {: name:str :}
   d name ADD-NAMED
   d DOC-ARENA @ IMPORTS-NEW {: i:^ :}
   name i OPERATION-IMPORT-NAME !
   d attr NEED i OPERATION-IMPORT-TARGET !
   d DOC-MODEL @ METADATA-IMPORTS {: list:^ :}
   list @ i OPERATION-IMPORT-NEXT !  i NULLABLE:SOME list !
   d SKIP-START ;

\ The holder of an operation NAME's parameters.
: PARAMETER-HOLDER ( ^doc str -- ^entity-type )
   {: d:^ name:str :}
   d DOC-ARENA @ TYPES-NEW {: t:^ :}
   name t ENTITY-TYPE-NAME !
   d DOC-NAMESPACE @ t ENTITY-TYPE-NAMESPACE !
   true t ENTITY-TYPE-COMPLEX !
   d DOC-MODEL @ METADATA-VERSION @ t ENTITY-TYPE-VERSION !
   d DOC-MODEL @ t ENTITY-TYPE-MODEL !
   t ;

: ADD-OPERATION ( ^doc ^operation -- )
   {: d:^ o:^ :}
   o NULLABLE:SOME {: it :}
   d DOC-OPERATION-LAST @ MATCH nullable
      none OF it d DOC-MODEL @ METADATA-OPERATIONS ! ENDOF
      some OF it swap OPERATION-NEXT ! ENDOF
   ;MATCH
   it d DOC-OPERATION-LAST ! ;

\ The operation NAME, an action when ACTION, made the open one and entered.
: NEW-OPERATION ( XML:reader ^doc str bool -- XML:reader ^operation )
   {: d:^ name:str action:bool :}
   d DOC-ARENA @ OPERATIONS-NEW {: o:^ :}
   name o OPERATION-NAME !
   d DOC-NAMESPACE @ o OPERATION-NAMESPACE !
   d DOC-ALIAS @ o OPERATION-ALIAS !
   action o OPERATION-ACTION !
   d HERE-AT o OPERATION-OFFSET !
   d name PARAMETER-HOLDER o OPERATION-HOLDER !
   d o ADD-OPERATION
   o d DOC-OPERATION !
   NULLABLE:NONE d DOC-PARAMETER-LAST !
   0 d DOC-PARAMETER-COUNT !
   d PHASE-OPERATION-BODY ENTER
   o ;

: DATA-SERVICES-METADATA$ ( -- str )
   s" http://schemas.microsoft.com/ado/2007/08/dataservices/metadata" ;

public

\ The namespace URI of SAP's V2 attributes, such as sap:label, the
\ namespace PROPERTY-ANNOTATION$ takes for them.
: SAP-DATA$ ( -- str ) s" http://www.sap.com/Protocols/SAPData" ;

\ The namespace of SAP's Common vocabulary, the namespace
\ PROPERTY-ANNOTATION$ takes for its V4 terms, such as IsUpperCase.
: SAP-COMMON$ ( -- str ) s" com.sap.vocabularies.Common.v1" ;

private

\ The V2 attribute LOCAL in the namespace URI, kept; empty when absent.
: V2-ATTR ( XML:reader ^doc str str -- XML:reader str )
   {: d:^ uri:str local:str :}
   XML:ATTR-RESET
   begin XML:ATTR-NEXT while
      XML:ATTR-LOCAL$ local STR:= if
         d CLEARED XML:ATTR-URI
         d SCRATCH$ uri STR:= if
            d ATTR-TEXT$ {: v:str :} d v KEEP exit
         then
      then
   repeat
   d d SCRATCH$ STR:DATA 0 >str KEEP ;

\ A V2 FunctionImport, a container child and an operation.
: FUNCTION-IMPORT-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name ADD-NAMED
   d name false NEW-OPERATION {: o:^ :}
   d DATA-SERVICES-METADATA$ s" HttpMethod" V2-ATTR o OPERATION-METHOD !
   d SAP-DATA$ s" action-for" V2-ATTR o OPERATION-ACTION-FOR-NAME ! ;

\ A V4 Action, when ACTION, or Function.
: OPERATION-START ( XML:reader ^doc bool -- XML:reader )
   {: d:^ action:bool :}
   d s" Name" NEED {: name:str :}
   d name action NEW-OPERATION {: o:^ :}
   d s" IsBound" false BOOL-ATTR o OPERATION-BOUND ! ;

: ADD-PARAMETER ( ^doc ^parameter -- )
   {: d:^ r:^ :}
   r NULLABLE:SOME {: it :}
   d DOC-PARAMETER-LAST @ MATCH nullable
      none OF it d DOC-OPERATION @ OPERATION-PARAMETERS ! ENDOF
      some OF it swap PARAMETER-NEXT ! ENDOF
   ;MATCH
   it d DOC-PARAMETER-LAST ! ;

\ A bound operation's first Parameter gives its binding type; another is a
\ property of its holder.
: PARAMETER-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-OPERATION @ {: o:^ :}
   d s" Name" NEED {: name:str :}
   d s" Type" NEED {: type:str :}
   1 d DOC-PARAMETER-COUNT +!
   o OPERATION-BOUND @ d DOC-PARAMETER-COUNT @ 1 = and if
      type o OPERATION-BINDING-TYPE ! d SKIP-START exit
   then
   d DOC-ARENA @ PROPERTIES-NEW {: p:^ :}
   name p PROPERTY-NAME !
   type p PROPERTY-TYPE !
   d s" Nullable" d DOC-V2? 0= BOOL-ATTR p PROPERTY-NULLABLE !
   d MAX-LENGTH p PROPERTY-MAX-LENGTH !
   o OPERATION-HOLDER @ p PROPERTY-OWNER !
   true p PROPERTY-PARAMETER !
   d HERE-AT p PROPERTY-OFFSET !
   d DOC-ARENA @ PARAMETERS-NEW {: r:^ :}
   p r PARAMETER-PROPERTY !
   d r ADD-PARAMETER
   p d DOC-PROPERTY !
   d PHASE-PARAMETER-BODY ENTER ;

: IN-OPERATION ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" Parameter" IS? if d PARAMETER-START exit then
   d SKIP-START ;

: IN-PARAMETER ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Annotation" IS? if
      d d DOC-PROPERTY @ PROPERTY-ANNOTATIONS OPTIONAL-START exit
   then
   d SKIP-START ;

: ADD-SET ( ^doc ^entity-set -- )
   {: d:^ s:^ :}
   s NULLABLE:SOME {: it :}
   d DOC-SET-LAST @ MATCH nullable
      none OF it d DOC-MODEL @ METADATA-SETS ! ENDOF
      some OF it swap ENTITY-SET-NEXT ! ENDOF
   ;MATCH
   it d DOC-SET-LAST !
   d KIND-SET-NAME s ENTITY-SET-NAME @ NAME-KEY d s REMEMBER-AT ;

: SET-REPEAT ( XML:reader ^doc ^entity-set -- XML:reader )
   {: d:^ s:^ :}
   s ENTITY-SET-NAME @ {: name:str :}
   d name s" EntityType" s ENTITY-SET-TYPE-NAME @ SAME-ATTR
   d name s ENTITY-SET-ANNOTATIONS REPEAT-ANNOTATIONS
   d s" EntitySet" name s ENTITY-SET-BODY @ REPEAT-START ;

: NEW-SET ( XML:reader ^doc str -- XML:reader )
   {: d:^ name:str :}
   d name MEMBER? if d name REPEATED then
   d DOC-ARENA @ SETS-NEW {: s:^ :}
   name s ENTITY-SET-NAME !
   d s" EntityType" NEED s ENTITY-SET-TYPE-NAME !
   d HERE-AT s ENTITY-SET-OFFSET !
   d s ENTITY-SET-ANNOTATIONS ATTR-ANNOTATIONS
   d s ADD-SET
   s d DOC-SET !
   d BODY-OPEN
   d PHASE-SET-BODY ENTER ;

: SET-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name IDENTIFIER
   d name FIND-SET MATCH nullable
      none OF d name NEW-SET ENDOF
      some OF d swap SET-REPEAT ENDOF
   ;MATCH ;

: ASSOCIATION-SET-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name NAME-TAKEN? if d name REPEATED then
   d name ADD-MEMBER
   d DOC-ARENA @ ASSOCIATION-SETS-NEW {: a:^ :}
   name a ASSOCIATION-SET-NAME !
   d s" Association" NEED a ASSOCIATION-SET-ASSOCIATION-NAME !
   d HERE-AT a ASSOCIATION-SET-OFFSET !
   d DOC-ASSOCIATION-SETS @ a ASSOCIATION-SET-NEXT !
   a NULLABLE:SOME d DOC-ASSOCIATION-SETS !
   a d DOC-ASSOCIATION-SET !
   d PHASE-SET-PAIRS ENTER ;

: IN-CONTAINER ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" EntitySet" IS? if d SET-START exit then
   d d CSDL s" AssociationSet" IS? if d ASSOCIATION-SET-START exit then
   d d CSDL s" FunctionImport" IS? if
      d DOC-V2? if d FUNCTION-IMPORT-START else d s" Function" IMPORT-START then
      exit
   then
   d d CSDL s" ActionImport" IS? if d s" Action" IMPORT-START exit then
   d d CSDL s" Singleton" IS? if d SINGLETON-START exit then
   d SKIP-START ;

\ The set's binding of a path under `binding-path` is the newest, under
\ `binding-second` the one before it: the first two in DOC-BINDINGS.
: ADD-BINDING ( ^doc ^binding -- )
   {: d:^ b:^ :}
   b BINDING-SET @ b BINDING-PATH @ {: s:^ p:str :}
   d KIND-BINDING-PATH s p OWNED-KEY d FIND MATCH nullable
      none OF ENDOF
      some OF {: old:^binding :} d KIND-BINDING-SECOND s p OWNED-KEY d old REMEMBER-AT ENDOF
   ;MATCH
   d KIND-BINDING-PATH s p OWNED-KEY d b REMEMBER-AT ;

: BINDING-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-ARENA @ BINDINGS-NEW {: b:^ :}
   d DOC-SET @ b BINDING-SET !
   d s" Path" NEED b BINDING-PATH !
   d s" Target" NEED b BINDING-TARGET-NAME !
   d HERE-AT b BINDING-OFFSET !
   d DOC-BINDINGS @ b BINDING-NEXT !  b NULLABLE:SOME d DOC-BINDINGS !
   d b ADD-BINDING
   d SKIP-START ;

: TERM-NAME$ ( capability -- str )
   MATCH capability
      filter OF s" FilterRestrictions" ENDOF
      sort OF s" SortRestrictions" ENDOF
      read OF s" ReadRestrictions" ENDOF
      update OF s" UpdateRestrictions" ENDOF
      insert OF s" InsertRestrictions" ENDOF
   ;MATCH ;

\ `-` is no PropertyValue's name: a member named so is not read.
: ALLOWED-NAME$ ( capability -- str )
   MATCH capability
      filter OF s" Filterable" ENDOF
      sort OF s" Sortable" ENDOF
      read OF s" Readable" ENDOF
      update OF s" Updatable" ENDOF
      insert OF s" -" ENDOF
   ;MATCH ;

: PATHS-NAME$ ( capability -- str )
   MATCH capability
      filter OF s" NonFilterableProperties" ENDOF
      sort OF s" NonSortableProperties" ENDOF
      read OF s" -" ENDOF
      update OF s" NonUpdatableProperties" ENDOF
      insert OF s" NonInsertableProperties" ENDOF
   ;MATCH ;

: REQUIRES-NAME$ ( capability -- str )
   MATCH capability
      filter OF s" RequiresFilter" ENDOF
      sort OF s" -" ENDOF
      read OF s" -" ENDOF
      update OF s" -" ENDOF
      insert OF s" -" ENDOF
   ;MATCH ;

: REQUIRED-NAME$ ( capability -- str )
   MATCH capability
      filter OF s" RequiredProperties" ENDOF
      sort OF s" -" ENDOF
      read OF s" -" ENDOF
      update OF s" -" ENDOF
      insert OF s" RequiredProperties" ENDOF
   ;MATCH ;

: NAVIGATIONS$ ( -- str ) s" NavigationRestrictions" ;

\ The capability whose restriction term is named TAIL, and whether one is.
: CAPABILITY-OF ( str -- capability bool )
   {: tail:str :}
   tail CAPABILITY-FILTER TERM-NAME$ STR:= if CAPABILITY-FILTER true exit then
   tail CAPABILITY-SORT TERM-NAME$ STR:= if CAPABILITY-SORT true exit then
   tail CAPABILITY-READ TERM-NAME$ STR:= if CAPABILITY-READ true exit then
   tail CAPABILITY-UPDATE TERM-NAME$ STR:= if CAPABILITY-UPDATE true exit then
   tail CAPABILITY-INSERT TERM-NAME$ STR:= if CAPABILITY-INSERT true exit then
   CAPABILITY-FILTER false ;

: RESTRICTION-TERM? ( XML:reader ^doc -- XML:reader bool )
   {: d:^ :}
   d s" Term" ATTR$ 0= if drop false exit then
   QUALIFIER {: q:str tail:str :}
   tail CAPABILITY-OF nip tail NAVIGATIONS$ STR:= or ;

\ A restriction of C, its term's namespace Q, onto LIST, read in
\ restriction-body, whose end returns to the open phase.
: NEW-RESTRICTION ( XML:reader ^doc capability str ^nullable<restriction> -- XML:reader )
   {: d:^ c:capability q:str list:^ :}
   d DOC-ARENA @ RESTRICTIONS-NEW {: r:^ :}
   c r RESTRICTION-CAPABILITY !
   q r RESTRICTION-NAMESPACE !
   true r RESTRICTION-ALLOWED !
   list @ r RESTRICTION-NEXT !  r NULLABLE:SOME list !
   r d DOC-RESTRICTION !
   d DOC-PHASE @ d DOC-HOME !
   d PHASE-RESTRICTION-BODY ENTER ;

\ A NavigationRestrictions, its term's namespace Q, whose entries'
\ InsertRestrictions go onto LIST, read in navigation-body.
: NAVIGATIONS-START ( XML:reader ^doc str ^nullable<restriction> -- XML:reader )
   {: d:^ q:str list:^ :}
   list d DOC-NESTED !
   q d DOC-NESTED-NAMESPACE !
   d DOC-PHASE @ d DOC-OUTER !
   d PHASE-NAVIGATION-BODY ENTER ;

\ A restriction term with no Qualifier onto LIST, read in restriction-body,
\ and a NavigationRestrictions in navigation-body; any other Annotation is
\ read past.
: RESTRICTION-START ( XML:reader ^doc ^nullable<restriction> -- XML:reader )
   {: d:^ list:^ :}
   s" Qualifier" FIND-ATTR if d SKIP-START exit then
   d TERM-OF {: q:str tail:str :}
   tail NAVIGATIONS$ STR:= if d q list NAVIGATIONS-START exit then
   tail CAPABILITY-OF 0= if drop d SKIP-START exit then
   {: c:capability :}
   d c q list NEW-RESTRICTION ;

: IN-SET ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" NavigationPropertyBinding" IS? if d BINDING-START exit then
   d SPACE-EDM4 s" Annotation" IS? if
      d d DOC-SET @ ENTITY-SET-RESTRICTIONS RESTRICTION-START exit
   then
   d SKIP-START ;

: SET-END-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-ARENA @ SET-ENDS-NEW {: e:^ :}
   d s" Role" NEED e SET-END-ROLE !
   d s" EntitySet" NEED e SET-END-SET-NAME !
   d HERE-AT e SET-END-OFFSET !
   d DOC-ASSOCIATION-SET @ {: a:^ :}
   a ASSOCIATION-SET-ENDS @ e SET-END-NEXT !  e NULLABLE:SOME a ASSOCIATION-SET-ENDS !
   d SKIP-START ;

: IN-SET-PAIRS ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" End" IS? if d SET-END-START exit then
   d SKIP-START ;

: BLOCK-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   s" Qualifier" FIND-ATTR if d SKIP-START exit then
   d DOC-ARENA @ BLOCKS-NEW {: b:^ :}
   d s" Target" NEED b BLOCK-TARGET !
   d DOC-BLOCKS @ b BLOCK-NEXT !  b NULLABLE:SOME d DOC-BLOCKS !
   b d DOC-BLOCK !
   d PHASE-ANNOTATIONS ENTER ;

\ An Annotation with a value attribute is a constant one, whatever its term.
: IN-ANNOTATIONS ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Annotation" IS? if
      d OPTIONAL-TERM? if
         d d DOC-BLOCK @ BLOCK-OPTIONAL OPTIONAL-START exit
      then
      FIND-VALUE 0= if d RESTRICTION-TERM? if
         d d DOC-BLOCK @ BLOCK-RESTRICTIONS RESTRICTION-START exit
      then then
      d d DOC-BLOCK @ BLOCK-ANNOTATIONS ANNOTATION-START exit
   then
   d SKIP-START ;

: ENUM-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name TYPE-TAKEN? if d name REPEATED then
   d DOC-ARENA @ ENUM-TYPES-NEW {: e:^ :}
   name e ENUM-TYPE-NAME !
   d DOC-NAMESPACE @ e ENUM-TYPE-NAMESPACE !
   d s" IsFlags" false BOOL-ATTR e ENUM-TYPE-FLAGS !
   d KIND-ENUM-NAME name DECLARED-KEY d e REMEMBER-AT
   e d DOC-ENUM-TYPE !
   d PHASE-ENUM-BODY ENTER ;

: ENUM-MEMBER-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-ARENA @ ENUM-MEMBERS-NEW {: m:^ :}
   d s" Name" NEED m ENUM-MEMBER-NAME !
   d DOC-ENUM-TYPE @ {: e:^ :}
   e ENUM-TYPE-MEMBERS @ m ENUM-MEMBER-NEXT !  m NULLABLE:SOME e ENUM-TYPE-MEMBERS !
   d SKIP-START ;

: IN-ENUM ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Member" IS? if d ENUM-MEMBER-START exit then
   d SKIP-START ;

: DEFINITION-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Name" NEED {: name:str :}
   d name TYPE-TAKEN? if d name REPEATED then
   d DOC-NAMES @ DEFINITIONS-NEW {: t:^ :}
   d s" UnderlyingType" NEED t TYPE-DEFINITION-UNDERLYING !
   d MAX-LENGTH t TYPE-DEFINITION-MAX-LENGTH !
   d KIND-DEFINITION-NAME name DECLARED-KEY d t REMEMBER-AT
   d SKIP-START ;

: IN-SCHEMA ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d d CSDL s" EntityType" IS? if d false TYPE-START exit then
   d d CSDL s" ComplexType" IS? if d true TYPE-START exit then
   d d CSDL s" Association" IS? if d ASSOCIATION-START exit then
   d d CSDL s" EntityContainer" IS? if d CONTAINER-START exit then
   d SPACE-EDM4 s" Annotations" IS? if d BLOCK-START exit then
   d SPACE-EDM4 s" EnumType" IS? if d ENUM-START exit then
   d SPACE-EDM4 s" TypeDefinition" IS? if d DEFINITION-START exit then
   d SPACE-EDM4 s" Action" IS? if d true OPERATION-START exit then
   d SPACE-EDM4 s" Function" IS? if d false OPERATION-START exit then
   d SKIP-START ;

: IN-RESTRICTION ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Record" IS? if d PHASE-RECORD ENTER exit then
   d SKIP-START ;

\ B into the flag member the open PropertyValue fills; a paths member never
\ reaches here.
: FLAG! ( bool ^doc -- )
   {: b:bool d:^ :}
   d DOC-RESTRICTION @ {: r:^restriction :}
   d DOC-MEMBER @ MATCH member
      allowed OF b r RESTRICTION-ALLOWED ! ENDOF
      required OF b r RESTRICTION-REQUIRED ! ENDOF
      excluded OF ENDOF
      required-paths OF ENDOF
   ;MATCH ;

\ A flag member's Bool attribute is read here, a Bool element in bool-value.
: FLAG-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   s" Bool" FIND-ATTR 0= if d PHASE-BOOL-VALUE ENTER exit then
   d s" Bool" true BOOL-ATTR d FLAG!
   d SKIP-START ;

\ The PropertyValue name of member M of a restriction of C.
: MEMBER-NAME$ ( member capability -- str )
   {: m:member c:capability :}
   m MATCH member
      allowed OF c ALLOWED-NAME$ ENDOF
      excluded OF c PATHS-NAME$ ENDOF
      required OF c REQUIRES-NAME$ ENDOF
      required-paths OF c REQUIRED-NAME$ ENDOF
   ;MATCH ;

\ The member of a restriction of C the PropertyValue NAME fills, and whether
\ one does.
: MEMBER-OF ( str capability -- member bool )
   {: name:str c:capability :}
   name MEMBER-ALLOWED c MEMBER-NAME$ STR:= if MEMBER-ALLOWED true exit then
   name MEMBER-EXCLUDED c MEMBER-NAME$ STR:= if MEMBER-EXCLUDED true exit then
   name MEMBER-REQUIRED c MEMBER-NAME$ STR:= if MEMBER-REQUIRED true exit then
   name MEMBER-REQUIRED-PATHS c MEMBER-NAME$ STR:= if
      MEMBER-REQUIRED-PATHS true exit
   then
   MEMBER-ALLOWED false ;

\ Where R's offset of the first PropertyValue giving M is.
: GIVEN-AT ( ^restriction member -- ^n )
   {: r:^ m:member :}
   m MATCH member
      allowed OF r RESTRICTION-ALLOWED-AT ENDOF
      excluded OF r RESTRICTION-PATHS-AT ENDOF
      required OF r RESTRICTION-REQUIRED-AT ENDOF
      required-paths OF r RESTRICTION-REQUIRED-PATHS-AT ENDOF
   ;MATCH ;

: PROPERTY-VALUE-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" Property" ATTR$ drop {: name:str :}
   d DOC-RESTRICTION @ {: r:^restriction :}
   name r RESTRICTION-CAPABILITY @ MEMBER-OF 0= if drop d SKIP-START exit then
   {: m:member :}
   m d DOC-MEMBER !
   r m GIVEN-AT @ 0<> r RESTRICTION-TWICE-AT @ 0= and if
      d HERE-AT r RESTRICTION-TWICE-AT ! m r RESTRICTION-TWICE !
   then
   r m GIVEN-AT @ 0= if d HERE-AT r m GIVEN-AT ! then
   m MATCH member
      allowed OF d FLAG-START ENDOF
      required OF d FLAG-START ENDOF
      excluded OF d PHASE-PATHS-VALUE ENTER ENDOF
      required-paths OF d PHASE-PATHS-VALUE ENTER ENDOF
   ;MATCH ;

: IN-RECORD ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" PropertyValue" IS? if d PROPERTY-VALUE-START exit then
   d SKIP-START ;

: IN-PATHS-VALUE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Collection" IS? if d PHASE-PATHS ENTER exit then
   d SKIP-START ;

: TEXT-START ( XML:reader ^doc phase -- XML:reader )
   {: d:^ p:phase :}
   d CLEARED drop
   d p ENTER ;

: IN-PATHS ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" PropertyPath" IS? if d PHASE-PATH-TEXT TEXT-START exit then
   d SKIP-START ;

: IN-BOOL-VALUE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Bool" IS? if d PHASE-BOOL-TEXT TEXT-START exit then
   d SKIP-START ;

\ A NavigationRestrictions: its Record's RestrictedProperties, a Collection
\ of entries, each a Record of a NavigationProperty and the InsertRestrictions
\ read for it; any other element is read past.

\ P at the element NAME, read past at any other.
: ONLY ( XML:reader ^doc str phase -- XML:reader )
   {: d:^ name:str p:phase :}
   d SPACE-EDM4 name IS? if d p ENTER exit then
   d SKIP-START ;

\ Whether the start tag is a PropertyValue of the Property NAME.
: VALUE? ( XML:reader ^doc str -- XML:reader bool )
   {: d:^ name:str :}
   d SPACE-EDM4 s" PropertyValue" IS? 0= if false exit then
   d s" Property" ATTR$ drop name STR:= ;

: IN-NAVIGATION-RECORD ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" RestrictedProperties" VALUE? if d PHASE-RESTRICTED-VALUE ENTER exit then
   d SKIP-START ;

\ An entry's InsertRestrictions go onto the list before `mark`.
: ENTRY-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-NESTED @ @ d DOC-MARK !
   s" " d DOC-NESTED-PATH !
   d PHASE-RESTRICTED-RECORD ENTER ;

: IN-RESTRICTED ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" Record" IS? if d ENTRY-START exit then
   d SKIP-START ;

\ A NavigationProperty's path, given as an attribute or in an element.
: NAVIGATION-PATH-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   s" NavigationPropertyPath" FIND-ATTR 0= if
      d PHASE-NAVIGATION-VALUE ENTER exit
   then
   d ATTR-TEXT$ d swap KEEP d DOC-NESTED-PATH !
   d SKIP-START ;

: IN-NAVIGATION-VALUE ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d SPACE-EDM4 s" NavigationPropertyPath" IS? if
      d PHASE-NAVIGATION-TEXT TEXT-START exit
   then
   d SKIP-START ;

: IN-RESTRICTED-RECORD ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d s" NavigationProperty" VALUE? if d NAVIGATION-PATH-START exit then
   d s" InsertRestrictions" VALUE? if
      d CAPABILITY-INSERT d DOC-NESTED-NAMESPACE @ d DOC-NESTED @
      NEW-RESTRICTION exit
   then
   d SKIP-START ;

\ The entry's restrictions take its path; an entry with none is dropped.
: ENTRY-END ( ^doc -- )
   {: d:^ :}
   d DOC-NESTED @ {: list:^ :}
   d DOC-MARK @ {: mark :}
   d DOC-NESTED-PATH @ {: path:str :}
   path STR:LEN 0= if mark list ! exit then
   list @ begin
      dup mark = if false else
         MATCH nullable
            none OF NULLABLE:NONE false ENDOF
            some OF
               {: r:^restriction :}
               path r RESTRICTION-NAVIGATION !  r RESTRICTION-NEXT @ true
            ENDOF
         ;MATCH
      then
   while repeat drop ;

\ Rejects an element inside EL, whose value is text.
: NOT-TEXT ( XML:reader ^doc str -- XML:reader )
   {: d:^ el:str :}
   d PLACE-HERE s" text in `" REASON:APPEND el REASON:APPEND s" `" REASON:APPEND
   s" an element" s" write the value as text" FOUND ;

\ A start tag: its namespace is classified, then the open phase takes it;
\ scratch holds the URI until the tag's first attribute is decoded.
: CLASSIFY ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d CLEARED XML:URI
   d SCRATCH$ SPACE-OF d DOC-SPACE ! ;

: ON-START ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d CLASSIFY
   d DOC-PHASE @ MATCH phase
      document OF d IN-DOCUMENT ENDOF
      edmx OF d IN-EDMX ENDOF
      reference OF d IN-REFERENCE ENDOF
      data-services OF d IN-DATA-SERVICES ENDOF
      schema OF d IN-SCHEMA ENDOF
      type-body OF d IN-TYPE ENDOF
      key OF d IN-KEY ENDOF
      property-body OF d IN-PROPERTY ENDOF
      container OF d IN-CONTAINER ENDOF
      set-body OF d IN-SET ENDOF
      association-body OF d IN-ASSOCIATION ENDOF
      set-pairs OF d IN-SET-PAIRS ENDOF
      annotations OF d IN-ANNOTATIONS ENDOF
      enum-body OF d IN-ENUM ENDOF
      restriction-body OF d IN-RESTRICTION ENDOF
      record OF d IN-RECORD ENDOF
      paths-value OF d IN-PATHS-VALUE ENDOF
      paths OF d IN-PATHS ENDOF
      path-text OF d s" PropertyPath" NOT-TEXT ENDOF
      bool-value OF d IN-BOOL-VALUE ENDOF
      bool-text OF d s" Bool" NOT-TEXT ENDOF
      navigation-body OF d s" Record" PHASE-NAVIGATION-RECORD ONLY ENDOF
      navigation-record OF d IN-NAVIGATION-RECORD ENDOF
      restricted-value OF d s" Collection" PHASE-RESTRICTED ONLY ENDOF
      restricted OF d IN-RESTRICTED ENDOF
      restricted-record OF d IN-RESTRICTED-RECORD ENDOF
      navigation-value OF d IN-NAVIGATION-VALUE ENDOF
      navigation-text OF d s" NavigationPropertyPath" NOT-TEXT ENDOF
      operation-body OF d IN-OPERATION ENDOF
      parameter-body OF d IN-PARAMETER ENDOF
      annotation-body OF d IN-ANNOTATION ENDOF
      repeated OF d DEEPER ENDOF
      skip OF d DEEPER ENDOF
   ;MATCH ;

\ A PropertyPath's, Bool's or NavigationPropertyPath's text, which may come
\ in several text and CDATA events, is collected in the scratch; other text
\ is read past.
: ON-TEXT ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   d DOC-PHASE @ {: p:phase :}
   p PHASE-PATH-TEXT PHASE-EQ p PHASE-BOOL-TEXT PHASE-EQ or
   p PHASE-NAVIGATION-TEXT PHASE-EQ or 0= if exit then
   d DOC-SCRATCH @ XML:TEXT ;

\ P onto LIST.
: PATH+ ( ^path ^nullable<path> -- )
   {: p:^ list:^ :}
   list @ p PATH-NEXT !  p NULLABLE:SOME list ! ;

\ LIST, from its first, reversed.
: REVERSED ( nullable<path> -- nullable<path> )
   NULLABLE:NONE swap begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            {: p:^path :}
            p PATH-NEXT @ swap p PATH-NEXT !  p NULLABLE:SOME swap true
         ENDOF
      ;MATCH
   while repeat drop ;

\ The paths member the open PropertyValue fills, read onto its list's front,
\ in the document's order.
: PATHS-END ( ^doc -- )
   {: d:^ :}
   d DOC-RESTRICTION @ {: r:^restriction :}
   d DOC-MEMBER @ MATCH member
      excluded OF r RESTRICTION-PATHS @ REVERSED r RESTRICTION-PATHS ! ENDOF
      required-paths OF
         r RESTRICTION-REQUIRED-PATHS @ REVERSED
         r RESTRICTION-REQUIRED-PATHS !
      ENDOF
      allowed OF ENDOF
      required OF ENDOF
   ;MATCH ;

\ The path read onto the paths member the open PropertyValue fills; a flag
\ member is never in paths-value.
: PATH-END ( ^doc -- )
   {: d:^ :}
   d DOC-ARENA @ PATHS-NEW {: p:^ :}
   d d SCRATCH$ KEEP p PATH-TEXT !
   d DOC-RESTRICTION @ {: r:^restriction :}
   d DOC-MEMBER @ MATCH member
      excluded OF p r RESTRICTION-PATHS PATH+ ENDOF
      required-paths OF p r RESTRICTION-REQUIRED-PATHS PATH+ ENDOF
      allowed OF ENDOF
      required OF ENDOF
   ;MATCH ;

: BOOL-END ( ^doc -- )
   {: d:^ :}
   d d HERE-AT s" Bool" s" PropertyValue" d SCRATCH$ BOOL-OF
   d FLAG! ;

\ The content, which closes where its end event starts, kept.
: BODY-KEPT ( ^doc -- ^body )
   {: d:^ :}
   d DOC-ARENA @ BODIES-NEW {: b:^ :}
   d DOC-OFFSET @ {: at:n :}
   at d DOC-BODY-START @ - b BODY-LEN !
   d d at BODY-CLOSE KEEP b BODY-SHA !
   b ;

: BODY-END ( ^doc phase -- )
   {: d:^ p:phase :}
   p PHASE-TYPE-BODY PHASE-EQ if d BODY-KEPT d DOC-TYPE @ ENTITY-TYPE-BODY ! then
   p PHASE-SET-BODY PHASE-EQ if d BODY-KEPT d DOC-SET @ ENTITY-SET-BODY ! then ;

: ON-END ( ^doc -- )
   {: d:^ :}
   d DOC-PHASE @ {: p:phase :}
   p PHASE-SKIP PHASE-EQ if d SHALLOWER exit then
   p PHASE-REPEATED PHASE-EQ if d REPEAT-END exit then
   d p BODY-END
   p PHASE-PATH-TEXT PHASE-EQ if d PATH-END then
   p PHASE-BOOL-TEXT PHASE-EQ if d BOOL-END then
   p PHASE-NAVIGATION-TEXT PHASE-EQ if
      d d SCRATCH$ KEEP d DOC-NESTED-PATH !
   then
   p PHASE-RESTRICTED-RECORD PHASE-EQ if d ENTRY-END then
   p PHASE-PATHS-VALUE PHASE-EQ if d PATHS-END then
   p PHASE-ANNOTATION-BODY PHASE-EQ if d HELD-END then
   d d p PARENT ENTER ;

\ One event; false at the end of the document.
: STEP ( XML:reader ^doc -- XML:reader bool )
   {: d:^ :}
   XML:NEXT {: k:XML:kind :}
   XML:RAW LEN>N d DOC-EVENT-LEN ! OFF>N d DOC-OFFSET !
   k MATCH XML:kind
      start OF d ON-START true ENDOF
      end OF d ON-END true ENDOF
      text OF d ON-TEXT true ENDOF
      comment OF true ENDOF
      pi OF true ENDOF
      cdata OF d ON-TEXT true ENDOF
      eof OF false ENDOF
   ;MATCH ;

: EVENTS ( XML:reader ^doc -- XML:reader )
   {: d:^ :}
   begin d STEP while repeat ;

\ RESOLVE: every name the document gives resolves to its record, or the
\ document is rejected at the element that holds the name.
\ Opens the text at the type T with its `BaseType`.
: BASE-PLACE ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   d t ENTITY-TYPE-OFFSET @ PLACE
   s" `BaseType` of `" REASON:APPEND t TYPE-ELEMENT$ REASON:APPEND s" ` " REASON:APPEND
   t ENTITY-TYPE-NAME @ QUOTE ;

: BASE ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-BASE-NAME @ {: bn:str :}
   bn STR:LEN 0= if exit then
   d bn FIND-TYPE dup NULLABLE:SOME? 0= if
      drop d t BASE-PLACE
      s"  to name a type the document declares" REASON:APPEND
      bn s" declare that type, or name one the document declares" FOUND-QUOTED
   then
   t ENTITY-TYPE-BASE ! ;

: REDECLARED ( ^doc n str str -- )
   {: d:^ at:n name:str el:str :}
   d at PLACE el name NOT-NEW ;

\ The open type holding NAME.
: HOLDER ( ^doc str -- nullable<entity-type> )
   {: d:^ name:str :}
   d KIND-VISIBLE name NAME-KEY d FIND MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup ENTITY-TYPE-RANK-END @ 0= if NULLABLE:SOME else drop NULLABLE:NONE then
      ENDOF
   ;MATCH ;

: HOLD ( ^doc ^entity-type str n str -- )
   {: d:^ t:^ name:str at:n el:str :}
   d name HOLDER NULLABLE:SOME? if d at name el REDECLARED then
   d KIND-VISIBLE name NAME-KEY d t REMEMBER-AT ;

: HOLD-PROPERTY ( ^doc ^entity-type ^property -- )
   {: d:^ t:^ p:^ :}
   d t p PROPERTY-NAME @ p PROPERTY-OFFSET @ s" Property" HOLD ;

: HOLD-NAVIGATION ( ^doc ^entity-type ^navigation -- )
   {: d:^ t:^ n:^ :}
   d t n NAVIGATION-NAME @ n NAVIGATION-OFFSET @ s" NavigationProperty" HOLD ;

: HOLD-MEMBERS ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-PROPERTIES @ [: d t rot HOLD-PROPERTY ;] WALK-PROPERTIES
   t ENTITY-TYPE-NAVIGATIONS @ [: d t rot HOLD-NAVIGATION ;] WALK-NAVIGATIONS ;

\ Each takes an Edm type's name without `Edm.` and answers its kind,
\ none for a name it does not list.
: SHARED-KIND ( str -- option<key-kind> )
   {: s:str :}
   s s" String" STR:= if KEY-KIND-STRING OPTION:SOME exit then
   s s" Boolean" STR:= if KEY-KIND-BOOLEAN OPTION:SOME exit then
   s s" Guid" STR:= if KEY-KIND-GUID OPTION:SOME exit then
   s s" Binary" STR:= if KEY-KIND-BINARY OPTION:SOME exit then
   s s" Byte" STR:= if KEY-KIND-BYTE OPTION:SOME exit then
   s s" SByte" STR:= if KEY-KIND-SBYTE OPTION:SOME exit then
   s s" Int16" STR:= if KEY-KIND-INT16 OPTION:SOME exit then
   s s" Int32" STR:= if KEY-KIND-INT32 OPTION:SOME exit then
   s s" Int64" STR:= if KEY-KIND-INT64 OPTION:SOME exit then
   s s" Decimal" STR:= if KEY-KIND-DECIMAL OPTION:SOME exit then
   s s" Double" STR:= if KEY-KIND-DOUBLE OPTION:SOME exit then
   s s" Single" STR:= if KEY-KIND-SINGLE OPTION:SOME exit then
   s s" DateTimeOffset" STR:= if
      KEY-KIND-DATE-TIME-OFFSET OPTION:SOME exit
   then
   OPTION:NONE ;

: V2-KIND ( str -- option<key-kind> )
   {: s:str :}
   s s" DateTime" STR:= if KEY-KIND-DATE-TIME OPTION:SOME exit then
   s s" Time" STR:= if KEY-KIND-TIME OPTION:SOME exit then
   s SHARED-KIND ;

: V4-KIND ( str -- option<key-kind> )
   {: s:str :}
   s s" Date" STR:= if KEY-KIND-DATE OPTION:SOME exit then
   s s" TimeOfDay" STR:= if KEY-KIND-TIME-OF-DAY OPTION:SOME exit then
   s s" Duration" STR:= if KEY-KIND-DURATION OPTION:SOME exit then
   s SHARED-KIND ;

: PRIMITIVE? ( str -- bool )
   {: s:str :}
   s STR:LEN 4 < if false exit then
   s STR:DATA 4 >str s" Edm." STR:= ;

\ The kind of the Edm type TYPE's values in VERSION, none for a type of no
\ kind: one the version lacks, Edm.Stream, a geography or geometry type.
: TYPE-KIND ( str version -- option<key-kind> )
   {: s:str v:version :}
   s PRIMITIVE? 0= if OPTION:NONE exit then
   s STR:DATA 4 + s STR:LEN 4 - >str v V2-VERSION? if V2-KIND else V4-KIND then ;

: UNKEYED ( ^doc ^key-ref ^property -- )
   {: d:^ k:^ p:^ :}
   d DOC-V2? if s" 2" else s" 4" then {: ver:str :}
   d k KEY-REF-OFFSET @ PLACE
   s" `Type` of key property " REASON:APPEND k KEY-REF-NAME @ QUOTE
   s"  to be a type OData V" REASON:APPEND ver REASON:APPEND
   s"  writes in a key" REASON:APPEND
   REASON:FOUND p PROPERTY-TYPE @ QUOTE
   REASON:FIX s" give the key property a type OData V" REASON:APPEND
   ver REASON:APPEND
   s"  writes in a key, or take it out of the `Key`" REASON:APPEND
   E-METADATA REASON:STOP ;

\ Sets K's kind from the Edm type TYPE, which P's type is or is defined
\ over, rejecting a type the document's version writes in no key.
: EDM-KIND ( ^doc ^key-ref ^property str -- )
   {: d:^ k:^ p:^ s:str :}
   s d DOC-MODEL @ METADATA-VERSION @ TYPE-KIND
   MATCH option
      none OF d k p UNKEYED ENDOF
      some OF k KEY-REF-KIND ! ENDOF
   ;MATCH ;

\ Whether TYPE is one namespace-qualified name, which another document can
\ declare; `Collection(...)` is not.
: QUALIFIED? ( str -- bool )
   {: s:str :}
   s s" Collection(" STR:STARTS-WITH? if false exit then
   s QUALIFIER {: q:str n:str :} n STR:LEN 0 > ;

: ENUM-KIND ( ^doc ^key-ref ^property -- )
   {: d:^ k:^ p:^ :}
   p PROPERTY-TYPE @ {: t:str :}
   d t FIND-ENUM MATCH nullable
      none OF
         t QUALIFIED? 0= d t FIND-TYPE NULLABLE:SOME? or if d k p UNKEYED then
         KEY-KIND-UNDECLARED k KEY-REF-KIND !
      ENDOF
      some OF
         KEY-KIND-ENUMERATION k KEY-REF-KIND !
         k KEY-REF-ENUM-TYPE !
      ENDOF
   ;MATCH ;

\ Sets K's kind from its property P's type: an Edm type, a V4 type definition
\ over one or enumeration type, else `undeclared`, rejecting any other.
: KEY-REF-TYPE ( ^doc ^key-ref ^property -- )
   {: d:^ k:^ p:^ :}
   p PROPERTY-TYPE @ {: t:str :}
   t PRIMITIVE? if d k p t EDM-KIND exit then
   d DOC-V2? if d k p UNKEYED then
   d t FIND-DEFINITION MATCH nullable
      none OF d k p ENUM-KIND ENDOF
      some OF {: def:^type-definition :} d k p def TYPE-DEFINITION-UNDERLYING @ EDM-KIND ENDOF
   ;MATCH ;

\ A property in T's Key is marked under `keyed`.
: KEYED? ( ^doc ^entity-type ^property -- bool )
   {: d:^ t:^ p:^ :}
   d KIND-KEYED t p PAIR-KEY d HELD? ;

\ K names no property of T, or one T's Key names before.
: UNNAMED ( ^doc ^entity-type ^key-ref -- )
   {: d:^ t:^ k:^ :}
   d k KEY-REF-OFFSET @ PLACE
   s" `Name` of `PropertyRef` to name a property of " REASON:APPEND
   t ENTITY-TYPE-NAME @ QUOTE s"  once" REASON:APPEND
   k KEY-REF-NAME @
   s" name a property the type declares or inherits, each once" FOUND-QUOTED ;

\ The property of T, the open type holding NAME, that K names.
: KEY-PROPERTY ( ^doc ^entity-type ^key-ref -- ^property )
   {: d:^ t:^ k:^ :}
   k KEY-REF-NAME @ {: name:str :}
   d name HOLDER MATCH nullable
      none OF d t k UNNAMED ENDOF
      some OF
         {: h:^entity-type :}
         d KIND-PROPERTY-NAME h name OWNED-KEY d FIND MATCH nullable
            none OF d t k UNNAMED ENDOF
            some OF ENDOF
         ;MATCH
      ENDOF
   ;MATCH {: p:^property :}
   d t p KEYED? if d t k UNNAMED then
   p ;

: KEY-REF ( ^doc ^entity-type ^key-ref -- )
   {: d:^ t:^ k:^ :}
   d t k KEY-PROPERTY {: p:^property :}
   d KIND-KEYED t p PAIR-KEY d 0 REMEMBER
   p k KEY-REF-PROPERTY !
   d k p KEY-REF-TYPE ;

\ T's depth, key holder and member bases from its base B's.
: INHERIT ( ^entity-type ^entity-type -- )
   {: t:^ b:^ :}
   b ENTITY-TYPE-DEPTH @ 1+ t ENTITY-TYPE-DEPTH !
   t ENTITY-TYPE-KEY @ NULLABLE:SOME? 0= if
      b ENTITY-TYPE-KEY-HOLDER @ t ENTITY-TYPE-KEY-HOLDER !
   then
   b ENTITY-TYPE-PROPERTIES @ NULLABLE:SOME? if b NULLABLE:SOME
   else b ENTITY-TYPE-PROPERTY-BASE @ then t ENTITY-TYPE-PROPERTY-BASE !
   b ENTITY-TYPE-NAVIGATIONS @ NULLABLE:SOME? if b NULLABLE:SOME
   else b ENTITY-TYPE-NAVIGATION-BASE @ then t ENTITY-TYPE-NAVIGATION-BASE ! ;

\ Sets T's fields from its base's, then holds its members and resolves its
\ Key.
: ENTER-TYPE ( ^doc ^entity-type n -- )
   {: d:^ t:^ rank:n :}
   rank t ENTITY-TYPE-RANK !
   t d DOC-RANKED @ rank 1- cells + !
   t t ENTITY-TYPE-KEY-HOLDER !
   t ENTITY-TYPE-BASE @ MATCH nullable
      none OF ENDOF
      some OF t swap INHERIT ENDOF
   ;MATCH
   d t HOLD-MEMBERS
   t ENTITY-TYPE-KEY @ [: d t rot KEY-REF ;] WALK-KEY-REFS ;

\ After T, of rank LAST: its first derived type, else the sibling of T or of
\ its nearest base with one, each type left getting rank-end LAST; none at end.
: NEXT-TYPE ( ^entity-type n -- nullable<entity-type> )
   {: t:^ last:n :}
   t ENTITY-TYPE-DERIVED @ dup NULLABLE:SOME? if exit then drop
   t NULLABLE:SOME begin
      MATCH nullable
         none OF NULLABLE:NONE true ENDOF
         some OF
            last over ENTITY-TYPE-RANK-END !
            dup ENTITY-TYPE-SIBLING @ dup NULLABLE:SOME? if nip true
            else drop ENTITY-TYPE-BASE @ false then
         ENDOF
      ;MATCH
   until ;

\ Links T into its base's `derived` list, or ROOTS when it has none; linking
\ the doc's list, last declared first, leaves each list in declaration order.
: ADOPT ( nullable<entity-type> ^entity-type -- nullable<entity-type> )
   {: roots t:^ :}
   t ENTITY-TYPE-BASE @ MATCH nullable
      none OF roots t ENTITY-TYPE-SIBLING !  t NULLABLE:SOME ENDOF
      some OF
         {: b:^ :}
         b ENTITY-TYPE-DERIVED @ t ENTITY-TYPE-SIBLING !
         t NULLABLE:SOME b ENTITY-TYPE-DERIVED !
         roots
      ENDOF
   ;MATCH ;

\ Enters each type whose base chain ends, depth first from the first of
\ ROOTS: down `derived`, across `sibling`, back up `base`.
: WALK-BASES ( ^doc nullable<entity-type> -- )
   {: d:^ roots :}
   0 roots begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            {: last:n t:^ :}
            last 1+ {: rank:n :}
            d t rank ENTER-TYPE
            rank t rank NEXT-TYPE true
         ENDOF
      ;MATCH
   while repeat 2drop ;

\ The last of the types from T on that no walk ranked.
: UNRANKED ( nullable<entity-type> ^entity-type -- nullable<entity-type> )
   dup ENTITY-TYPE-RANK @ 0= if nip NULLABLE:SOME else drop then ;

\ A type no walk reaches is in a cycle of base types or leads to one; the
\ first declared, the last such in the doc's list, is rejected.
: RESOLVE-BASES ( ^doc -- )
   {: d:^ :}
   d DOC-TYPES @ [: d swap BASE ;] WALK-TYPES
   NULLABLE:NONE d DOC-TYPES @ [: ADOPT ;] WALK-TYPES
   d DOC-NAMES @ d DOC-TYPE-COUNT @ cells ARENA:ALLOC drop >TYPES
   d DOC-RANKED !
   d swap WALK-BASES
   NULLABLE:NONE d DOC-TYPES @ [: UNRANKED ;] WALK-TYPES
   MATCH nullable
      none OF ENDOF
      some OF
         {: t:^ :}
         d t BASE-PLACE
         s"  to lead to a type with none" REASON:APPEND
         s" a cycle" s" remove a `BaseType` from the cycle" FOUND
      ENDOF
   ;MATCH ;

\ The model's index of names, made once the walk has ranked the types.
: OWN-MEMBERS ( ^entity-type -- n )
   {: t:^ :}
   0 t ENTITY-TYPE-PROPERTIES @ [: drop 1+ ;] WALK-PROPERTIES
   t ENTITY-TYPE-NAVIGATIONS @ [: drop 1+ ;] WALK-NAVIGATIONS ;

\ The model's sets and every type's members.
: NAME-COUNT ( ^doc -- n )
   {: d:^ :}
   0 d DOC-MODEL @ METADATA-SETS @ [: drop 1+ ;] WALK-SETS
   d DOC-TYPES @ [: OWN-MEMBERS + ;] WALK-TYPES ;

\ NAME's `named`, made in the caller's arena under the name's own bytes
\ when the name is new.
: INDEX-ENTRY ( ^doc str -- ^named )
   {: d:^ name:str :}
   d DOC-MODEL @ name INDEXED MATCH nullable
      none OF
         d DOC-ARENA @ NAMEDS-NEW {: y:^ :}
         y PTR>N d DOC-MODEL @ NAMES-OF name MAP:SET
         y
      ENDOF
      some OF ENDOF
   ;MATCH ;

: TALLY-SET ( ^doc ^entity-set -- )
   {: d:^ s:^ :}
   s NULLABLE:SOME d s ENTITY-SET-NAME @ INDEX-ENTRY NAMED-SET ! ;

: TALLY-PROPERTY ( ^doc ^property -- )
   {: d:^ p:^ :}
   1 d p PROPERTY-NAME @ INDEX-ENTRY NAMED-PROPERTY-COUNT +! ;

: TALLY-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   1 d n NAVIGATION-NAME @ INDEX-ENTRY NAMED-NAVIGATION-COUNT +! ;

: TALLY-TYPE ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-PROPERTIES @ [: d swap TALLY-PROPERTY ;] WALK-PROPERTIES
   t ENTITY-TYPE-NAVIGATIONS @ [: d swap TALLY-NAVIGATION ;] WALK-NAVIGATIONS ;

\ Records each set under its name and counts each name's members.
: TALLY-NAMES ( ^doc -- )
   {: d:^ :}
   d DOC-MODEL @ METADATA-SETS @ [: d swap TALLY-SET ;] WALK-SETS
   d DOC-TYPES @ [: d swap TALLY-TYPE ;] WALK-TYPES ;

\ The first append to a name's array makes it, of the counted cells, and
\ counts again from 0.
: FILE-PROPERTY ( ^doc ^property -- )
   {: d:^ p:^ :}
   d p PROPERTY-NAME @ INDEX-ENTRY {: x:^named :}
   x NAMED-PROPERTIES @ MATCH nullable
      none OF
         d DOC-ARENA @ x NAMED-PROPERTY-COUNT @ cells ARENA:ALLOC drop >PROPS
         dup NULLABLE:SOME x NAMED-PROPERTIES !
         0 x NAMED-PROPERTY-COUNT !
      ENDOF
      some OF ENDOF
   ;MATCH {: ps:^ :}
   p ps x NAMED-PROPERTY-COUNT @ cells + !
   1 x NAMED-PROPERTY-COUNT +! ;

: FILE-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   d n NAVIGATION-NAME @ INDEX-ENTRY {: x:^named :}
   x NAMED-NAVIGATIONS @ MATCH nullable
      none OF
         d DOC-ARENA @ x NAMED-NAVIGATION-COUNT @ cells ARENA:ALLOC drop >NAVS
         dup NULLABLE:SOME x NAMED-NAVIGATIONS !
         0 x NAMED-NAVIGATION-COUNT !
      ENDOF
      some OF ENDOF
   ;MATCH {: ns:^ :}
   n ns x NAMED-NAVIGATION-COUNT @ cells + !
   1 x NAMED-NAVIGATION-COUNT +! ;

\ The map holds at most half its capacity, so it never grows.
: INDEX-NAMES ( ^doc -- )
   {: d:^ :}
   d NAME-COUNT 2 * {: cap:n :}
   d DOC-ARENA @ ARENA:ALLOCATOR cap >COUNT MAP:IN
   d DOC-MODEL @ METADATA-NAMES !
   d TALLY-NAMES
   d DOC-TYPE-COUNT @ 0 ?do
      d DOC-RANKED @ i cells + @ {: t:^ :}
      t ENTITY-TYPE-PROPERTIES @ [: d swap FILE-PROPERTY ;] WALK-PROPERTIES
      t ENTITY-TYPE-NAVIGATIONS @ [: d swap FILE-NAVIGATION ;] WALK-NAVIGATIONS
   loop ;

: ROOT-OF ( ^entity-type -- ^entity-type )
   begin dup ENTITY-TYPE-BASE @ MATCH nullable
      none OF false ENDOF
      some OF nip true ENDOF
   ;MATCH while repeat ;

\ Whether S's type is in T's inheritance tree.
: IN-TREE? ( ^entity-set ^entity-type -- bool )
   ROOT-OF swap ENTITY-SET-TYPE @ ROOT-OF = ;

\ The expected text of a set in the inheritance tree of the type NAME.
: TREE-EXPECTED ( str -- )
   s"  to name an entity set of a type in the inheritance tree of "
   REASON:APPEND QUOTE ;

\ The found and fix of S, a set outside the tree expected.
: TREE-FOUND ( ^entity-set -- )
   {: s:^ :}
   REASON:FOUND s ENTITY-SET-NAME @ QUOTE
   s"  of `EntityType` " REASON:APPEND s ENTITY-SET-TYPE-NAME @ QUOTE
   s" name an entity set of a type in that tree" FIX ;

\ The entity type NAME names; else the rejection PLACE opens is closed with
\ what NAME, shown as SHOWN, resolves to.
: ENTITY-NAMED ( ^doc str str [ -- ] -- ^entity-type )
   {: d:^ name:str shown:str place :}
   d name FIND-TYPE MATCH nullable
      none OF
         place execute
         shown s" declare that entity type, or name one the document declares"
         FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH {: t:^ :}
   t ENTITY-TYPE-COMPLEX @ if
      place execute
      REASON:FOUND shown QUOTE s" , a `ComplexType`" REASON:APPEND
      s" name an `EntityType` instead" FIX
   then
   t ;

: SET-TYPE ( ^doc ^entity-set -- )
   {: d:^ s:^ :}
   s ENTITY-SET-TYPE-NAME @ {: name:str :}
   d name name [:
      d s ENTITY-SET-OFFSET @ PLACE
      s" `EntityType` of `EntitySet` " REASON:APPEND s ENTITY-SET-NAME @ QUOTE
      s"  to name an entity type the document declares" REASON:APPEND
   ;] ENTITY-NAMED {: t:^ :}
   t ENTITY-TYPE-KEY-HOLDER @ ENTITY-TYPE-KEY @ NULLABLE:SOME? 0= if
      d s ENTITY-SET-OFFSET @ PLACE
      s" `EntityType` " REASON:APPEND s ENTITY-SET-TYPE-NAME @ QUOTE
      s"  of `EntitySet` " REASON:APPEND s ENTITY-SET-NAME @ QUOTE
      s"  to have a `Key`" REASON:APPEND
      NONE$ s" give the entity type a `Key`" FOUND
   then
   t s ENTITY-SET-TYPE ! ;

: SINGLETON-RESOLVES ( ^doc ^singleton -- )
   {: d:^ s:^ :}
   s SINGLETON-TYPE-NAME @ {: name:str :}
   d name name [:
      d s SINGLETON-OFFSET @ PLACE
      s" `Type` of `Singleton` " REASON:APPEND s SINGLETON-NAME @ QUOTE
      s"  to name an entity type the document declares" REASON:APPEND
   ;] ENTITY-NAMED drop ;

: RESOLVE-CONTAINER-TYPES ( ^doc -- )
   {: d:^ :}
   d DOC-MODEL @ METADATA-SETS @ [: d swap SET-TYPE ;] WALK-SETS
   d DOC-SINGLETONS @ [: d swap SINGLETON-RESOLVES ;] WALK-SINGLETONS ;

\ The entity type the End E names.
: END-TYPE ( ^doc ^association-end -- ^entity-type )
   {: d:^ e:^ :}
   e ASSOCIATION-END-TYPE @ {: name:str :}
   d name name [:
      d e ASSOCIATION-END-OFFSET @ PLACE
      s" `Type` of `End` " REASON:APPEND e ASSOCIATION-END-ROLE @ QUOTE
      s"  to name an entity type the document declares" REASON:APPEND
   ;] ENTITY-NAMED ;

\ What EL named NAME is expected to hold: an End for each of two roles.
: ENDS ( str str -- )
   {: el:str name:str :}
   s" two `End` elements in `" REASON:APPEND el REASON:APPEND s" ` " REASON:APPEND
   name QUOTE s" , one for each role" REASON:APPEND ;

: ENDS-FOUND ( n -- )
   FMT:INT$ s" give it one `End` for each of the two roles" FOUND ;

: ASSOCIATION-RESOLVES ( ^doc ^association -- )
   {: d:^ a:^ :}
   0 a ASSOCIATION-ENDS @ [: d swap END-TYPE drop 1+ ;] WALK-ENDS {: count:n :}
   count 2 = if exit then
   d a ASSOCIATION-OFFSET @ PLACE
   s" Association" a ASSOCIATION-NAME @ ENDS count ENDS-FOUND ;

: RESOLVE-ENDS ( ^doc -- )
   {: d:^ :}
   d DOC-ASSOCIATIONS @ [: d swap ASSOCIATION-RESOLVES ;] WALK-ASSOCIATIONS ;

\ Opens the text with ATTR of the navigation property N.
: NAVIGATION-PLACE ( ^doc ^navigation str -- )
   {: d:^ n:^ attr:str :}
   d n NAVIGATION-OFFSET @ PLACE
   s" `" REASON:APPEND attr REASON:APPEND s" ` of `NavigationProperty` " REASON:APPEND
   n NAVIGATION-NAME @ QUOTE ;

: ROLE ( ^doc ^navigation ^association str str -- ^association-end )
   {: d:^ n:^ a:^ role:str attr:str :}
   d a role FIND-END MATCH nullable
      none OF
         d n attr NAVIGATION-PLACE
         s"  to name a role an `End` of `Association` " REASON:APPEND
         a ASSOCIATION-NAME @ QUOTE s"  declares" REASON:APPEND
         role s" name a role an `End` of the `Association` declares"
         FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH ;

: V2-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   d n NAVIGATION-RELATIONSHIP @ FIND-ASSOCIATION MATCH nullable
      none OF
         d n s" Relationship" NAVIGATION-PLACE
         s"  to name an `Association` the document declares" REASON:APPEND
         n NAVIGATION-RELATIONSHIP @
         s" declare that `Association`, or name one the document declares"
         FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH {: a:^ :}
   a n NAVIGATION-ASSOCIATION !
   d n a n NAVIGATION-FROM-ROLE @ s" FromRole" ROLE n NAVIGATION-FROM !
   d n a n NAVIGATION-TO-ROLE @ s" ToRole" ROLE {: e:^ :}
   e n NAVIGATION-TO !
   d e END-TYPE n NAVIGATION-TARGET-TYPE !
   e ASSOCIATION-END-MANY @ n NAVIGATION-MANY ! ;

\ `Collection(X)` is to-many X.
: COLLECTION ( str -- str bool )
   {: text:str :}
   text s" Collection(" STR:STARTS-WITH?
   text STR:LEN 0 > if text STR:DATA text STR:LEN + 1- c@ [char] ) = and then
   if s" Collection(" STR:LEN {: open:n :} text STR:DATA open + text STR:LEN open - 1- >str true exit then
   text false ;

: V4-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   n NAVIGATION-TYPE @ COLLECTION n NAVIGATION-MANY !
   {: tn:str :}
   d tn n NAVIGATION-TYPE @ [:
      d n s" Type" NAVIGATION-PLACE
      s"  to name an entity type the document declares" REASON:APPEND
   ;] ENTITY-NAMED n NAVIGATION-TARGET-TYPE ! ;

\ An enumeration type NAME names, else `undeclared`.
: ENUM-VALUE-KIND ( ^doc ^property str -- )
   {: d:^ p:^ tn:str :}
   d tn FIND-ENUM MATCH nullable
      none OF KEY-KIND-UNDECLARED OPTION:SOME p PROPERTY-KIND ! ENDOF
      some OF
         NULLABLE:SOME p PROPERTY-ENUM-TYPE !
         KEY-KIND-ENUMERATION OPTION:SOME p PROPERTY-KIND !
      ENDOF
   ;MATCH ;

\ P typed by the type definition DEF takes its MaxLength when P has none.
: DEFINITION-LIMIT ( ^property ^type-definition -- )
   {: p:^ def:^ :}
   p PROPERTY-MAX-LENGTH @ MATCH option
      none OF def TYPE-DEFINITION-MAX-LENGTH @ p PROPERTY-MAX-LENGTH ! ENDOF
      some OF drop ENDOF
   ;MATCH ;

\ The kind of the values of the type NAME, which names no complex type.
: VALUE-KIND ( ^doc ^property str -- )
   {: d:^ p:^ tn:str :}
   d DOC-MODEL @ METADATA-VERSION @ {: v:version :}
   tn PRIMITIVE? if tn v TYPE-KIND p PROPERTY-KIND ! exit then
   d tn FIND-DEFINITION MATCH nullable
      none OF d p tn ENUM-VALUE-KIND ENDOF
      some OF
         {: def:^type-definition :}
         def TYPE-DEFINITION-UNDERLYING @ v TYPE-KIND p PROPERTY-KIND !
         p def DEFINITION-LIMIT
      ENDOF
   ;MATCH ;

\ An entity type named as a property's type has no kind.
: VALUE-TYPE ( ^doc ^property -- )
   {: d:^ p:^ :}
   p PROPERTY-TYPE @ COLLECTION {: tn:str many:bool :}
   many p PROPERTY-MANY !
   OPTION:NONE p PROPERTY-KIND !
   d tn FIND-TYPE MATCH nullable
      none OF d p tn VALUE-KIND ENDOF
      some OF
         {: t:^ :}
         t ENTITY-TYPE-COMPLEX @ if
            t NULLABLE:SOME p PROPERTY-COMPLEX-TYPE !
         then
      ENDOF
   ;MATCH ;

: TYPE-VALUE-TYPES ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-PROPERTIES @ [: d swap VALUE-TYPE ;] WALK-PROPERTIES ;

: RESOLVE-VALUE-TYPES ( ^doc -- )
   {: d:^ :}
   d DOC-TYPES @ [: d swap TYPE-VALUE-TYPES ;] WALK-TYPES ;

\ O's binding: the entity type its binding parameter's Type names, alone or
\ in `Collection(...)`, setting `many`; none for a complex or undeclared type.
: BIND-OPERATION ( ^doc ^operation -- )
   {: d:^ o:^ :}
   o OPERATION-BINDING-TYPE @ COLLECTION o OPERATION-MANY !
   {: tn:str :}
   d tn FIND-TYPE MATCH nullable
      none OF ENDOF
      some OF
         {: t:^ :}
         t ENTITY-TYPE-COMPLEX @ 0= if t NULLABLE:SOME o OPERATION-BINDING ! then
      ENDOF
   ;MATCH ;

\ O's action-for: the entity type its sap:action-for names, none when absent.
: ACTION-FOR-TYPE ( ^doc ^operation -- )
   {: d:^ o:^ :}
   o OPERATION-ACTION-FOR-NAME @ {: name:str :}
   name STR:LEN 0= if exit then
   d name name [:
      d o OPERATION-OFFSET @ PLACE
      s" `sap:action-for` of `FunctionImport` " REASON:APPEND
      o OPERATION-NAME @ QUOTE
      s"  to name an entity type the document declares" REASON:APPEND
   ;] ENTITY-NAMED NULLABLE:SOME o OPERATION-ACTION-FOR ! ;

: OPERATION-TYPES ( ^doc ^operation -- )
   {: d:^ o:^ :}
   o OPERATION-BOUND @ if d o BIND-OPERATION then
   d o ACTION-FOR-TYPE
   o OPERATION-PARAMETERS @
   [: PARAMETER-PROPERTY @ d swap VALUE-TYPE ;] WALK-PARAMETERS ;

: RESOLVE-OPERATIONS ( ^doc -- )
   {: d:^ :}
   d DOC-MODEL @ METADATA-OPERATIONS @
   [: d swap OPERATION-TYPES ;] WALK-OPERATIONS ;

\ Whether O is named NAME: simple, or qualified by its Schema's namespace or
\ alias.
: NAMED? ( ^operation str -- bool )
   {: o:^ name:str :}
   name QUALIFIER {: q:str tail:str :}
   tail STR:LEN 0= if name o OPERATION-NAME @ STR:= exit then
   tail o OPERATION-NAME @ STR:= 0= if false exit then
   q o OPERATION-NAMESPACE @ STR:= if true exit then
   q STR:LEN 0 > q o OPERATION-ALIAS @ STR:= and ;

: RESOLVE-NAVIGATION ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   d DOC-V2? if d n V2-NAVIGATION else d n V4-NAVIGATION then ;

: TYPE-NAVIGATIONS ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-NAVIGATIONS @ [: d swap RESOLVE-NAVIGATION ;] WALK-NAVIGATIONS ;

: RESOLVE-NAVIGATIONS ( ^doc -- )
   {: d:^ :}
   d DOC-TYPES @ [: d swap TYPE-NAVIGATIONS ;] WALK-TYPES ;

\ Rejects E when its set is outside its End's Type's inheritance tree.
: END-FITS ( ^doc ^set-end -- )
   {: d:^ e:^ :}
   e SET-END-SET @ {: s:^ :}
   e SET-END-END @ ASSOCIATION-END-TYPE @ {: tn:str :}
   s d e SET-END-END @ END-TYPE IN-TREE? if exit then
   d e SET-END-OFFSET @ PLACE
   s" `EntitySet` of `End` " REASON:APPEND e SET-END-ROLE @ QUOTE
   tn TREE-EXPECTED s TREE-FOUND ;

: SET-END ( ^set-end ^doc ^association -- )
   {: e:^ d:^ a:^ :}
   d a e SET-END-ROLE @ FIND-END MATCH nullable
      none OF
         d e SET-END-OFFSET @ PLACE
         s" `Role` of `End` to name a role of `Association` " REASON:APPEND
         a ASSOCIATION-NAME @ QUOTE
         e SET-END-ROLE @ s" name a role an `End` of the `Association` declares"
         FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH e SET-END-END !
   d e SET-END-SET-NAME @ FIND-SET MATCH nullable
      none OF
         d e SET-END-OFFSET @ PLACE
         s" `EntitySet` of `End` " REASON:APPEND e SET-END-ROLE @ QUOTE
         s"  to name an entity set the document declares" REASON:APPEND
         e SET-END-SET-NAME @
         s" declare that entity set, or name one the document declares" FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH e SET-END-SET !
   d e END-FITS ;

: TARGETS-OF ( ^metadata -- ^n ) METADATA-TARGETS @ ;

\ A targets key: S's address, then R's, with no kind.
: TARGET-KEY ( ^doc ^entity-set ^t -- )
   {: d:^ s:^ r:^ :}
   0 d DOC-KEY-LEN ! d s KEY-AT+ d r KEY-AT+ ;

: TARGET-HELD? ( ^doc -- bool )
   {: d:^ :}
   d DOC-MODEL @ TARGETS-OF d KEY$ MAP:HAS? ;


\ Sets the key to V, the key copied into the caller's arena.
: ADD-TARGET ( ^doc n -- )
   {: d:^ v:n :}
   d DOC-ARENA @ d DOC-KEY-LEN @ ARENA:ALLOC {: copy:^ len:n :}
   d DOC-KEY @ copy len BYTE-COPY
   v d DOC-MODEL @ TARGETS-OF copy len >str MAP:SET ;

\ The bindings and the association sets' Ends: a targets entry each at most.
: TARGET-COUNT ( ^doc -- n )
   {: d:^ :}
   0 d DOC-BINDINGS @ [: drop 1+ ;] WALK-BINDINGS
   d DOC-ASSOCIATION-SETS @ [:
      ASSOCIATION-SET-ENDS @ [: drop 1+ ;] WALK-SET-ENDS
   ;] WALK-ASSOCIATION-SETS ;

\ `targets` holds at most half its capacity, so it never grows.
: TARGETS-NEW ( ^doc -- )
   {: d:^ :}
   d TARGET-COUNT {: count:n :}
   count 2 * {: cap:n :}
   d DOC-ARENA @ ARENA:ALLOCATOR cap >COUNT MAP:IN
   d DOC-MODEL @ METADATA-TARGETS !
   d DOC-NAMES @ count cells ARENA:ALLOC drop >SET-ENDS d DOC-SECONDS ! ;

: NOTE-SECOND ( ^doc ^set-end -- )
   {: d:^ e:^ :}
   e d DOC-SECONDS @ d DOC-SECOND-COUNT @ cells + !
   1 d DOC-SECOND-COUNT +! ;

\ The first association set to put a set at a role is in `targets`, the
\ second under `link-second`, its End in `seconds`.
: ADD-LINK ( ^doc ^association-set ^set-end -- )
   {: d:^ x:^ e:^ :}
   e SET-END-END @ e SET-END-SET @ {: ae:^ s:^ :}
   d s ae TARGET-KEY
   d TARGET-HELD? 0= if d x PTR>N ADD-TARGET exit then
   d KIND-LINK-SECOND ae s PAIR-KEY
   d HELD? if exit then
   d x REMEMBER-AT
   d e NOTE-SECOND ;

: ASSOCIATION-SET-PLACE ( ^doc ^association-set -- )
   {: d:^ x:^ :}
   d x ASSOCIATION-SET-OFFSET @ PLACE ;

\ Rejects X, whose Ends are not two, with their count.
: ENDS-REJECTED ( ^doc ^association-set -- )
   {: d:^ x:^ :}
   0 x ASSOCIATION-SET-ENDS @ [: drop 1+ ;] WALK-SET-ENDS {: count:n :}
   d x ASSOCIATION-SET-PLACE
   s" AssociationSet" x ASSOCIATION-SET-NAME @ ENDS count ENDS-FOUND ;

\ The End after E's place in X's list, X rejected without one.
: NEXT-END ( ^doc ^association-set nullable<set-end> -- ^set-end )
   {: d:^ x:^ e :}
   e MATCH nullable
      none OF d x ENDS-REJECTED ENDOF
      some OF ENDOF
   ;MATCH ;

: ASSOCIATION-SET ( ^doc ^association-set -- )
   {: d:^ x:^ :}
   d x ASSOCIATION-SET-ASSOCIATION-NAME @ FIND-ASSOCIATION MATCH nullable
      none OF
         d x ASSOCIATION-SET-PLACE
         s" `Association` of `AssociationSet` " REASON:APPEND x ASSOCIATION-SET-NAME @ QUOTE
         s"  to name an `Association` the document declares" REASON:APPEND
         x ASSOCIATION-SET-ASSOCIATION-NAME @
         s" declare that `Association`, or name one the document declares"
         FOUND-QUOTED
      ENDOF
      some OF ENDOF
   ;MATCH {: a:^ :}
   a x ASSOCIATION-SET-ASSOCIATION !
   d x x ASSOCIATION-SET-ENDS @ NEXT-END {: e:^ :}
   d x e SET-END-NEXT @ NEXT-END {: f:^ :}
   f SET-END-NEXT @ NULLABLE:SOME? if d x ENDS-REJECTED then
   e d a SET-END f d a SET-END
   e SET-END-END @ f SET-END-END @ = if
      d x ASSOCIATION-SET-PLACE
      s" AssociationSet" x ASSOCIATION-SET-NAME @ e SET-END-ROLE @
      ROLE-TWICE
   then
   d x e ADD-LINK d x f ADD-LINK ;

: RESOLVE-ASSOCIATION-SETS ( ^doc -- )
   {: d:^ :}
   d DOC-ASSOCIATION-SETS @ [: d swap ASSOCIATION-SET ;] WALK-ASSOCIATION-SETS ;

\ A binding Target is a set or singleton, alone or after the container's name;
\ a containment path (a slash and navigations after it) leads to no set.
: CONTAINER-PATH? ( ^doc str -- bool )
   {: d:^ s:str :}
   s d DOC-CONTAINER @ STR:= if true exit then
   s QUALIFIER {: q:str tail:str :}
   tail d DOC-CONTAINER @ STR:= 0= if false exit then
   d q ALIAS d DOC-CONTAINER-NAMESPACE @ STR:= ;

: TARGET-PLACE ( ^doc ^binding -- )
   {: d:^ b:^ :}
   d b BINDING-OFFSET @ PLACE
   s" `Target` of `NavigationPropertyBinding` " REASON:APPEND b BINDING-PATH @ QUOTE ;

: TARGET-RESOLVES ( ^doc ^binding -- )
   {: d:^ b:^ :}
   b BINDING-TARGET-NAME @ {: text:str :}
   text SLASH {: i:n :}
   i 0 < if
      text
   else
      text i SPLIT {: head:str tail:str :}
      d head CONTAINER-PATH? if tail else text then
   then {: name:str :}
   name SLASH {: j:n :}
   j 0 >= if
      name j SPLIT drop {: owner:str :}
      d owner FIND-SET NULLABLE:SOME? 0= d owner SINGLETON? 0= and if
         d b TARGET-PLACE
         s"  to name an entity set or singleton of " REASON:APPEND
         d DOC-CONTAINER @ QUOTE
         b BINDING-TARGET-NAME @
         s" name an entity set or singleton the container declares" FOUND-QUOTED
      then
      NULLABLE:NONE b BINDING-TARGET ! exit
   then
   d name FIND-SET dup b BINDING-TARGET !
   NULLABLE:SOME? if exit then
   d name SINGLETON? if exit then
   d b TARGET-PLACE
   s"  to name an entity set or singleton the document declares" REASON:APPEND
   b BINDING-TARGET-NAME @
   s" declare that entity set or singleton, or name one the document declares"
   FOUND-QUOTED ;

\ The navigation a Path without a slash names; none for a Path with one.
: PATH-RESOLVES ( ^doc ^binding -- nullable<navigation> )
   {: d:^ b:^ :}
   b BINDING-PATH @ HAS-SLASH? if NULLABLE:NONE exit then
   b BINDING-SET @ ENTITY-SET-TYPE @
   b BINDING-PATH @ FIND-NAVIGATION dup NULLABLE:SOME? if exit then
   drop d b BINDING-OFFSET @ PLACE
   s" `Path` of `NavigationPropertyBinding` to name a navigation property of " REASON:APPEND
   b BINDING-SET @ ENTITY-SET-TYPE @ ENTITY-TYPE-NAME @ QUOTE
   b BINDING-PATH @
   s" name a navigation property the type declares or inherits" FOUND-QUOTED ;

\ Rejects B when the set S it targets along N is outside N's target type's
\ inheritance tree.
: SET-FITS ( ^doc ^binding ^navigation ^entity-set -- )
   {: d:^ b:^ n:^ s:^ :}
   s n NAVIGATION-TARGET-TYPE @ IN-TREE? if exit then
   d b TARGET-PLACE
   n NAVIGATION-TYPE @ COLLECTION drop TREE-EXPECTED s TREE-FOUND ;

: TARGET-FITS ( ^doc ^binding nullable<navigation> -- )
   {: d:^ b:^ n :}
   n MATCH nullable
      none OF ENDOF
      some OF
         b BINDING-TARGET @ MATCH nullable
            none OF drop ENDOF
            some OF {: nv:^ s:^ :} d b nv s SET-FITS ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ V4: a second binding of N on the set is rejected; the target is kept.
: BIND-TARGET ( ^doc ^binding ^navigation -- )
   {: d:^ b:^ n:^ :}
   b BINDING-SET @ {: s:^ :}
   d KIND-BINDING-SECOND s b BINDING-PATH @ OWNED-KEY
   d FIND MATCH nullable
      none OF ENDOF
      some OF
         {: c:^binding :}
         d c BINDING-OFFSET @ PLACE
         s" a `Path` no other `NavigationPropertyBinding` of `EntitySet` " REASON:APPEND
         s ENTITY-SET-NAME @ QUOTE s"  has" REASON:APPEND
         c BINDING-PATH @ s" remove one of the two bindings" FOUND-QUOTED
      ENDOF
   ;MATCH
   b BINDING-TARGET @ MATCH nullable
      none OF ENDOF
      some OF d s n TARGET-KEY  d swap PTR>N ADD-TARGET ENDOF
   ;MATCH ;

: ADD-BINDING-TARGET ( ^doc ^binding nullable<navigation> -- )
   {: d:^ b:^ n :}
   d DOC-V2? if exit then
   n MATCH nullable
      none OF ENDOF
      some OF d b rot BIND-TARGET ENDOF
   ;MATCH ;

: RESOLVE-BINDING ( ^doc ^binding -- )
   {: d:^ b:^ :}
   d b TARGET-RESOLVES
   d b PATH-RESOLVES {: n :}
   d b n TARGET-FITS
   d b n ADD-BINDING-TARGET ;

: RESOLVE-BINDINGS ( ^doc -- )
   {: d:^ :}
   d DOC-BINDINGS @ [: d swap RESOLVE-BINDING ;] WALK-BINDINGS ;

\ Seconds sort by their End's role end, then by their set's type's rank.
: SECOND-KEY ( ^set-end -- n n )
   dup SET-END-END @ PTR>N
   swap SET-END-SET @ ENTITY-SET-TYPE @ ENTITY-TYPE-RANK @ ;

: KEY<? ( n n n n -- bool )
   {: a:n r:n b:n q:n :}
   a b = if r q < exit then
   a b < ;

: SECOND<? ( ^set-end ^set-end -- bool )
   swap SECOND-KEY rot SECOND-KEY KEY<? ;

\ An association set SECOND-REJECTED looks up: ADD-LINK put an End in
\ `seconds` only with its set and role in `targets` and its pair under
\ `link-second`, and no entry leaves either map.
: HELD-SET ( nullable<t> -- ^t )
   MATCH nullable
      none OF s" metadata.f: a second End's association set is not held" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

\ The second association set at E's role and set is rejected for N.
: SECOND-REJECTED ( ^doc ^set-end ^navigation -- )
   {: d:^ e:^ n:^ :}
   e SET-END-END @ e SET-END-SET @ {: ae:^ s:^ :}
   d KIND-LINK-SECOND ae s PAIR-KEY d FIND HELD-SET {: y:^association-set :}
   d s ae TARGET-KEY d DOC-MODEL @ TARGETS-OF d KEY$ MAP-RECORD HELD-SET {: x:^association-set :}
   d y ASSOCIATION-SET-PLACE
   s" `AssociationSet` " REASON:APPEND y ASSOCIATION-SET-NAME @ QUOTE
   s"  to be the only one for `EntitySet` " REASON:APPEND s ENTITY-SET-NAME @ QUOTE
   s"  and `NavigationProperty` " REASON:APPEND n NAVIGATION-NAME @ QUOTE
   x ASSOCIATION-SET-NAME @ s" remove one of the two association sets"
   FOUND-QUOTED ;

\ N reaches a second at its FromRole end whose set's type ranks in its owner's
\ interval; the first second at or above the owner's rank decides.
: REACHES-SECOND ( ^doc ^navigation -- )
   {: d:^ n:^ :}
   n NAVIGATION-FROM @ PTR>N {: from:n :}
   n NAVIGATION-OWNER @ {: o:^ :}
   d DOC-SECONDS @ {: es:^ :}
   d DOC-SECOND-COUNT @ {: count:n :}
   0 count
   [: cells es + @ SECOND-KEY from o ENTITY-TYPE-RANK @ KEY<? ;]
   SORT:PARTITION-POINT {: i:n :}
   i count >= if exit then
   es i cells + @ {: e:^ :}
   e SECOND-KEY {: end:n rank:n :}
   end from = rank o ENTITY-TYPE-RANK-END @ <= and 0= if exit then
   d e n SECOND-REJECTED ;

: TYPE-SECONDS ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   t ENTITY-TYPE-NAVIGATIONS @ [: d swap REACHES-SECOND ;] WALK-NAVIGATIONS ;

\ V2: a role and a set two association sets share are rejected when a
\ navigation from that role is the set's type's or a base type's.
: RESOLVE-SECONDS ( ^doc -- )
   {: d:^ :}
   d DOC-V2? 0= d DOC-SECOND-COUNT @ 0= or if exit then
   d DOC-SECONDS @ d DOC-SECOND-COUNT @ [: SECOND<? ;] SORT:SORT!
   d DOC-TYPES @ [: d swap TYPE-SECONDS ;] WALK-TYPES ;

\ Moves A's list onto LIST's.
: ATTACH ( nullable<annotation> ^nullable<annotation> -- )
   {: list:^ :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            {: b:^annotation :}
            b ANNOTATION-NEXT @
            list @ b ANNOTATION-NEXT !
            b NULLABLE:SOME list ! true
         ENDOF
      ;MATCH
   while repeat drop ;

: ATTACH-RESTRICTIONS ( nullable<restriction> ^nullable<restriction> -- )
   {: list:^ :}
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            {: g:^restriction :}
            g RESTRICTION-NEXT @
            list @ g RESTRICTION-NEXT !
            g NULLABLE:SOME list ! true
         ENDOF
      ;MATCH
   while repeat drop ;

\ The property NAME of the type HEAD names takes the block's annotations.
: PROPERTY-BLOCK ( ^doc ^block str str -- )
   {: d:^ b:^ head:str tail:str :}
   d head FIND-TYPE MATCH nullable
      none OF ENDOF
      some OF
         {: t:^ :}
         d KIND-PROPERTY-NAME t tail OWNED-KEY d FIND MATCH nullable
            none OF ENDOF
            some OF b BLOCK-ANNOTATIONS @ swap PROPERTY-ANNOTATIONS ATTACH ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ A copy of A onto P's annotations.
: COPY-ANNOTATION ( ^doc ^property ^annotation -- )
   {: d:^ p:^ a:^ :}
   d DOC-ARENA @ ANNOTATIONS-NEW {: c:^ :}
   a ANNOTATION-NAMESPACE @ c ANNOTATION-NAMESPACE !
   a ANNOTATION-NAME @ c ANNOTATION-NAME !
   a ANNOTATION-TEXT @ c ANNOTATION-TEXT !
   a ANNOTATION-OFFSET @ c ANNOTATION-OFFSET !
   p PROPERTY-ANNOTATIONS @ c ANNOTATION-NEXT !
   c NULLABLE:SOME p PROPERTY-ANNOTATIONS ! ;

\ P, when it is named NAME, takes copies of the block's `optional`.
: PARAMETER-TAKES ( ^property ^doc ^block str -- )
   {: p:^ d:^ b:^ name:str :}
   p PROPERTY-NAME @ name STR:= 0= if exit then
   b BLOCK-OPTIONAL @ [: d p rot COPY-ANNOTATION ;] WALK-ANNOTATIONS ;

\ Whether the type names A and B, alone or in `Collection(...)`, name one
\ type, their qualifiers' aliases resolved.
: SAME-TYPE? ( ^doc str str -- bool )
   {: d:^ a:str b:str :}
   a COLLECTION {: x:str x-many:bool :}
   b COLLECTION {: y:str y-many:bool :}
   x-many if y-many else y-many 0= then 0= if false exit then
   x QUALIFIER {: x-q:str x-tail:str :}
   y QUALIFIER {: y-q:str y-tail:str :}
   x-tail y-tail STR:= 0= if false exit then
   d x-q ALIAS d y-q ALIAS STR:= ;

\ A signature's next type, TYPE, taken from the list REST, which holds an
\ item while LEFT: OK stays true while each item names its type.
: TAKE-TYPE ( str bool bool ^doc str -- str bool bool )
   {: rest:str left:bool ok:bool d:^ type:str :}
   ok left and 0= if rest false false exit then
   rest [char] , STR:CUT {: item:str after:str more:bool :}
   after more d item type SAME-TYPE? ;

: TAKE-PARAMETER ( str bool bool ^parameter ^doc -- str bool bool )
   {: rest:str left:bool ok:bool r:^ d:^ :}
   rest left ok d r PARAMETER-PROPERTY @ PROPERTY-TYPE @ TAKE-TYPE ;

\ Whether LIST, the types between a Target's parentheses, is O's overload:
\ a bound operation's binding type, then a function's parameters' types.
: SIGNATURE? ( ^doc ^operation str -- bool )
   {: d:^ o:^ list:str :}
   list list STR:LEN 0 > true
   o OPERATION-BOUND @ if d o OPERATION-BINDING-TYPE @ TAKE-TYPE then
   o OPERATION-ACTION @ 0= if
      o OPERATION-PARAMETERS @ [: d TAKE-PARAMETER ;] WALK-PARAMETERS
   then
   {: rest:str left:bool ok:bool :}
   ok left 0= and ;

\ A Target's operation HEAD: its name and, true, the types between its
\ parentheses; HEAD, none and false without them.
: OVERLOAD ( str -- str str bool )
   {: head:str :}
   head [char] ( STR:CUT {: name:str rest:str open:bool :}
   open rest s" )" STR:ENDS-WITH? and 0= if
      head head STR:DATA 0 >str false exit
   then
   name rest STR:DATA rest STR:LEN 1- >str true ;

\ O, when it is NAME and, when LISTED, its overload's types are LIST, has
\ its parameter TAIL take the block's `optional`.
: OPERATION-BLOCK ( ^operation ^doc ^block str str bool str -- )
   {: o:^ d:^ b:^ name:str list:str listed:bool tail:str :}
   o name NAMED? 0= if exit then
   listed if d o list SIGNATURE? 0= if exit then then
   o OPERATION-PARAMETERS @
   [: PARAMETER-PROPERTY @ d b tail PARAMETER-TAKES ;] WALK-PARAMETERS ;

\ The parameter TAIL takes the block's `optional` in each overload HEAD
\ names: an operation's qualified name, with or without an overload's types.
: PARAMETER-BLOCK ( ^doc ^block str str -- )
   {: d:^ b:^ head:str tail:str :}
   b BLOCK-OPTIONAL @ NULLABLE:SOME? 0= if exit then
   head OVERLOAD {: name:str list:str listed:bool :}
   name QUALIFIER nip STR:LEN 0= if exit then
   d DOC-MODEL @ METADATA-OPERATIONS @
   [: d b name list listed tail OPERATION-BLOCK ;] WALK-OPERATIONS ;

\ A type or property Target takes the block's annotations, a container's set
\ its restrictions, a parameter its `optional`; others are read past.
: BLOCK ( ^doc ^block -- )
   {: d:^ b:^ :}
   b BLOCK-TARGET @ {: text:str :}
   text SLASH {: i:n :}
   i 0 < if
      d text FIND-TYPE MATCH nullable
         none OF ENDOF
         some OF b BLOCK-ANNOTATIONS @ swap ENTITY-TYPE-ANNOTATIONS ATTACH ENDOF
      ;MATCH exit
   then
   text i SPLIT {: head:str tail:str :}
   d head CONTAINER-PATH? if
      d tail FIND-SET MATCH nullable
         none OF ENDOF
         some OF
            b BLOCK-RESTRICTIONS @ swap ENTITY-SET-RESTRICTIONS ATTACH-RESTRICTIONS
         ENDOF
      ;MATCH exit
   then
   d b head tail PROPERTY-BLOCK
   d b head tail PARAMETER-BLOCK ;

: RESOLVE-BLOCKS ( ^doc -- )
   {: d:^ :}
   d DOC-BLOCKS @ [: d swap BLOCK ;] WALK-BLOCKS ;

\ An alias becomes its namespace.
: TERM ( ^doc ^annotation -- )
   {: d:^ a:^ :}
   d a ANNOTATION-NAMESPACE @ ALIAS a ANNOTATION-NAMESPACE ! ;

\ A's term on the target whose list starts at LIST.
: TERM-KEY ( ^doc ^annotation ^annotation -- )
   {: d:^ list:^ a:^ :}
   a ANNOTATION-NAMESPACE @ {: ns:str :}
   d KIND-TERM KEY-NEW d list KEY-AT+ d ns STR:LEN KEY-CELL+ d ns KEY+
   d a ANNOTATION-NAME @ KEY+ ;

\ The earlier of A and B in the document.
: EARLIER ( nullable<annotation> nullable<annotation> -- nullable<annotation> )
   {: a b :}
   a MATCH nullable
      none OF b ENDOF
      some OF
         {: x:^annotation :}
         b MATCH nullable
            none OF a ENDOF
            some OF
               {: y:^annotation :}
               x ANNOTATION-OFFSET @ y ANNOTATION-OFFSET @ < if a else b then
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ The candidate A makes when an annotation in LIST has its term.
: UNIQUE ( ^doc ^annotation ^annotation -- nullable<annotation> )
   {: d:^ list:^ a:^ :}
   d list a TERM-KEY
   d FIND MATCH nullable
      none OF d a REMEMBER-AT NULLABLE:NONE ENDOF
      some OF
         {: held:^annotation :}
         held ANNOTATION-OFFSET @ a ANNOTATION-OFFSET @ < if a NULLABLE:SOME
         else d a REMEMBER-AT held NULLABLE:SOME then
      ENDOF
   ;MATCH ;

\ The Annotation at AT is rejected as a second of the term NAMESPACE, NAME.
: SECOND-TERM ( ^doc n str str -- )
   {: d:^ at:n ns:str nm:str :}
   d at PLACE
   s" one `Annotation` of term " REASON:APPEND nm QUOTE
   s"  of " REASON:APPEND ns QUOTE s"  per target" REASON:APPEND
   s" a second" s" remove one of the two" FOUND ;

\ A, unless none, is rejected as a second annotation of its term.
: DUPLICATE ( ^doc nullable<annotation> -- )
   {: d:^ a :}
   a MATCH nullable
      none OF ENDOF
      some OF
         {: x:^annotation :}
         d x ANNOTATION-OFFSET @ x ANNOTATION-NAMESPACE @ x ANNOTATION-NAME @
         SECOND-TERM
      ENDOF
   ;MATCH ;

\ A, an annotation of the list from LIST, read; LEAST the least candidate yet.
: TERM-STEP ( nullable<annotation> ^doc ^annotation ^annotation -- nullable<annotation> )
   {: least d:^ list:^ a:^ :}
   d a TERM
   least d list a UNIQUE EARLIER ;

\ Rejects a second annotation of one term on one target, at its later copy.
: TERMS ( ^doc nullable<annotation> -- )
   {: d:^ list :}
   list MATCH nullable
      none OF ENDOF
      some OF
         {: head:^annotation :}
         NULLABLE:NONE list [: d head rot TERM-STEP ;] WALK-ANNOTATIONS
         d swap DUPLICATE
      ENDOF
   ;MATCH ;

: TYPE-TERMS ( ^doc ^entity-type -- )
   {: d:^ t:^ :}
   d t ENTITY-TYPE-ANNOTATIONS @ TERMS
   t ENTITY-TYPE-PROPERTIES @ [: PROPERTY-ANNOTATIONS @ d swap TERMS ;] WALK-PROPERTIES ;

: OPERATION-TERMS ( ^doc ^operation -- )
   {: d:^ o:^ :}
   o OPERATION-PARAMETERS @
   [: PARAMETER-PROPERTY @ PROPERTY-ANNOTATIONS @ d swap TERMS ;]
   WALK-PARAMETERS ;

: RESOLVE-TERMS ( ^doc -- )
   {: d:^ :}
   d DOC-TYPES @ [: d swap TYPE-TERMS ;] WALK-TYPES
   d DOC-MODEL @ METADATA-OPERATIONS @
   [: d swap OPERATION-TERMS ;] WALK-OPERATIONS ;

: CAPABILITIES$ ( -- str ) s" Org.OData.Capabilities.V1" ;

: CAPABILITIES? ( ^doc ^restriction -- bool )
   {: d:^ r:^ :}
   d r RESTRICTION-NAMESPACE @ ALIAS CAPABILITIES$ STR:= ;

\ The PropertyValue at AT is rejected as a second giving member M of a
\ restriction of C, of the navigation NAME where NAME is not empty.
: SECOND-MEMBER ( ^doc n member capability str -- )
   {: d:^ at:n m:member c:capability name:str :}
   d at PLACE
   s" one `PropertyValue` " REASON:APPEND m c MEMBER-NAME$ QUOTE
   s"  of term " REASON:APPEND c TERM-NAME$ QUOTE
   s"  of " REASON:APPEND CAPABILITIES$ QUOTE s"  per target" REASON:APPEND
   name STR:LEN 0<> if s"  and navigation " REASON:APPEND name QUOTE then
   s" a second" s" remove one of the two" FOUND ;

\ The earlier of the clashes of K at AT and of M at X, an offset of 0 none.
: EARLIER-CLASH ( member n member n -- member n )
   {: k:member at:n m:member x:n :}
   x 0= if k at exit then
   at 0<> at x < and if k at exit then
   m x ;

\ G's member M into R.
: TAKE-MEMBER ( ^restriction ^restriction member -- )
   {: r:^ g:^ m:member :}
   g m GIVEN-AT @ {: x:n :}
   x r m GIVEN-AT !
   m MATCH member
      allowed OF g RESTRICTION-ALLOWED @ r RESTRICTION-ALLOWED ! ENDOF
      excluded OF g RESTRICTION-PATHS @ r RESTRICTION-PATHS ! ENDOF
      required OF g RESTRICTION-REQUIRED @ r RESTRICTION-REQUIRED ! ENDOF
      required-paths OF
         g RESTRICTION-REQUIRED-PATHS @ r RESTRICTION-REQUIRED-PATHS !
      ENDOF
   ;MATCH ;

\ G's member M into R when only G gives it; when both do, R keeps the earlier
\ offset, and the later is a clash, answered when earlier than K at AT.
: CLASH ( member n ^restriction ^restriction member -- member n )
   {: k:member at:n r:^ g:^ m:member :}
   g m GIVEN-AT @ {: x:n :}
   r m GIVEN-AT @ {: y:n :}
   x 0= if k at exit then
   y 0= if r g m TAKE-MEMBER k at exit then
   x y min r m GIVEN-AT !
   k at m x y max EARLIER-CLASH ;

\ G's members into R, the earliest of K at AT and their clashes answered.
: COMBINE ( member n ^restriction ^restriction -- member n )
   {: k:member at:n r:^ g:^ :}
   k at r g MEMBER-ALLOWED CLASH r g MEMBER-EXCLUDED CLASH
   r g MEMBER-REQUIRED CLASH r g MEMBER-REQUIRED-PATHS CLASH ;

\ Whether G is a restriction of C read for the navigation NAME, empty for
\ a set's own.
: OF-GROUP? ( ^doc capability str ^restriction -- bool )
   {: d:^ c:capability name:str g:^ :}
   g RESTRICTION-CAPABILITY @ c CAPABILITY-EQ d g CAPABILITIES? and
   g RESTRICTION-NAVIGATION @ name STR:= and ;

\ G, when a restriction of C for the navigation NAME, combined into R, the
\ restrictions combined so far, with the earliest clash K at AT.
: COMBINE-STEP ( nullable<restriction> member n ^restriction ^doc capability str -- nullable<restriction> member n )
   {: r k:member at:n g:^ d:^ c:capability name:str :}
   d c name g OF-GROUP? 0= if r k at exit then
   k at g RESTRICTION-TWICE @ g RESTRICTION-TWICE-AT @ EARLIER-CLASH
   {: k2:member at2:n :}
   r MATCH nullable
      none OF g NULLABLE:SOME k2 at2 ENDOF
      some OF {: held:^restriction :} r k2 at2 held g COMBINE ENDOF
   ;MATCH ;

\ S's restrictions of C for the navigation NAME, empty for its own,
\ combined into one, in any order.
: COMBINED ( ^doc ^entity-set capability str -- nullable<restriction> )
   {: d:^ s:^ c:capability name:str :}
   NULLABLE:NONE MEMBER-ALLOWED 0
   s ENTITY-SET-RESTRICTIONS @ [: d c name COMBINE-STEP ;]
   WALK-RESTRICTIONS
   {: r k:member at:n :}
   at 0<> if d at k c name SECOND-MEMBER then
   r ;

\ S's InsertRestrictions for the navigation NAME, combined; none for none.
: NAVIGATION-INSERT ( ^entity-set str -- nullable<restriction> )
   {: s:^ name:str :}
   s ENTITY-SET-INSERTS @ begin dup MATCH nullable
      none OF false ENDOF
      some OF
         dup RESTRICTION-NAVIGATION @ name STR:= if drop false
         else nip RESTRICTION-KEPT @ true then
      ENDOF
   ;MATCH while repeat ;

\ G's navigation's InsertRestrictions combined onto S's `inserts`, once.
: KEEP-NAVIGATION ( ^doc ^entity-set ^restriction -- )
   {: d:^ s:^ g:^ :}
   g RESTRICTION-NAVIGATION @ {: name:str :}
   name STR:LEN 0= if exit then
   s name NAVIGATION-INSERT NULLABLE:SOME? if exit then
   d s CAPABILITY-INSERT name COMBINED MATCH nullable
      none OF ENDOF
      some OF
         {: r:^restriction :}
         s ENTITY-SET-INSERTS @ r RESTRICTION-KEPT !
         r NULLABLE:SOME s ENTITY-SET-INSERTS !
      ENDOF
   ;MATCH ;

: SET-RESTRICTIONS ( ^doc ^entity-set -- )
   {: d:^ s:^ :}
   d s CAPABILITY-FILTER s" " COMBINED s ENTITY-SET-FILTER !
   d s CAPABILITY-SORT s" " COMBINED s ENTITY-SET-SORT !
   d s CAPABILITY-READ s" " COMBINED s ENTITY-SET-READ !
   d s CAPABILITY-UPDATE s" " COMBINED s ENTITY-SET-UPDATE !
   d s CAPABILITY-INSERT s" " COMBINED s ENTITY-SET-INSERT !
   s ENTITY-SET-RESTRICTIONS @ [: d s rot KEEP-NAVIGATION ;] WALK-RESTRICTIONS ;

: RESOLVE-RESTRICTIONS ( ^doc -- )
   {: d:^ :}
   d DOC-MODEL @ METADATA-SETS @ [: d swap SET-RESTRICTIONS ;] WALK-SETS ;

: RESOLVE ( ^doc -- )
   {: d:^ :}
   d RESOLVE-BASES
   d INDEX-NAMES
   d RESOLVE-CONTAINER-TYPES
   d RESOLVE-ENDS
   d RESOLVE-NAVIGATIONS
   d RESOLVE-VALUE-TYPES
   d RESOLVE-OPERATIONS
   d TARGETS-NEW
   d RESOLVE-ASSOCIATION-SETS
   d RESOLVE-BINDINGS
   d RESOLVE-SECONDS
   d RESOLVE-BLOCKS
   d RESOLVE-RESTRICTIONS
   d RESOLVE-TERMS ;

: PARSE ( XML:reader ^doc -- )
   {: d:^ :}
   d EVENTS XML:CLOSE
   d RESOLVE ;

\ Drops the window's bytes before the last event, counted and hashed, once they
\ are as many as those after them: each move copies fewer bytes than were read
\ since the last.
: AHEAD-TRIM ( ^doc -- )
   {: d:^ :}
   d DOC-OFFSET @ {: at:n :}
   d at d WINDOW-END WINDOW-PART {: s:str :}
   at d DOC-WINDOW-AT @ - s STR:LEN < if exit then
   d LINES-OF
   d at COUNT-TO
   d at HASH-TO
   d DOC-AHEAD @ {: v:^ :}
   s STR:DATA v VEC:BYTES STR:DATA s STR:LEN BYTE-COPY
   v s STR:LEN VEC:RESIZE-N
   v VEC:BYTES d DOC-WINDOW !
   at d DOC-WINDOW-AT ! ;

\ The fill's next bytes, at most ROOM, onto the window; none once it has ended.
: PULL ( ^doc n -- str )
   {: d:^ room:n :}
   d WINDOW-END {: end:n :}
   d DOC-SUPPLY @ SUPPLY-OPEN SUPPLY-EQ 0= if d end end WINDOW-PART exit then
   d AHEAD-TRIM
   SUPPLY-BROKEN d DOC-SUPPLY !
   d DOC-AHEAD @ {: v:^ :}
   d DOC-FILL-CTX @ v room VEC:EXTEND-N d DOC-FILL @ execute {: got:n :}
   got 0 < got room > or if XML:E-RANGE throw then
   got 0= if SUPPLY-ENDED else SUPPLY-OPEN then d DOC-SUPPLY !
   v d DOC-WINDOW @ STR:LEN got + VEC:RESIZE-N
   v VEC:BYTES d DOC-WINDOW !
   d end end got + WINDOW-PART ;

\ Rejects the window's first two bytes as METADATA does: XML:INIT-INPUT reads
\ UTF-16, where its offsets are no count of the fill's bytes, and words its
\ rejection of UTF-32 otherwise. XML:INIT rejects each start UTF-16 has, and
\ NEXT a NUL, which begins the other starts of UTF-32.
: START-CHECK ( ^doc -- )
   {: d:^ :}
   d DOC-WINDOW @ {: s:str :}
   d DOC-START-CURSOR @ HEAP:ALLOCATOR s XML:INIT
   s STR:DATA c@ 0= if XML:NEXT drop then
   XML:CLOSE ;

\ The XML reader's fill. The reader takes a start START-CHECK rejects for no
\ shorter than two bytes, so it reads nothing before the check.
: SUPPLIED ( ^n SPAN:span<u8> -- n )
   {: ctx:^ out :}
   ctx CTX>DOC {: d:^ :}
   d WINDOW-END {: before:n :}
   d out SPAN:LEN PULL {: s:str :}
   before 2 < d WINDOW-END 2 >= and if d START-CHECK then
   s out SPAN:COPY
   s STR:LEN ;

\ The most bytes one step of REACHES? asks the fill for.
4096 constant PIECE

\ Whether the document goes on to the offset TO, the fill asked for more; the
\ bytes before FROM count as passed, so a long content is never held whole.
: REACHES? ( ^doc n n -- bool )
   {: d:^ from:n to:n :}
   begin d WINDOW-END to < while
      d WINDOW-END from min d DOC-OFFSET !
      d PIECE PULL STR:LEN 0= if false exit then
   repeat true ;

\ Whether the repeat's content, read to the last event's end, goes on as the
\ first's does to its end tag.
: GOES-ON? ( ^doc -- bool )
   {: d:^ :}
   d DOC-FIRST-BODY @ {: b:^ :}
   d DOC-BODY-START @ b BODY-LEN @ + {: end:n :}
   end d DOC-OFFSET @ d DOC-EVENT-LEN @ + < if false exit then
   d end end 2 + REACHES? 0= if false exit then
   d end BODY-CLOSE b BODY-SHA @ STR:= 0= if false exit then
   d end end 2 + WINDOW-PART s" </" STR:= ;

\ CODE, thrown while the document was read: a fault of the document inside a
\ repeat that differs from its first is the difference. E-ENCODING may be of
\ bytes past the repeat, and a `broken` fill's code is its own. CODE's text is
\ kept over the fill, which may state one of its own.
: REPEAT-FAULT ( ^doc n -- )
   {: d:^ code:n :}
   d DOC-PHASE @ PHASE-REPEATED PHASE-EQ 0= if exit then
   code XML:INPUT-FAULT? 0= code XML:E-ENCODING = or if exit then
   d DOC-SUPPLY @ SUPPLY-BROKEN SUPPLY-EQ if exit then
   code REASON:KEEP {: kept :}
   [: d GOES-ON? 0= if d REPEAT-DIFFERS then ;] catch {: other:n :}
   other 0= if kept code REASON:THROW-KEPT then
   kept MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   other throw ;

\ The types from T up that declare properties, collected in BUF, a cell per
\ base type and T, so the callback runs over them from the top down.
: PROPERTIES-IN ( ^entity-type [ ^property -- ] ^u8 NUMBER:alloc-byte-len -- )
   drop >TYPES {: t:^ q buf:^ :}
   0 t ENTITY-TYPE-PROPERTIES @ NULLABLE:SOME? if t NULLABLE:SOME
   else t ENTITY-TYPE-PROPERTY-BASE @ then
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            2dup swap cells buf swap + ! ENTITY-TYPE-PROPERTY-BASE @ swap 1+ swap
            true
         ENDOF
      ;MATCH
   while repeat drop
   begin dup 0 > while
      1- dup cells buf swap + @ ENTITY-TYPE-PROPERTIES @
      [: q execute ;] WALK-PROPERTIES
   repeat drop ;

: PROPERTIES-OF ( ^entity-type [ ^property -- ] -- )
   over ENTITY-TYPE-DEPTH @ 1+ cells MEM:BYTES-ALLOC-LEN
   [: PROPERTIES-IN ;] MEM:WITH-BYTES ;

: NAVIGATIONS-IN ( ^entity-type [ ^navigation -- ] ^u8 NUMBER:alloc-byte-len -- )
   drop >TYPES {: t:^ q buf:^ :}
   0 t ENTITY-TYPE-NAVIGATIONS @ NULLABLE:SOME? if t NULLABLE:SOME
   else t ENTITY-TYPE-NAVIGATION-BASE @ then
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            2dup swap cells buf swap + ! ENTITY-TYPE-NAVIGATION-BASE @ swap 1+ swap
            true
         ENDOF
      ;MATCH
   while repeat drop
   begin dup 0 > while
      1- dup cells buf swap + @ ENTITY-TYPE-NAVIGATIONS @
      [: q execute ;] WALK-NAVIGATIONS
   repeat drop ;

: NAVIGATIONS-OF ( ^entity-type [ ^navigation -- ] -- )
   over ENTITY-TYPE-DEPTH @ 1+ cells MEM:BYTES-ALLOC-LEN
   [: NAVIGATIONS-IN ;] MEM:WITH-BYTES ;

\ Whether T is the navigation's owner or derives from it.
: HAS-NAVIGATION? ( ^entity-type ^navigation -- bool )
   NAVIGATION-OWNER @ {: t:^ o:^ :}
   t ENTITY-TYPE-RANK @ {: r:n :}
   o ENTITY-TYPE-RANK @ r <= r o ENTITY-TYPE-RANK-END @ <= and ;

: TARGET-IN ( ^metadata n n ^u8 NUMBER:alloc-byte-len -- option<n> )
   drop {: m:^ a:n b:n key:^ :}
   a key CELL-VIEW !
   b key 1 cells + CELL-VIEW !
   m TARGETS-OF key 2 cells >str MAP:GET ;

\ The targets entry under the addresses A and B.
: TARGET-OF ( ^metadata n n -- option<n> )
   2 cells MEM:BYTES-ALLOC-LEN [: TARGET-IN ;] MEM:WITH-BYTES ;

\ The set at X's End for the role E plays.
: END-SET ( ^association-set ^association-end -- nullable<entity-set> )
   {: x:^ e:^ :}
   x ASSOCIATION-SET-ENDS @ begin dup MATCH nullable
      none OF false ENDOF
      some OF
         dup SET-END-END @ e = if drop false
         else nip SET-END-NEXT @ true then
      ENDOF
   ;MATCH while repeat
   MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF SET-END-SET @ NULLABLE:SOME ENDOF
   ;MATCH ;

: V2-TARGET ( ^entity-set ^navigation -- nullable<entity-set> )
   {: s:^ n:^ :}
   n NAVIGATION-OWNER @ ENTITY-TYPE-MODEL @
   s PTR>N n NAVIGATION-FROM @ PTR>N TARGET-OF MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF >RECORD n NAVIGATION-TO @ END-SET ENDOF
   ;MATCH ;

: V4-TARGET ( ^entity-set ^navigation -- nullable<entity-set> )
   {: s:^ n:^ :}
   n NAVIGATION-OWNER @ ENTITY-TYPE-MODEL @
   s PTR>N n PTR>N TARGET-OF MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF >RECORD NULLABLE:SOME ENDOF
   ;MATCH ;

: KEY-REFS-OF ( ^entity-type [ ^key-ref -- ] -- )
   {: t:^ q :}
   t ENTITY-TYPE-KEY-HOLDER @ ENTITY-TYPE-KEY @ [: q execute ;] WALK-KEY-REFS ;

\ Whether the paths from the first on list P's name.
: LISTS? ( nullable<path> ^property -- bool )
   {: p:^ :}
   begin dup MATCH nullable
      none OF false ENDOF
      some OF
         dup PATH-TEXT @ p PROPERTY-NAME @ STR:= if drop false
         else nip PATH-NEXT @ true then
      ENDOF
   ;MATCH while repeat NULLABLE:SOME? ;

\ Whether R allows its capability on no property or lists P's name.
: RESTRICTS? ( ^restriction ^property -- bool )
   {: r:^ p:^ :}
   r RESTRICTION-ALLOWED @ 0= if true exit then
   r RESTRICTION-PATHS @ p LISTS? ;

\ Whether LIST holds the sap: attribute NAME with the text TEXT exactly.
: SAP? ( nullable<annotation> str str -- bool )
   {: list name:str text:str :}
   list SAP-DATA$ name ANNOTATION
   if text STR:= else drop false then ;

\ Whether P's sap: attribute NAME and R, unless none, allow P.
: ALLOWED? ( ^property str nullable<restriction> -- bool )
   {: p:^ name:str r :}
   p PROPERTY-ANNOTATIONS @ name s" false" SAP? if false exit then
   r MATCH nullable
      none OF true ENDOF
      some OF p RESTRICTS? 0= ENDOF
   ;MATCH ;

: OPERATION-V2? ( ^operation -- bool ) OPERATION-HOLDER @ TYPE-V2? ;

\ Whether O's binding is a collection exactly when MANY.
: SAME-MANY? ( ^operation bool -- bool )
   {: o:^ many:bool :}
   o OPERATION-MANY @ if many else many 0= then ;

\ Whether O is bound to T, to a collection of T when MANY, or unbound for
\ none.
: BOUND-TO? ( ^operation nullable<entity-type> bool -- bool )
   {: o:^ t many:bool :}
   t MATCH nullable
      none OF o OPERATION-BOUND @ 0= ENDOF
      some OF
         {: u:^ :}
         o OPERATION-BINDING @ MATCH nullable
            none OF false ENDOF
            some OF u = o many SAME-MANY? and ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ LAST and COUNT, after O when O is NAME bound as BOUND-TO? asks.
: COUNT-MATCH ( nullable<operation> n ^operation str nullable<entity-type> bool -- nullable<operation> n )
   {: last count:n o:^ name:str t many:bool :}
   o name NAMED? o t many BOUND-TO? and 0= if last count exit then
   o NULLABLE:SOME count 1+ ;

\ The operations NAME bound to T, to a collection of T when MANY, or
\ unbound for none: the last of them, none for none, and their count.
: OPERATIONS-OF ( ^metadata str nullable<entity-type> bool -- nullable<operation> n )
   {: m:^ name:str t many:bool :}
   NULLABLE:NONE 0 m METADATA-OPERATIONS @
   [: name t many COUNT-MATCH ;] WALK-OPERATIONS ;

\ The one operation OPERATIONS-OF finds; none for none or more than one.
: SOLE-OPERATION ( ^metadata str nullable<entity-type> bool -- nullable<operation> )
   OPERATIONS-OF 1 = if exit then drop NULLABLE:NONE ;

\ T or its nearest base type to which an operation NAME is bound, alone or,
\ when MANY, as a collection; none for none.
: BINDING-OF ( ^metadata str ^entity-type bool -- nullable<entity-type> )
   {: m:^ name:str t:^ many:bool :}
   t NULLABLE:SOME begin
      dup MATCH nullable
         none OF false ENDOF
         some OF
            {: u:^ :}
            m name u NULLABLE:SOME many OPERATIONS-OF nip 0=
         ENDOF
      ;MATCH
   while
      MATCH nullable
         none OF NULLABLE:NONE ENDOF
         some OF ENTITY-TYPE-BASE @ ENDOF
      ;MATCH
   repeat ;

\ The import NAME, none for none.
: IMPORT-OF ( ^metadata str -- nullable<operation-import> )
   {: m:^ name:str :}
   m METADATA-IMPORTS @ begin dup MATCH nullable
      none OF false ENDOF
      some OF
         dup OPERATION-IMPORT-NAME @ name STR:= if drop false
         else nip OPERATION-IMPORT-NEXT @ true then
      ENDOF
   ;MATCH while repeat ;

\ The operation the import NAME leads to, else the unbound operation NAME.
: UNBOUND-OPERATION ( ^metadata str -- nullable<operation> )
   {: m:^ name:str :}
   m name IMPORT-OF MATCH nullable
      none OF m name NULLABLE:NONE false SOLE-OPERATION ENDOF
      some OF
         OPERATION-IMPORT-TARGET @ {: target:str :}
         m target NULLABLE:NONE false SOLE-OPERATION
      ENDOF
   ;MATCH ;

\ The operation NAME bound to T, or to its nearest base type that has one,
\ as a collection when MANY.
: BOUND-OPERATION ( ^metadata str ^entity-type bool -- nullable<operation> )
   {: m:^ name:str t:^ many:bool :}
   m name t many BINDING-OF MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :} m name b NULLABLE:SOME many SOLE-OPERATION ENDOF
   ;MATCH ;

: CORE$ ( -- str ) s" Org.OData.Core.V1" ;

\ Whether R carries Core.OptionalParameter.
: PARAMETER-OPTIONAL? ( ^parameter -- bool )
   PARAMETER-PROPERTY @ PROPERTY-ANNOTATIONS @
   CORE$ s" OptionalParameter" ANNOTATION-OF NULLABLE:SOME? ;

\ Whether LIST holds Core's tag term NAME as true: valueless or `true`.
: CORE-TAG? ( nullable<annotation> str -- bool )
   {: list name:str :}
   list CORE$ name ANNOTATION 0= if drop false exit then
   {: v:str :}
   v STR:LEN 0= v s" true" STR:= or ;

\ Whether a property of LIST is declared ConcurrencyMode="Fixed".
: ANY-FIXED? ( nullable<property> -- bool )
   false swap [: PROPERTY-FIXED @ or ;] WALK-PROPERTIES ;

: SCRATCH-NEW ( ^doc -- )
   {: d:^ :}
   d DOC-NAMES @ ARENA:ALLOCATOR {: al:^ :}
   al [type] XML:cursor ALLOC:NEW d DOC-CURSOR !
   al [type] XML:cursor ALLOC:NEW d DOC-START-CURSOR !
   al 0 [type] u8 VEC:NEW d DOC-SCRATCH !
   al 0 [type] u8 VEC:NEW d DOC-AHEAD !
   SUPPLY-ENDED d DOC-SUPPLY !
   al 0 [type] text-line VEC:NEW d DOC-LINES !
   al 0 [type] n VEC:NEW d DOC-UNPLACED !
   1 d DOC-LINE-NUMBER !
   d DOC-NAMES @ SHA256-CTX-BYTES SHA-BYTES + ARENA:ALLOC drop d DOC-SHA !
   d 16 MAP-NEW ;

\ A document not yet read, its scratch in `names`, which MODEL-READ releases.
: DOC-NEW ( ^ARENA:arena -- ^doc )
   {: arena:^ :}
   arena DOCS-NEW {: d:^ :}
   arena MODELS-NEW d DOC-MODEL !
   arena d DOC-ARENA !
   ARENA:NEW d DOC-NAMES !
   [: d SCRATCH-NEW ;] catch {: code:n :}
   code 0<> if d DOC-NAMES @ ARENA:RELEASE code throw then
   d ;

\ The model of D, read with the code CODE, its scratch released.
: MODEL-READ ( ^doc n -- ^metadata )
   {: d:^ code:n :}
   [: d code REPEAT-FAULT ;] catch {: differs:n :}
   d DOC-CURSOR @ XML:DISPOSE
   d DOC-START-CURSOR @ XML:DISPOSE
   d DOC-NAMES @ ARENA:RELEASE
   differs 0<> if differs throw then
   code 0<> if code throw then
   d DOC-TYPES @ d DOC-MODEL @ METADATA-TYPES !
   d DOC-MODEL @ ;

public

: METADATA ( ^ARENA:arena str -- ^metadata )
   {: arena:^ src:str :}
   arena DOC-NEW {: d:^ :}
   src d DOC-WINDOW !
   [: d DOC-CURSOR @ HEAP:ALLOCATOR src XML:INIT d PARSE ;] catch
   d swap MODEL-READ ;

\ METADATA of the document the fill gives, called with ctx as XML:INIT-INPUT
\ calls it.
: METADATA-INPUT ( ^ARENA:arena ^n [ ^n SPAN:span<u8> -- n ] -- ^metadata )
   {: arena:^ ctx:^ fill :}
   arena DOC-NEW {: d:^ :}
   ctx d DOC-FILL-CTX !
   fill d DOC-FILL !
   SUPPLY-OPEN d DOC-SUPPLY !
   [: d DOC-CURSOR @ HEAP:ALLOCATOR d DOC>CTX [: SUPPLIED ;] XML:INIT-INPUT
      d PARSE ;] catch
   d swap MODEL-READ ;

: ENTITY-SET ( ^metadata str -- nullable<entity-set> ) INDEXED-SET ;

: EACH-ENTITY-SET ( ^metadata [ ^entity-set -- ] -- )
   {: m:^ q :}
   m METADATA-SETS @ [: q execute ;] WALK-SETS ;

: ENTITY-SET-NAME$ ( ^entity-set -- str ) ENTITY-SET-NAME @ ;

: ENTITY-TYPE ( ^entity-set -- ^entity-type ) ENTITY-SET-TYPE @ ;

\ The type's Name as its Schema declares it, unqualified: the model's copy,
\ which lives in METADATA's arena.
: ENTITY-TYPE-NAME$ ( ^entity-type -- str ) ENTITY-TYPE-NAME @ ;

\ The base type's properties first, then the type's own, in declared order.
: EACH-PROPERTY ( ^entity-type [ ^property -- ] -- ) PROPERTIES-OF ;

\ The type's or a base type's property NAME.
: PROPERTY ( ^entity-type str -- nullable<property> ) FIND-PROPERTY ;

\ The key in declared order: the type's own, else its nearest base type's.
: EACH-KEY ( ^entity-type [ ^property -- ] -- )
   {: q :}
   [: KEY-REF-PROPERTY @ q execute ;] KEY-REFS-OF ;

: PROPERTY-NAME$ ( ^property -- str ) PROPERTY-NAME @ ;
: PROPERTY-TYPE$ ( ^property -- str ) PROPERTY-TYPE @ ;
: NULLABLE? ( ^property -- bool ) PROPERTY-NULLABLE @ ;

\ Whether a property of the type or a base type, a key property included,
\ is declared ConcurrencyMode="Fixed": V2's mark of a property whose value
\ the service checks for optimistic concurrency, through the entity's ETag.
\ V4 CSDL has no such attribute and names those properties in
\ its set's Core.OptimisticConcurrency annotation, which is not read here:
\ a V4 type answers true only for a document that gives the attribute anyway.
: TOKENED? ( ^entity-type -- bool )
   NULLABLE:SOME false swap begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF
            dup ENTITY-TYPE-PROPERTIES @ ANY-FIXED? rot or
            swap ENTITY-TYPE-BASE @ true
         ENDOF
      ;MATCH
   while repeat drop ;

\ The base type's navigation properties first, then the type's own.
: EACH-NAVIGATION ( ^entity-type [ ^navigation -- ] -- ) NAVIGATIONS-OF ;

\ The type's or a base type's navigation property NAME.
: NAVIGATION ( ^entity-type str -- nullable<navigation> ) FIND-NAVIGATION ;

: NAVIGATION-NAME$ ( ^navigation -- str ) NAVIGATION-NAME @ ;
: TO-MANY? ( ^navigation -- bool ) NAVIGATION-MANY @ ;

\ The entity type of the navigation's rows: V2 its ToRole End's type, V4 its
\ Type's, `Collection(...)` taken off; WIRE-ENTITY writes a deep insert's
\ rows of the navigation by it. Unlike NAVIGATION-TARGET it takes no source
\ set, so it answers for a row nested in another, and answers a type where
\ NAVIGATION-TARGET finds no set.
: TARGET-TYPE ( ^navigation -- ^entity-type ) NAVIGATION-TARGET-TYPE @ ;

\ The set the navigation leads to from SET; none when SET's type lacks it or no
\ association set or binding names a set.
: NAVIGATION-TARGET ( ^entity-set ^navigation -- nullable<entity-set> )
   {: s:^ n:^ :}
   s ENTITY-SET-TYPE @ n HAS-NAVIGATION? 0= if NULLABLE:NONE exit then
   n NAVIGATION-OWNER @ TYPE-V2? if s n V2-TARGET exit then
   s n V4-TARGET ;

private

\ The paths R's RequiredProperties lists; none for none.
: REQUIRED-OF ( nullable<restriction> -- nullable<path> )
   MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF RESTRICTION-REQUIRED-PATHS @ ENDOF
   ;MATCH ;

\ Whether R gives RequiredProperties, an empty Collection among them.
: GIVES-REQUIRED? ( nullable<restriction> -- bool )
   MATCH nullable
      none OF false ENDOF
      some OF RESTRICTION-REQUIRED-PATHS-AT @ 0<> ENDOF
   ;MATCH ;

\ The paths a create into S must name.
: INSERT-REQUIRED ( ^entity-set -- nullable<path> )
   ENTITY-SET-INSERT @ REQUIRED-OF ;

\ The paths a record nested along N in a create into S must name: N's own
\ InsertRestrictions' RequiredProperties in S's NavigationRestrictions, else
\ those of the set N leads to from S; none when it leads to none.
: NAVIGATION-REQUIRED ( ^entity-set ^navigation -- nullable<path> )
   {: s:^ n:^ :}
   s n NAVIGATION-NAME @ NAVIGATION-INSERT {: own :}
   own GIVES-REQUIRED? if own REQUIRED-OF exit then
   s n NAVIGATION-TARGET MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF INSERT-REQUIRED ENDOF
   ;MATCH ;

: SOURCE-NAV ( ^navigation ^entity-set ^entity-set [ ^entity-set ^navigation -- ] -- )
   {: n:^ s:^ t:^ q :}
   s n NAVIGATION-TARGET MATCH nullable
      none OF ENDOF
      some OF t = if s n q execute then ENDOF
   ;MATCH ;

: SOURCE-SET ( ^entity-set ^entity-set [ ^entity-set ^navigation -- ] -- )
   {: s:^ t:^ q :}
   s ENTITY-SET-TYPE @ [: s t q SOURCE-NAV ;] EACH-NAVIGATION ;

public

\ Each set and navigation leading to the given set, by set then by navigation.
: EACH-SOURCE ( ^metadata ^entity-set [ ^entity-set ^navigation -- ] -- )
   {: m:^ t:^ q :}
   m [: t q SOURCE-SET ;] EACH-ENTITY-SET ;

\ The text of the type's annotation of the term NAMESPACE, NAME, and whether
\ it has one.
: TYPE-ANNOTATION$ ( ^entity-type str str -- str bool )
   {: t:^ ns:str name:str :}
   t ENTITY-TYPE-ANNOTATIONS @ ns name ANNOTATION ;

: PROPERTY-ANNOTATION$ ( ^property str str -- str bool )
   {: p:^ ns:str name:str :}
   p PROPERTY-ANNOTATIONS @ ns name ANNOTATION ;

\ Whether a $filter on SET may name PROP, a property of SET's type: false when
\ PROP's sap:filterable or SET's FilterRestrictions says not, else true.
: FILTERABLE? ( ^entity-set ^property -- bool )
   {: s:^ p:^ :} p s" filterable" s ENTITY-SET-FILTER @ ALLOWED? ;

\ Whether an $orderby on SET may name PROP, a property of SET's type: false
\ when PROP's sap:sortable or SET's SortRestrictions says not, else true.
: SORTABLE? ( ^entity-set ^property -- bool )
   {: s:^ p:^ :} p s" sortable" s ENTITY-SET-SORT @ ALLOWED? ;

\ Whether SET may be read alone: false when SET's sap:addressable or its
\ ReadRestrictions says not, else true.
: READABLE? ( ^entity-set -- bool )
   {: s:^ :}
   s ENTITY-SET-ANNOTATIONS @ s" addressable" s" false" SAP?
   if false exit then
   s ENTITY-SET-READ @ MATCH nullable
      none OF true ENDOF
      some OF RESTRICTION-ALLOWED @ ENDOF
   ;MATCH ;

\ Whether a read of SET must give a $filter: true when SET's
\ sap:requires-filter or its FilterRestrictions says so, else false.
: FILTER-REQUIRED? ( ^entity-set -- bool )
   {: s:^ :}
   s ENTITY-SET-ANNOTATIONS @ s" requires-filter" s" true" SAP?
   if true exit then
   s ENTITY-SET-FILTER @ MATCH nullable
      none OF false ENDOF
      some OF RESTRICTION-REQUIRED @ ENDOF
   ;MATCH ;

\ Whether a $filter on SET must name PROP, a property of SET's type: true when
\ PROP's sap:required-in-filter or SET's FilterRestrictions says so, else false.
: REQUIRED-IN-FILTER? ( ^entity-set ^property -- bool )
   {: s:^ p:^ :}
   p PROPERTY-ANNOTATIONS @ s" required-in-filter" s" true" SAP?
   if true exit then
   s ENTITY-SET-FILTER @ MATCH nullable
      none OF false ENDOF
      some OF RESTRICTION-REQUIRED-PATHS @ p LISTS? ENDOF
   ;MATCH ;

private

\ Whether S's sap:updatable lets an update set its properties; true for none.
: SET-UPDATABLE? ( nullable<entity-set> -- bool )
   MATCH nullable
      none OF true ENDOF
      some OF
         ENTITY-SET-ANNOTATIONS @ s" updatable" s" false" SAP? 0=
      ENDOF
   ;MATCH ;

\ The restriction S's field FIELD holds, none for none.
: SET-RESTRICTION ( nullable<entity-set> [ ^entity-set -- ^nullable<restriction> ] -- nullable<restriction> )
   {: s field :}
   s MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF field execute @ ENDOF
   ;MATCH ;

public

\ Whether an update of SET may set PROP, of SET's type: false when SET's or
\ PROP's sap:updatable, SET's UpdateRestrictions or PROP's Core terms say
\ not; with no set, PROP's terms alone decide.
: UPDATABLE? ( nullable<entity-set> ^property -- bool )
   {: s p:^ :}
   s SET-UPDATABLE? 0= if false exit then
   p s" updatable" s [: ENTITY-SET-UPDATE ;] SET-RESTRICTION ALLOWED?
   0= if false exit then
   p PROPERTY-ANNOTATIONS @ {: list :}
   list s" Computed" CORE-TAG? list s" Immutable" CORE-TAG? or 0= ;

\ Whether a create may set PROP, of SET's type; SET's own create permission is
\ not read, as a set marked not creatable takes records through a navigation.
\ With no set, PROP's terms alone decide.
: CREATABLE? ( nullable<entity-set> ^property -- bool )
   {: s p:^ :}
   p s" creatable" s [: ENTITY-SET-INSERT ;] SET-RESTRICTION ALLOWED?
   0= if false exit then
   p PROPERTY-ANNOTATIONS @ s" Computed" CORE-TAG? 0= ;

\ The operation NAME bound to TYPE, or unbound for none.
: OPERATION ( ^metadata str nullable<entity-type> -- nullable<operation> )
   {: m:^ name:str t :}
   t MATCH nullable
      none OF m name UNBOUND-OPERATION ENDOF
      some OF {: u:^ :} m name u false BOUND-OPERATION ENDOF
   ;MATCH ;

\ The operation NAME bound to a collection of TYPE.
: COLLECTION-OPERATION ( ^metadata str ^entity-type -- nullable<operation> )
   true BOUND-OPERATION ;

: OPERATION-METHOD$ ( ^operation -- str )
   {: o:^ :}
   o OPERATION-V2? if
      o OPERATION-METHOD @ {: verb:str :}
      verb STR:LEN 0= if s" GET" exit then
      verb exit
   then
   o OPERATION-ACTION @ if s" POST" else s" GET" then ;

\ The entity type whose one record a V2 function import acts on, named by its
\ sap:action-for; none without one, and for a V4 operation.
: ACTION-FOR ( ^operation -- nullable<entity-type> ) OPERATION-ACTION-FOR @ ;

: EACH-PARAMETER ( ^operation [ ^parameter -- ] -- )
   {: o:^ q :}
   o OPERATION-PARAMETERS @ [: q execute ;] WALK-PARAMETERS ;

: PARAMETER-NAME$ ( ^parameter -- str ) PARAMETER-PROPERTY @ PROPERTY-NAME @ ;
: PARAMETER-TYPE$ ( ^parameter -- str ) PARAMETER-PROPERTY @ PROPERTY-TYPE @ ;
: PARAMETER-NULLABLE? ( ^parameter -- bool )
   PARAMETER-PROPERTY @ PROPERTY-NULLABLE @ ;

;package
