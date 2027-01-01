\ odata-test.f - ODATA over the hand-written documents and responses in
\ test/fixtures/odata/: every document read by METADATA read the same, model or
\ rejection, by METADATA-INPUT from pieces of 1, 7 and 4096 bytes and of drawn
\ sizes, whose fill's throws pass on and leave nothing held, UTF-16, UTF-32
\ and documents of 0 to 3 bytes among them; each model
\ printed as one canonical text and compared with the expected text beside it;
\ a V2 and a V4 page and record of the same
\ records written plain and compared with one expected text, the V4 page
\ also in 4.01's spelling, and each page PAGE reads or rejects here, and
\ drawn ones, read the same by EACH-RECORD from pieces however cut, with the
\ places of its rejections, and a throw of its quotation or its fill passed
\ on with its storage freed; a binding to a singleton leading to no set; each
\ corrupted copy rejected with its reason text, two with document text cut, a
\ MaxLength that is no whole number among them; and
\ ODATA:KEY's literal for each type a key may hold, and its rejection naming the
\ type's form with a value it takes, in both versions, over
\ keys-v2.xml and keys-v4.xml, which hold one set per type the version writes
\ in a key, keyed by it, a string longer than its MaxLength rejected and one
\ of its length in characters taken, as a key and in a record WIRE-ENTITY
\ writes, a type definition's MaxLength among them, string keys of one to
\ three parts drawn by a property and read back; a record copied as sets whose types share a member
\ name with types they do not derive from; a navigation of another type
\ leading to no set; properties and navigations looked up by name; a constant
\ annotation named like a restriction kept; a valueless term in an
\ Annotations block kept with empty text, and one holding a Record not; each
\ property's CREATABLE? and UPDATABLE? over settable-v2.xml's sap:creatable
\ and sap:updatable, of properties and of sets, and settable-v4.xml's
\ Core.Computed and Core.Immutable, valueless, true and false, inline and in
\ Annotations blocks under an alias, and one holding a Record, and over
\ settable-sets-v4.xml, cut from SAP's, a set's UpdateRestrictions and
\ InsertRestrictions, a set's Updatable false ruling out every property, its
\ Insertable false none, and its NonUpdatableProperties or
\ NonInsertableProperties what they name, a set with neither leaving each
\ property its own, and with no set a property ruled out by its set's
\ terms alone settable and one ruled out by its own sap: attribute or
\ Core terms not; a type and its set each declared twice read as one, and
\ a repeat one byte off, cut or malformed in its content rejected; the
\ records of expanded navigations given in order, or rejected with
\ COPY-ENTITY's texts; records' key objects, read back by KEY, or rejected; V2 date-time texts written and
\ read back, zoned ones read as UTC, and ones out of range or malformed read
\ as none; each set's read rules, V2 and V4, a set's restrictions of one term
\ read as one, and a member given twice rejected; the property
\ paths $filter values name, or their rejections; the sets and
\ navigations leading to a set; and records written by WIRE-ENTITY: the V2
\ record written plain and a V4 one of wire-v4.xml's Items, a property of
\ each type, every value, nested complex values, collections and deep
\ inserts included, written and read back plain by COPY-ENTITY byte for
\ byte; each V2 type's wire form over keys-v2.xml, a V2 date alone among
\ them, and over keys-v4.xml the V4 forms the round trip does not show; a V2
\ deep insert; the type a navigation's rows are written by, found with no
\ set; a record nested 100000 levels deep; each rejection's reason
\ text; each property EACH-WIRED gives with its type, set and place, at
\ depth 0 to 3, in complex values and to-many navigations' records, a
\ navigation leading to no set among them, and its
\ rejections, WIRE-ENTITY's, each after the properties given before it;
\ each member EACH-MISSING gives with its record's place: over
\ required-v2.xml, shaped as SAP's API_MAINTENANCEPLAN, a target set's list
\ in its order, and over required-v4.xml a navigation's own in place of its
\ target set's, to-one and two navigations deep; and operations over v2.xml
\ and wire-v4.xml: V2 function imports and
\ V4 actions and functions found by name and binding type, overloads on two
\ types, a base type's binding, a collection's and an import's name among
\ them, and an overloaded unbound function found by none, with their
\ methods and parameters; CALL-ARGS's text in both versions, a V4
\ function's Core.OptionalParameter, inline, targeted and targeted at one
\ overload, left out and a nullable parameter written null, and
\ CALL-BODY's, an action's Core.OptionalParameter left out; and each of
\ their rejections' reason texts, a V2 parameter with no Nullable and a
\ string over a parameter's MaxLength, its own or its type definition's,
\ among them, a rejected CALL-ARGS leaving its vector as it was; the entity type
\ an SAP function import's sap:action-for names, over action-for.xml, shown
\ by its key, and none for an import without one and for a V4 action; a
\ type's unqualified name, and whether it carries a V2 concurrency token:
\ a Fixed property of its own, a key one among them, or of its base type,
\ and none for a property declared ConcurrencyMode="None"; and a
\ $batch request's body, a bodyless part and a boundary starting with `c`
\ among them, and its rejections, and the responses read from a changeset,
\ out of Content-ID order and a 204 among them, a part with no Content-ID
\ numbered 0, a failed changeset, and a malformed status line, header line
\ and Content-ID, a Content-ID above the parts sent and one two parts share,
\ each rejected before any call; and whether two values of a property are
\ known to differ, a rule of OTHER-VALUE? to each case, over wire-v4.xml
\ and keys-v2.xml.
\ Run: bin/hb --load src/lib/odata-test.f

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/odata/expand.f
require src/lib/odata/filter.f
require src/lib/odata/key.f
require src/lib/odata/metadata.f
require src/lib/odata/response.f
require src/lib/span.f
require src/lib/adt/option.f
require src/lib/test/assert.f
require src/lib/test/mapped.f
require src/lib/property.f
require src/lib/xml/scalar.f
require src/lib/heap.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/ffi-abi.f
require src/lib/test/mapped.f
require src/lib/json.f
require src/lib/xml.f
require src/lib/vector.f
require src/lib/odata.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/value.f

package ODATA-TEST

$4000 constant CAP
CAP BUFFER: SRC
CAP BUFFER: WANT
CAP BUFFER: DESC
variable DESC-LEN
TYPED-VARIABLE SET ^ODATA:entity-set
TYPED-VARIABLE WRITER JSON:writer
TYPED-VARIABLE OUT ^VEC:vector<u8>   \ TEST-MAIN makes and deletes it
TYPED-VARIABLE LINK ^VEC:vector<u8>  \ and this one

: ADD ( str -- )
   {: text:str :}
   text STR:DATA DESC DESC-LEN @ + text STR:LEN BYTE-COPY
   text STR:LEN DESC-LEN +! ;

: NL ( -- ) s\" \n" ADD ;
: DESC$ ( -- str ) DESC DESC-LEN @ >str ;

: CORE$ ( -- str ) s" Org.OData.Core.V1" ;

\ ` LABEL=text` when the annotation is there.
: SHOW ( str bool str -- )
   {: text:str has:bool label:str :}
   has if s"  " ADD label ADD s" =" ADD text ADD then ;

: SHOW-PROPERTY ( ^ODATA:property -- )
   {: p:^ :}
   s"  property " ADD p ODATA:PROPERTY-NAME$ ADD
   s"  " ADD p ODATA:PROPERTY-TYPE$ ADD
   p ODATA:NULLABLE? if s"  nullable" else s"  not-null" then ADD
   p ODATA:SAP-DATA$ s" label" ODATA:PROPERTY-ANNOTATION$ s" sap:label" SHOW
   p ODATA:SAP-COMMON$ s" Label" ODATA:PROPERTY-ANNOTATION$ s" Common.Label" SHOW
   p CORE$ s" Computed" ODATA:PROPERTY-ANNOTATION$ s" Core.Computed" SHOW
   SET @ p ODATA:FILTERABLE? 0= if s"  unfilterable" ADD then
   SET @ p ODATA:SORTABLE? 0= if s"  unsortable" ADD then
   SET @ p ODATA:REQUIRED-IN-FILTER? if s"  required-in-filter" ADD then
   NL ;

: SHOW-KEY ( ^ODATA:property -- ) s"  " ADD ODATA:PROPERTY-NAME$ ADD ;

: SHOW-TARGET ( nullable<ODATA:entity-set> -- )
   MATCH nullable
      none OF s" none" ADD ENDOF
      some OF ODATA:ENTITY-SET-NAME$ ADD ENDOF
   ;MATCH ;

: SHOW-NAVIGATION ( ^ODATA:navigation -- )
   {: n:^ :}
   s"  navigation " ADD n ODATA:NAVIGATION-NAME$ ADD
   n ODATA:TO-MANY? if s"  to-many " else s"  to-one " then ADD
   SET @ n ODATA:NAVIGATION-TARGET SHOW-TARGET NL ;

: SHOW-SET ( ^ODATA:entity-set -- )
   {: s:^ :}
   s SET !
   s ODATA:ENTITY-TYPE {: t:^ :}
   s" set " ADD s ODATA:ENTITY-SET-NAME$ ADD
   s ODATA:READABLE? 0= if s"  unreadable" ADD then
   s ODATA:FILTER-REQUIRED? if s"  filter-required" ADD then NL
   s"  type" ADD
   t ODATA:SAP-DATA$ s" label" ODATA:TYPE-ANNOTATION$ s" sap:label" SHOW
   t ODATA:SAP-COMMON$ s" Label" ODATA:TYPE-ANNOTATION$ s" Common.Label" SHOW NL
   s"  key" ADD t [: SHOW-KEY ;] ODATA:EACH-KEY NL
   t [: SHOW-PROPERTY ;] ODATA:EACH-PROPERTY
   t [: SHOW-NAVIGATION ;] ODATA:EACH-NAVIGATION ;

\ `NAME none` for a name ENTITY-SET does not answer as a set.
: SHOW-LOOKUP ( ^ODATA:metadata str -- )
   {: m:^ name:str :}
   name ADD s"  " ADD
   m name ODATA:ENTITY-SET SHOW-TARGET NL ;

: READ ( str ^u8 -- str )
   {: path:str dst:^ :}
   path dst CAP FS:READ-ALL {: got:n :}
   dst got >str ;

\ METADATA-INPUT beside METADATA: PIECES gives the text TEXT-AT, TEXT-LEN in
\ pieces of at most MOST bytes, or of 1 to 64 drawn when MOST is 0, and throws
\ THROWN once THROW-AT bytes are given; while STATES holds it catches a throw
\ that states a text before each piece.
PTR-VARIABLE TEXT-AT
variable STATES
variable TEXT-LEN
variable GIVEN
variable MOST
variable THROW-AT
variable THROWN
$7FFFFFFFFFFFFFFF constant NEVER
TYPED-VARIABLE WHOLE ^VEC:vector<u8>   \ TEST-MAIN makes and deletes these two
TYPED-VARIABLE PIECED ^VEC:vector<u8>

: PIECES ( ^n SPAN:span<u8> -- n )
   {: given:^ out :}
   given @ THROW-AT @ >= if THROWN @ throw then
   STATES @ 0<> if [: s" a text of the fill's own" -9298 REASON:THROW ;] -9298 TTHROWSQ then
   MOST @ 0= if 64 PROP:RND% 1+ else MOST @ then
   TEXT-LEN @ given @ - min out SPAN:LEN min {: count:n :}
   TEXT-AT @ given @ + count >str out SPAN:COPY
   count given +!
   count ;

: BY-PIECES ( ^ARENA:arena str n -- ^ODATA:metadata )
   {: a:^ src:str most:n :}
   src STR:DATA TEXT-AT !  src STR:LEN TEXT-LEN !
   most MOST !  0 GIVEN !
   a GIVEN [: PIECES ;] ODATA:METADATA-INPUT ;

\ The sets of the model Q gives, or its code and reason text, into V; DESC and
\ SET stay as they were.
: OUTCOME ( ^VEC:vector<u8> [ ^ARENA:arena -- ^ODATA:metadata ] -- )
   {: v:^ q :}
   v 0 VEC:RESIZE
   DESC-LEN @ {: from:n :}
   SET @ {: set:^ :}
   ARENA:NEW {: a:^ :}
   [: a q execute [: SHOW-SET ;] ODATA:EACH-ENTITY-SET ;] catch {: code:n :}
   code 0= if DESC from + DESC-LEN @ from - >str v VEC:APPEND
   else
      code FMT:INT$ v VEC:APPEND  s"  " v VEC:APPEND
      code REASON:TEXT$ v VEC:APPEND  REASON:RELEASE
   then
   from DESC-LEN !  set SET !
   a ARENA:RELEASE ;

: SAME-IN-PIECES ( str n -- )
   {: src:str most:n :}
   PIECED @ [: src most BY-PIECES ;] OUTCOME
   PIECED @ VEC:BYTES WHOLE @ VEC:BYTES T$= ;

\ METADATA-INPUT reads the document SOURCE as METADATA does, however it is cut.
: SAME-BY-FILL ( str -- )
   {: src:str :}
   NEVER THROW-AT !
   WHOLE @ [: src ODATA:METADATA ;] OUTCOME
   src 1 SAME-IN-PIECES
   src 7 SAME-IN-PIECES
   src 4096 SAME-IN-PIECES
   src 0 SAME-IN-PIECES ;

\ METADATA's model of a document METADATA-INPUT reads the same.
: MODEL-OF ( ^ARENA:arena str -- ^ODATA:metadata )
   {: a:^ src:str :}
   src SAME-BY-FILL
   a src ODATA:METADATA ;

: MODEL ( ^ARENA:arena str -- ^ODATA:metadata )
   {: a:^ path:str :}
   a path SRC READ MODEL-OF ;

: TEST-V2 ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/v2.xml" MODEL {: m:^ :}
   m [: SHOW-SET ;] ODATA:EACH-ENTITY-SET
   m s" ReleaseOrder" SHOW-LOOKUP
   DESC$ s" test/fixtures/odata/v2.txt" WANT READ T$=
   m ODATA:COUNT-OPTION$ s" $inlinecount=allpages" T$=
   m ODATA:V2? TTRUE
   a ARENA:RELEASE ;

: TEST-V4 ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/v4.xml" MODEL {: m:^ :}
   m [: SHOW-SET ;] ODATA:EACH-ENTITY-SET
   m s" Shop" SHOW-LOOKUP
   m s" RestockAll" SHOW-LOOKUP
   DESC$ s" test/fixtures/odata/v4.txt" WANT READ T$=
   m ODATA:COUNT-OPTION$ s" $count=true" T$=
   m ODATA:V2? TFALSE
   a ARENA:RELEASE ;

\ The sets of the document SOURCE, printed against the text TEXT.
: SOURCE-DESCRIBES ( str str -- )
   {: src:str text:str :}
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a src MODEL-OF [: SHOW-SET ;] ODATA:EACH-ENTITY-SET
   DESC$ text T$=
   a ARENA:RELEASE ;

\ The sets of the document at XML, printed against the text at TXT.
: DESCRIBES ( str str -- )
   {: xml:str txt:str :}
   xml SRC READ txt WANT READ SOURCE-DESCRIBES ;

: TEST-DERIVED ( -- )
   s" test/fixtures/odata/derived-keys.xml"
   s" test/fixtures/odata/derived-keys.txt" DESCRIBES
   s" test/fixtures/odata/derived-annotations.xml"
   s" test/fixtures/odata/derived-annotations.txt" DESCRIBES ;

: SHOW-HOUSEHOLD ( ^ODATA:navigation -- )
   dup ODATA:NAVIGATION-NAME$ s" Household" STR:=
   if SHOW-NAVIGATION else drop then ;

\ Customers' Household is bound to the singleton Shop.
: TEST-SINGLETON-TARGET ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/singleton-target.xml" MODEL
   s" Customers" ODATA:ENTITY-SET MATCH nullable
      none OF ENDOF
      some OF
         dup SET ! ODATA:ENTITY-TYPE [: SHOW-HOUSEHOLD ;] ODATA:EACH-NAVIGATION
      ENDOF
   ;MATCH
   DESC$ S\"  navigation Household to-many none\n" T$=
   a ARENA:RELEASE ;

\ The document SOURCE is rejected with CODE and TEXT.
: SOURCE-REJECTS ( str str n -- )
   {: src:str text:str code:n :}
   src SAME-BY-FILL
   ARENA:NEW {: a:^ :}
   [: a src ODATA:METADATA drop ;] code TTHROWSQ
   code REASON:TEXT$ text T$=
   REASON:RELEASE
   a ARENA:RELEASE ;

\ The document at PATH is rejected with CODE and TEXT.
: REJECTS-CODE ( str str n -- )
   {: path:str text:str code:n :}
   path SRC READ text code SOURCE-REJECTS ;

: REJECTS ( str str -- ) ODATA:E-METADATA REJECTS-CODE ;

\ undeclared-type.xml's type name has a two-byte character over byte 32;
\ long-names.xml's set name is 33 bytes and its type name 34.
: TEST-FOUND-CUT ( -- )
   s" test/fixtures/odata/undeclared-type.xml"
   s" 38:9: expected `EntityType` of `EntitySet` `ArchivedOrders` to name an entity type the document declares, found `SHOP.ArchivedInvoicesOfLastYear...`; declare that entity type, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/long-names.xml"
   s" 46:9: expected `EntityType` `SHOP.KeylessAddressOfEveryCustom...` of `EntitySet` `AddressesOfEveryCustomerOfTheSho...` to have a `Key`, found none; give the entity type a `Key`"
   REJECTS ;

: TEST-REJECTIONS ( -- )
   TEST-FOUND-CUT
   s" test/fixtures/odata/import-target.xml"
   s" 58:11: expected `Target` of `NavigationPropertyBinding` `Household` to name an entity set or singleton the document declares, found `RestockAll`; declare that entity set or singleton, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/undeclared-association.xml"
   s" 27:9: expected `Relationship` of `NavigationProperty` `Buyer` to name an `Association` the document declares, found `SHOP.OrderParties`; declare that `Association`, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/repeated-set.xml"
   s" 43:9: expected the repeated `EntitySet` `Orders` to repeat its first declaration, found `EntityType` `SHOP.Customer` where the first has `SHOP.Order`; make the two the same or remove one"
   REJECTS
   s" test/fixtures/odata/repeated-type-annotation.xml"
   s" 12:7: expected the repeated `EntityType` `Customer` to repeat its first declaration, found `sap:label` `Buyer` where an earlier declaration has `Customer`; make the two the same or remove one"
   REJECTS
   s" test/fixtures/odata/repeated-type-body.xml"
   s" 12:7: expected the repeated `EntityType` `Customer` to repeat its first declaration, found a different body; make the two the same or remove one"
   REJECTS
   s" test/fixtures/odata/keyless-set.xml"
   s" 46:9: expected `EntityType` `SHOP.Keyless` of `EntitySet` `Addresses` to have a `Key`, found none; give the entity type a `Key`"
   REJECTS
   s" test/fixtures/odata/redeclared-property.xml"
   s" 17:9: expected `Property` to have a name not declared before, found `Name`; rename or remove it"
   REJECTS
   s" test/fixtures/odata/base-cycle.xml"
   s" 32:7: expected `BaseType` of `EntityType` `Order` to lead to a type with none, found a cycle; remove a `BaseType` from the cycle"
   REJECTS
   s" test/fixtures/odata/unknown-key.xml"
   s" 43:11: expected `Name` of `PropertyRef` to name a property of `Line` once, found `LineNo`; name a property the type declares or inherits, each once"
   REJECTS
   s" test/fixtures/odata/repeated-binding.xml"
   s" 61:11: expected a `Path` no other `NavigationPropertyBinding` of `EntitySet` `Orders` has, found `Buyer`; remove one of the two bindings"
   REJECTS
   s" test/fixtures/odata/repeated-association-set.xml"
   s" 47:9: expected `AssociationSet` `CurrentOrders` to be the only one for `EntitySet` `Orders` and `NavigationProperty` `Buyer`, found `ProspectOrders`; remove one of the two association sets"
   REJECTS
   s" test/fixtures/odata/three-end-association.xml"
   s" 37:7: expected two `End` elements in `Association` `CustomerOrders`, one for each role, found 3; give it one `End` for each of the two roles"
   REJECTS
   s" test/fixtures/odata/three-end-association-set.xml"
   s" 46:9: expected two `End` elements in `AssociationSet` `CurrentOrders`, one for each role, found 3; give it one `End` for each of the two roles"
   REJECTS
   s" test/fixtures/odata/repeated-set-role.xml"
   s" 46:9: expected the two `End` elements of `AssociationSet` `CurrentOrders` to have different roles, found `Buyer`; give one `End` the other role"
   REJECTS
   s" test/fixtures/odata/v3-schema.xml"
   s" 7:5: expected `Schema` in a CSDL namespace of OData V2 (1.0, 1.1 or 2.0), found `http://schemas.microsoft.com/ado/2009/11/edm`; put the `Schema` in that namespace"
   REJECTS
   s" test/fixtures/odata/wrong-root.xml"
   s" 1:1: expected `edmx:Edmx` in the EDMX namespace of OData V2 or V4, found `Edm` in `http://schemas.microsoft.com/ado/2007/06/edmx`; make the root element `edmx:Edmx` in that namespace"
   REJECTS
   s" test/fixtures/odata/complex-base.xml"
   s" 4:7: expected `BaseType` of `ComplexType` `C` to name a type the document declares, found `N.Missing`; declare that type, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/one-end-association.xml"
   s" 5:7: expected two `End` elements in `Association` `AB`, one for each role, found 1; give it one `End` for each of the two roles"
   REJECTS
   s" test/fixtures/odata/repeated-end-role.xml"
   s" 7:9: expected the two `End` elements of `Association` `AB` to have different roles, found `X`; give one `End` the other role"
   REJECTS
   s" test/fixtures/odata/enum-entity-name.xml"
   s" 10:7: expected `EnumType` to have a name not declared before, found `Color`; rename or remove it"
   REJECTS
   s" test/fixtures/odata/definition-enum-name.xml"
   s" 7:7: expected `TypeDefinition` to have a name not declared before, found `Color`; rename or remove it"
   REJECTS
   s" test/fixtures/odata/enum-definition-name.xml"
   s" 5:7: expected `EnumType` to have a name not declared before, found `Color`; rename or remove it"
   REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<TypeDefinition Name=\"Co\xE2\x80\xAElor\" UnderlyingType=\"Edm.String\"/>\n<EnumType Name=\"Co\xE2\x80\xAElor\"><Member Name=\"Red\"/></EnumType>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 5:1: expected `EnumType` to have a name not declared before, found `CoU+202Elor`; rename or remove it"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"SHOP\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Customer\"><Property Name=\"Name\" Type=\"Edm.String\"/></EntityType>\n<ComplexType Name=\"Customer\"><Property Name=\"Name\" Type=\"Edm.String\"/></ComplexType>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 5:1: expected `ComplexType` to have a name not declared before, found `Customer`; rename or remove it"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"SHOP\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Customer\"><Key><PropertyRef Name=\"ID\"/></Key><Property Name=\"ID\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"Shop\">\n<FunctionImport Name=\"Customers\" Function=\"SHOP.Find\"/>\n<EntitySet Name=\"Customers\" EntityType=\"SHOP.Customer\"/>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 7:1: expected `EntitySet` to have a name not declared before, found `Customers`; rename or remove it"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://x\xE2\x80\xAEy\">\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 3:1: expected `Schema` in the CSDL namespace of OData V4, found `http://xU+202Ey`; put the `Schema` in that namespace"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\" xmlns:sap=\"http://www.sap.com/Protocols/SAPData\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\">\n<FunctionImport Name=\"Post\" m:HttpMethod=\"POST\" sap:action-for=\"N.Missing\"/>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 5:1: expected `sap:action-for` of `FunctionImport` `Post` to name an entity type the document declares, found `N.Missing`; declare that entity type, or name one the document declares"
   ODATA:E-METADATA SOURCE-REJECTS
   s" test/fixtures/odata/unrelated-target.xml"
   s" 26:11: expected `Target` of `NavigationPropertyBinding` `B` to name an entity set of a type in the inheritance tree of `N.B`, found `Cs` of `EntityType` `N.C`; name an entity set of a type in that tree"
   REJECTS
   s" test/fixtures/odata/property-name-byte.xml"
   s" 11:9: expected `Property` to have a name of letters, digits, `_` or bytes above 127, found `A-b`; rename it to an OData identifier"
   REJECTS
   s" test/fixtures/odata/set-name-byte.xml"
   s" 14:9: expected `EntitySet` to have a name of letters, digits, `_` or bytes above 127, found `X-y`; rename it to an OData identifier"
   REJECTS
   s" test/fixtures/odata/singleton-name-byte.xml"
   s" 14:9: expected `Singleton` to have a name of letters, digits, `_` or bytes above 127, found `M-e`; rename it to an OData identifier"
   REJECTS
   s" test/fixtures/odata/navigation-name-byte.xml"
   s" 11:9: expected `NavigationProperty` to have a name of letters, digits, `_` or bytes above 127, found `To-B`; rename it to an OData identifier"
   REJECTS
   s" test/fixtures/odata/empty-set-name.xml"
   s" 14:9: expected `EntitySet` to have a name of letters, digits, `_` or bytes above 127, found ``; rename it to an OData identifier"
   REJECTS
   s" test/fixtures/odata/undeclared-singleton-type.xml"
   s" 14:9: expected `Type` of `Singleton` `Me` to name an entity type the document declares, found `N.U`; declare that entity type, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/unrelated-end.xml"
   s" 47:11: expected `EntitySet` of `End` `Buyer` to name an entity set of a type in the inheritance tree of `SHOP.Customer`, found `Orders` of `EntityType` `SHOP.Order`; name an entity set of a type in that tree"
   REJECTS
   s" test/fixtures/odata/enum-is-flags.xml"
   s" 4:7: expected `IsFlags` of `EnumType` to be true or false, found `yes`; set `IsFlags` to true or false"
   REJECTS
   s" test/fixtures/odata/filter-path-element.xml"
   s" 16:33: expected text in `PropertyPath`, found an element; write the value as text"
   REJECTS
   s" test/fixtures/odata/filter-bool-text.xml"
   s" 15:26: expected `Bool` of `PropertyValue` to be true or false, found `yes`; set `Bool` to true or false"
   REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<ComplexType Name=\"T\"><Property Name=\"P\" Type=\"Edm.String\" MaxLength=\"-6\"/></ComplexType>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 4:23: expected `MaxLength` of `Property` to be a whole number or `max`, found `-6`; set `MaxLength` to a whole number or `max`"
   ODATA:E-METADATA SOURCE-REJECTS
   s" test/fixtures/odata/mismatched-end.xml"
   s" 7:9: expected `</EntityType>`, found `EntityTypo`; close elements in the reverse of the order they were opened"
   XML:E-MALFORMED REJECTS-CODE ;

\ A type repeated with one more annotation is read as the first with it, and
\ a set repeated byte for byte as the first.
: TEST-REPEATED-TYPE ( -- )
   s" test/fixtures/odata/repeated-type.xml"
   s" test/fixtures/odata/repeated-type.txt" DESCRIBES
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/repeated-type.xml" MODEL
   s" Customers" ODATA:ENTITY-SET MATCH nullable
      none OF s" odata-test: no set Customers" 1 die ENDOF
      some OF ENDOF
   ;MATCH ODATA:ENTITY-TYPE
   ODATA:SAP-DATA$ s" value-list" ODATA:TYPE-ANNOTATION$ TTRUE s" true" T$=
   a ARENA:RELEASE ;

TYPED-VARIABLE DOC ^VEC:vector<u8>   \ TEST-MAIN makes and deletes it
TYPED-VARIABLE AFTER ^VEC:vector<u8>   \ and this one
: DOC+ ( str -- ) DOC @ VEC:APPEND ;
: PADDING ( n -- ) 0 ?do s" <!-- pad -->" DOC+ loop ;

: REST-V4$ ( -- str )
   s\" \n<EntityContainer Name=\qC\q><EntitySet Name=\qTs\q EntityType=\qN.T\q/></EntityContainer>\n</Schema>\n</e:DataServices>\n</e:Edmx>\n" ;

: HEAD-V4$ ( -- str )
   s\" <e:Edmx Version=\q4.0\q xmlns:e=\qhttp://docs.oasis-open.org/odata/ns/edmx\q>\n<e:DataServices>\n<Schema Namespace=\qN\q xmlns=\qhttp://docs.oasis-open.org/odata/ns/edm\q>\n" ;
: START$ ( -- str ) s\" <EntityType Name=\qT\q xmlns:p=\qu\q><p:X/>" ;

\ Line 4 declares the type T, N comments in its content, and line 5 is START,
\ the comments and AFTER.
: REPEATED$ ( str str n -- str )
   {: start:str after:str n:n :}
   DOC @ 0 VEC:RESIZE
   HEAD-V4$ DOC+  START$ DOC+
   n PADDING
   s\" <Key><PropertyRef Name=\qP\q/></Key><Property Name=\qP\q Type=\qEdm.String\q Nullable=\qfalse\q/></EntityType>\n" DOC+
   start DOC+  n PADDING  after DOC+
   DOC @ VEC:BYTES ;

: CONTENT$ ( -- str )
   s\" <Key><PropertyRef Name=\qP\q/></Key><Property Name=\qP\q Type=\qEdm.String\q Nullable=\qfalse\q/>" ;

\ The type's content repeated byte for byte, its end and the document's rest.
: AGAIN$ ( -- str )
   AFTER @ 0 VEC:RESIZE
   CONTENT$ AFTER @ VEC:APPEND  s" </EntityType>" AFTER @ VEC:APPEND
   REST-V4$ AFTER @ VEC:APPEND
   AFTER @ VEC:BYTES ;

: DIFFERS ( str str n -- )
   REPEATED$
   s" 5:1: expected the repeated `EntityType` `T` to repeat its first declaration, found a different body; make the two the same or remove one"
   ODATA:E-METADATA SOURCE-REJECTS ;

\ A content of N comments: the same bytes read as one type; other bytes, a cut
\ or a fault in the content or after a same content is a different body.
: REPEATS ( n -- )
   {: n:n :}
   START$ AGAIN$ n REPEATED$
   s\" set Ts\n type\n key P\n property P Edm.String not-null\n" SOURCE-DESCRIBES
   START$ s\" <Key><PropertyRef Name=\qP\q/></Key><Property Name=\qP\q Type=\qEdm.String\q Nullable=\qfalse\q /></EntityType>" n DIFFERS
   START$ s\" <Key><PropertyRef Name=\qP\q/></Key><Property Name=\qP\q Type=\qEdm.Stream\q Nullable=\qfalse\q/></EntityType>" n DIFFERS
   s\" <EntityType Name=\qT\q/>" s" " n DIFFERS
   START$ s\" <Key><Prop" n DIFFERS
   START$ CONTENT$ n DIFFERS
   START$ s\" <Key><PropertyRef Name=P/></Key></EntityType>" n DIFFERS
   s\" <EntityType Name=\qT\q><p:Y/>" AGAIN$ n DIFFERS ;

\ A fault past the same content is the document's, and so is a prefix the
\ first's start tag binds and the repeat's does not.
: REPEAT-FAULTS ( -- )
   START$ s\" <Key><PropertyRef Name=\qP\q/></Key><Property Name=\qP\q Type=\qEdm.String\q Nullable=\qfalse\q/></EntityTypo>" 0 REPEATED$
   s" 5:131: expected `</EntityType>`, found `EntityTypo`; close elements in the reverse of the order they were opened"
   XML:E-MALFORMED SOURCE-REJECTS
   s\" <EntityType Name=\qT\q><p:X/>" AGAIN$ 0 REPEATED$
   s" 5:23: expected a prefix an `xmlns:` declaration binds in scope, found `p:X`; declare it with `xmlns:` on this element or an enclosing one"
   XML:E-NAMESPACE SOURCE-REJECTS ;

TYPED-VARIABLE WIDE ^VEC:vector<u8>   \ TEST-MAIN makes and deletes it
: TEST-REPEATED-CONTENT ( -- )
   0 REPEATS  1000 REPEATS  REPEAT-FAULTS
   1 STATES !  0 REPEATS  REPEAT-FAULTS  0 STATES ! ;

\ SOURCE, UTF-8, in UTF-16 after BOM, big-endian when BE.
: UTF16$ ( str str bool -- str )
   {: bom:str src:str be:bool :}
   WIDE @ {: v:^ :}
   v 0 VEC:RESIZE
   bom v VEC:APPEND
   src v UTF16:APPEND-UTF8>LE
   v VEC:BYTES {: s:str :}
   be if
      s STR:LEN bom STR:LEN ?do
         s STR:DATA i + {: at:^ :}
         at c@ at 1+ c@ at c! at 1+ c!
      2 +loop
   then
   s ;

: REJECTS-UTF16 ( str str -- )
   XML:E-ENCODING SOURCE-REJECTS ;

: LE-BOM$ ( -- str ) s\" \xFF\xFE" ;
: BE-BOM$ ( -- str ) s\" \xFE\xFF" ;

: FF$ ( -- str ) s" 1:1: expected a document in UTF-8 or US-ASCII, found byte $FF; save the document as UTF-8, or read UTF-16 with XML:INIT-SOURCE" ;
: FE$ ( -- str ) s" 1:1: expected a document in UTF-8 or US-ASCII, found byte $FE; save the document as UTF-8, or read UTF-16 with XML:INIT-SOURCE" ;
: LT$ ( -- str ) s" 1:1: expected a document in UTF-8 or US-ASCII, found `<`; save the document as UTF-8, or read UTF-16 with XML:INIT-SOURCE" ;
: NUL$ ( -- str ) s" 1:1: expected a document in UTF-8 or US-ASCII, found byte $00; save the document as UTF-8, or read UTF-16 with XML:INIT-SOURCE" ;

\ A document after DECLARED whose type begins with N comments of 60 characters,
\ each three bytes in UTF-8 and two in UTF-16.
: WIDE-DOC$ ( str n -- str )
   {: declared:str n:n :}
   DOC @ 0 VEC:RESIZE
   declared DOC+  HEAD-V4$ DOC+  START$ DOC+
   n 0 ?do
      s" <!--" DOC+  60 0 ?do s\" \xE6\x97\xA5" DOC+ loop  s" -->" DOC+
   loop
   AGAIN$ DOC+
   DOC @ VEC:BYTES ;

: UTF16-DOCS ( n -- )
   {: n:n :}
   LE-BOM$ s\" <?xml version=\q1.0\q encoding=\qUTF-16\q?>" n WIDE-DOC$ false UTF16$ FF$ REJECTS-UTF16
   BE-BOM$ s\" <?xml version=\q1.0\q encoding=\qUTF-16\q?>" n WIDE-DOC$ true UTF16$ FE$ REJECTS-UTF16
   s" " s\" <?xml version=\q1.0\q encoding=\qUTF-16LE\q?>" n WIDE-DOC$ false UTF16$ LT$ REJECTS-UTF16
   s" " s\" <?xml version=\q1.0\q encoding=\qUTF-16BE\q?>" n WIDE-DOC$ true UTF16$ NUL$ REJECTS-UTF16 ;

\ UTF-16 is rejected by its first two bytes, before the reader counts offsets
\ in another encoding's bytes than the fill's.
: TEST-UTF16 ( -- )
   0 UTF16-DOCS  400 UTF16-DOCS ;

\ The bytes UTF-16 and UTF-32 start with, and a space.
: STARTS$ ( -- str ) s\" <\z\xFF\xFE " ;

4 BUFFER: START-BYTES
: SHORT-DOC ( n n -- )
   {: pick:n len:n :}
   pick len 0 ?do
      dup 5 mod STARTS$ STR:DATA + c@ START-BYTES i + c!
      5 /
   loop drop
   START-BYTES len >str SAME-BY-FILL ;

\ Each document of 0 to 3 bytes of STARTS$, UTF-32's four starts and a
\ UTF-8 byte order mark alone.
: TEST-STARTS ( -- )
   1 4 0 do
      dup 0 ?do i j SHORT-DOC loop
      5 *
   loop drop
   s\" \z\z\xFE\xFF\z\z\z<" SAME-BY-FILL
   s\" \xFF\xFE\z\z<\z\z\z" SAME-BY-FILL
   s\" \z\z\z<\z\z\z?" SAME-BY-FILL
   s\" <\z\z\z?\z\z\z" SAME-BY-FILL
   s\" \xEF\xBB\xBF" SAME-BY-FILL ;

\ A declared encoding, a UTF-8 byte order mark and US-ASCII leave a place, and
\ so an offset, what METADATA gives it.
: TEST-DECLARED ( -- )
   s\" <?xml version=\q1.0\q encoding=\qUTF-16\q?>\n<x/>" SAME-BY-FILL
   s\" <?xml version=\q1.0\q encoding=\qISO-8859-1\q?>\n<x/>" SAME-BY-FILL
   s\" <?xml version=\q1.0\q encoding=\qUS-ASCII\q?>\n<x/>" SAME-BY-FILL
   s\" \xEF\xBB\xBF<?xml version=\q1.0\q encoding=\qUTF-8\q?><x/>" SAME-BY-FILL
   s\" \xEF\xBB\xBF<?xml version=\q1.0\q encoding=\qUS-ASCII\q?>\n<x/>" SAME-BY-FILL ;

\ A byte order mark counts on line 1, and a DOCTYPE's lines count.
: TEST-PROLOG-PLACE ( -- )
   s\" \xEF\xBB\xBF<x/>"
   s" 1:4: expected `edmx:Edmx` in the EDMX namespace of OData V2 or V4, found `x` in no namespace; make the root element `edmx:Edmx` in that namespace"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <?xml version=\q1.0\q?>\n<!-- a\nb -->\n<!DOCTYPE x\n SYSTEM\n \qa\nb\q>\n\n  <x/>"
   s" 9:3: expected `edmx:Edmx` in the EDMX namespace of OData V2 or V4, found `x` in no namespace; make the root element `edmx:Edmx` in that namespace"
   ODATA:E-METADATA SOURCE-REJECTS ;

\ A fill's throw at each byte of a document that repeats a type passes on,
\ an XML code of its own too, and nothing stays held.
: THROW-EACH ( str n -- )
   {: src:str code:n :}
   code THROWN !
   src STR:LEN 1+ 0 ?do
      i THROW-AT !
      ARENA:NEW {: a:^ :}
      [: a src 7 BY-PIECES drop ;] code TTHROWSQ
      a ARENA:RELEASE
   loop ;

: THROWS ( -- )
   START$ AGAIN$ 0 REPEATED$ {: src:str :}
   src -9299 THROW-EACH
   src XML:E-TRUNCATED THROW-EACH ;

32 constant LEAST-BLOCK
HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: MALLINFO mallinfo2 ( ^u8 -- ) 80 STRUCT-RESULT ;FUNCTION
10 TYPED-BUFFER INFO n
\ The heap's bytes in use, in mapped blocks and in the others, some freed into
\ malloc's thread cache among them: a round of throws may add those, but a
\ block lost by each throw adds LEAST-BLOCK at least a throw.
: HEAP-HELD ( -- n )
   0 INFO BYTE-VIEW MALLINFO  4 INFO @ 7 INFO @ + ;
[then]
HB-TARGET-LINUX? 0= [if]
: HEAP-HELD ( -- n ) 0 ;
[then]

: TEST-FILL-THROWS ( -- )
   THROWS
   s" a fill's throws leave no mapping" T-LABEL
   [: THROWS ;] MAPPED:RELEASED? TTRUE
   s" and no heap" T-LABEL
   HEAP-HELD {: held:n :}
   THROWS
   HEAP-HELD held - DOC @ VEC:COUNT 2 * LEAST-BLOCK * < TTRUE
   T-LABEL-CLEAR
   ARENA:NEW {: a:^ :}
   [: a GIVEN [: nip SPAN:LEN 1+ ;] ODATA:METADATA-INPUT drop ;]
   XML:E-RANGE TTHROWSQ
   a ARENA:RELEASE ;

\ A constant annotation whose term is named like a restriction is kept.
: TEST-CONSTANT-RESTRICTION ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/constant-restriction.xml" MODEL
   s" As" ODATA:ENTITY-SET MATCH nullable
      none OF s" odata-test: no set As" 1 die ENDOF
      some OF ENDOF
   ;MATCH ODATA:ENTITY-TYPE
   s" N" s" SortRestrictions" ODATA:TYPE-ANNOTATION$ TTRUE s" x" T$=
   a ARENA:RELEASE ;

\ Shaped as SAP's API_PRODUCTION_ORDERS and API_MRP_MATERIALS_SRV_01: a set
\ served only through a navigation, and one read only with a filter.
: RULES-V2$ ( -- str )
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\" xmlns:sap=\"http://www.sap.com/Protocols/SAPData\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityType Name=\"Message\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityType Name=\"Item\"><Key><PropertyRef Name=\"Material\"/></Key><Property Name=\"Material\" Type=\"Edm.String\" Nullable=\"false\" sap:required-in-filter=\"true\"/><Property Name=\"Plant\" Type=\"Edm.String\" sap:required-in-filter=\"true\"/><Property Name=\"Note\" Type=\"Edm.String\" sap:required-in-filter=\"false\"/></EntityType>\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\">\n<EntitySet Name=\"FunctionMessageSet\" EntityType=\"N.Message\" sap:pageable=\"false\" sap:addressable=\"false\"/>\n<EntitySet Name=\"SupplyDemandItems\" EntityType=\"N.Item\" sap:requires-filter=\"true\"/>\n<EntitySet Name=\"Messages\" EntityType=\"N.Message\" sap:addressable=\"true\" sap:requires-filter=\"false\"/>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

\ Shaped as SAP's productionorder, alias SAP__capabilities: InsertRestrictions'
\ RequiredProperties and ReadByKeyRestrictions' Readable restrict no read.
: RULES-V4$ ( -- str )
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:Reference Uri=\"c\"><edmx:Include Namespace=\"Org.OData.Capabilities.V1\" Alias=\"SAP__capabilities\"/></edmx:Reference>\n<edmx:DataServices>\n<Schema Namespace=\"N\" Alias=\"SAP__self\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"Plant\" Type=\"Edm.String\"/><Property Name=\"Note\" Type=\"Edm.String\"/></EntityType>\n<EntityContainer Name=\"Container\">\n<EntitySet Name=\"PostingRule\" EntityType=\"N.Rule\"/>\n<EntitySet Name=\"Demands\" EntityType=\"N.Rule\"><Annotation Term=\"SAP__capabilities.FilterRestrictions\"><Record><PropertyValue Property=\"RequiresFilter\" Bool=\"true\"/><PropertyValue Property=\"RequiredProperties\"><Collection><PropertyPath>Id</PropertyPath><PropertyPath>Plant</PropertyPath></Collection></PropertyValue></Record></Annotation></EntitySet>\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"/>\n</EntityContainer>\n<Annotations Target=\"SAP__self.Container/PostingRule\"><Annotation Term=\"SAP__capabilities.ReadRestrictions\"><Record><PropertyValue Property=\"Readable\" Bool=\"false\"/></Record></Annotation><Annotation Term=\"SAP__capabilities.InsertRestrictions\"><Record><PropertyValue Property=\"RequiredProperties\"><Collection><PropertyPath>Plant</PropertyPath></Collection></PropertyValue></Record></Annotation></Annotations>\n<Annotations Target=\"SAP__self.Container/Rules\"><Annotation Term=\"SAP__capabilities.ReadRestrictions\"><Record><PropertyValue Property=\"Readable\"><Bool>true</Bool></PropertyValue><PropertyValue Property=\"ReadByKeyRestrictions\"><Record><PropertyValue Property=\"Readable\" Bool=\"false\"/></Record></PropertyValue></Record></Annotation><Annotation Term=\"SAP__capabilities.FilterRestrictions\"><Record><PropertyValue Property=\"RequiresFilter\"><Bool>false</Bool></PropertyValue><PropertyValue Property=\"NonFilterableProperties\"><Collection><PropertyPath>Note</PropertyPath></Collection></PropertyValue></Record></Annotation></Annotations>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

: TEST-READ-RULES ( -- )
   RULES-V2$
   s\" set FunctionMessageSet unreadable\n type\n key Id\n property Id Edm.String not-null\nset SupplyDemandItems filter-required\n type\n key Material\n property Material Edm.String not-null required-in-filter\n property Plant Edm.String nullable required-in-filter\n property Note Edm.String nullable\nset Messages\n type\n key Id\n property Id Edm.String not-null\n"
   SOURCE-DESCRIBES
   RULES-V4$
   s\" set PostingRule unreadable\n type\n key Id\n property Id Edm.String not-null\n property Plant Edm.String nullable\n property Note Edm.String nullable\nset Demands filter-required\n type\n key Id\n property Id Edm.String not-null required-in-filter\n property Plant Edm.String nullable required-in-filter\n property Note Edm.String nullable\nset Rules\n type\n key Id\n property Id Edm.String not-null\n property Plant Edm.String nullable\n property Note Edm.String nullable unfilterable\n"
   SOURCE-DESCRIBES
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\"><edmx:Reference Uri=\"/v/$value\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\"><edmx:Include Namespace=\"Org.OData.Capabilities.V1\" Alias=\"Capabilities\"/></edmx:Reference><edmx:DataServices m:DataServiceVersion=\"2.0\"><Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\"><EntityType Name=\"T\"><Key><PropertyRef Name=\"ID\"/></Key><Property Name=\"ID\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType><EntityContainer Name=\"N_Entities\" m:IsDefaultEntityContainer=\"true\"><EntitySet Name=\"S\" EntityType=\"N.T\"/></EntityContainer><Annotations Target=\"N.N_Entities/S\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\"><Annotation Term=\"Capabilities.ReadRestrictions\"><Record><PropertyValue Property=\"Description\" String=\"Reads S.\"/></Record></Annotation></Annotations><Annotations Target=\"N.N_Entities/S\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\"><Annotation Term=\"Capabilities.ReadRestrictions\"><Record><PropertyValue Property=\"Readable\" Bool=\"false\"/></Record></Annotation></Annotations></Schema></edmx:DataServices></edmx:Edmx>"
   s\" set S unreadable\n type\n key ID\n property ID Edm.String not-null\n"
   SOURCE-DESCRIBES
   s" test/fixtures/odata/repeated-filter-inline.xml" SRC READ
   s\" set As\n type\n key ID\n property ID Edm.String not-null unfilterable\n"
   SOURCE-DESCRIBES
   s" test/fixtures/odata/repeated-sort-inline.xml" SRC READ
   s\" set As\n type\n key ID\n property ID Edm.String not-null unsortable\n"
   SOURCE-DESCRIBES
   s" test/fixtures/odata/repeated-filter-thrice.xml" SRC READ
   s\" set As filter-required\n type\n key ID\n property ID Edm.String not-null unfilterable required-in-filter\n"
   SOURCE-DESCRIBES
   s" test/fixtures/odata/repeated-filter-block.xml" SRC READ
   s" 24:19: expected one `PropertyValue` `Filterable` of term `FilterRestrictions` of `Org.OData.Capabilities.V1` per target, found a second; remove one of the two"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\">\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"><Annotation Term=\"Org.OData.Capabilities.V1.FilterRestrictions\"><Record><PropertyValue Property=\"RequiresFilter\" Bool=\"true\"/><PropertyValue Property=\"RequiresFilter\" Bool=\"false\"/></Record></Annotation></EntitySet>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 6:171: expected one `PropertyValue` `RequiresFilter` of term `FilterRestrictions` of `Org.OData.Capabilities.V1` per target, found a second; remove one of the two"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\">\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"><Annotation Term=\"Common.FilterRestrictions\"><Record><PropertyValue Property=\"Filterable\" Bool=\"false\"/><PropertyValue Property=\"Filterable\" Bool=\"false\"/></Record></Annotation></EntitySet>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s\" set Rules\n type\n key Id\n property Id Edm.String not-null\n"
   SOURCE-DESCRIBES
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\">\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"><Annotation Term=\"Org.OData.Capabilities.V1.FilterRestrictions\"><Record><PropertyValue Property=\"Filterable\" Bool=\"true\"/></Record></Annotation></EntitySet>\n</EntityContainer>\n<Annotations Target=\"N.C/Rules\"><Annotation Term=\"Org.OData.Capabilities.V1.FilterRestrictions\"><Record><PropertyValue Property=\"Filterable\" Bool=\"false\"/><PropertyValue Property=\"Filterable\" Bool=\"true\"/></Record></Annotation></Annotations>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 8:105: expected one `PropertyValue` `Filterable` of term `FilterRestrictions` of `Org.OData.Capabilities.V1` per target, found a second; remove one of the two"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\">\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"><Annotation Term=\"Org.OData.Capabilities.V1.ReadRestrictions\"><Record><PropertyValue Property=\"Readable\" Bool=\"true\"/></Record></Annotation></EntitySet>\n</EntityContainer>\n<Annotations Target=\"N.C/Rules\"><Annotation Term=\"Org.OData.Capabilities.V1.ReadRestrictions\"><Record><PropertyValue Property=\"Readable\" Bool=\"false\"/></Record></Annotation></Annotations>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 8:103: expected one `PropertyValue` `Readable` of term `ReadRestrictions` of `Org.OData.Capabilities.V1` per target, found a second; remove one of the two"
   ODATA:E-METADATA SOURCE-REJECTS
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Rule\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/><NavigationProperty Name=\"Subs\" Type=\"Collection(N.Rule)\"/></EntityType>\n<EntityContainer Name=\"C\">\n<EntitySet Name=\"Rules\" EntityType=\"N.Rule\"><NavigationPropertyBinding Path=\"Subs\" Target=\"Rules\"/><Annotation Term=\"Org.OData.Capabilities.V1.NavigationRestrictions\"><Record><PropertyValue Property=\"RestrictedProperties\"><Collection>\n<Record><PropertyValue Property=\"NavigationProperty\" NavigationPropertyPath=\"Subs\"/><PropertyValue Property=\"InsertRestrictions\"><Record><PropertyValue Property=\"RequiredProperties\"><Collection><PropertyPath>Id</PropertyPath></Collection></PropertyValue></Record></PropertyValue></Record>\n<Record><PropertyValue Property=\"NavigationProperty\" NavigationPropertyPath=\"Subs\"/><PropertyValue Property=\"InsertRestrictions\"><Record><PropertyValue Property=\"RequiredProperties\"><Collection><PropertyPath>Id</PropertyPath></Collection></PropertyValue></Record></PropertyValue></Record>\n</Collection></PropertyValue></Record></Annotation></EntitySet>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n"
   s" 8:138: expected one `PropertyValue` `RequiredProperties` of term `InsertRestrictions` of `Org.OData.Capabilities.V1` per target and navigation `Subs`, found a second; remove one of the two"
   ODATA:E-METADATA SOURCE-REJECTS ;

: TEST-METADATA-SITE-TEXTS ( -- )
   s" test/fixtures/odata/missing-property-type.xml"
   s" 30:9: expected attribute `Type` of `Property`, found none; add the attribute"
   REJECTS
   s" test/fixtures/odata/unqualified-term.xml"
   s" 21:9: expected `Term` of `Annotation` to be a qualified name, found `Label`; write the term's namespace or alias, a dot and its name"
   REJECTS
   s" test/fixtures/odata/v2-edmx-version.xml"
   s" 2:1: expected `Version` of `Edmx` to be 1.0 for OData V2, found `2.0`; set `Version` to 1.0"
   REJECTS
   s" test/fixtures/odata/v4-edmx-version.xml"
   s" 2:1: expected `Version` of `Edmx` to be 4.0 or 4.01 for OData V4, found `4.1`; set `Version` to 4.0 or 4.01"
   REJECTS
   s" test/fixtures/odata/schema-in-no-namespace.xml"
   s" 7:5: expected `Schema` in a CSDL namespace of OData V2 (1.0, 1.1 or 2.0), found no namespace; put the `Schema` in that namespace"
   REJECTS
   s" test/fixtures/odata/bad-nullable.xml"
   s" 26:9: expected `Nullable` of `Property` to be true or false, found `no`; set `Nullable` to true or false"
   REJECTS
   s" test/fixtures/odata/bad-multiplicity.xml"
   s" 39:9: expected `Multiplicity` of `End` to be 1, 0..1 or *, found `many`; set `Multiplicity` to 1, 0..1 or *"
   REJECTS
   s" test/fixtures/odata/second-container.xml"
   s" 69:7: expected no `EntityContainer` after the first, found `Extra`; move its contents into the first and remove it"
   REJECTS
   s" test/fixtures/odata/v2-date-key.xml"
   s" 6:11: expected `Type` of key property `On` to be a type OData V2 writes in a key, found `Edm.Date`; give the key property a type OData V2 writes in a key, or take it out of the `Key`"
   REJECTS
   s" test/fixtures/odata/v2-enum-key.xml"
   s" 6:11: expected `Type` of key property `On` to be a type OData V2 writes in a key, found `N.Day`; give the key property a type OData V2 writes in a key, or take it out of the `Key`"
   REJECTS
   s" test/fixtures/odata/v4-date-time-key.xml"
   s" 6:11: expected `Type` of key property `At` to be a type OData V4 writes in a key, found `Edm.DateTime`; give the key property a type OData V4 writes in a key, or take it out of the `Key`"
   REJECTS
   s" test/fixtures/odata/v4-complex-key.xml"
   s" 6:11: expected `Type` of key property `At` to be a type OData V4 writes in a key, found `N.Place`; give the key property a type OData V4 writes in a key, or take it out of the `Key`"
   REJECTS
   s" test/fixtures/odata/v4-collection-key.xml"
   s" 6:11: expected `Type` of key property `At` to be a type OData V4 writes in a key, found `Collection(Edm.String)`; give the key property a type OData V4 writes in a key, or take it out of the `Key`"
   REJECTS ;

: TEST-RESOLVE-SITE-TEXTS ( -- )
   s" test/fixtures/odata/undeclared-end-type.xml"
   s" 38:9: expected `Type` of `End` `Buyer` to name an entity type the document declares, found `SHOP.Client`; declare that entity type, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/complex-end-type.xml"
   s" 38:9: expected `Type` of `End` `Buyer` to name an entity type the document declares, found `SHOP.Address`, a `ComplexType`; name an `EntityType` instead"
   REJECTS
   s" test/fixtures/odata/complex-set-type.xml"
   s" 43:9: expected `EntityType` of `EntitySet` `ArchivedOrders` to name an entity type the document declares, found `SHOP.Address`, a `ComplexType`; name an `EntityType` instead"
   REJECTS
   s" test/fixtures/odata/undeclared-role.xml"
   s" 19:9: expected `FromRole` of `NavigationProperty` `Orders` to name a role an `End` of `Association` `CustomerOrders` declares, found `Client`; name a role an `End` of the `Association` declares"
   REJECTS
   s" test/fixtures/odata/undeclared-to-role.xml"
   s" 19:9: expected `ToRole` of `NavigationProperty` `Orders` to name a role an `End` of `Association` `CustomerOrders` declares, found `Sold`; name a role an `End` of the `Association` declares"
   REJECTS
   s" test/fixtures/odata/undeclared-navigation-type.xml"
   s" 26:9: expected `Type` of `NavigationProperty` `LastLine` to name an entity type the document declares, found `self.Lime`; declare that entity type, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/complex-navigation-type.xml"
   s" 26:9: expected `Type` of `NavigationProperty` `LastLine` to name an entity type the document declares, found `self.Address`, a `ComplexType`; name an `EntityType` instead"
   REJECTS
   s" test/fixtures/odata/undeclared-set-role.xml"
   s" 47:11: expected `Role` of `End` to name a role of `Association` `CustomerOrders`, found `Client`; name a role an `End` of the `Association` declares"
   REJECTS
   s" test/fixtures/odata/undeclared-end-set.xml"
   s" 47:11: expected `EntitySet` of `End` `Buyer` to name an entity set the document declares, found `Clients`; declare that entity set, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/undeclared-set-association.xml"
   s" 46:9: expected `Association` of `AssociationSet` `CurrentOrders` to name an `Association` the document declares, found `SHOP.ClientOrders`; declare that `Association`, or name one the document declares"
   REJECTS
   s" test/fixtures/odata/undeclared-container-target.xml"
   s" 57:11: expected `Target` of `NavigationPropertyBinding` `LastLine` to name an entity set or singleton of `Container`, found `self.Container/Nowhere/Lines`; name an entity set or singleton the container declares"
   REJECTS
   s" test/fixtures/odata/undeclared-binding-path.xml"
   s" 58:11: expected `Path` of `NavigationPropertyBinding` to name a navigation property of `Customer`, found `Housemates`; name a navigation property the type declares or inherits"
   REJECTS
   s" test/fixtures/odata/repeated-term.xml"
   s" 72:9: expected one `Annotation` of term `Label` of `com.sap.vocabularies.Common.v1` per target, found a second; remove one of the two"
   REJECTS
   s" test/fixtures/odata/repeated-term-inline-first.xml"
   s" 8:9: expected one `Annotation` of term `Label` of `T` per target, found a second; remove one of the two"
   REJECTS
   s" test/fixtures/odata/repeated-term-block-first.xml"
   s" 8:9: expected one `Annotation` of term `Label` of `T` per target, found a second; remove one of the two"
   REJECTS
   s" test/fixtures/odata/repeated-term-thrice.xml"
   s" 6:9: expected one `Annotation` of term `Label` of `T` per target, found a second; remove one of the two"
   REJECTS ;

: SET-NAMED ( ^ODATA:metadata str -- ^ODATA:entity-set )
   ODATA:ENTITY-SET MATCH nullable
      none OF s" odata-test: no such set" 1 die ENDOF
      some OF ENDOF
   ;MATCH ;

: SET-TYPE ( ^ODATA:metadata str -- ^ODATA:entity-type )
   SET-NAMED ODATA:ENTITY-TYPE ;

\ A valueless term in an Annotations block is kept with empty text, beside
\ a valued one; one whose value is a Record is not kept.
: TEST-VALUELESS-TERM ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/valueless-term.xml" MODEL s" As" SET-TYPE
   s" ID" ODATA:PROPERTY MATCH nullable
      none OF s" odata-test: no property ID" 1 die ENDOF
      some OF ENDOF
   ;MATCH {: p:^ :}
   p CORE$ s" Computed" ODATA:PROPERTY-ANNOTATION$ TTRUE s" " T$=
   p ODATA:SAP-COMMON$ s" Label" ODATA:PROPERTY-ANNOTATION$ TTRUE s" Id" T$=
   p ODATA:SAP-COMMON$ s" ValueList" ODATA:PROPERTY-ANNOTATION$ TFALSE drop
   a ARENA:RELEASE ;

\ `NAME`, then ` creatable` and ` updatable` where a write to SET may set it.
: SHOW-SETTABLE ( ^ODATA:property -- )
   {: p:^ :}
   p ODATA:PROPERTY-NAME$ ADD
   SET @ NULLABLE:SOME {: s :}
   s p ODATA:CREATABLE? if s"  creatable" ADD then
   s p ODATA:UPDATABLE? if s"  updatable" ADD then NL ;

\ The properties of the set NAME in the document at XML, printed against
\ TEXT.
: SETTABLE ( str str str -- )
   {: xml:str name:str text:str :}
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a xml MODEL name SET-NAMED {: s:^ :}
   s SET !
   s ODATA:ENTITY-TYPE [: SHOW-SETTABLE ;] ODATA:EACH-PROPERTY
   DESC$ text T$=
   a ARENA:RELEASE ;

: SETS-V4$ ( -- str ) s" test/fixtures/odata/settable-sets-v4.xml" ;

\ SAP's set, its type less SAP's Core.Immutable on SuperiorOperationInternalID
\ so the set's list alone rules it out, and the sets over that type added here.
: TEST-SETTABLE-SETS ( -- )
   SETS-V4$ s" MaintenanceTaskListSubOp"
   s\" TaskListType creatable updatable\nTaskListGroup creatable updatable\nTaskListGroupCounter creatable updatable\nTaskListSequence creatable updatable\nTaskListOperationInternalId creatable updatable\nTaskListOpBOMItmIntVersCounter creatable updatable\nSubOperation creatable updatable\nSuperiorOperationInternalID creatable\nSubOperationText creatable updatable\n"
   SETTABLE
   SETS-V4$ s" NotUpdatable"
   s\" TaskListType creatable\nTaskListGroup creatable\nTaskListGroupCounter creatable\nTaskListSequence creatable\nTaskListOperationInternalId creatable\nTaskListOpBOMItmIntVersCounter creatable\nSubOperation creatable\nSuperiorOperationInternalID creatable\nSubOperationText creatable\n"
   SETTABLE
   SETS-V4$ s" NotInsertable"
   s\" TaskListType creatable updatable\nTaskListGroup creatable updatable\nTaskListGroupCounter creatable updatable\nTaskListSequence creatable updatable\nTaskListOperationInternalId creatable updatable\nTaskListOpBOMItmIntVersCounter creatable updatable\nSubOperation creatable updatable\nSuperiorOperationInternalID creatable updatable\nSubOperationText creatable updatable\n"
   SETTABLE
   SETS-V4$ s" NonInsertable"
   s\" TaskListType creatable updatable\nTaskListGroup creatable updatable\nTaskListGroupCounter creatable updatable\nTaskListSequence creatable updatable\nTaskListOperationInternalId creatable updatable\nTaskListOpBOMItmIntVersCounter creatable updatable\nSubOperation creatable updatable\nSuperiorOperationInternalID creatable updatable\nSubOperationText updatable\n"
   SETTABLE
   SETS-V4$ s" Unrestricted"
   s\" TaskListType creatable updatable\nTaskListGroup creatable updatable\nTaskListGroupCounter creatable updatable\nTaskListSequence creatable updatable\nTaskListOperationInternalId creatable updatable\nTaskListOpBOMItmIntVersCounter creatable updatable\nSubOperation creatable updatable\nSuperiorOperationInternalID creatable updatable\nSubOperationText creatable updatable\n"
   SETTABLE ;

: TEST-SETTABLE ( -- )
   s" test/fixtures/odata/settable-v2.xml" s" Rows"
   s\" Id creatable updatable\nFixed creatable\nLater updatable\nNeither\nBoth creatable updatable\n"
   SETTABLE
   s" test/fixtures/odata/settable-v2.xml" s" Items"
   s\" Id creatable updatable\nNote creatable updatable\n"
   SETTABLE
   s" test/fixtures/odata/settable-v2.xml" s" Unchanged"
   s\" Id creatable\nNote creatable\n"
   SETTABLE
   s" test/fixtures/odata/settable-v2.xml" s" Uncreated"
   s\" Id creatable updatable\nNote creatable updatable\n"
   SETTABLE
   s" test/fixtures/odata/settable-v4.xml" s" Rows"
   s\" Id creatable updatable\nComputed\nComputedTrue\nComputedFalse creatable updatable\nImmutable creatable\nImmutableTrue creatable\nImmutableFalse creatable updatable\nBlockComputed\nBlockComputedTrue\nBlockComputedFalse creatable updatable\nBlockImmutable creatable\nBlockImmutableTrue creatable\nBlockImmutableFalse creatable updatable\nRecordComputed creatable updatable\n"
   SETTABLE ;

\ The property NAME of the type of the set SET.
: TYPE-PROPERTY ( ^ODATA:metadata str str -- ^ODATA:property )
   {: m:^ set:str name:str :}
   m set SET-TYPE name ODATA:PROPERTY MATCH nullable
      none OF s" odata-test: no such property" 1 die ENDOF
      some OF ENDOF
   ;MATCH ;

\ Given no set, a property ruled out by its set's terms alone may be set,
\ and one ruled out by its own sap: attribute or Core terms may not.
: TEST-SETLESS ( -- )
   ARENA:NEW {: a:^ :}
   a SETS-V4$ MODEL {: m:^ :}
   a s" test/fixtures/odata/settable-v4.xml" MODEL {: v:^ :}
   NULLABLE:NONE m s" NotUpdatable" s" TaskListType" TYPE-PROPERTY
   ODATA:UPDATABLE? TTRUE
   NULLABLE:NONE m s" MaintenanceTaskListSubOp"
   s" SuperiorOperationInternalID" TYPE-PROPERTY ODATA:UPDATABLE? TTRUE
   NULLABLE:NONE m s" NonInsertable" s" SubOperationText" TYPE-PROPERTY
   ODATA:CREATABLE? TTRUE
   NULLABLE:NONE v s" Rows" s" Immutable" TYPE-PROPERTY
   ODATA:UPDATABLE? TFALSE
   NULLABLE:NONE v s" Rows" s" Computed" TYPE-PROPERTY
   ODATA:CREATABLE? TFALSE
   a s" test/fixtures/odata/settable-v2.xml" MODEL {: w:^ :}
   NULLABLE:NONE w s" Rows" s" Fixed" TYPE-PROPERTY ODATA:UPDATABLE? TFALSE
   NULLABLE:NONE w s" Rows" s" Later" TYPE-PROPERTY ODATA:CREATABLE? TFALSE
   a ARENA:RELEASE ;

: BODY ( str -- str ) SRC READ ;

\ The records array of the page, its count and next link not read.
: RECORDS ( ^ODATA:metadata JSON:value -- JSON:value )
   LINK @ ODATA:PAGE {: records total:option<n> :} records ;

: TOTAL ( option<n> -- n )
   MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

: PLAIN-ONE ( ^JSON:writer JSON:value ^ODATA:entity-type -- ^JSON:writer )
   {: w v t:^ :}
   v w JSON:WRITE-COMMA t ODATA:COPY-ENTITY ;

\ The plain forms of the records in the array, as one array.
: PLAIN ( ^ODATA:entity-type JSON:value -- str )
   {: t:^ records :}
   WRITER OUT @ JSON:OPEN JSON:WRITE-ARRAY-START
   records [: t PLAIN-ONE ;] JSON:EACH
   JSON:WRITE-ARRAY-END JSON:WRITTEN$ ;

\ A page given by PAGE-FILL in pieces of FILL-CUT bytes, or of 1 to 9 drawn
\ ones for 0, is read by EACH-RECORD as PAGE reads it whole.
TYPED-VARIABLE PAGE-SAID ^VEC:vector<u8>   \ what PAGE answers, or its rejection
TYPED-VARIABLE FILL-SAID ^VEC:vector<u8>   \ and EACH-RECORD
PTR-VARIABLE FILL-FROM
variable FILL-LEN
variable FILL-AT
variable FILL-CUT

: PIECE-LEN ( -- n )
   FILL-CUT @ {: u:n :}
   u 0= if 9 PROP:RND% 1+ else u then ;

: PAGE-FILL ( ^n SPAN:span<u8> -- n )
   {: at:^ room :}
   FILL-LEN @ at @ -  room SPAN:LEN min  PIECE-LEN min {: u:n :}
   FILL-FROM @ at @ + u >str room SPAN:COPY
   u at +!  u ;

: FILL-SET ( str n -- )
   {: s:str cut:n :}
   s STR:DATA FILL-FROM !  s STR:LEN FILL-LEN !
   0 FILL-AT !  cut FILL-CUT ! ;

: SAY-RECORD ( JSON:value ^VEC:vector<u8> -- )
   {: v out:^ :}
   v JSON:TEXT$ out VEC:APPEND  s\" \n" out VEC:APPEND ;

: SAY-END ( option<n> ^VEC:vector<u8> -- )
   {: total:option<n> out:^ :}
   s" count " out VEC:APPEND  total TOTAL FMT:INT$ out VEC:APPEND
   s"  link " out VEC:APPEND  LINK @ VEC:BYTES out VEC:APPEND ;

: PAGE-WHOLE ( ^ODATA:metadata str -- )
   {: m:^ s:str :}
   PAGE-SAID @ {: out:^ :}
   out 0 VEC:RESIZE
   m s JSON:PARSE LINK @ ODATA:PAGE {: records total:option<n> :}
   records [: out SAY-RECORD ;] JSON:EACH
   total out SAY-END ;

: PAGE-PIECES ( ^ODATA:metadata str n -- )
   {: m:^ s:str cut:n :}
   FILL-SAID @ {: out:^ :}
   out 0 VEC:RESIZE
   s cut FILL-SET
   m FILL-AT [: PAGE-FILL ;] LINK @ [: out SAY-RECORD ;] ODATA:EACH-RECORD
   out SAY-END ;

\ The code of what was caught, its text in the vector when it threw.
: STATED ( n ^VEC:vector<u8> -- n )
   {: code:n out:^ :}
   code 0<> if out 0 VEC:RESIZE  code REASON:TEXT$ out VEC:APPEND then
   code ;

: WHOLE-CODE ( ^ODATA:metadata str -- n )
   {: m:^ s:str :}
   [: m s PAGE-WHOLE ;] catch PAGE-SAID @ STATED ;

: PIECES-CODE ( ^ODATA:metadata str n -- n )
   {: m:^ s:str cut:n :}
   [: m s cut PAGE-PIECES ;] catch FILL-SAID @ STATED ;

\ The code is the whole page's, and so is what was said, the text of a
\ rejection PARSE makes aside.
: CUT-AGREES ( ^ODATA:metadata str n n -- )
   {: m:^ s:str code:n cut:n :}
   m s cut PIECES-CODE code s" code" PROP:AGREE
   code 0= code ODATA:E-RESPONSE = or if
      FILL-SAID @ VEC:BYTES PAGE-SAID @ VEC:BYTES s" said" PROP:AGREE$
   then ;

\ The pieces of the page agree with it, a rejection PAGE makes placed as it
\ places it in the envelope, the page without its records.
: ENVELOPE-AGREES ( ^ODATA:metadata str str -- )
   {: m:^ s:str envelope:str :}
   m s WHOLE-CODE {: code:n :}
   code ODATA:E-RESPONSE = if
      m envelope WHOLE-CODE code s" envelope's code" PROP:AGREE
   then
   m s code 1 CUT-AGREES
   m s code 7 CUT-AGREES
   m s code 4096 CUT-AGREES
   m s code 0 CUT-AGREES ;

\ ENVELOPE-AGREES for a page PAGE takes, or rejects before any record.
: PIECES-AGREE ( ^ODATA:metadata str -- )
   {: m:^ s:str :}
   m s s ENVELOPE-AGREES ;

\ A page of Customers: its count, its next link and its records written
\ plain, against page.txt.
: PAGE-OF ( str str -- )
   {: xml:str body:str :}
   ARENA:NEW {: a:^ :}
   a xml MODEL {: m:^ :}
   m s" Customers" SET-TYPE {: t:^ :}
   m body BODY JSON:PARSE LINK @ ODATA:PAGE
   {: records total:option<n> :}
   total TOTAL 2 T=
   LINK @ VEC:BYTES
   s" https://h.example/svc/Customers?$skiptoken='C2'" T$=
   t records PLAIN s" test/fixtures/odata/page.txt" WANT READ T$=
   m body BODY PIECES-AGREE
   a ARENA:RELEASE ;

: TEST-PAGES ( -- )
   s" test/fixtures/odata/v2.xml" s" test/fixtures/odata/v2-page.json" PAGE-OF
   s" test/fixtures/odata/v4.xml" s" test/fixtures/odata/v4-page.json" PAGE-OF
   s" test/fixtures/odata/v4.xml" s" test/fixtures/odata/v401-page.json" PAGE-OF ;

: TEST-ARRAY-PAGE ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/v2.xml" MODEL {: m:^ :}
   m s" Orders" SET-TYPE {: t:^ :}
   m s" test/fixtures/odata/v2-array-page.json" BODY JSON:PARSE LINK @
   ODATA:PAGE {: records total:option<n> :}
   total TOTAL -1 T=
   LINK @ VEC:COUNT 0 T=
   t records PLAIN s\" [{\"OrderID\":\"1003\",\"Year\":2024,\"Placed\":null}]" T$=
   m s" test/fixtures/odata/v2-array-page.json" BODY PIECES-AGREE
   a ARENA:RELEASE ;

\ The record of the single-entity response BODY written plain as one of SET.
: COPY-AS ( ^ODATA:metadata str str -- str )
   {: m:^ set:str body:str :}
   m set SET-TYPE {: t:^ :}
   m body JSON:PARSE ODATA:RECORD
   WRITER OUT @ JSON:OPEN t ODATA:COPY-ENTITY JSON:WRITTEN$ ;

\ A record of Orders written plain, against record.txt.
: RECORD-OF ( str str -- )
   {: xml:str body:str :}
   ARENA:NEW {: a:^ :}
   a xml MODEL s" Orders" body BODY COPY-AS
   s" test/fixtures/odata/record.txt" WANT READ T$=
   a ARENA:RELEASE ;

: TEST-RECORDS ( -- )
   s" test/fixtures/odata/v2.xml" s" test/fixtures/odata/v2-record.json" RECORD-OF
   s" test/fixtures/odata/v4.xml" s" test/fixtures/odata/v4-record.json" RECORD-OF ;

\ E-RESPONSE's text is WANT, then released, so a later case's plain throw
\ cannot match it.
: SAID ( str -- )
   {: want:str :}
   ODATA:E-RESPONSE REASON:TEXT$ want T$=
   REASON:RELEASE ;

: PAGE-REJECTS ( str str str -- )
   {: xml:str path:str want:str :}
   ARENA:NEW {: a:^ :}
   a xml MODEL {: m:^ :}
   [: m path BODY JSON:PARSE RECORDS JSON:TEXT$ drop ;]
   ODATA:E-RESPONSE TTHROWSQ
   want SAID
   m path BODY PIECES-AGREE
   a ARENA:RELEASE ;

\ PAGE takes the page of the set; COPY-ENTITY rejects one of its records,
\ placed in the records array PAGE answers, parsed alone.
: COPY-REJECTS ( str str str str -- )
   {: xml:str set:str path:str want:str :}
   ARENA:NEW {: a:^ :}
   a xml MODEL {: m:^ :}
   m set SET-TYPE {: t:^ :}
   m path BODY JSON:PARSE RECORDS {: records :}
   [: t records JSON:TEXT$ JSON:PARSE PLAIN drop ;]
   ODATA:E-RESPONSE TTHROWSQ
   want SAID
   m path BODY PIECES-AGREE
   a ARENA:RELEASE ;

: V2$ ( -- str ) s" test/fixtures/odata/v2.xml" ;
: V2-BASE-ROLE$ ( -- str ) s" test/fixtures/odata/v2-base-role.xml" ;
: V4$ ( -- str ) s" test/fixtures/odata/v4.xml" ;

\ EACH-RECORD's code for the page and the start of its text, however cut.
: PIECES-REJECT ( ^ODATA:metadata str n str -- )
   {: m:^ s:str code:n want:str :}
   m s 1 PIECES-CODE code T=
   FILL-SAID @ VEC:BYTES want STR:STARTS-WITH? TTRUE
   m s 4096 PIECES-CODE code T=
   FILL-SAID @ VEC:BYTES want STR:STARTS-WITH? TTRUE ;

\ A page PARSE rejects for a repeated name of its envelope.
: REPEAT-AGREES ( ^ODATA:metadata str str -- )
   {: m:^ s:str envelope:str :}
   m s WHOLE-CODE JSON:E-MEMBER T=
   m envelope WHOLE-CODE JSON:E-MEMBER T=
   m s 1 PIECES-CODE JSON:E-MEMBER T=
   FILL-SAID @ VEC:BYTES PAGE-SAID @ VEC:BYTES T$= ;

: TEST-PIECE-PAGES ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: v2:^ :}
   a V4$ MODEL {: v4:^ :}
   v2 s\" {\"d\":[]}" PIECES-AGREE
   v2 s\" {\"d\":[{\"a\":1},{\"b\":[{}]}]}" PIECES-AGREE
   v2 s\" {\"d\":{\"results\":[ ]}}" PIECES-AGREE
   v2 s\" {\"\\u0064\":{\"x\":[1],\"results\":[{}\n,\n{}],\"__next\":\"n\",\"__count\":\"2\"}}"
   PIECES-AGREE
   v4 s\" {\"value\":[]}" PIECES-AGREE
   v4 s\" {\"value\":[{\"a\":\"]}\\\"\\\\\"},1,\"s\",null,[2]],\"@odata.count\":5,\"@odata.nextLink\":\"n\"}"
   PIECES-AGREE
   v4 s\" {\"x\":{\"value\":[1]},\"value\":[ {} ],\"y\":[{\"value\":[2]}]}"
   PIECES-AGREE
   a ARENA:RELEASE ;

\ A repeated name or a member PAGE rejects has its place in the envelope, a
\ record's fault in the record, and another syntax fault in the page.
: TEST-PIECE-PLACES ( -- )
   ARENA:NEW {: a:^ :}
   a V4$ MODEL {: m:^ :}
   m s\" {\"value\":[{}\n,{}] ,\"@count\":-3}"
   s\" {\"value\":[] ,\"@count\":-3}" ENVELOPE-AGREES
   m s\" {\"value\":[{}\n,{}] ,\n\"@count\":-3}"
   s\" {\"value\":[] ,\n\"@count\":-3}" ENVELOPE-AGREES
   m s\" {\"value\":[{},{}] ,\"@count\":-3}"
   s\" {\"value\":[] ,\"@count\":-3}" ENVELOPE-AGREES
   m s\" {\"value\":[{}\n,{}],\"x\":1,\"x\":2}"
   s\" {\"value\":[],\"x\":1,\"x\":2}" REPEAT-AGREES
   m s\" {\"value\":[{}],\"x\":{\"y\":1,\"y\":2}}"
   s\" {\"value\":[],\"x\":{\"y\":1,\"y\":2}}" REPEAT-AGREES
   m s\" {\"value\":[{}],\"value\":[{}]}"
   s\" {\"value\":[],\"value\":[]}" REPEAT-AGREES
   m s\" {\"value\":[{}\n,{} {}]}" E-JSON-READ-COMMA
   s" 2:5: expected `,` or the close" PIECES-REJECT
   m s\" {\"value\":[{},]}" E-JSON-READ-MALFORMED
   s" 1:14: expected a value, found `]`" PIECES-REJECT
   m s\" {\"value\":[{}]" E-JSON-READ-EOF
   s" 1:14: expected `,` or the close" PIECES-REJECT
   m s\" {\"value\":[{}\n]}\n]" E-JSON-READ-TRAILING
   s" 3:1: expected the end of the input" PIECES-REJECT
   m s\" {\"value\":[{},\n{\"a\":1,\n\"a\":2}]}" JSON:E-MEMBER
   s\" 2:1: expected a member name not used before in this object, found `\"a\"`"
   PIECES-REJECT
   m s\" {\"value\":[{},\n{\"a\":01}]}" E-JSON-READ-NUMBER
   s" 1:6: expected a number" PIECES-REJECT
   m s\" {\"value\":[{},\n{\"a\":" E-JSON-READ-EOF
   s" 1:6: expected a value" PIECES-REJECT
   m s\" {\"value\":[{},\n 1.]}" E-JSON-READ-NUMBER
   s" 1:1: expected a number" PIECES-REJECT
   m s\" {\"value\":[{},\n 01]}" E-JSON-READ-NUMBER
   s" 1:1: expected a number" PIECES-REJECT
   m s\" {\"value\":[{},\n tru]}" E-JSON-READ-MALFORMED
   s" 1:1: expected `true`" PIECES-REJECT
   m s\" {\"value\":[{},\n truX]}" E-JSON-READ-MALFORMED
   s" 2:2: expected `true`" PIECES-REJECT
   m s\" {\"value\":[{},\n 1.x]}" E-JSON-READ-NUMBER
   s" 2:2: expected a number" PIECES-REJECT
   m s\" {\"value\":[{},\n 1." E-JSON-READ-NUMBER
   s" 2:2: expected a number" PIECES-REJECT
   a ARENA:RELEASE ;

-9299 constant E-STOP

: STOP-SECOND ( n JSON:value -- n )
   {: seen:n v :}
   seen 1 = if E-STOP throw then
   v FILL-SAID @ SAY-RECORD  seen 1+ ;

: BAD-FILL ( ^n SPAN:span<u8> -- n )
   {: at:^ room :}
   at @ 0<> if E-STOP throw then
   s\" {\"value\":[{}" {: s:str :}
   s room SPAN:COPY  s STR:LEN dup at ! ;

: LONG-FILL ( ^n SPAN:span<u8> -- n )
   {: at:^ room :}  room SPAN:LEN 1+ ;

$40000 constant LONG-RECORD

\ A page whose first record is a string of LONG-RECORD bytes.
: LONG-PAGE$ ( -- str )
   PAGE-SAID @ {: v:^ :}
   v 0 VEC:RESIZE
   s\" {\"value\":[\"" v VEC:APPEND
   LONG-RECORD 0 ?do [char] x >U8 v VEC:PUSH c! loop
   s\" \",2,3]}" v VEC:APPEND
   v VEC:BYTES ;

: STOPPED ( ^ODATA:metadata -- )
   {: m:^ :}
   FILL-SAID @ 0 VEC:RESIZE
   LONG-PAGE$ 4096 FILL-SET
   [: 0 m FILL-AT [: PAGE-FILL ;] LINK @ [: STOP-SECOND ;] ODATA:EACH-RECORD
      drop drop ;] E-STOP TTHROWSQ
   FILL-SAID @ VEC:COUNT LONG-RECORD 3 + T= ;

: READ-BY ( ^ODATA:metadata [ ^n SPAN:span<u8> -- n ] -- )
   {: m:^ fill :}
   0 FILL-AT !
   m FILL-AT fill LINK @ [: FILL-SAID @ SAY-RECORD ;] ODATA:EACH-RECORD
   {: total:option<n> :} ;

\ A throw of the quotation or the fill passes on after the records before it,
\ and the storage read into is given back.
: TEST-PIECE-THROWS ( -- )
   ARENA:NEW {: a:^ :}
   a V4$ MODEL {: m:^ :}
   m STOPPED
   [: m STOPPED ;] MAPPED:RELEASED? TTRUE
   FILL-SAID @ 0 VEC:RESIZE
   [: m [: BAD-FILL ;] READ-BY ;] E-STOP TTHROWSQ
   FILL-SAID @ VEC:BYTES s\" {}\n" T$=
   [: m [: LONG-FILL ;] READ-BY ;] XML:E-RANGE TTHROWSQ
   a ARENA:RELEASE ;

\ Drawn pages with no fault or with one kind: a byte broken, a member PAGE or
\ PARSE rejects, or names repeated in the records.
TYPED-VARIABLE DRAWN-PAGE ^VEC:vector<u8>
TYPED-VARIABLE DRAWN-ENVELOPE ^VEC:vector<u8>
variable RECORDS-AT    \ past the records' `[` in the page
variable RECORDS-END   \ their `]`
0 constant PAGE-SOUND
1 constant PAGE-BROKEN
2 constant PAGE-ODD
3 constant PAGE-REPEATS

: PAGE+ ( str -- ) DRAWN-PAGE @ VEC:APPEND ;

: DRAW-GAP ( -- )
   begin 3 PROP:MORE? while
      s\"  \t\n\r" 4 PROP:RND% 1 STR:SLICE PAGE+
   repeat ;

: LEAF$ ( n -- str )
   case
      0 of s" 1" endof
      1 of s" null" endof
      2 of s" -2.5e3" endof
      3 of s" false" endof
      4 of s\" \"\"" endof
      5 of s\" \"]}\\\"[{\"" endof
      6 of s\" \"\\\\\"" endof
      s\" \"\xC3\xA9,\\u00e9\"" swap
   endcase ;

\ The I-th member's name, any of four where names repeat.
: DRAW-NAME ( n n -- )
   {: way:n i:n :}
   s\" \"" PAGE+
   s" abcd" way PAGE-REPEATS = if 4 PROP:RND% else i then 1 STR:SLICE PAGE+
   s\" \"" PAGE+  DRAW-GAP s" :" PAGE+  DRAW-GAP ;

: DRAW-VALUE-IN ( n n -- )
   {: way:n deep:n :}
   deep 0= if 1 else 3 then PROP:RND% {: kind:n :}
   kind 0= if 8 PROP:RND% LEAF$ PAGE+ exit then
   kind 1 = if s" [" else s" {" then PAGE+  DRAW-GAP
   0 begin dup 4 <  3 PROP:MORE?  and while
      dup 0<> if s" ," PAGE+ DRAW-GAP then
      kind 2 = if way over DRAW-NAME then
      way deep 1- RECURSE  DRAW-GAP  1+
   repeat drop
   kind 1 = if s" ]" else s" }" then PAGE+ ;

: DRAW-RECORDS ( n -- )
   {: way:n :}
   s" [" PAGE+  DRAWN-PAGE @ VEC:COUNT RECORDS-AT !  DRAW-GAP
   0 begin 4 PROP:MORE? while
      dup 0<> if s" ," PAGE+ DRAW-GAP then
      way 3 DRAW-VALUE-IN  DRAW-GAP  1+
   repeat drop
   DRAWN-PAGE @ VEC:COUNT RECORDS-END !
   s" ]" PAGE+ ;

\ The envelope's members beside the records: three sound ones, then for each
\ one an odd page holds in its place.
: V2-MEMBER$ ( n -- str )
   case
      0 of s\" \"__count\":\"2\"" endof
      1 of s\" \"__next\":\"n\\/1\"" endof
      2 of s\" \"x\":{\"results\":[1]}" endof
      3 of s\" \"__count\":2" endof
      4 of s\" \"__next\":null" endof
      s\" \"results\":3" swap
   endcase ;

: V4-MEMBER$ ( n -- str )
   case
      0 of s\" \"@odata.count\":2" endof
      1 of s\" \"@nextLink\":\"n\\/1\"" endof
      2 of s\" \"x\":{\"value\":[1]}" endof
      3 of s\" \"@count\":2.5" endof
      4 of s\" \"@odata.nextLink\":5" endof
      s\" \"value\":{}" swap
   endcase ;

\ Member I, or for the odd one its other.
: DRAW-MEMBER ( bool n n -- )
   {: v2:bool i:n odd:n :}
   i odd = if i 3 + else i then
   v2 if V2-MEMBER$ else V4-MEMBER$ then PAGE+ DRAW-GAP ;

\ Some of the members before the records and the others, or some, after.
: DRAW-ENVELOPE ( bool n -- )
   {: v2:bool way:n :}
   way PAGE-ODD = if 3 PROP:RND% else -1 then {: odd:n :}
   3 PROP:RND% {: before:n :}
   s" {" PAGE+ DRAW-GAP
   before 0 ?do v2 i odd DRAW-MEMBER s" ," PAGE+ DRAW-GAP loop
   v2 if s\" \"results\"" else s\" \"value\"" then PAGE+
   DRAW-GAP s" :" PAGE+ DRAW-GAP  way DRAW-RECORDS  DRAW-GAP
   3 before ?do
      i odd =  2 PROP:RND% 0<>  or if
         s" ," PAGE+ DRAW-GAP v2 i odd DRAW-MEMBER
      then
   loop
   s" }" PAGE+ ;

: DRAW-PAGE ( bool n -- )
   {: v2:bool way:n :}
   DRAWN-PAGE @ 0 VEC:RESIZE
   v2 if s\" {\"d\":" PAGE+ then
   v2 2 PROP:RND% 0<> and if way DRAW-RECORDS else v2 way DRAW-ENVELOPE then
   v2 if s" }" PAGE+ then
   DRAW-GAP ;

\ Writes a byte JSON turns on over one past the body's `{`, or cuts the page.
: BREAK-PAGE ( -- )
   DRAWN-PAGE @ {: v:^ :}
   v VEC:COUNT 1- PROP:RND% 1+ {: at:n :}
   s\" \"\\{}[]:,0-.eut \n\x01\x80\xC3" {: s:str :}
   s STR:LEN 1+ PROP:RND% {: k:n :}
   k 0= if v at VEC:RESIZE-N exit then
   s STR:DATA k 1- + c@ >U8 v at VEC:AT c! ;

\ The drawn page without its records; a cut one may end before them.
: ENVELOPE$ ( -- str )
   DRAWN-PAGE @ VEC:BYTES {: s:str :}
   DRAWN-ENVELOPE @ {: v:^ :}
   RECORDS-AT @ s STR:LEN min  RECORDS-END @ s STR:LEN min {: from:n to:n :}
   v 0 VEC:RESIZE
   s 0 from STR:SLICE v VEC:APPEND
   s to  s STR:LEN to -  STR:SLICE v VEC:APPEND
   v VEC:BYTES ;

TYPED-VARIABLE PAGE-V2 ^ODATA:metadata
TYPED-VARIABLE PAGE-V4 ^ODATA:metadata

: PIECES-AS-PAGE? ( -- bool )
   2 PROP:RND% 0<> {: v2:bool :}
   4 PROP:RND% {: way:n :}
   v2 way DRAW-PAGE
   way PAGE-BROKEN = if BREAK-PAGE then
   DRAWN-PAGE @ VEC:BYTES {: s:str :}
   s PROP:NOTE
   v2 if PAGE-V2 @ else PAGE-V4 @ then s ENVELOPE$ ENVELOPE-AGREES
   true ;

2000 constant PAGE-CASES
TYPED-VARIABLE PAGE-RUN PROP:config

: TEST-DRAWN-PAGES ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL PAGE-V2 !
   a V4$ MODEL PAGE-V4 !
   PAGE-CASES PAGE-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PAGE-RUN PROP-CONFIG:SEED !
   PAGE-RUN [: PIECES-AS-PAGE? ;] PROP:CHECK TTRUE
   a ARENA:RELEASE ;

: TEST-RESPONSE-REJECTIONS ( -- )
   V2$ s" test/fixtures/odata/no-records.json"
   s" 1:6: expected the member `results` in the envelope, found `{`; add the member to the object"
   PAGE-REJECTS
   V2$ s" test/fixtures/odata/bad-count.json"
   s\" 1:17: expected a non-negative integer for member `__count`, found `\"2.5\"`; write the count as one to 18 decimal digits"
   PAGE-REJECTS
   V4$ s" test/fixtures/odata/repeated-count.json"
   s\" 1:63: expected member `@odata.count` once, found `\"@odata.count\"`; remove the repeated member, keeping one"
   PAGE-REJECTS
   V4$ s" test/fixtures/odata/repeated-link.json"
   s\" 1:35: expected member `@nextLink` once, found `\"@nextLink\"`; remove the repeated member, keeping one"
   PAGE-REJECTS
   V2$ s" Orders" s" test/fixtures/odata/bad-date.json"
   s\" 1:42: expected /Date(ms)/ or null for member `Shipped` of type Edm.DateTime, found `\"2024-01-01T00:00:00\"`; write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999, or null"
   COPY-REJECTS
   V2$ s" Orders" s" test/fixtures/odata/object-date.json"
   s" 1:42: expected /Date(ms)/ or null for member `Shipped` of type Edm.DateTime, found `{`; write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999, or null"
   COPY-REJECTS ;

\ COPY-ENTITY rejects a value that is no record, placed at the value.
: TEST-ENTITY-REJECTION ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL s" Orders" SET-TYPE {: t:^ :}
   [: t s" [1]" JSON:PARSE PLAIN drop ;]
   ODATA:E-RESPONSE TTHROWSQ
   s" 1:2: expected a record object, found `1`; write that kind of value here"
   SAID
   a ARENA:RELEASE ;

\ Customers' Orders is to-many in both documents, Orders' Buyer to-one.
: TEST-RESPONSE-SITE-TEXTS ( -- )
   V2$ s" test/fixtures/odata/number-d.json"
   s" 1:6: expected an array or an object for member `d`, found `5`; write that kind of value here"
   PAGE-REJECTS
   V4$ s" test/fixtures/odata/array-body.json"
   s" 1:1: expected an object for the body, found `[`; write that kind of value here"
   PAGE-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/number-in-records.json"
   s" 1:13: expected a record object in an array of records, found `5`; write that kind of value here"
   COPY-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/array-in-records.json"
   s" 1:13: expected a record object in an array of records, found `[`; write that kind of value here"
   COPY-REJECTS
   V2$ s" Customers" s" test/fixtures/odata/number-results.json"
   s" 1:23: expected an array of records for member `results`, found `5`; write that kind of value here"
   COPY-REJECTS
   V2$ s" Customers" s" test/fixtures/odata/object-results.json"
   s" 1:23: expected an array of records for member `results`, found `{`; write that kind of value here"
   COPY-REJECTS
   V2$ s" Customers" s" test/fixtures/odata/empty-results.json"
   s" 1:12: expected the member `results` in a results object, found `{`; add the member to the object"
   COPY-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/number-navigation.json"
   s" 1:12: expected null or an array of records for navigation `Orders`, found `5`; write that kind of value here"
   COPY-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/object-navigation.json"
   s" 1:12: expected null or an array of records for navigation `Orders`, found `{`; write that kind of value here"
   COPY-REJECTS
   V2$ s" Customers" s" test/fixtures/odata/v2-number-navigation.json"
   s" 1:12: expected null, an array of records or an object with `results` for navigation `Orders`, found `5`; write that kind of value here"
   COPY-REJECTS
   V4$ s" Orders" s" test/fixtures/odata/array-navigation.json"
   s" 1:11: expected null or a record for navigation `Buyer`, found `[`; write that kind of value here"
   COPY-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/object-collection.json"
   s" 1:14: expected null or an array of records for member `Branches`, found `{`; write that kind of value here"
   COPY-REJECTS
   V4$ s" Customers" s" test/fixtures/odata/array-complex.json"
   s" 1:10: expected null or a record for member `Home`, found `[`; write that kind of value here"
   COPY-REJECTS ;

\ A to-many navigation holding null is written as null.
: TEST-NULL-NAVIGATION ( -- )
   ARENA:NEW {: a:^ :}
   a V4$ MODEL {: m:^ :}
   m s" Customers" SET-TYPE {: t:^ :}
   m s\" {\"value\":[{\"Orders\":null}]}" JSON:PARSE RECORDS
   {: records :}
   t records PLAIN s\" [{\"Orders\":null}]" T$=
   a ARENA:RELEASE ;

: NAV-NAMED ( ^ODATA:entity-type str -- ^ODATA:navigation )
   ODATA:NAVIGATION MATCH nullable
      none OF s" odata-test: no such navigation" 1 die ENDOF
      some OF ENDOF
   ;MATCH ;

\ The texts of the records EACH-EXPANDED gives for the navigation NAV of BODY,
\ a record of SET, each followed by `;`.
: EXPANDED$ ( ^ODATA:metadata str str str -- str )
   {: m:^ set:str nav:str body:str :}
   0 DESC-LEN !
   body JSON:PARSE m set SET-TYPE nav NAV-NAMED
   [: JSON:TEXT$ ADD s" ;" ADD ;] ODATA:EACH-EXPANDED
   DESC$ ;

\ EACH-EXPANDED rejects the navigation NAV of a record of the page at PATH,
\ of SET, as WANT says; the records array is parsed alone, as COPY-REJECTS
\ parses it.
: EXPANDED-REJECTS ( str str str str str -- )
   {: xml:str set:str nav:str path:str want:str :}
   ARENA:NEW {: a:^ :}
   a xml MODEL {: m:^ :}
   m set SET-TYPE nav NAV-NAMED {: n:^ :}
   m path BODY JSON:PARSE RECORDS JSON:TEXT$ JSON:PARSE {: records :}
   [: records [: n [: drop ;] ODATA:EACH-EXPANDED ;] JSON:EACH ;]
   ODATA:E-RESPONSE TTHROWSQ
   want SAID
   a ARENA:RELEASE ;

: TWO$ ( -- str )
   s\" {\"Orders\":{\"results\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}]}}" ;
: TWO-GIVEN$ ( -- str )
   s\" {\"OrderID\":\"1\"};{\"OrderID\":\"2\"};" ;
: ONE$ ( -- str ) s\" {\"Orders\":[{\"OrderID\":\"1\"}]}" ;
: ONE-GIVEN$ ( -- str ) s\" {\"OrderID\":\"1\"};" ;
: BUYER-ONE$ ( -- str ) s\" {\"Buyer\":{\"PartyID\":\"C1\"}}" ;
: DEFERRED$ ( -- str ) s\" {\"Orders\":{\"__deferred\":{\"uri\":\"u\"}}}" ;

\ The records of an expanded navigation, given in order.
: TEST-EXPANDED-CALLS ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: v2:^ :}
   a V4$ MODEL {: v4:^ :}
   v2 s" Customers" s" Orders" TWO$ EXPANDED$ TWO-GIVEN$ T$=
   v2 s" Customers" s" Orders" ONE$ EXPANDED$ ONE-GIVEN$ T$=
   v2 s" Customers" s" Orders" DEFERRED$ EXPANDED$ s" " T$=
   v4 s" Customers" s" Orders" ONE$ EXPANDED$ ONE-GIVEN$ T$=
   v4 s" Orders" s" Buyer" BUYER-ONE$ EXPANDED$
   s\" {\"PartyID\":\"C1\"};" T$=
   v4 s" Customers" s" Orders" s\" {\"Orders\":null}" EXPANDED$ s" " T$=
   v4 s" Customers" s" Orders" s" {}" EXPANDED$ s" " T$=
   a ARENA:RELEASE ;

\ EACH-EXPANDED rejects what COPY-ENTITY rejects, with its texts.
: TEST-EXPANDED ( -- )
   V4$ s" Customers" s" Orders" s" test/fixtures/odata/number-navigation.json"
   s" 1:12: expected null or an array of records for navigation `Orders`, found `5`; write that kind of value here"
   EXPANDED-REJECTS
   V2$ s" Customers" s" Orders" s" test/fixtures/odata/empty-results.json"
   s" 1:12: expected the member `results` in a results object, found `{`; add the member to the object"
   EXPANDED-REJECTS
   V4$ s" Customers" s" Orders" s" test/fixtures/odata/number-in-records.json"
   s" 1:13: expected a record object in an array of records, found `5`; write that kind of value here"
   EXPANDED-REJECTS
   V4$ s" Orders" s" Buyer" s" test/fixtures/odata/array-navigation.json"
   s" 1:11: expected null or a record for navigation `Buyer`, found `[`; write that kind of value here"
   EXPANDED-REJECTS
   V2$ s" Customers" s" Orders" s" test/fixtures/odata/number-results.json"
   s" 1:23: expected an array of records for member `results`, found `5`; write that kind of value here"
   EXPANDED-REJECTS
   V4$ s" Customers" s" Orders" s" test/fixtures/odata/object-navigation.json"
   s" 1:12: expected null or an array of records for navigation `Orders`, found `{`; write that kind of value here"
   EXPANDED-REJECTS ;

\ EACH-EXPANDED rejects a value that is no record, placed at the value.
: TEST-EXPANDED-RECORD ( -- )
   ARENA:NEW {: a:^ :}
   a V4$ MODEL s" Customers" SET-TYPE s" Orders" NAV-NAMED {: n:^ :}
   [: s" [1]" JSON:PARSE [: n [: drop ;] ODATA:EACH-EXPANDED ;] JSON:EACH ;]
   ODATA:E-RESPONSE TTHROWSQ
   s" 1:2: expected an object for the record, found `1`; write that kind of value here"
   SAID
   a ARENA:RELEASE ;

\ BODY, a record of SET, written plain.
: COPIED$ ( ^ODATA:metadata str str -- str )
   {: m:^ set:str body:str :}
   m set SET-TYPE {: t:^ :}
   body JSON:PARSE WRITER OUT @ JSON:OPEN t ODATA:COPY-ENTITY JSON:WRITTEN$ ;

\ COPY-ENTITY and EACH-EXPANDED on its navigation NAV reject BODY, a record
\ of SET, as WANT says.
: CUT-REJECTS ( ^ODATA:metadata str str str str -- )
   {: m:^ set:str nav:str body:str want:str :}
   [: m set body COPIED$ drop ;] ODATA:E-RESPONSE TTHROWSQ
   want SAID
   [: m set nav body EXPANDED$ drop ;] ODATA:E-RESPONSE TTHROWSQ
   want SAID ;

: CUT$ ( -- str )
   s" : expected an expanded list the service sent whole, found `" ;
: CUT-FIX$ ( -- str )
   s" `; read the list by a request of its own, which PAGE pages" ;

\ The rejection CUT-REJECTS wants, of the name at 1:COL.
: CUT-SAID$ ( str str -- str )
   {: col:str name:str :}
   0 DESC-LEN !
   s" 1:" ADD col ADD CUT$ ADD name ADD CUT-FIX$ ADD
   DESC WANT DESC-LEN @ BYTE-COPY  WANT DESC-LEN @ >str ;

: CUT-V2$ ( -- str )
   s\" {\"Orders\":{\"results\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}],\"__next\":\"Customers('C1')/Orders?$skiptoken=2\"}}" ;
: WHOLE-V4$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}]}" ;
: CUT-V4$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}],\"Orders@odata.nextLink\":\"Customers('C1')/Orders?$skiptoken=2\"}" ;
: CUT-V401$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}],\"Orders@nextLink\":\"Customers('C1')/Orders?$skiptoken=2\"}" ;
: LINKED-V4$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}],\"Orders@odata.navigationLink\":\"Customers('C1')/Orders\"}" ;
: TWO-PLAIN$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\"},{\"OrderID\":\"2\"}]}" ;

\ A list the service sent whole is read as before, another `@` annotation
\ dropped; one it cut short, V2 `__next`, V4 `<list>@odata.nextLink` or
\ 4.01 `<list>@nextLink`, is rejected by both words.
: TEST-CUT-LIST ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: v2:^ :}
   a V4$ MODEL {: v4:^ :}
   v2 s" Customers" s" Orders" TWO$ EXPANDED$ TWO-GIVEN$ T$=
   v2 s" Customers" TWO$ COPIED$ TWO-PLAIN$ T$=
   v4 s" Customers" s" Orders" WHOLE-V4$ EXPANDED$ TWO-GIVEN$ T$=
   v4 s" Customers" WHOLE-V4$ COPIED$ TWO-PLAIN$ T$=
   v4 s" Customers" s" Orders" LINKED-V4$ EXPANDED$ TWO-GIVEN$ T$=
   v4 s" Customers" LINKED-V4$ COPIED$ TWO-PLAIN$ T$=
   v2 s" Customers" s" Orders" CUT-V2$
   s" 56" s\" \"__next\"" CUT-SAID$ CUT-REJECTS
   v4 s" Customers" s" Orders" CUT-V4$
   s" 45" s\" \"Orders@odata.nextLink\"" CUT-SAID$ CUT-REJECTS
   v4 s" Customers" s" Orders" CUT-V401$
   s" 45" s\" \"Orders@nextLink\"" CUT-SAID$ CUT-REJECTS
   a ARENA:RELEASE ;

: DEEP-V2$ ( -- str )
   s\" {\"Orders\":{\"results\":[{\"OrderID\":\"1\",\"Buyer\":{\"PartyID\":\"C1\",\"Orders\":{\"results\":[{\"OrderID\":\"1\"}],\"__next\":\"n\"}}}]}}" ;
: DEEP-V4$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\",\"Lines\":[{\"LineNo\":1}],\"Lines@odata.nextLink\":\"n\"}]}" ;
: DEEP-V401$ ( -- str )
   s\" {\"Orders\":[{\"OrderID\":\"1\",\"Lines\":[{\"LineNo\":1}],\"Lines@nextLink\":\"n\"}]}" ;

\ COPY-ENTITY rejects BODY, a record of Customers, as WANT says; so does
\ EACH-EXPANDED reached by the body EACHED gives Orders' EACH-EXPANDED.
: DEEP-REJECTS ( ^ODATA:metadata str [ ^ODATA:metadata JSON:value -- ] str -- )
   {: m:^ body inner want:str :}
   [: m s" Customers" body COPIED$ drop ;] ODATA:E-RESPONSE TTHROWSQ
   want SAID
   m s" Customers" SET-TYPE s" Orders" NAV-NAMED {: n:^ :}
   [: body JSON:PARSE n [: m swap inner execute ;] ODATA:EACH-EXPANDED ;]
   ODATA:E-RESPONSE TTHROWSQ
   want SAID ;

\ EACH-EXPANDED on an Order's Lines.
: LINES ( ^ODATA:metadata JSON:value -- )
   {: m:^ v :}
   v m s" Orders" SET-TYPE s" Lines" NAV-NAMED [: drop ;] ODATA:EACH-EXPANDED ;

\ EACH-EXPANDED on an Order's Buyer, then on that Customer's Orders.
: BUYER-ORDERS ( ^ODATA:metadata JSON:value -- )
   {: m:^ v :}
   m s" Customers" SET-TYPE s" Orders" NAV-NAMED {: n:^ :}
   v m s" Orders" SET-TYPE s" Buyer" NAV-NAMED
   [: n [: drop ;] ODATA:EACH-EXPANDED ;] ODATA:EACH-EXPANDED ;

\ A list cut short in a record a navigation holds is rejected as well.
: TEST-DEEP-CUT ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: v2:^ :}
   a V4$ MODEL {: v4:^ :}
   v2 DEEP-V2$ ['] BUYER-ORDERS s" 100" s\" \"__next\"" CUT-SAID$ DEEP-REJECTS
   v4 DEEP-V4$ ['] LINES
   s" 50" s\" \"Lines@odata.nextLink\"" CUT-SAID$ DEEP-REJECTS
   v4 DEEP-V401$ ['] LINES
   s" 50" s\" \"Lines@nextLink\"" CUT-SAID$ DEEP-REJECTS
   a ARENA:RELEASE ;

TYPED-VARIABLE KEY-OUT ^VEC:vector<u8>
PTR-VARIABLE VALUE-AT
variable VALUE-LEN

: VALUE$ ( -- str ) VALUE-AT @ VALUE-LEN @ >str ;

\ The key predicate KEY appends to KEY-OUT, emptied first.
: KEY$ ( ^ODATA:entity-type [ ^ODATA:property -- str ] -- str )
   KEY-OUT @ {: v:^ :}
   v 0 VEC:RESIZE
   v ODATA:KEY
   v VEC:BYTES ;

\ The $expand value EXPAND appends to KEY-OUT, emptied first.
: EXPAND$ ( ^ODATA:metadata str -- str ) {: m:^ paths:str :}
   KEY-OUT @ {: v:^ :}
   v 0 VEC:RESIZE
   m paths v ODATA:EXPAND
   v VEC:BYTES ;

\ A path of n `_A` segments EXPANDs without a rejection: each level but the
\ last writes `_A($select=_A;$expand=` and `)`, 23 bytes, the last `_A`.
: EXPAND-DEEP ( ^ARENA:arena ^ODATA:metadata n -- )
   {: a:^ m:^ n:n :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: p:^ :}
   s" _A" p VEC:APPEND
   n 1 ?do s" /_A" p VEC:APPEND loop
   m p VEC:BYTES EXPAND$ STR:LEN
   n 1- 23 * 2 + T= ;

: TEST-EXPAND ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW KEY-OUT !
   a s" test/fixtures/odata/v2.xml" MODEL {: m2:^ :}
   a s" test/fixtures/odata/v4.xml" MODEL {: m4:^ :}
   m2 s" to_Items/to_Notes,to_Items" EXPAND$ s" to_Items/to_Notes,to_Items" T$=
   m4 s" _A,_A/_B" EXPAND$ s" _A($expand=_B)" T$=
   m4 s" _A/_X,_AB/_X,_A" EXPAND$
   s" _A($expand=_X),_AB($select=_X;$expand=_X)" T$=
   m4 s" _P/_PI/_PIE" EXPAND$
   s" _P($select=_PI;$expand=_PI($select=_PIE;$expand=_PIE))" T$=
   m4 s" _Item/_ItemPartner,_Partner,_Item/_ItemPartner" EXPAND$
   s" _Item($select=_ItemPartner;$expand=_ItemPartner),_Partner" T$=
   m4 s" _A/_B/_C,_A/_D,_A/_B" EXPAND$
   s" _A($select=_B,_D;$expand=_B($expand=_C),_D)" T$=
   KEY-OUT @ {: v:^ :}
   v 0 VEC:RESIZE  s" $expand=" v VEC:APPEND
   m4 s" _A,_B" v ODATA:EXPAND
   v VEC:BYTES s" $expand=_A,_B" T$=
   a m4 3000 EXPAND-DEEP
   a ARENA:RELEASE ;

\ The paths FILTER-PATHS gives for the filter, each followed by `;`.
: PATHS$ ( str ^VEC:vector<u8> -- str ) {: f:str v:^ :}
   v 0 VEC:RESIZE
   f [: v VEC:APPEND s" ;" v VEC:APPEND ;] ODATA:FILTER-PATHS
   v VEC:BYTES ;

: GIVES ( ^VEC:vector<u8> str str -- ) {: v:^ f:str want:str :}
   f v PATHS$ want T$= ;

: FILTER-REJECTS ( ^VEC:vector<u8> str str -- ) {: v:^ f:str want:str :}
   [: f v PATHS$ drop ;] ODATA:E-FILTER TTHROWSQ
   ODATA:E-FILTER REASON:TEXT$ want T$=
   REASON:RELEASE ;

: SAP-FILTERS ( ^VEC:vector<u8> -- ) {: v:^ :}
   v s" P_CapEvalBucketType eq 'D'" s" P_CapEvalBucketType;" GIVES
   v s" Plant eq '2710' and substringof('P_X', WorkCenter)"
   s" Plant;WorkCenter;" GIVES
   v s" contains(Name,'and Plant eq') or Price gt 5" s" Name;Price;" GIVES
   v s" Date ge datetime'2026-12-01T00:00:00'" s" Date;" GIVES
   v s" to_Item/Material eq 'A''B'" s" to_Item/Material;" GIVES
   v s" not (IsDeleted eq true)" s" IsDeleted;" GIVES
   v s" -Capacity gt 0" s" Capacity;" GIVES
   v s" -(Capacity) gt 0" s" Capacity;" GIVES ;

: LAMBDA-FILTERS ( ^VEC:vector<u8> -- ) {: v:^ :}
   v s" Items/any(d:d/Qty gt 5 and d/to_P/any(p:p/Id eq 1))"
   s" Items;Items/Qty;Items/to_P;Items/to_P/Id;" GIVES
   v s" Tags/any(t:t eq 'x')" s" Tags;Tags;" GIVES
   v s" Ns.Derived/any(d:d/Qty gt 5)" s" Ns.Derived/Qty;" GIVES
   v s" Ns.Derived/any(d:d/any(e:e/Qty gt 1))" s" Ns.Derived/Qty;" GIVES
   v s" Ns.Derived/any(d:d eq 1)" s" " GIVES
   v s" A/any(a:a/B/any(b:b/C/any(c:a/X eq c/Y)))"
   s" A;A/B;A/B/C;A/X;A/B/C/Y;" GIVES
   v s" $it/Name eq 'a'" s" Name;" GIVES ;

: LITERAL-FILTERS ( ^VEC:vector<u8> -- ) {: v:^ :}
   v s" cast(Price, Edm.Int32) gt 5" s" Price;" GIVES
   v s" Color eq Ns.Color'Red'" s" Color;" GIVES
   v s" Id eq abcdef01-89ab-cdef-0123-456789abcdef" s" Id;" GIVES
   v s" Date ge 2026-12-01T00:00:00Z" s" Date;" GIVES
   v s" Price gt -5.5M" s" Price;" GIVES
   v s" Name in ('a','b')" s" Name;" GIVES
   v s" Ns.Derived/Prop eq 5" s" Ns.Derived/Prop;" GIVES
   v s" Items/Ns.F() eq 1" s" Items;" GIVES
   v s" X eq -INF" s" X;" GIVES
   v s" Items/$count gt 2" s" Items;" GIVES ;

: REJECTED-FILTERS ( ^VEC:vector<u8> -- ) {: v:^ :}
   v s" Name eq 'a"
   s" 1:9: expected the string to end with `'`, found the end of the filter; close the string with `'`, writing a quote in it as `''`"
   FILTER-REJECTS
   v s" (Name eq 'a'"
   s" 1:13: expected `)` to close each `(`, found the end of the filter; add the missing `)`"
   FILTER-REJECTS
   v s" Name = 'a'"
   s" 1:6: expected a name, a literal, `(`, `)` or `,`, found `=`; write the filter in OData's $filter syntax"
   FILTER-REJECTS
   v s" $root/X eq 1"
   s" 1:1: expected a property path, found `$root`; name the property from the set the filter reads"
   FILTER-REJECTS
   v s" @p eq 5"
   s" 1:1: expected a path or a literal, found the parameter alias `@p`; write the alias's value in its place"
   FILTER-REJECTS
   v s" @Core.Description eq 'x'"
   s" 1:1: expected a name, a literal, `(`, `)` or `,`, found `@`; write the filter in OData's $filter syntax"
   FILTER-REJECTS
   v s" a eq 1)"
   s" 1:7: expected `)` only after its `(`, found `)` with no `(` open; remove the `)` or add its `(`"
   FILTER-REJECTS ;

: TEST-FILTER ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v SAP-FILTERS v LAMBDA-FILTERS v LITERAL-FILTERS v REJECTED-FILTERS
   v VEC:DELETE ;

\ The key predicate of the set's type when its one key's value is VALUE.
: PREDICATE$ ( ^ODATA:metadata str str -- str )
   str> VALUE-LEN ! VALUE-AT ! SET-TYPE [: drop VALUE$ ;] KEY$ ;

: WRITES ( ^ODATA:metadata str str str -- )
   {: m:^ set:str v:str want:str :}
   m set v PREDICATE$ want T$= ;

: REJECTS-KEY ( ^ODATA:metadata str str str -- )
   {: m:^ set:str s:str want:str :}
   [: m set s PREDICATE$ drop ;] ODATA:E-KEY TTHROWSQ
   ODATA:E-KEY REASON:TEXT$ want T$=
   REASON:RELEASE ;

: V2-FORMS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Boolean" s" yes"
   s" expected a `Edm.Boolean` value for key property `K`, found `yes`; give `K` `true` or `false`"
   REJECTS-KEY
   m s" Byte" s" 256"
   s" expected a `Edm.Byte` value for key property `K`, found `256`; give `K` an integer from 0 to 255, such as `42`"
   REJECTS-KEY
   m s" Byte" s" 42" s" (42)" WRITES
   m s" SByte" s" 128"
   s" expected a `Edm.SByte` value for key property `K`, found `128`; give `K` an integer from -128 to 127, such as `42`"
   REJECTS-KEY
   m s" SByte" s" 42" s" (42)" WRITES
   m s" Int16" s" 32768"
   s" expected a `Edm.Int16` value for key property `K`, found `32768`; give `K` an integer from -32768 to 32767, such as `42`"
   REJECTS-KEY
   m s" Int16" s" 42" s" (42)" WRITES
   m s" Int32" s" 42" s" (42)" WRITES
   m s" Int64" s" 9223372036854775808"
   s" expected a `Edm.Int64` value for key property `K`, found `9223372036854775808`; give `K` an integer from -9223372036854775808 to 9223372036854775807, such as `42`"
   REJECTS-KEY
   m s" Int64" s" 42" s" (42L)" WRITES
   m s" Decimal" s" 1e3"
   s" expected a `Edm.Decimal` value for key property `K`, found `1e3`; give `K` a number with an optional sign and fraction, such as `-1.50`"
   REJECTS-KEY
   m s" Decimal" s" -1.50" s" (-1.50M)" WRITES
   m s" Double" s" .5"
   s" expected a `Edm.Double` value for key property `K`, found `.5`; give `K` a number with an optional sign, fraction and exponent, such as `1.5e3`"
   REJECTS-KEY
   m s" Single" s" 1.5x"
   s" expected a `Edm.Single` value for key property `K`, found `1.5x`; give `K` a number with an optional sign, fraction and exponent, such as `1.5e3`"
   REJECTS-KEY
   m s" Single" s" 1.5e3" s" (1.5e3f)" WRITES
   m s" DateTimeOffset" s" 2024-03-05T10:30:00+01:00"
   s" expected a `Edm.DateTimeOffset` value for key property `K`, found `2024-03-05T10:30:00+01:00`; give `K` an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z`, such as `2026-12-01T00:00:00Z`"
   REJECTS-KEY
   m s" DateTimeOffset" s" 2026-12-01T00:00:00Z"
   s" (datetimeoffset'2026-12-01T00%3A00%3A00Z')" WRITES
   m s" Binary" s" AQL_"
   s" expected a `Edm.Binary` value for key property `K`, found `AQL_`; give `K` standard base64 with its `=` padding, such as `AQL/`"
   REJECTS-KEY ;

: V2-KEYS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Boolean" s" true" s" (true)" WRITES
   m s" Byte" s" 255" s" (255)" WRITES
   m s" SByte" s" -128" s" (-128)" WRITES
   m s" Int16" s" 32767" s" (32767)" WRITES
   m s" Int64" s" 123" s" (123L)" WRITES
   m s" Decimal" s" 1.5" s" (1.5M)" WRITES
   m s" Double" s" 1.5e3" s" (1.5e3d)" WRITES
   m s" Single" s" 1.5" s" (1.5f)" WRITES
   m s" Guid" s" 0050568d-393c-1ed4-9d97-e2a6e1c5e8a1"
   s" (guid'0050568d-393c-1ed4-9d97-e2a6e1c5e8a1')" WRITES
   m s" DateTime" s" 2024-03-05T10:30:00.123Z"
   s" (datetime'2024-03-05T10%3A30%3A00.123')" WRITES
   m s" DateTimeOffset" s" 2024-03-05T10:30:00Z"
   s" (datetimeoffset'2024-03-05T10%3A30%3A00Z')" WRITES
   m s" Time" s" 10:30:00" s" (time'PT10H30M00S')" WRITES
   m s" Time" s" 10:30" s" (time'PT10H30M00S')" WRITES
   m s" Time" s" 10:30:00.5" s" (time'PT10H30M00.5S')" WRITES
   m s" Binary" s" AQL/" s" (X'0102FF')" WRITES
   m s" Int32" s" 4.2"
   s" expected a `Edm.Int32` value for key property `K`, found `4.2`; give `K` an integer from -2147483648 to 2147483647, such as `42`"
   REJECTS-KEY
   m s" Int32" s\" 4\xE2\x80\xAE2"
   s" expected a `Edm.Int32` value for key property `K`, found `4U+202E2`; give `K` an integer from -2147483648 to 2147483647, such as `42`"
   REJECTS-KEY
   m s" Guid" s" 0050568d393c1ed49d97e2a6e1c5e8a1"
   s" expected a `Edm.Guid` value for key property `K`, found `0050568d393c1ed49d97e2a6e1c5e8a1`; give `K` a GUID, 8-4-4-4-12 hex digits joined by `-`, such as `0050568d-393c-1ed4-9d97-e2a6e1c5e8a1`"
   REJECTS-KEY
   m s" DateTime" s" /Date(1709634600000)/"
   s" expected a `Edm.DateTime` value for key property `K`, found `/Date(1709634600000)/`; give `K` an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z`, such as `2026-12-01T00:00:00Z`"
   REJECTS-KEY
   m s" DateTime" s" 2026-12-01T00:00:00"
   s" expected a `Edm.DateTime` value for key property `K`, found `2026-12-01T00:00:00`; give `K` an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z`, such as `2026-12-01T00:00:00Z`"
   REJECTS-KEY
   m s" DateTime" s" 2026-12-01T00:00:00Z"
   s" (datetime'2026-12-01T00%3A00%3A00')" WRITES
   m s" Time" s" PT10H30M00S"
   s" expected a `Edm.Time` value for key property `K`, found `PT10H30M00S`; give `K` a time of day `hh:mm[:ss[.fff]]`, such as `10:30:00`"
   REJECTS-KEY
   m V2-FORMS ;

: V4-FORMS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" DateTimeOffset" s" 2024-03-05T10:30:00"
   s" expected a `Edm.DateTimeOffset` value for key property `K`, found `2024-03-05T10:30:00`; give `K` an ISO 8601 timestamp `yyyy-mm-ddThh:mm:ss[.fff]` ending in `Z` or an offset `+hh:mm` or `-hh:mm`, such as `2026-12-01T00:00:00+01:00`"
   REJECTS-KEY
   m s" DateTimeOffset" s" 2026-12-01T00:00:00+01:00"
   s" (2026-12-01T00%3A00%3A00%2B01%3A00)" WRITES
   m s" Date" s" 2024-3-5"
   s" expected a `Edm.Date` value for key property `K`, found `2024-3-5`; give `K` an ISO 8601 date `yyyy-mm-dd`, such as `2026-12-01`"
   REJECTS-KEY
   m s" Date" s" 2026-12-01" s" (2026-12-01)" WRITES
   m s" TimeOfDay" s" 10h30"
   s" expected a `Edm.TimeOfDay` value for key property `K`, found `10h30`; give `K` a time of day `hh:mm[:ss[.fff]]`, such as `10:30:00`"
   REJECTS-KEY
   m s" TimeOfDay" s" 10:30:00" s" (10%3A30%3A00)" WRITES
   m s" Duration" s" PT"
   s" expected a `Edm.Duration` value for key property `K`, found `PT`; give `K` an ISO 8601 duration `[-]P[nD][T[nH][nM][n[.f]S]]` with one part at least, such as `P1DT2H`"
   REJECTS-KEY
   m s" Binary" s" AQL/"
   s" expected a `Edm.Binary` value for key property `K`, found `AQL/`; give `K` base64url, its `=` padding optional, such as `AQL_`"
   REJECTS-KEY
   m s" Binary" s" AQL_" s" (binary'AQL_')" WRITES ;

: V4-KEYS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Boolean" s" false" s" (false)" WRITES
   m s" Byte" s" 0" s" (0)" WRITES
   m s" SByte" s" 127" s" (127)" WRITES
   m s" Int16" s" -32768" s" (-32768)" WRITES
   m s" Int32" s" -2147483648" s" (-2147483648)" WRITES
   m s" Int64" s" 123" s" (123)" WRITES
   m s" Decimal" s" -1.50" s" (-1.50)" WRITES
   m s" Double" s" 2.5E-3" s" (2.5E-3)" WRITES
   m s" Single" s" 1.5" s" (1.5)" WRITES
   m s" Guid" s" 0050568d-393c-1ed4-9d97-e2a6e1c5e8a1"
   s" (0050568d-393c-1ed4-9d97-e2a6e1c5e8a1)" WRITES
   m s" DateTimeOffset" s" 2024-03-05T10:30:00+01:00"
   s" (2024-03-05T10%3A30%3A00%2B01%3A00)" WRITES
   m s" Date" s" 2024-03-05" s" (2024-03-05)" WRITES
   m s" TimeOfDay" s" 10:30:00.5" s" (10%3A30%3A00.5)" WRITES
   m s" Duration" s" P1DT2H" s" (duration'P1DT2H')" WRITES
   m s" Binary" s" AQI=" s" (binary'AQI%3D')" WRITES
   m s" ByColor" s" Red" s" (keys.Color'Red')" WRITES
   m s" ByAccess" s" Read,Write" s" (keys.Access'Read%2CWrite')" WRITES
   m s" ByColor" s" Green"
   s" expected a `keys.Color` value for key property `K`, found `Green`; give `K` a member name of that type, such as `Blue`"
   REJECTS-KEY
   m s" ByColor" s" Red,Blue"
   s" expected a `keys.Color` value for key property `K`, found `Red,Blue`; give `K` a member name of that type, such as `Blue`"
   REJECTS-KEY
   m s" ByColor" s" Blue" s" (keys.Color'Blue')" WRITES
   m s" ByAccess" s" Read,Exec"
   s" expected a `keys.Access` value for key property `K`, found `Read,Exec`; give `K` one or more member names of that type joined by `,`, such as `Write`"
   REJECTS-KEY
   m s" ByAccess" s" Write" s" (keys.Access'Write')" WRITES
   m s" ByOutside" s" Red"
   s" expected `K` to have a type the document declares, found `C.Color`; give METADATA a document that declares `C.Color`"
   REJECTS-KEY
   m s" Guid" s" {0050568d-393c-1ed4-9d97-e2a6e1c5e8a1}"
   s" expected a `Edm.Guid` value for key property `K`, found `{0050568d-393c-1ed4-9d97-e2a6e1c...`; give `K` a GUID, 8-4-4-4-12 hex digits joined by `-`, such as `0050568d-393c-1ed4-9d97-e2a6e1c5e8a1`"
   REJECTS-KEY
   m s" ByCode" s" 1000000"
   s" expected a `keys.Code` value for key property `K`, found `1000000`; give `K` text of at most 6 characters"
   REJECTS-KEY
   m s" ByCode" s" 100000" s" ('100000')" WRITES
   m V4-FORMS ;

\ Short's K has MaxLength 6, counted in characters: six of two bytes fit.
: SHORT-KEYS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Short" s" 1000000"
   s" expected a `Edm.String` value for key property `K`, found `1000000`; give `K` text of at most 6 characters"
   REJECTS-KEY
   m s" Short" s" 100000" s" ('100000')" WRITES
   m s" Short" s\" \xC3\xA4\xC3\xB6\xC3\xBC\xC3\x84\xC3\x96\xC3\x9C"
   s" ('%C3%A4%C3%B6%C3%BC%C3%84%C3%96%C3%9C')" WRITES ;

: ORDER-VALUE ( ^ODATA:property -- str )
   ODATA:PROPERTY-NAME$ s" Year" STR:= if s" 2024" else s" it's a/b" then ;

: MULTI-KEY ( ^ODATA:metadata -- )
   s" Orders" SET-TYPE {: t:^ :}
   KEY-OUT @ {: v:^ :}
   v 0 VEC:RESIZE  s" Orders" v VEC:APPEND
   t [: ORDER-VALUE ;] v ODATA:KEY
   [: t [: drop s" x" ;] v ODATA:KEY ;] ODATA:E-KEY TTHROWSQ
   REASON:RELEASE
   v VEC:BYTES
   s" Orders(Year=2024,OrderID='it%27%27s%20a%2Fb')" T$= ;

\ The string-key property: KEY's predicate for drawn values, read back by
\ the test, gives each key property its own value, the parts in key order.
500 constant STRING-KEY-CASES
TYPED-VARIABLE STRING-KEY-RUN PROP:config
3 TYPED-BUFFER KEY-MODELS ^ODATA:metadata  \ keys-v2, keys-v4, PARTS-V4$
TYPED-VARIABLE DRAWN ^VEC:vector<u8>      \ the values, one after another
3 TYPED-BUFFER PART-END n                 \ the index past each value
TYPED-VARIABLE DECODED ^VEC:vector<u8>
variable AT                               \ the predicate's next byte
TYPED-VARIABLE SOUND bool
variable PARTS

\ Three's key order, C, A, B, is not its property order.
: PARTS-V4$ ( -- str )
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"Two\"><Key><PropertyRef Name=\"A\"/><PropertyRef Name=\"B\"/></Key><Property Name=\"A\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"B\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityType Name=\"Three\"><Key><PropertyRef Name=\"C\"/><PropertyRef Name=\"A\"/><PropertyRef Name=\"B\"/></Key><Property Name=\"A\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"B\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"C\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\"><EntitySet Name=\"Two\" EntityType=\"N.Two\"/><EntitySet Name=\"Three\" EntityType=\"N.Three\"/></EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

\ The model and the name of the set the property draws as N.
: STRING-SET ( n -- ^ODATA:metadata str )
   {: i:n :}
   i 2 < if i KEY-MODELS @ s" String" exit then
   i 2 = if 1 KEY-MODELS @ s" BySku" exit then
   2 KEY-MODELS @  i 3 = if s" Two" else s" Three" then ;

: KEY-COUNT ( ^ODATA:entity-type -- n )
   0 PARTS !  [: drop 1 PARTS +! ;] ODATA:EACH-KEY  PARTS @ ;

\ The value of property K or A is value 0, of B 1, of C 2.
: PART-OF ( ^ODATA:property -- n )
   ODATA:PROPERTY-NAME$ STR:DATA c@ {: c:n :}
   c [char] K = if 0 else c [char] A - then ;

: PART$ ( n -- str )
   {: i:n :}
   i 0= if 0 else i 1- PART-END @ then {: from:n :}
   DRAWN @ VEC:BYTES STR:DATA from +
   i PART-END @ from - >str ;

: BYTE+ ( n -- ) >U8 DRAWN @ VEC:PUSH c! ;

\ Scalar U as UTF-8 of LEN bytes, 2 to 4.
: UTF8+ ( n n -- )
   {: u:n len:n :}
   len 2 = if $C0 else len 3 = if $E0 else $F0 then then
   u len 1- 6 * rshift or BYTE+
   len 1- 0 ?do
      u len 2 - i - 6 * rshift $3F and $80 or BYTE+
   loop ;

: PLAIN$ ( -- str ) s" aZ09-._~" ;
: ODD$ ( -- str ) s" '/%&#+ " ;   \ ends in a space

\ One byte or scalar of a value: a plain byte, one OData or a URL treats
\ apart, UTF-8 of 2, 3 or 4 bytes, or any byte.
: DRAW-BYTE ( -- )
   12 PROP:RND% {: k:n :}
   k 0= if PLAIN$ STR:DATA 8 PROP:RND% + c@ BYTE+ exit then
   k 8 < if ODD$ STR:DATA k 1- + c@ BYTE+ exit then
   k 8 = if $780 PROP:RND% $80 + 2 UTF8+ exit then
   k 9 = if $D000 PROP:RND% $800 + 3 UTF8+ exit then
   k 10 = if $100000 PROP:RND% $10000 + 4 UTF8+ exit then
   256 PROP:RND% BYTE+ ;

: DRAW-VALUE ( -- ) begin 8 PROP:MORE? while DRAW-BYTE repeat ;

: SOUND-AND ( bool -- ) SOUND @ and SOUND ! ;

: BYTE@ ( str n -- n )
   {: s:str j:n :}
   j s STR:LEN < if s STR:DATA j + c@ else -1 then ;

\ The predicate's byte at AT, -1 past its end; AT moves past it.
: BYTE-AT ( str -- n ) AT @ BYTE@  1 AT +! ;

: EXPECT ( str n -- ) {: s:str c:n :} s BYTE-AT c = SOUND-AND ;

: UNRESERVED? ( n -- bool )
   {: c:n :}
   c STR:ALNUM?  c [char] - = or  c [char] . = or
   c [char] _ = or  c [char] ~ = or ;

: UPPER-HEX? ( n -- bool )
   {: c:n :}
   c STR:DIGIT?  c [char] A >=  c [char] F <= and  or ;

: NIBBLE ( str -- n )
   BYTE-AT {: c:n :}
   c UPPER-HEX? dup SOUND-AND
   if c STR:HEX-DIGIT-VALUE else 0 then ;

\ The byte after a `%`: two upper-case hex digits, of a byte that is not
\ unreserved (RFC 3986 2.1 and 2.3), so a value has one spelling.
: ESCAPED-BYTE ( str -- n )
   {: s:str :}
   s NIBBLE 4 lshift  s NIBBLE or {: b:n :}
   b UNRESERVED? 0= SOUND-AND  b ;

\ DECODED becomes the bytes from AT to the raw byte STOP, read past.
: DECODE ( str n -- )
   {: s:str stop:n :}
   DECODED @ 0 VEC:RESIZE
   begin s BYTE-AT dup stop <>  over 0 >= and while
      dup [char] % = if
         drop s ESCAPED-BYTE
      else
         dup UNRESERVED? SOUND-AND
      then >U8 DECODED @ VEC:PUSH c!
   repeat 0 >= SOUND-AND ;

\ SOUND stays only when D is V with each `'` written twice.
: DOUBLED ( str str -- )
   {: d:str v:str :}
   0 v STR:LEN 0 ?do
      v STR:DATA i + c@ {: b:n :}
      d over BYTE@ b = SOUND-AND 1+
      b [char] ' = if d over BYTE@ b = SOUND-AND 1+ then
   loop d STR:LEN = SOUND-AND ;

\ One part: its name and `=` when the key has more, then its value quoted.
\ Past the first part AT is beyond the `(`.
: READ-PART ( ^ODATA:property str n -- )
   {: p:^ s:str parts:n :}
   AT @ 1 > if s [char] , EXPECT then
   parts 1 > if
      s [char] = DECODE
      DECODED @ VEC:BYTES p ODATA:PROPERTY-NAME$ STR:= SOUND-AND
   then
   s [char] ' EXPECT  s [char] ' DECODE
   DECODED @ VEC:BYTES p PART-OF PART$ DOUBLED ;

\ Whether the predicate reads back as the drawn values, in key order.
: READS-BACK? ( ^ODATA:entity-type str n -- bool )
   {: t:^ s:str parts:n :}
   0 AT !  true SOUND !
   s [char] ( EXPECT
   t [: s parts READ-PART ;] ODATA:EACH-KEY
   s [char] ) EXPECT
   AT @ s STR:LEN = SOUND-AND  SOUND @ ;

: NOTE-VALUES ( n str n -- )
   {: which:n set:str parts:n :}
   s" set " which PROP:NOTE-N  set PROP:NOTE  s" ; values" PROP:NOTE
   parts 0 ?do s"  `" PROP:NOTE  i PART$ PROP:NOTE  s" `" PROP:NOTE loop ;

: STRING-KEY-OK? ( -- bool )
   5 PROP:RND% {: which:n :}
   which STRING-SET {: m:^ set:str :}
   m set SET-TYPE {: t:^ :}
   t KEY-COUNT {: parts:n :}
   DRAWN @ 0 VEC:RESIZE
   parts 0 ?do DRAW-VALUE  DRAWN @ VEC:COUNT i PART-END ! loop
   which set parts NOTE-VALUES
   t [: PART-OF PART$ ;] KEY$ {: got:str :}
   s" ; KEY wrote " PROP:NOTE  got PROP:NOTE
   t got parts READS-BACK? ;

: STRING-KEYS ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW DRAWN !
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW DECODED !
   a PARTS-V4$ MODEL-OF 2 KEY-MODELS !
   STRING-KEY-CASES STRING-KEY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED STRING-KEY-RUN PROP-CONFIG:SEED !
   s" string keys read back" T-LABEL
   STRING-KEY-RUN [: STRING-KEY-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

: TEST-KEYS ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW KEY-OUT !
   a s" test/fixtures/odata/keys-v2.xml" MODEL dup 0 KEY-MODELS ! dup V2-KEYS
   SHORT-KEYS
   a s" test/fixtures/odata/keys-v4.xml" MODEL dup 1 KEY-MODELS ! dup V4-KEYS
   SHORT-KEYS
   a s" test/fixtures/odata/v2.xml" MODEL MULTI-KEY
   a STRING-KEYS
   KEY-OUT @ VEC:DELETE
   a ARENA:RELEASE ;

\ shared-names.xml: B and A both declare Stamp, B as Edm.String and A as
\ Edm.DateTime; BB derives from B, AA from A, and C declares no Stamp.
: SHARED$ ( -- str ) s\" {\"d\":{\"Id\":\"1\",\"Stamp\":\"/Date(0)/\"}}" ;
: SENT$ ( -- str ) s\" {\"Id\":\"1\",\"Stamp\":\"/Date(0)/\"}" ;

: TEST-SHARED-NAMES ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/shared-names.xml" MODEL {: m:^ :}
   m s" AAs" SHARED$ COPY-AS
   s\" {\"Id\":\"1\",\"Stamp\":\"1970-01-01T00:00:00Z\"}" T$=
   m s" BBs" SHARED$ COPY-AS SENT$ T$=
   m s" Cs" SHARED$ COPY-AS SENT$ T$=
   0 DESC-LEN !
   m s" Stamp" SHOW-LOOKUP
   DESC$ S\" Stamp none\n" T$=
   a ARENA:RELEASE ;

\ The record of AAs whose Stamp is /Date(MS)/, written plain.
: STAMPED ( ^ODATA:metadata ^VEC:vector<u8> str -- str )
   {: m:^ v:^ ms:str :}
   v 0 VEC:RESIZE
   s\" {\"d\":{\"Id\":\"1\",\"Stamp\":\"/Date(" v VEC:APPEND
   ms v VEC:APPEND  s\" )/\"}}" v VEC:APPEND
   m s" AAs" v VEC:BYTES COPY-AS ;

: STAMP-READS ( ^ODATA:metadata ^VEC:vector<u8> str str -- )
   {: m:^ v:^ ms:str iso:str :}
   m v ms STAMPED {: got:str :}
   v 0 VEC:RESIZE
   s\" {\"Id\":\"1\",\"Stamp\":\"" v VEC:APPEND
   iso v VEC:APPEND  s\" \"}" v VEC:APPEND
   got v VEC:BYTES T$= ;

\ Julian 0100-02-29 is epoch day -682946.
: TEST-REFORM-CALENDAR ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/shared-names.xml" MODEL {: m:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   m v s" -12219379200000" s" 1582-10-04T00:00:00Z" STAMP-READS
   m v s" -12219292800000" s" 1582-10-15T00:00:00Z" STAMP-READS
   m v s" -59006534400000" s" 0100-02-29T00:00:00Z" STAMP-READS
   m v s" -62167392000000" s" 0000-01-01T00:00:00Z" STAMP-READS
   [: m v s" -62167392000001" STAMPED drop ;]
   ODATA:E-RESPONSE TTHROWSQ
   s\" 1:24: expected /Date(ms)/ or null for member `Stamp` of type Edm.DateTime, found `\"/Date(-62167392000001)/\"`; write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999, or null"
   SAID
   v VEC:DELETE
   a ARENA:RELEASE ;

: DATE-TIME-READS ( str n -- )
   {: text:str want:n :}
   text ODATA:DATE-TIME>MS MATCH option
      none OF false T-ASSERT ENDOF
      some OF want T= ENDOF
   ;MATCH ;

: DATE-TIME-NONE ( str -- )
   ODATA:DATE-TIME>MS MATCH option
      none OF true T-ASSERT ENDOF
      some OF drop false T-ASSERT ENDOF
   ;MATCH ;

\ N written as the text WANT, which reads back as N.
: DATE-TIME-WRITES ( n str -- )
   {: n:n want:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   n v ODATA:MS>DATE-TIME
   v VEC:BYTES want T$=
   v VEC:BYTES n DATE-TIME-READS
   v VEC:DELETE ;

\ 1796774400000 is 2026-12-09T00:00:00Z; 253402300799999 the last
\ millisecond of 9999, -62167392000000 the first of Julian 0000.
: TEST-DATE-TIME ( -- )
   0 s" /Date(0)/" DATE-TIME-WRITES
   -1 s" /Date(-1)/" DATE-TIME-WRITES
   -62167392000000 s" /Date(-62167392000000)/" DATE-TIME-WRITES
   253402300799999 s" /Date(253402300799999)/" DATE-TIME-WRITES
   1796774400123 s" /Date(1796774400123)/" DATE-TIME-WRITES
   s" /Date(1796774400000+0060)/" 1796770800000 DATE-TIME-READS
   s" /Date(1796774400000-0090)/" 1796779800000 DATE-TIME-READS
   s" /Date(0000000000000000001)/" 1 DATE-TIME-READS
   s" /Date(253402300800000)/" DATE-TIME-NONE
   s" /Date(-62167392000001)/" DATE-TIME-NONE
   s" /Date(9223372036854775808)/" DATE-TIME-NONE
   s" /Date(12a)/" DATE-TIME-NONE
   s" /Date()/" DATE-TIME-NONE
   s" Date(0)/" DATE-TIME-NONE
   s" 2026-12-09T00:00:00Z" DATE-TIME-NONE ;

: CLOCKED-V2$ ( -- str )
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityType Name=\"T\"><Key><PropertyRef Name=\"Id\"/></Key><Property Name=\"Id\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"At\" Type=\"Edm.Time\"/></EntityType>\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\"><EntitySet Name=\"Ts\" EntityType=\"N.T\"/></EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

\ The record of Ts whose At is the JSON text AT, written plain.
: TIMED-RECORD ( ^ODATA:metadata ^VEC:vector<u8> str -- str )
   {: m:^ v:^ at:str :}
   v 0 VEC:RESIZE
   s\" {\"d\":{\"Id\":\"1\",\"At\":" v VEC:APPEND
   at v VEC:APPEND  s" }}" v VEC:APPEND
   m s" Ts" v VEC:BYTES COPY-AS ;

: TIME-READS ( ^ODATA:metadata ^VEC:vector<u8> str str -- )
   {: m:^ v:^ at:str want:str :}
   m v at TIMED-RECORD {: got:str :}
   v 0 VEC:RESIZE
   s\" {\"Id\":\"1\",\"At\":" v VEC:APPEND
   want v VEC:APPEND  s" }" v VEC:APPEND
   got v VEC:BYTES T$= ;

: TIME-REJECTS ( ^ODATA:metadata ^VEC:vector<u8> str -- )
   {: m:^ v:^ at:str :}
   [: m v at TIMED-RECORD drop ;] ODATA:E-RESPONSE TTHROWSQ
   REASON:RELEASE ;

: TEST-TIME-OF-DAY ( -- )
   ARENA:NEW {: a:^ :}
   a CLOCKED-V2$ MODEL-OF {: m:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   m v s\" \"PT10H29M27S\"" s\" \"10:29:27\"" TIME-READS
   m v s\" \"PT0S\"" s\" \"00:00:00\"" TIME-READS
   m v s\" \"PT9H5M\"" s\" \"09:05:00\"" TIME-READS
   m v s\" \"PT10H29M27.5S\"" s\" \"10:29:27.5\"" TIME-READS
   m v s\" \"PT24H00M00S\"" s\" \"24:00:00\"" TIME-READS
   m v s\" \"PT24H0M0.00S\"" s\" \"24:00:00.00\"" TIME-READS
   m v s\" \"PT0 H  M  S\"" s" null" TIME-READS
   m v s\" \"PT H M S\"" s" null" TIME-READS
   m v s" null" s" null" TIME-READS
   m v s\" \"PT24H0M1S\"" TIME-REJECTS
   m v s\" \"PT24H0M0.5S\"" TIME-REJECTS
   m v s\" \"PT1 H  M  S\"" TIME-REJECTS
   m v s\" \"PT0 H  M\"" TIME-REJECTS
   m v s\" \"PTHMS\"" TIME-REJECTS
   m v s\" \"P1DT1H\"" TIME-REJECTS
   m v s\" \"-PT1H\"" TIME-REJECTS
   m v s\" \"PT\"" TIME-REJECTS
   m v s\" \"10:29:27\"" TIME-REJECTS
   m v s" 5" TIME-REJECTS
   m v s" {}" TIME-REJECTS
   [: m v s\" \"PT25H\"" TIMED-RECORD drop ;] ODATA:E-RESPONSE TTHROWSQ
   s\" 1:21: expected PThhHmmMssS or null for member `At` of type Edm.Time, found `\"PT25H\"`; write the value as a duration of 24 hours at most, such as PT10H29M27S, or null"
   SAID
   v VEC:DELETE
   a ARENA:RELEASE ;

: KEYED-V2$ ( -- str )
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityType Name=\"T\"><Key><PropertyRef Name=\"Name\"/><PropertyRef Name=\"At\"/></Key><Property Name=\"Name\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"At\" Type=\"Edm.DateTime\" Nullable=\"false\"/><Property Name=\"Note\" Type=\"Edm.String\"/></EntityType>\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\"><EntitySet Name=\"Ts\" EntityType=\"N.T\"/></EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

: TIME-KEYED-V2$ ( -- str )
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityType Name=\"T\"><Key><PropertyRef Name=\"At\"/></Key><Property Name=\"At\" Type=\"Edm.Time\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\"><EntitySet Name=\"Ts\" EntityType=\"N.T\"/></EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

: KEYED-V4$ ( -- str )
   s\" <edmx:Edmx Version=\"4.0\" xmlns:edmx=\"http://docs.oasis-open.org/odata/ns/edmx\">\n<edmx:DataServices>\n<Schema Namespace=\"N\" xmlns=\"http://docs.oasis-open.org/odata/ns/edm\">\n<EntityType Name=\"T\"><Key><PropertyRef Name=\"Id\"/><PropertyRef Name=\"Name\"/></Key><Property Name=\"Id\" Type=\"Edm.Int32\" Nullable=\"false\"/><Property Name=\"Name\" Type=\"Edm.String\" Nullable=\"false\"/></EntityType>\n<EntityContainer Name=\"C\"><EntitySet Name=\"Ts\" EntityType=\"N.T\"/></EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

\ The key object COPY-KEY writes for the record BODY of the set Ts.
: KEY-OBJECT$ ( ^ODATA:metadata str -- str )
   {: m:^ body:str :}
   m s" Ts" SET-TYPE {: t:^ :}
   body JSON:PARSE WRITER OUT @ JSON:OPEN t ODATA:COPY-KEY
   JSON:WRITTEN$ ;

: KEY-REJECTS ( ^ODATA:metadata str str -- )
   {: m:^ body:str want:str :}
   [: m body KEY-OBJECT$ drop ;] ODATA:E-RESPONSE TTHROWSQ
   want SAID ;

: MS-RECORD$ ( -- str )
   s\" {\"At\":\"/Date(1709634600123)/\",\"Note\":\"n\",\"Name\":\"x\"}" ;

\ The member of the key object the property names, decoded into TEXT.
: MEMBER-TEXT ( ^ODATA:property JSON:value ^VEC:vector<u8> -- str )
   {: p:^ o text:^ :}
   text 0 VEC:RESIZE
   o p ODATA:PROPERTY-NAME$ JSON:GET text JSON:APPEND-STRING
   text VEC:BYTES ;

: DIRECT-TEXT ( ^ODATA:property -- str )
   ODATA:PROPERTY-NAME$ s" Name" STR:= if s" x" exit then
   s" 2024-03-05T10:30:00.123Z" ;

\ KEY given the key object's values gives what KEY given the texts does.
: KEY-ROUND-TRIP ( ^ODATA:entity-type str -- )
   {: t:^ obj:str :}
   obj JSON:PARSE {: o :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: got:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^ :}
   t [: o text MEMBER-TEXT ;] got ODATA:KEY
   t [: DIRECT-TEXT ;] want ODATA:KEY
   got VEC:BYTES want VEC:BYTES T$=
   want VEC:BYTES
   s" (Name='x',At=datetime'2024-03-05T10%3A30%3A00.123')" T$=
   text VEC:DELETE  got VEC:DELETE  want VEC:DELETE ;

: V2-KEY-OBJECTS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s\" {\"At\":\"/Date(1709634600000)/\",\"Note\":\"n\",\"Name\":\"x\"}"
   KEY-OBJECT$ s\" {\"Name\":\"x\",\"At\":\"2024-03-05T10:30:00Z\"}" T$=
   m MS-RECORD$ KEY-OBJECT$
   s\" {\"Name\":\"x\",\"At\":\"2024-03-05T10:30:00.123Z\"}" T$=
   m s" Ts" SET-TYPE m MS-RECORD$ KEY-OBJECT$ KEY-ROUND-TRIP
   m s\" {\"Name\":\"x\"}"
   s" 1:1: expected the member `At` in the record, found `{`; add the member to the object"
   KEY-REJECTS
   m s\" {\"Name\":\"x\",\"At\":5}"
   s" 1:18: expected /Date(ms)/ for member `At` of type Edm.DateTime, found `5`; write the value as /Date(ms)/, /Date(ms+mmmm)/ or /Date(ms-mmmm)/ in the years 0 to 9999"
   KEY-REJECTS
   m s\" {\"Name\":null,\"At\":\"/Date(0)/\"}"
   s" 1:9: expected a key value for member `Name`, found `null`; write that kind of value here"
   KEY-REJECTS ;

: TEST-COPY-KEY ( -- )
   ARENA:NEW {: a:^ :}
   a KEYED-V2$ MODEL-OF V2-KEY-OBJECTS
   a TIME-KEYED-V2$ MODEL-OF {: tm:^ :}
   tm s\" {\"At\":\"PT10H29M27S\"}" KEY-OBJECT$ s\" {\"At\":\"10:29:27\"}" T$=
   tm s\" {\"At\":\"PT24H\"}" KEY-OBJECT$ s\" {\"At\":\"24:00:00\"}" T$=
   tm s\" {\"At\":\"PT25H\"}"
   s\" 1:7: expected PThhHmmMssS for member `At` of type Edm.Time, found `\"PT25H\"`; write the value as a duration of 24 hours at most, such as PT10H29M27S"
   KEY-REJECTS
   tm s\" {\"At\":\"PT0 H  M  S\"}"
   s\" 1:7: expected PThhHmmMssS for member `At` of type Edm.Time, found `\"PT0 H  M  S\"`; write the value as a duration of 24 hours at most, such as PT10H29M27S"
   KEY-REJECTS
   a KEYED-V4$ MODEL-OF
   s\" {\"Name\":\"x\",\"Id\":42}" KEY-OBJECT$
   s\" {\"Id\":\"42\",\"Name\":\"x\"}" T$=
   a ARENA:RELEASE ;

\ Parties, of Customer's base type Party, is at Orders' FromRole Buyer:
\ Customer's Orders asked from Parties leads to no set.
: TEST-FOREIGN-NAVIGATION ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a V2-BASE-ROLE$ MODEL {: m:^ :}
   m s" Parties" SET-NAMED SET !
   m s" Customers" SET-TYPE [: SHOW-NAVIGATION ;] ODATA:EACH-NAVIGATION
   DESC$ S\"  navigation Orders to-many none\n" T$=
   a ARENA:RELEASE ;

\ Orders is at role Bought of two association sets, but no navigation's
\ FromRole is Bought: the document is read.
: TEST-UNREACHED-PAIR ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/unreached-association-set.xml" MODEL {: m:^ :}
   m s" Customers" SET-TYPE {: t:^ :}
   m s" Prospects" SET-NAMED SET !
   t [: SHOW-NAVIGATION ;] ODATA:EACH-NAVIGATION
   m s" FormerCustomers" SET-NAMED SET !
   t [: SHOW-NAVIGATION ;] ODATA:EACH-NAVIGATION
   DESC$ S\"  navigation Orders to-many Orders\n navigation Orders to-many ArchivedOrders\n" T$=
   a ARENA:RELEASE ;

: SHOW-SOURCE ( ^ODATA:entity-set ^ODATA:navigation -- )
   {: s:^ n:^ :}
   s ODATA:ENTITY-SET-NAME$ ADD s"  " ADD n ODATA:NAVIGATION-NAME$ ADD NL ;

\ Customers' Household and Orders' Buyer lead to Customers; Customers' Orders
\ leads to Orders, and the other navigations to none.
: TEST-SOURCES ( -- )
   0 DESC-LEN !
   ARENA:NEW {: a:^ :}
   a V4$ MODEL {: m:^ :}
   m m s" Customers" SET-NAMED [: SHOW-SOURCE ;] ODATA:EACH-SOURCE
   DESC$ S\" Customers Household\nOrders Buyer\n" T$=
   a ARENA:RELEASE ;

: FOUND-PROPERTY$ ( ^ODATA:entity-type str -- str )
   ODATA:PROPERTY MATCH nullable
      none OF s" none" ENDOF
      some OF ODATA:PROPERTY-NAME$ ENDOF
   ;MATCH ;

: FOUND-NAVIGATION$ ( ^ODATA:entity-type str -- str )
   ODATA:NAVIGATION MATCH nullable
      none OF s" none" ENDOF
      some OF ODATA:NAVIGATION-NAME$ ENDOF
   ;MATCH ;

\ A1's own X and its base A's K are found; A2's sibling X is not.
: TEST-LOOKUPS ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/derived-keys.xml" MODEL {: m:^ :}
   m s" A1s" SET-TYPE {: t:^ :}
   t s" X" FOUND-PROPERTY$ s" X" T$=
   t s" K" FOUND-PROPERTY$ s" K" T$=
   t s" Y" FOUND-PROPERTY$ s" none" T$=
   m s" A2s" SET-TYPE s" X" FOUND-PROPERTY$ s" none" T$=
   a s" test/fixtures/odata/singleton-target.xml" MODEL
   s" Customers" SET-TYPE {: c:^ :}
   c s" Household" FOUND-NAVIGATION$ s" Household" T$=
   c s" Nope" FOUND-NAVIGATION$ s" none" T$=
   c s" Name" FOUND-NAVIGATION$ s" none" T$=
   c s" Household" FOUND-PROPERTY$ s" none" T$=
   a ARENA:RELEASE ;

\ A record whose Referrer, a Party, expands 100000 levels deep is copied as
\ it stands: COPY-ENTITY holds a level in a frame, not on the machine stack.
100000 constant FAR

\ A record whose navigation NAME holds a record FAR levels deep.
: NEST$ ( str -- ^VEC:vector<u8> )
   {: name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   FAR 0 ?do
      s\" {\"" buf VEC:APPEND name buf VEC:APPEND s\" \":" buf VEC:APPEND
   loop
   s" {}" buf VEC:APPEND
   FAR 0 ?do [char] } buf VEC:PUSH c! loop
   buf ;

: TEST-DEEP-RECORD ( -- )
   ARENA:NEW {: a:^ :}
   a V4$ MODEL s" Customers" SET-TYPE {: t:^ :}
   s" Referrer" NEST$ {: buf:^ :}
   buf VEC:BYTES JSON:PARSE
   WRITER OUT @ JSON:OPEN t ODATA:COPY-ENTITY JSON:WRITTEN$
   buf VEC:BYTES T$=
   buf VEC:DELETE
   a ARENA:RELEASE ;

\ WIRE-ENTITY's text for BODY, a plain record of SET's type.
: WIRED$ ( ^ODATA:metadata str str -- str )
   {: m:^ set:str body:str :}
   m set SET-TYPE {: t:^ :}
   body JSON:PARSE WRITER OUT @ JSON:OPEN t ODATA:WIRE-ENTITY JSON:WRITTEN$ ;

: WIRES ( ^ODATA:metadata str str str -- )
   {: m:^ set:str body:str want:str :}
   m set body WIRED$ want T$= ;

: WIRE-REJECTS ( ^ODATA:metadata str str str -- )
   {: m:^ set:str body:str want:str :}
   [: m set body WIRED$ drop ;] ODATA:E-BODY TTHROWSQ
   ODATA:E-BODY REASON:TEXT$ want T$=
   REASON:RELEASE ;

\ WIRE-ENTITY of PLAIN, a record of SET's type, writes WANT, and
\ COPY-ENTITY of that gives PLAIN back, byte for byte.
: ROUND-TRIP ( ^ODATA:metadata str str str -- )
   {: m:^ set:str plain:str want:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: wired:^ :}
   m set plain WIRED$ wired VEC:APPEND
   wired VEC:BYTES want T$=
   m set SET-TYPE {: t:^ :}
   wired VEC:BYTES JSON:PARSE WRITER OUT @ JSON:OPEN t ODATA:COPY-ENTITY
   JSON:WRITTEN$ plain T$=
   wired VEC:DELETE ;

: WIRE-V4$ ( -- str ) s" test/fixtures/odata/wire-v4.xml" ;

\ record.txt is the V2 record written plain; wire-v4-record.json a V4 one,
\ every value in its wire form, so its wire form is itself.
: TEST-WIRE-ROUND-TRIP ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL s" Orders" s" test/fixtures/odata/record.txt" WANT READ
   s\" {\"OrderID\":\"1001\",\"Year\":2023,\"Amount\":\"12.50\",\"Placed\":\"/Date(1699996400000)/\",\"Shipped\":\"/Date(1700003600123)/\"}"
   ROUND-TRIP
   a WIRE-V4$ MODEL {: m:^ :}
   s" test/fixtures/odata/wire-v4-record.json" WANT READ {: r:str :}
   m s" Items" r r ROUND-TRIP
   a ARENA:RELEASE ;

\ Each V2 type's wire form, over keys-v2.xml's set of its name; Byte and
\ SByte numbers read back by COPY-ENTITY.
: V2-WIRES ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Byte" s\" {\"K\":5}" s\" {\"K\":5}" ROUND-TRIP
   m s" SByte" s\" {\"K\":\"-5\"}" s\" {\"K\":-5}" WIRES
   m s" SByte" s\" {\"K\":-128}" s\" {\"K\":-128}" ROUND-TRIP
   m s" Int16" s\" {\"K\":\"12\"}" s\" {\"K\":12}" WIRES
   m s" Int32" s\" {\"K\":-7}" s\" {\"K\":-7}" WIRES
   m s" Int64" s\" {\"K\":9007199254740993}" s\" {\"K\":\"9007199254740993\"}" WIRES
   m s" Decimal" s\" {\"K\":12.5}" s\" {\"K\":\"12.5\"}" WIRES
   m s" Double" s\" {\"K\":1.5e3}" s\" {\"K\":\"1.5e3\"}" WIRES
   m s" Single" s\" {\"K\":\"NaN\"}" s\" {\"K\":\"NaN\"}" WIRES
   m s" Guid" s\" {\"K\":\"0050568d-393c-1ed4-9d97-e2a6e1c5e8a1\"}"
   s\" {\"K\":\"0050568d-393c-1ed4-9d97-e2a6e1c5e8a1\"}" WIRES
   m s" Binary" s\" {\"K\":\"AQL/\"}" s\" {\"K\":\"AQL/\"}" WIRES
   m s" DateTime" s\" {\"K\":\"2024-03-05T10:30:00.5Z\"}"
   s\" {\"K\":\"/Date(1709634600500)/\"}" WIRES
   m s" DateTimeOffset" s\" {\"K\":\"1582-10-04T00:00:00Z\"}"
   s\" {\"K\":\"/Date(-12219379200000)/\"}" WIRES
   m s" Time" s\" {\"K\":\"10:29:27\"}" s\" {\"K\":\"PT10H29M27S\"}" WIRES
   m s" Time" s\" {\"K\":\"10:29:27.25\"}" s\" {\"K\":\"PT10H29M27.25S\"}" WIRES
   m s" Time" s\" {\"K\":\"24:00:00\"}" s\" {\"K\":\"PT24H00M00S\"}" WIRES ;

\ A V2 date alone is midnight UTC, in the reform calendar: Julian
\ 0100-02-29 is epoch day -682946.
: V2-DATES ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" DateTime" s\" {\"K\":\"2024-03-05\"}"
   s\" {\"K\":\"/Date(1709596800000)/\"}" WIRES
   m s" DateTime" s\" {\"K\":\"0100-02-29\"}"
   s\" {\"K\":\"/Date(-59006534400000)/\"}" WIRES ;

\ V4 writes numbers for strings of them; the other types as given.
: V4-WIRES ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Byte" s\" {\"K\":\"7\"}" s\" {\"K\":7}" WIRES
   m s" Int64" s\" {\"K\":\"-9007199254740993\"}"
   s\" {\"K\":-9007199254740993}" WIRES
   m s" Decimal" s\" {\"K\":\"+001.50\"}" s\" {\"K\":1.50}" WIRES
   m s" Double" s\" {\"K\":\"-0.5e-3\"}" s\" {\"K\":-0.5e-3}" WIRES
   m s" Single" s\" {\"K\":\"-INF\"}" s\" {\"K\":\"-INF\"}" WIRES
   m s" DateTimeOffset" s\" {\"K\":\"2026-12-01T10:30Z\"}"
   s\" {\"K\":\"2026-12-01T10:30Z\"}" WIRES
   m s" TimeOfDay" s\" {\"K\":\"23:59\"}" s\" {\"K\":\"23:59\"}" WIRES
   m s" Duration" s\" {\"K\":\"-P1D\"}" s\" {\"K\":\"-P1D\"}" WIRES
   m s" Binary" s\" {\"K\":\"AQL_\"}" s\" {\"K\":\"AQL_\"}" WIRES
   m s" ByAccess" s\" {\"K\":\"Write\"}" s\" {\"K\":\"Write\"}" WIRES
   m s" BySku" s\" {\"K\":\"A-1\"}" s\" {\"K\":\"A-1\"}" WIRES
   m s" ByCode" s\" {\"K\":\"1000000\"}"
   s\" expected a `keys.Code` value for member `K`, found `\"1000000\"`; give `K` a string of at most 6 characters"
   WIRE-REJECTS ;

\ A deep insert in V2: a to-many navigation's array, a to-one's object.
: V2-DEEP ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Customers"
   s\" {\"PartyID\":\"C9\",\"Home\":{\"City\":\"Y\",\"Since\":\"1970-01-02\"},\"Branches\":[{\"City\":\"Z\",\"Since\":null}],\"Orders\":[{\"OrderID\":\"1\",\"Year\":2024,\"Placed\":\"2024-03-05\",\"Buyer\":{\"PartyID\":\"C9\"}}]}"
   s\" {\"PartyID\":\"C9\",\"Home\":{\"City\":\"Y\",\"Since\":\"/Date(86400000)/\"},\"Branches\":[{\"City\":\"Z\",\"Since\":null}],\"Orders\":[{\"OrderID\":\"1\",\"Year\":2024,\"Placed\":\"/Date(1709596800000)/\",\"Buyer\":{\"PartyID\":\"C9\"}}]}"
   WIRES ;

\ Short's K has MaxLength 6, counted in characters: six of two bytes fit;
\ Free's MaxLength is V2's `Max` or V4's `max`, no limit.
: SHORT-WIRES ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Short" s\" {\"K\":\"1000000\"}"
   s\" expected a `Edm.String` value for member `K`, found `\"1000000\"`; give `K` a string of at most 6 characters"
   WIRE-REJECTS
   m s" Short" s\" {\"K\":\"100000\"}" s\" {\"K\":\"100000\"}" WIRES
   m s" Short" s\" {\"K\":\"\xC3\xA4\xC3\xB6\xC3\xBC\xC3\x84\xC3\x96\xC3\x9C\"}"
   s\" {\"K\":\"\xC3\xA4\xC3\xB6\xC3\xBC\xC3\x84\xC3\x96\xC3\x9C\"}" WIRES
   m s" Short" s\" {\"Free\":\"10000000\"}" s\" {\"Free\":\"10000000\"}" WIRES ;

: TEST-WIRE-FORMS ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/keys-v2.xml" MODEL dup V2-WIRES dup V2-DATES
   SHORT-WIRES
   a s" test/fixtures/odata/keys-v4.xml" MODEL dup V4-WIRES SHORT-WIRES
   a V2$ MODEL V2-DEEP
   a ARENA:RELEASE ;

\ TARGET-TYPE answers, with no set, the type WIRE-ENTITY writes a
\ navigation's rows by: Customer's Orders the Orders set's type, Order, and
\ Order's Buyer Customer, the End's type, not its base Party, which lacks the
\ Region a Buyer nested in an Orders row is written with.
: TEST-TARGET-TYPE ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: m:^ :}
   m s" Customers" SET-TYPE {: c:^ :}
   m s" Orders" SET-TYPE {: o:^ :}
   c s" Orders" NAV-NAMED ODATA:TARGET-TYPE o = TTRUE
   o s" Buyer" NAV-NAMED ODATA:TARGET-TYPE c = TTRUE
   m s" Customers"
   s\" {\"PartyID\":\"C9\",\"Orders\":[{\"OrderID\":\"1\",\"Year\":2024,\"Buyer\":{\"PartyID\":\"C9\",\"Region\":\"N\"}}]}"
   s\" {\"PartyID\":\"C9\",\"Orders\":[{\"OrderID\":\"1\",\"Year\":2024,\"Buyer\":{\"PartyID\":\"C9\",\"Region\":\"N\"}}]}"
   WIRES
   a ARENA:RELEASE ;

: V2-WIRE-REJECTIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Orders" s\" {\"Nope\":1}"
   s" expected a property or navigation property of `Order`, found member `Nope`; remove `Nope`, or name a member `Order` declares or inherits"
   WIRE-REJECTS
   m s" Orders" s\" {\"Year\":true}"
   s" expected a `Edm.Int16` value for member `Year`, found `true`; give `Year` an integer from -32768 to 32767, such as `42`"
   WIRE-REJECTS
   m s" Orders" s\" {\"OrderID\":null}"
   s\" expected a `Edm.String` value for member `OrderID`, found `null`; give `OrderID` a string, such as `\"A-1\"`"
   WIRE-REJECTS
   m s" Orders" s\" {\"Shipped\":\"2023-02-29\"}"
   s\" expected a `Edm.DateTime` value for member `Shipped`, found `\"2023-02-29\"`; give `Shipped` an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z` or a date `yyyy-mm-dd`, such as `2026-12-01T00:00:00Z`"
   WIRE-REJECTS
   m s" Orders" s\" {\"Shipped\":\"1582-10-10\"}"
   s\" expected a `Edm.DateTime` value for member `Shipped`, found `\"1582-10-10\"`; give `Shipped` an ISO 8601 UTC timestamp `yyyy-mm-ddThh:mm:ss[.fff]Z` or a date `yyyy-mm-dd`, such as `2026-12-01T00:00:00Z`"
   WIRE-REJECTS
   m s" Orders" s\" {\"Buyer\":[{\"Home\":{}}]}"
   s\" expected a record of `Customer` for navigation `Buyer`, found `[{\"Home\":{}}]`; give `Buyer` an object of members of `Customer`"
   WIRE-REJECTS
   m s" Customers" s\" {\"Orders\":null}"
   s" expected an array of records of `Order` for navigation `Orders`, found `null`; give `Orders` an array of objects of members of `Order`"
   WIRE-REJECTS
   m s" Orders" s" [1]"
   s" expected a record of `Order`, found `[1]`; give WIRE-ENTITY an object of members of `Order`"
   WIRE-REJECTS ;

: V4-WIRE-REJECTIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Items" s\" {\"Photo\":\"x\"}"
   s" expected a type WIRE-ENTITY writes for member `Photo`, found `Edm.Stream`; leave `Photo` out: WIRE-ENTITY does not write that type"
   WIRE-REJECTS
   m s" Items" s\" {\"Spot\":{\"type\":\"Point\"}}"
   s" expected a type WIRE-ENTITY writes for member `Spot`, found `Edm.GeographyPoint`; leave `Spot` out: WIRE-ENTITY does not write that type"
   WIRE-REJECTS
   m s" Items" s\" {\"Odd\":1}"
   s" expected a type the document declares for member `Odd`, found `other.Thing`; give METADATA a document that declares `other.Thing`"
   WIRE-REJECTS
   m s" Items" s\" {\"Home\":5}"
   s" expected a `wire.Address` value for member `Home`, found `5`; give `Home` an object of members of `Address`"
   WIRE-REJECTS
   m s" Items" s\" {\"Office\":null}"
   s" expected a `wire.Address` value for member `Office`, found `null`; give `Office` an object of members of `Address`"
   WIRE-REJECTS
   m s" Items" s\" {\"Tags\":null}"
   s\" expected a `Collection(Edm.String)` value for member `Tags`, found `null`; give `Tags` an array of values, each a string, such as `\"A-1\"`"
   WIRE-REJECTS
   m s" Items" s\" {\"Branches\":{}}"
   s" expected a `Collection(wire.Address)` value for member `Branches`, found `{}`; give `Branches` an array of objects of members of `Address`"
   WIRE-REJECTS
   m s" Items" s\" {\"Tags\":[5]}"
   s\" expected a `Edm.String` value in member `Tags`, found `5`; give each element of `Tags` a string, such as `\"A-1\"`"
   WIRE-REJECTS
   m s" Items" s\" {\"Codes\":[null]}"
   s" expected a `wire.Color` value in member `Codes`, found `null`; give each element of `Codes` a member name of that type, such as `Blue`"
   WIRE-REJECTS
   m s" Items" s\" {\"Lines\":[5]}"
   s" expected a record of `Line` in member `Lines`, found `5`; give each element of `Lines` an object of members of `Line`"
   WIRE-REJECTS
   m s" Items" s\" {\"Lines\":{}}"
   s" expected an array of records of `Line` for navigation `Lines`, found `{}`; give `Lines` an array of objects of members of `Line`"
   WIRE-REJECTS
   m s" Items" s\" {\"Parent\":{\"Lines\":[{\"Qty\":\"1x\"}]}}"
   s\" expected a `Edm.Decimal` value for member `Qty`, found `\"1x\"`; give `Qty` a number with an optional sign and fraction, such as `-1.50`"
   WIRE-REJECTS
   m s" Items" s\" {\"Small\":256}"
   s" expected a `Edm.Byte` value for member `Small`, found `256`; give `Small` an integer from 0 to 255, such as `42`"
   WIRE-REJECTS
   m s" Items" s\" {\"Day\":\"2023-13-01\"}"
   s\" expected a `Edm.Date` value for member `Day`, found `\"2023-13-01\"`; give `Day` an ISO 8601 date `yyyy-mm-dd`, such as `2026-12-01`"
   WIRE-REJECTS
   m s" Items" s\" {\"At\":\"2026-12-01T24:00Z\"}"
   s\" expected a `Edm.DateTimeOffset` value for member `At`, found `\"2026-12-01T24:00Z\"`; give `At` an ISO 8601 timestamp `yyyy-mm-ddThh:mm[:ss[.f]]` ending in `Z` or an offset `+hh:mm` or `-hh:mm`, such as `2026-12-01T00:00:00+01:00`"
   WIRE-REJECTS
   m s" Items" s\" {\"Access\":\"Read,Exec\"}"
   s\" expected a `wire.Access` value for member `Access`, found `\"Read,Exec\"`; give `Access` one or more member names of that type joined by `,`, such as `Write`"
   WIRE-REJECTS
   m s" Items" s\" {\"Data\":\"A\"}"
   s\" expected a `Edm.Binary` value for member `Data`, found `\"A\"`; give `Data` base64url, its `=` padding optional, such as `AQL_`"
   WIRE-REJECTS
   m s" Items" s\" {\"Total\":\"x\"}"
   s\" expected a `wire.Amount` value for member `Total`, found `\"x\"`; give `Total` a number with an optional sign and fraction, such as `-1.50`"
   WIRE-REJECTS ;

\ WIRE-ENTITY holds a level in a frame, as COPY-ENTITY does.
: TEST-DEEP-WIRE ( -- )
   ARENA:NEW {: a:^ :}
   a WIRE-V4$ MODEL s" Items" SET-TYPE {: t:^ :}
   s" Parent" NEST$ {: buf:^ :}
   buf VEC:BYTES JSON:PARSE
   WRITER OUT @ JSON:OPEN t ODATA:WIRE-ENTITY JSON:WRITTEN$
   buf VEC:BYTES T$=
   buf VEC:DELETE
   a ARENA:RELEASE ;

: TEST-WIRE-REJECTIONS ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL V2-WIRE-REJECTIONS
   a WIRE-V4$ MODEL V4-WIRE-REJECTIONS
   a ARENA:RELEASE ;

\ Each property EACH-WIRED gives.

\ The type's name: Item and Line by the types ITEM and LINE, and Address,
\ the one type wire-v4.xml declares City in, which no set or navigation
\ reaches.
: OWNER$ ( ^ODATA:entity-type ^ODATA:entity-type ^ODATA:entity-type -- str )
   {: t:^ item:^ line:^ :}
   t item = if s" Item" exit then
   t line = if s" Line" exit then
   t s" City" ODATA:PROPERTY NULLABLE:SOME? if s" Address" exit then
   s" ?" ;

\ The set's name, `-` for none.
: SET$ ( nullable<ODATA:entity-set> -- str )
   MATCH nullable
      none OF s" -" ENDOF
      some OF ODATA:ENTITY-SET-NAME$ ENDOF
   ;MATCH ;

\ Appends `NAME OWNER SET PLACE;` to BUF.
: SHOWN ( ^ODATA:property ^ODATA:entity-type nullable<ODATA:entity-set> str ^VEC:vector<u8> ^ODATA:entity-type ^ODATA:entity-type -- )
   {: p:^ t:^ s at:str buf:^ item:^ line:^ :}
   p ODATA:PROPERTY-NAME$ buf VEC:APPEND  s"  " buf VEC:APPEND
   t item line OWNER$ buf VEC:APPEND  s"  " buf VEC:APPEND
   s SET$ buf VEC:APPEND  s"  " buf VEC:APPEND
   at buf VEC:APPEND  s" ;" buf VEC:APPEND ;

\ Properties at depth 0 to 3, a complex value's and a complex
\ collection's, and a to-many navigation's records, one inside another's,
\ the inner along Subs, which no binding of Lines leads to a set.
: NESTED$ ( -- str )
   s\" {\"Name\":\"A\",\"Home\":{\"City\":\"X\"},\"Parent\":{\"Note\":\"n\",\"Lines\":[{\"LineID\":1},{\"LineID\":2,\"Subs\":[{\"LineID\":3}],\"Qty\":1.5}]},\"Branches\":[{\"City\":\"Y\"},{\"Since\":\"2024-01-01\"}],\"Flag\":true}" ;

: TEST-EACH-WIRED ( -- )
   ARENA:NEW {: a:^ :}
   a WIRE-V4$ MODEL s" Items" SET-NAMED {: items:^ :}
   items ODATA:ENTITY-TYPE {: item:^ :}
   item s" Lines" NAV-NAMED ODATA:TARGET-TYPE {: line:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   NESTED$ JSON:PARSE items [: buf item line SHOWN ;] ODATA:EACH-WIRED
   buf VEC:BYTES
   s" Name Item Items Name;Home Item Items Home;City Address - Home.City;Note Item Items Parent.Note;LineID Line Lines Parent.Lines[0].LineID;LineID Line Lines Parent.Lines[1].LineID;LineID Line - Parent.Lines[1].Subs[0].LineID;Qty Line Lines Parent.Lines[1].Qty;Branches Item Items Branches;City Address - Branches[0].City;Since Address - Branches[1].Since;Flag Item Items Flag;"
   T$=
   buf VEC:DELETE
   a ARENA:RELEASE ;

\ Appends the property's name and `;` to BUF.
: NAMED ( ^ODATA:property ^ODATA:entity-type nullable<ODATA:entity-set> str ^VEC:vector<u8> -- )
   {: buf:^ :}
   drop drop drop ODATA:PROPERTY-NAME$ buf VEC:APPEND  s" ;" buf VEC:APPEND ;

\ EACH-WIRED rejects BODY, a record of SET's type, with E-BODY and WANT,
\ after giving the properties GIVEN names, each followed by `;`.
: EACH-REJECTS ( ^ODATA:metadata str str str str -- )
   {: m:^ set:str body:str given:str want:str :}
   m set SET-NAMED {: s:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   [: body JSON:PARSE s [: buf NAMED ;] ODATA:EACH-WIRED ;]
   ODATA:E-BODY TTHROWSQ
   buf VEC:BYTES given T$=
   ODATA:E-BODY REASON:TEXT$ want T$=
   REASON:RELEASE  buf VEC:DELETE ;

\ A member Line lacks, a navigation's wrong container, a value of the wrong
\ type in a nested record, given before its rejection, a type WIRE-ENTITY
\ does not write, not given, after a member that is, and a record that is
\ no object.
: TEST-EACH-REJECTIONS ( -- )
   ARENA:NEW {: a:^ :}
   a WIRE-V4$ MODEL {: m:^ :}
   m s" Items" s\" {\"Parent\":{\"Lines\":[{\"Nope\":1}]}}" s" "
   s" expected a property or navigation property of `Line`, found member `Nope`; remove `Nope`, or name a member `Line` declares or inherits"
   EACH-REJECTS
   m s" Items" s\" {\"Lines\":{}}" s" "
   s" expected an array of records of `Line` for navigation `Lines`, found `{}`; give `Lines` an array of objects of members of `Line`"
   EACH-REJECTS
   m s" Items" s\" {\"Parent\":{\"Lines\":[{\"Qty\":\"1x\"}]}}"
   s" Qty;"
   s\" expected a `Edm.Decimal` value for member `Qty`, found `\"1x\"`; give `Qty` a number with an optional sign and fraction, such as `-1.50`"
   EACH-REJECTS
   m s" Items" s\" {\"Name\":\"a\",\"Photo\":\"x\"}" s" Name;"
   s" expected a type WIRE-ENTITY writes for member `Photo`, found `Edm.Stream`; leave `Photo` out: WIRE-ENTITY does not write that type"
   EACH-REJECTS
   m s" Items" s" [1]" s" "
   s" expected a record of `Item`, found `[1]`; give WIRE-ENTITY an object of members of `Item`"
   EACH-REJECTS
   a ARENA:RELEASE ;

\ Each member EACH-MISSING gives.

: REQUIRED-V2$ ( -- str ) s" test/fixtures/odata/required-v2.xml" ;
: REQUIRED-V4$ ( -- str ) s" test/fixtures/odata/required-v4.xml" ;

\ Appends `NAME PLACE;` to BUF.
: MISSED ( ^ODATA:property str ^VEC:vector<u8> -- )
   {: p:^ at:str buf:^ :}
   p ODATA:PROPERTY-NAME$ buf VEC:APPEND  s"  " buf VEC:APPEND
   at buf VEC:APPEND  s" ;" buf VEC:APPEND ;

\ EACH-MISSING gives WANT for BODY, a record of SET.
: MISSING-GIVES ( ^ODATA:metadata str str str -- )
   {: m:^ set:str body:str want:str :}
   m set SET-NAMED {: s:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   body JSON:PARSE s [: buf MISSED ;] ODATA:EACH-MISSING
   buf VEC:BYTES want T$=
   buf VEC:DELETE ;

\ Shaped as SAP's API_MAINTENANCEPLAN: to_Item gives no RequiredProperties,
\ so an item lacks its set's two, in their order, and the plan its category.
: TEST-MISSING-SAP ( -- )
   ARENA:NEW {: a:^ :}
   a REQUIRED-V2$ MODEL s" MaintenancePlan"
   s\" {\"MaintenancePlan\":\"1\",\"to_Item\":[{\"MaintenanceItem\":\"1\"}]}"
   s" MaintenanceItemDescription to_Item[0];MaintenancePlanCategory to_Item[0];MaintenancePlanCategory ;"
   MISSING-GIVES
   a ARENA:RELEASE ;

\ The Orders' navigation Lines requires Qty in place of the Lines set's
\ Product; a line's Subs, two navigations deep, and the to-one Customer
\ take their sets' lists.
: TEST-MISSING-OVERRIDE ( -- )
   ARENA:NEW {: a:^ :}
   a REQUIRED-V4$ MODEL s" Orders"
   s\" {\"OrderID\":1,\"Buyer\":\"b\",\"Lines\":[{\"LineID\":1,\"Subs\":[{\"LineID\":2}]},{\"LineID\":3,\"Qty\":2}],\"Customer\":{\"CustomerID\":7}}"
   s" Product Lines[0].Subs[0];Qty Lines[0];Name Customer;"
   MISSING-GIVES
   a ARENA:RELEASE ;

\ Operations, over v2.xml's function imports and wire-v4.xml's actions,
\ functions and imports.

\ ` NAME:TYPE`, `!` after it when the parameter is not nullable.
: SHOW-PARAMETER ( ^ODATA:parameter -- )
   {: r:^ :}
   s"  " ADD r ODATA:PARAMETER-NAME$ ADD s" :" ADD
   r ODATA:PARAMETER-TYPE$ ADD
   r ODATA:PARAMETER-NULLABLE? 0= if s" !" ADD then ;

\ The operation's method and its parameters, `none` for no operation.
: SHOW-OPERATION ( nullable<ODATA:operation> -- str )
   0 DESC-LEN !
   MATCH nullable
      none OF s" none" ADD ENDOF
      some OF
         {: o:^ :}
         o ODATA:OPERATION-METHOD$ ADD o [: SHOW-PARAMETER ;] ODATA:EACH-PARAMETER
      ENDOF
   ;MATCH DESC$ ;

: OPERATION$ ( ^ODATA:metadata str nullable<ODATA:entity-type> -- str )
   ODATA:OPERATION SHOW-OPERATION ;

\ The operation bound to a collection of the set's type.
: COLLECTION$ ( ^ODATA:metadata str str -- str )
   {: m:^ name:str set:str :}
   m name m set SET-TYPE ODATA:COLLECTION-OPERATION SHOW-OPERATION ;

: BOUND ( ^ODATA:metadata str -- nullable<ODATA:entity-type> )
   SET-TYPE NULLABLE:SOME ;

: OPERATION-NAMED ( ^ODATA:metadata str nullable<ODATA:entity-type> -- ^ODATA:operation )
   ODATA:OPERATION MATCH nullable
      none OF s" odata-test: no such operation" 1 die ENDOF
      some OF ENDOF
   ;MATCH ;

\ CALL-ARGS's text for ARGS, a JSON text.
: ARGS$ ( str ^ODATA:operation -- str )
   {: args:str o:^ :}
   OUT @ 0 VEC:RESIZE
   args JSON:PARSE o OUT @ ODATA:CALL-ARGS
   OUT @ VEC:BYTES ;

: BODY$ ( str ^ODATA:operation -- str )
   {: args:str o:^ :}
   args JSON:PARSE o WRITER OUT @ JSON:OPEN ODATA:CALL-BODY JSON:WRITTEN$ ;

: CALL-REJECTS ( [ -- ] str -- )
   {: q want:str :}
   q ODATA:E-BODY TTHROWSQ
   ODATA:E-BODY REASON:TEXT$ want T$=
   REASON:RELEASE ;

: V2-OPERATIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Schedule" NULLABLE:NONE OPERATION$
   s" POST Note:Edm.String Due:Edm.DateTime Amount:Edm.Decimal! Ref:Edm.Guid Count:Edm.Int64 At:Edm.DateTimeOffset"
   T$=
   m s" Ping" NULLABLE:NONE OPERATION$ s" GET" T$=
   m s" Schedule" m s" Orders" BOUND OPERATION$ s" none" T$=
   m s" Nope" NULLABLE:NONE OPERATION$ s" none" T$= ;

\ Ship has an overload bound to Item, found for Kit, which derives from it,
\ and one bound to Line; Price is reached by its import PriceOf too.
: V4-OPERATIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   s" POST When:Edm.DateTimeOffset! Home:wire.Address Count:Edm.Int64" {: item:str :}
   m s" Ship" m s" Items" BOUND OPERATION$ item T$=
   m s" wire.Ship" m s" Kits" BOUND OPERATION$ item T$=
   m s" w.Ship" m s" Lines" BOUND OPERATION$ s" POST Qty:Edm.Decimal! From:wire.Item!" T$=
   m s" Ship" NULLABLE:NONE OPERATION$ s" none" T$=
   m s" other.Ship" m s" Items" BOUND OPERATION$ s" none" T$=
   m s" Reset" m s" Items" BOUND OPERATION$ s" none" T$=
   m s" ResetAll" NULLABLE:NONE OPERATION$ s" POST" T$=
   s" GET Sku:Edm.String! Day:Edm.Date! Color:wire.Color Where:wire.Address!"
   {: price:str :}
   m s" Price" NULLABLE:NONE OPERATION$ price T$=
   m s" PriceOf" NULLABLE:NONE OPERATION$ price T$=
   m s" Rate" NULLABLE:NONE OPERATION$ s" none" T$=
   m s" RateOf" NULLABLE:NONE OPERATION$ s" none" T$= ;

\ Restock is bound to a collection of Item, which Kit derives from; Ship to
\ one Item.
: V4-COLLECTION-OPERATIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Restock" s" Items" COLLECTION$ s" POST Qty:Edm.Int32" T$=
   m s" w.Restock" s" Kits" COLLECTION$ s" POST Qty:Edm.Int32" T$=
   m s" Restock" m s" Items" BOUND OPERATION$ s" none" T$=
   m s" Ship" s" Items" COLLECTION$ s" none" T$= ;

: V2-ARGS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Schedule" NULLABLE:NONE OPERATION-NAMED {: o:^ :}
   s\" {\"Ref\":\"0050568d-393c-1ed4-9d97-e2a6e1c5e8a1\",\"Note\":\"a b&c\",\"Due\":\"2026-12-01T10:30:00Z\",\"Amount\":12.5}"
   o ARGS$
   s" Note='a%20b%26c'&Due=datetime'2026-12-01T10%3A30%3A00'&Amount=12.5M&Ref=guid'0050568d-393c-1ed4-9d97-e2a6e1c5e8a1'"
   T$=
   s\" {\"Note\":\"100000\",\"Amount\":1}" o ARGS$ s" Note='100000'&Amount=1M" T$=
   s\" {\"Due\":\"2026-12-01\",\"Amount\":\"-3\",\"Note\":null,\"Count\":\"007\",\"At\":\"2026-12-01\"}"
   o ARGS$
   s" Note=null&Due=datetime'2026-12-01T00%3A00%3A00'&Amount=-3M&Count=7L&At=datetimeoffset'2026-12-01T00%3A00%3A00Z'"
   T$= ;

: V4-ARGS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" PriceOf" NULLABLE:NONE OPERATION-NAMED {: o:^ :}
   s\" {\"Color\":\"Blue\",\"Sku\":\"A'1\",\"Day\":\"2026-12-01\"}" o ARGS$
   s" (Sku='A%27%271',Day=2026-12-01,Color=wire.Color'Blue')" T$=
   s\" {\"Sku\":\"B\"}" o ARGS$ s" (Sku='B',Color=null)" T$= ;

\ The body's members in the parameters' order.
: V4-BODY ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Ship" m s" Items" BOUND OPERATION-NAMED {: o:^ :}
   s\" {\"Count\":\"5\",\"When\":\"2026-12-01T10:30Z\",\"Home\":{\"City\":\"Y\",\"Since\":\"2026-01-02\"}}"
   o BODY$
   s\" {\"When\":\"2026-12-01T10:30Z\",\"Home\":{\"City\":\"Y\",\"Since\":\"2026-01-02\"},\"Count\":5}"
   T$= ;

\ Ship's When, bound to Item, is not nullable but Core.OptionalParameter, so
\ a body may leave it out; Ship's Qty, bound to Line, is neither.
: V4-OPTIONAL-BODY ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Ship" m s" Items" BOUND OPERATION-NAMED {: item:^ :}
   m s" Ship" m s" Lines" BOUND OPERATION-NAMED {: line:^ :}
   s\" {\"Count\":1}" item BODY$ s\" {\"Count\":1}" T$=
   [: s\" {\"From\":{\"ID\":1}}" line BODY$ drop ;]
   s" expected a value for parameter `Qty` of `Ship`, found none; give `Qty` a value: it is not nullable"
   CALL-REJECTS ;

\ A rejected CALL-ARGS leaves the vector as it was, the arguments before the
\ rejected one written into it included.
: V2-CALL-REJECTIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Schedule" NULLABLE:NONE OPERATION-NAMED {: o:^ :}
   [: s\" {\"Amount\":1,\"Nope\":1}" o ARGS$ drop ;]
   s" expected a parameter of `Schedule`, found member `Nope`; remove `Nope`, or name a parameter `Schedule` declares"
   CALL-REJECTS
   [: s" {}" o ARGS$ drop ;]
   s" expected a value for parameter `Amount` of `Schedule`, found none; give `Amount` a value: it is not nullable"
   CALL-REJECTS
   m s" ReleaseOrder" NULLABLE:NONE OPERATION-NAMED {: release:^ :}
   [: s" {}" release ARGS$ drop ;]
   s" expected a value for parameter `OrderID` of `ReleaseOrder`, found none; give `OrderID` a value: it is not nullable"
   CALL-REJECTS
   OUT @ 0 VEC:RESIZE s" /Schedule?" OUT @ VEC:APPEND
   [: s\" {\"Note\":\"a\",\"Amount\":\"x\"}" JSON:PARSE o OUT @ ODATA:CALL-ARGS ;]
   s\" expected a `Edm.Decimal` value for parameter `Amount` of `Schedule`, found `\"x\"`; give `Amount` a number with an optional sign and fraction, such as `-1.50`"
   CALL-REJECTS
   OUT @ VEC:BYTES s" /Schedule?" T$=
   [: s\" {\"Note\":\"1000000\",\"Amount\":1}" o ARGS$ drop ;]
   s\" expected a `Edm.String` value for parameter `Note` of `Schedule`, found `\"1000000\"`; give `Note` a string of at most 6 characters"
   CALL-REJECTS
   [: s\" {\"Amount\":null}" o ARGS$ drop ;]
   s" expected a `Edm.Decimal` value for parameter `Amount` of `Schedule`, found `null`; give `Amount` a number with an optional sign and fraction, such as `-1.50`"
   CALL-REJECTS
   [: s" [1]" o ARGS$ drop ;]
   s" expected an object of parameters of `Schedule`, found `[1]`; give CALL-ARGS an object of parameters of `Schedule`"
   CALL-REJECTS
   [: s\" {\"Amount\":1}" o BODY$ drop ;]
   s" expected a V4 action for CALL-BODY, found function import `Schedule`; give its parameters to CALL-ARGS"
   CALL-REJECTS ;

\ An annotation targeted at Cost's overload bound to Item makes its Qty
\ optional; one naming Line with other parameter types leaves Line's required.
: V4-OVERLOAD-TARGET ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Cost" m s" Items" BOUND OPERATION-NAMED {: item:^ :}
   m s" Cost" m s" Lines" BOUND OPERATION-NAMED {: line:^ :}
   s" {}" item ARGS$ s" ()" T$=
   [: s" {}" line ARGS$ drop ;]
   s" expected a value for parameter `Qty` of `Cost`, found none; give `Qty` a value: it is not nullable"
   CALL-REJECTS ;

: V4-CALL-REJECTIONS ( ^ODATA:metadata -- )
   {: m:^ :}
   m s" Ship" m s" Items" BOUND OPERATION-NAMED {: ship:^ :}
   m s" Price" NULLABLE:NONE OPERATION-NAMED {: price:^ :}
   m s" Tally" NULLABLE:NONE OPERATION-NAMED {: tally:^ :}
   [: s\" {\"When\":\"2026-12-01T10:30Z\"}" ship ARGS$ drop ;]
   s" expected a V2 function import or a V4 function for CALL-ARGS, found action `Ship`; give its parameters to CALL-BODY"
   CALL-REJECTS
   [: s\" {\"Sku\":\"a\"}" price BODY$ drop ;]
   s" expected a V4 action for CALL-BODY, found function `Price`; give its parameters to CALL-ARGS"
   CALL-REJECTS
   [: s\" {\"Sku\":\"a\",\"Where\":{}}" price ARGS$ drop ;]
   s" expected a type CALL-ARGS writes for parameter `Where`, found `wire.Address`; leave `Where` out: CALL-ARGS does not write that type"
   CALL-REJECTS
   [: s\" {\"Sku\":\"1000000\"}" price ARGS$ drop ;]
   s\" expected a `Edm.String` value for parameter `Sku` of `Price`, found `\"1000000\"`; give `Sku` a string of at most 6 characters"
   CALL-REJECTS
   m s" Label" NULLABLE:NONE OPERATION-NAMED {: label:^ :}
   s\" {\"Text\":\"100000\",\"Code\":\"100000\"}" label BODY$
   s\" {\"Text\":\"100000\",\"Code\":\"100000\"}" T$=
   [: s\" {\"Text\":\"1000000\"}" label BODY$ drop ;]
   s\" expected a `Edm.String` value for parameter `Text` of `Label`, found `\"1000000\"`; give `Text` a string of at most 6 characters"
   CALL-REJECTS
   [: s\" {\"Code\":\"1000000\"}" label BODY$ drop ;]
   s\" expected a `wire.Code` value for parameter `Code` of `Label`, found `\"1000000\"`; give `Code` a string of at most 6 characters"
   CALL-REJECTS
   m s" Pack" NULLABLE:NONE OPERATION-NAMED {: pack:^ :}
   [: s\" {\"Boxes\":[1]}" pack BODY$ drop ;]
   s" expected a record of `Address` in parameter `Boxes` of `Pack`, found `1`; give each element of `Boxes` an object of members of `Address`"
   CALL-REJECTS
   [: s\" {\"Seal\":1}" pack BODY$ drop ;]
   s" expected a type the document declares for parameter `Seal` of `Pack`, found `other.Thing`; give METADATA a document that declares `other.Thing`"
   CALL-REJECTS
   [: s\" {\"When\":\"x\"}" ship BODY$ drop ;]
   s\" expected a `Edm.DateTimeOffset` value for parameter `When` of `Ship`, found `\"x\"`; give `When` an ISO 8601 timestamp `yyyy-mm-ddThh:mm[:ss[.f]]` ending in `Z` or an offset `+hh:mm` or `-hh:mm`, such as `2026-12-01T00:00:00+01:00`"
   CALL-REJECTS
   [: s\" {\"Qty\":1}" ship BODY$ drop ;]
   s" expected a parameter of `Ship`, found member `Qty`; remove `Qty`, or name a parameter `Ship` declares"
   CALL-REJECTS
   m s" Ship" m s" Lines" BOUND OPERATION-NAMED {: line:^ :}
   [: s\" {\"Qty\":1,\"From\":{\"ID\":1}}" line BODY$ drop ;]
   s" expected a type CALL-BODY writes for parameter `From`, found `wire.Item`; CALL-BODY does not write that type"
   CALL-REJECTS
   [: s" {}" tally ARGS$ drop ;]
   s" expected a value for parameter `Tags` of `Tally`, found none; give `Tags` a value: a collection is never null"
   CALL-REJECTS ;

: TEST-OPERATIONS ( -- )
   ARENA:NEW {: a:^ :}
   a V2$ MODEL {: m2:^ :}
   m2 V2-OPERATIONS m2 V2-ARGS m2 V2-CALL-REJECTIONS
   a WIRE-V4$ MODEL {: m4:^ :}
   m4 V4-OPERATIONS m4 V4-COLLECTION-OPERATIONS m4 V4-ARGS m4 V4-BODY
   m4 V4-OPTIONAL-BODY m4 V4-OVERLOAD-TARGET m4 V4-CALL-REJECTIONS
   a ARENA:RELEASE ;

\ `key` and the key of the type the operation acts for, `none` for none.
: ACTION-FOR$ ( ^ODATA:operation -- str )
   0 DESC-LEN !
   ODATA:ACTION-FOR MATCH nullable
      none OF s" none" ADD ENDOF
      some OF
         s" key" ADD [: s"  " ADD ODATA:PROPERTY-NAME$ ADD ;] ODATA:EACH-KEY
      ENDOF
   ;MATCH DESC$ ;

\ PostGoodsReceipt acts for a delivery's header and PutawayOneItem for one of
\ its items; v2.xml's Schedule, with no sap:action-for, and wire-v4.xml's
\ Ship, an action bound to Item, act for none.
: TEST-ACTION-FOR ( -- )
   ARENA:NEW {: a:^ :}
   a s" test/fixtures/odata/action-for.xml" MODEL {: m:^ :}
   m s" PostGoodsReceipt" NULLABLE:NONE OPERATION-NAMED ACTION-FOR$
   s" key DeliveryDocument" T$=
   m s" PutawayOneItem" NULLABLE:NONE OPERATION-NAMED ACTION-FOR$
   s" key DeliveryDocument DeliveryDocumentItem" T$=
   a V2$ MODEL s" Schedule" NULLABLE:NONE OPERATION-NAMED ACTION-FOR$
   s" none" T$=
   a WIRE-V4$ MODEL {: m4:^ :}
   m4 s" Ship" m4 s" Items" BOUND OPERATION-NAMED ACTION-FOR$ s" none" T$=
   a ARENA:RELEASE ;

\ Order's Stamp and Tag's key are Fixed, Rush derives from Order, and Line's
\ one property is declared None.
: TOKENED-V2$ ( -- str )
   s\" <edmx:Edmx Version=\"1.0\" xmlns:edmx=\"http://schemas.microsoft.com/ado/2007/06/edmx\" xmlns:m=\"http://schemas.microsoft.com/ado/2007/08/dataservices/metadata\">\n<edmx:DataServices m:DataServiceVersion=\"2.0\">\n<Schema Namespace=\"N\" xmlns=\"http://schemas.microsoft.com/ado/2008/09/edm\">\n<EntityType Name=\"Order\"><Key><PropertyRef Name=\"ID\"/></Key><Property Name=\"ID\" Type=\"Edm.String\" Nullable=\"false\"/><Property Name=\"Stamp\" Type=\"Edm.DateTime\" ConcurrencyMode=\"Fixed\"/></EntityType>\n<EntityType Name=\"Rush\" BaseType=\"N.Order\"><Property Name=\"Due\" Type=\"Edm.DateTime\"/></EntityType>\n<EntityType Name=\"Tag\"><Key><PropertyRef Name=\"ETag\"/></Key><Property Name=\"ETag\" Type=\"Edm.String\" Nullable=\"false\" ConcurrencyMode=\"Fixed\"/></EntityType>\n<EntityType Name=\"Line\"><Key><PropertyRef Name=\"ID\"/></Key><Property Name=\"ID\" Type=\"Edm.String\" Nullable=\"false\" ConcurrencyMode=\"None\"/></EntityType>\n<EntityContainer Name=\"C\" m:IsDefaultEntityContainer=\"true\">\n<EntitySet Name=\"Orders\" EntityType=\"N.Order\"/>\n<EntitySet Name=\"Rushes\" EntityType=\"N.Rush\"/>\n<EntitySet Name=\"Tags\" EntityType=\"N.Tag\"/>\n<EntitySet Name=\"Lines\" EntityType=\"N.Line\"/>\n</EntityContainer>\n</Schema>\n</edmx:DataServices>\n</edmx:Edmx>\n" ;

: TEST-TYPE-FACTS ( -- )
   ARENA:NEW {: a:^ :}
   a TOKENED-V2$ MODEL-OF {: m:^ :}
   m s" Orders" SET-TYPE ODATA:ENTITY-TYPE-NAME$ s" Order" T$=
   m s" Rushes" SET-TYPE ODATA:ENTITY-TYPE-NAME$ s" Rush" T$=
   m s" Orders" SET-TYPE ODATA:TOKENED? TTRUE
   m s" Rushes" SET-TYPE ODATA:TOKENED? TTRUE
   m s" Tags" SET-TYPE ODATA:TOKENED? TTRUE
   m s" Lines" SET-TYPE ODATA:TOKENED? TFALSE
   a ARENA:RELEASE ;

: PART ( ^VEC:vector<ODATA:part> str str str str -- )
   {: v:^ m:str p:str b:str i:str :}
   m p b i ODATA-PART:MAKE v VEC:PUSH ! ;

: BATCH$ ( ^VEC:vector<ODATA:part> -- str )
   OUT @ 0 VEC:RESIZE s" batch_t" OUT @ ODATA:BATCH-BODY OUT @ VEC:BYTES ;

: BATCH-REJECTS ( ^VEC:vector<ODATA:part> str -- )
   {: v:^ want:str :}
   [: v BATCH$ drop ;] ODATA:E-BODY TTHROWSQ
   ODATA:E-BODY REASON:TEXT$ want T$=
   REASON:RELEASE ;

: TEST-BATCH-BODY ( -- )
   HEAP:ALLOCATOR 0 [type] ODATA:part VEC:NEW {: v:^ :}
   v s" expected a part for BATCH-BODY, found none; give BATCH-BODY one part at least"
   BATCH-REJECTS
   v s" POST" s" A_X" s\" {\"Id\":\"1\"}" s" " PART
   v s" PATCH" s" A_X('2')" s\" {\"Name\":\"B\"}" s\" W/\"'2'\"" PART
   v s" DELETE" s" A_X('3')" s" " s\" W/\"'3'\"" PART
   v BATCH$ s" test/fixtures/odata/batch-request.txt" WANT READ T$=
   OUT @ 0 VEC:RESIZE v s" c" OUT @ ODATA:BATCH-BODY
   OUT @ VEC:BYTES s\" boundary=_changeset_c\r\n" STR:CONTAINS? TTRUE
   v s" GET" s" A_X('4')" s" " s" " PART
   v s" expected the method `POST`, `PATCH`, `MERGE`, `PUT` or `DELETE` for part 4, found `GET`; give part 4 one of those methods"
   BATCH-REJECTS
   v VEC:DELETE ;

: SHOW-RESPONSE ( n n str str -- )
   {: id:n status:n etag:str body:str :}
   id FMT:INT$ OUT @ VEC:APPEND s"  " OUT @ VEC:APPEND
   status FMT:INT$ OUT @ VEC:APPEND s"  [" OUT @ VEC:APPEND
   etag OUT @ VEC:APPEND s" ] " OUT @ VEC:APPEND
   body OUT @ VEC:APPEND s\" \n" OUT @ VEC:APPEND ;

: RESPONSES$ ( n str str -- str )
   OUT @ 0 VEC:RESIZE
   [: ( n n str str -- ) SHOW-RESPONSE ;] ODATA:EACH-BATCH-RESPONSE
   OUT @ VEC:BYTES ;

: BATCH-TYPE$ ( -- str ) s" multipart/mixed; boundary=batch_6d0e2c1a" ;

\ The response rejected with the text, before any call.
: RESPONSE-REJECTS ( [ -- ] str -- )
   {: q want:str :}
   q ODATA:E-RESPONSE TTHROWSQ
   ODATA:E-RESPONSE REASON:TEXT$ want T$=
   REASON:RELEASE
   OUT @ VEC:COUNT 0 T= ;

: MALFORMED-RESPONSE ( -- )
   2 BATCH-TYPE$ s" test/fixtures/odata/batch-malformed.txt" SRC READ
   RESPONSES$ drop ;

\ A response whose body follows its headers with no blank line.
: UNHEADED-RESPONSE ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 200 OK\r\nX: y\r\n{\"a\":1}\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

\ A changeset response whose Content-ID is not digits.
: UNNUMBERED-RESPONSE ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed; boundary=changeset_6d0e2c1b\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: x\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

\ A response to a request of one part whose Content-ID is 2.
: ABOVE-SENT-RESPONSE ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed; boundary=changeset_6d0e2c1b\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 2\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

\ A response to a request of two parts whose two parts give Content-ID 1.
: REPEATED-RESPONSE ( -- )
   2 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed; boundary=changeset_6d0e2c1b\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 1\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 1\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

\ A response whose batch Content-Type gives an empty boundary.
: EMPTY-BOUNDARY-RESPONSE ( -- )
   1 s\" multipart/mixed; boundary=\"\""
   s\" --batch_6d0e2c1a\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

\ A changeset response whose Content-Type gives no boundary.
: UNBOUNDED-CHANGESET-RESPONSE ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ drop ;

: TEST-BATCH-RESPONSES ( -- )
   3 BATCH-TYPE$ s" test/fixtures/odata/batch-created.txt" SRC READ RESPONSES$
   s\" 2 201 [W/\"'1'\"] {\"d\":{\"Id\":\"1\"}}\n1 201 [] {\"d\":{\"Id\":\"2\"}}\n3 204 [] \n"
   T$=
   3 BATCH-TYPE$ s" test/fixtures/odata/batch-failed.txt" SRC READ RESPONSES$
   s\" 0 400 [] {\"error\":{\"code\":\"SY/530\",\"message\":{\"lang\":\"en\",\"value\":\"Maintenance plan category is not valid\"},\"innererror\":{\"transactionid\":\"0\",\"errordetails\":[]}}}\n"
   T$=
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed; boundary=changeset_6d0e2c1b\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   RESPONSES$ s\" 0 204 [] \n" T$=
   [: MALFORMED-RESPONSE ;]
   s" 19:1: expected a status line such as `HTTP/1.1 201 Created`, found `HTTP/1.1 Created`; start each response with its status line"
   RESPONSE-REJECTS
   [: UNHEADED-RESPONSE ;]
   s\" 6:1: expected a header line `name: value`, found `{\"a\":1}`; give each header line a name of ASCII letters, digits and !#$%&'*+-.^_`|~, then `:` and its value"
   RESPONSE-REJECTS
   [: UNNUMBERED-RESPONSE ;]
   s" 5:1: expected a part whose `Content-ID` is digits for a number from 1 to 1, found `x`; give each response the Content-ID of its request"
   RESPONSE-REJECTS
   [: ABOVE-SENT-RESPONSE ;]
   s" 5:1: expected a part whose `Content-ID` is digits for a number from 1 to 1, found `2`; give each response the Content-ID of its request"
   RESPONSE-REJECTS
   [: REPEATED-RESPONSE ;]
   s" 11:1: expected one part for each `Content-ID`, found a second part for `1`; each response answers one request: give it that request's Content-ID"
   RESPONSE-REJECTS
   [: EMPTY-BOUNDARY-RESPONSE ;]
   s\" expected a Content-Type `multipart/mixed` with a `boundary` parameter, found `multipart/mixed; boundary=\"\"`; answer the batch as multipart/mixed with its boundary"
   RESPONSE-REJECTS
   [: UNBOUNDED-CHANGESET-RESPONSE ;]
   s" 2:1: expected a `boundary` parameter in the changeset's Content-Type, found `multipart/mixed`; give the changeset's Content-Type its boundary"
   RESPONSE-REJECTS ;

\ Appends the value of the header NAME in the head in brackets, `-` for
\ none.
: SHOW-HEADER ( str str -- )
   ODATA:PART-HEADER if
      s" [" OUT @ VEC:APPEND OUT @ VEC:APPEND s" ] " OUT @ VEC:APPEND
   else drop s" - " OUT @ VEC:APPEND then ;

: SHOW-PART ( n n str str -- )
   {: id:n status:n head:str body:str :}
   id FMT:INT$ OUT @ VEC:APPEND s"  " OUT @ VEC:APPEND
   status FMT:INT$ OUT @ VEC:APPEND s"  " OUT @ VEC:APPEND
   head s" etag" SHOW-HEADER
   head s" SAP-MESSAGE" SHOW-HEADER
   head s" sap-messages" SHOW-HEADER
   s" <" OUT @ VEC:APPEND head OUT @ VEC:APPEND s" > " OUT @ VEC:APPEND
   body OUT @ VEC:APPEND s\" \n" OUT @ VEC:APPEND ;

\ Each part EACH-BATCH-PART gives, by SHOW-PART.
: PARTS$ ( n str str -- str )
   OUT @ 0 VEC:RESIZE
   [: ( n n str str -- ) SHOW-PART ;] ODATA:EACH-BATCH-PART
   OUT @ VEC:BYTES ;

\ Each part's head, and its headers found in any case: a V2 warning beside
\ an ETag, a V4 one padded, and none.
: TEST-BATCH-PARTS ( -- )
   3 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: multipart/mixed; boundary=changeset_6d0e2c1b\r\n\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 1\r\n\r\nHTTP/1.1 201 Created\r\nETag: W/\"'1'\"\r\nsap-message: {\"code\":\"W/1\",\"severity\":\"warning\"}\r\n\r\n{\"d\":{\"Id\":\"1\"}}\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 2\r\n\r\nHTTP/1.1 200 OK\r\nSAP-Messages:  [{\"code\":\"N/2\"}] \r\n\r\n{\"a\":2}\r\n--changeset_6d0e2c1b\r\nContent-Type: application/http\r\nContent-ID: 3\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n--changeset_6d0e2c1b--\r\n\r\n--batch_6d0e2c1a--\r\n"
   PARTS$
   s\" 1 201 [W/\"'1'\"] [{\"code\":\"W/1\",\"severity\":\"warning\"}] - <ETag: W/\"'1'\"\r\nsap-message: {\"code\":\"W/1\",\"severity\":\"warning\"}\r\n> {\"d\":{\"Id\":\"1\"}}\n2 200 - - [[{\"code\":\"N/2\"}]] <SAP-Messages:  [{\"code\":\"N/2\"}] \r\n> {\"a\":2}\n3 204 - - - <> \n"
   T$= ;

\ A part whose second header line is an obsolete folded continuation.
: FOLDED-PART ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 200 OK\r\nX: 1\r\n  more: y\r\n\r\n{}\r\n--batch_6d0e2c1a--\r\n"
   PARTS$ drop ;

\ A part whose lines end with LF alone.
: LF-PART ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 201 Created\nsap-message: x\n\n{\"a\":1}\r\n--batch_6d0e2c1a--\r\n"
   PARTS$ drop ;

\ A part whose header value holds a bare LF.
: LF-VALUE-PART ( -- )
   1 BATCH-TYPE$
   s\" --batch_6d0e2c1a\r\nContent-Type: application/http\r\n\r\nHTTP/1.1 201 Created\r\nsap-message: a\nb\r\n\r\n{}\r\n--batch_6d0e2c1a--\r\n"
   PARTS$ drop ;

\ A part's folded header line, LF line ends and bare LF in a value are
\ rejected; PART-HEADER rejects a non-header line at its place in the head
\ and gives a present empty value.
: TEST-PART-REJECTIONS ( -- )
   [: FOLDED-PART ;]
   s\" 6:1: expected a header line `name: value`, found `  more: y`; give each header line a name of ASCII letters, digits and !#$%&'*+-.^_`|~, then `:` and its value"
   RESPONSE-REJECTS
   [: LF-PART ;]
   s" 4:1: expected a status line such as `HTTP/1.1 201 Created`, found `HTTP/1.1 201 CreatedU+000Asap-message...`; start each response with its status line"
   RESPONSE-REJECTS
   [: LF-VALUE-PART ;]
   s" 5:1: expected a header value without CR, LF or NUL, found `sap-message: aU+000Ab`; end each header line with CRLF and keep CR, LF and NUL out of its value"
   RESPONSE-REJECTS
   OUT @ 0 VEC:RESIZE
   [: s\" X: 1\r\nbad\r\n" s" X" ODATA:PART-HEADER drop drop ;]
   s\" 2:1: expected a header line `name: value`, found `bad`; give each header line a name of ASCII letters, digits and !#$%&'*+-.^_`|~, then `:` and its value"
   RESPONSE-REJECTS
   s\" X:\r\nY: 2\r\n" s" X" ODATA:PART-HEADER TTRUE s" " T$= ;

\ OTHER-VALUE? of the JSON texts X and Y, values of the property P, is
\ WANT.
: COMPARES-AS ( ^ODATA:property str str bool -- )
   {: p:^ x:str y:str want:bool :}
   p x JSON:PARSE y JSON:PARSE ODATA:OTHER-VALUE?
   want if TTRUE else TFALSE then ;

\ COMPARES-AS of wire-v4.xml's Items' property NAME.
: COMPARES ( ^ODATA:metadata str str str bool -- )
   {: m:^ name:str x:str y:str want:bool :}
   name T-LABEL
   m s" Items" name TYPE-PROPERTY x y want COMPARES-AS ;

\ COMPARES-AS of the key K of keys-v2.xml's set SET.
: V2-COMPARES ( ^ODATA:metadata str str str bool -- )
   {: m:^ set:str x:str y:str want:bool :}
   set T-LABEL
   m set s" K" TYPE-PROPERTY x y want COMPARES-AS ;

\ Each case a rule of OTHER-VALUE?: Total is a type definition over
\ Edm.Decimal, a Double is never compared, and V2's 1500-03-01 is Julian.
: TEST-OTHER-VALUE ( -- )
   ARENA:NEW {: a:^ :}
   a WIRE-V4$ MODEL {: m:^ :}
   m s" Price" s" 1" s" 1.000" false COMPARES
   m s" Count" s" 12" s\" \"12\"" false COMPARES
   m s" Total" s" 1" s" 2" true COMPARES
   m s" Count" s" 9007199254740993" s" 9007199254740992" true COMPARES
   m s" Ratio" s" 0.1" s" 0.10000000000000001" false COMPARES
   m s" Flag" s" true" s" false" true COMPARES
   m s" Name" s\" \"a\"" s\" \"A\"" true COMPARES
   m s" Day" s\" \"2026-12-14\"" s\" \"/Date(1797206400000)/\"" false COMPARES
   m s" Day" s\" \"2026-12-15\"" s\" \"/Date(1797206400000)/\"" true COMPARES
   m s" At" s\" \"2026-12-14T10:00:00+01:00\"" s\" \"2026-12-14T09:00:00Z\""
   false COMPARES
   m s" Clock" s\" \"10:30\"" s\" \"10:30:00\"" false COMPARES
   m s" Clock" s\" \"10:30:00\"" s\" \"10:30:01\"" true COMPARES
   m s" Ref" s\" \"0050568D-393C-1ED4-9D97-E2A6E1C5E8A1\""
   s\" \"0050568d-393c-1ed4-9d97-e2a6e1c5e8a1\"" false COMPARES
   m s" At" s\" \"2026-12-14T10:00:00Z\"" s\" \"2026-12-14T10:00:00.001Z\""
   true COMPARES
   m s" Ref" s\" \"0050568D-393C-1ED4-9D97-E2A6E1C5E8A1\""
   s\" \"0050568d-393c-1ed4-9d97-e2a6e1c5e8a2\"" true COMPARES
   m s" Name" s\" \"a\"" s" null" true COMPARES
   m s" Name" s" null" s" null" false COMPARES
   m s" Day" s\" \"2026-13-01\"" s\" \"2026-12-14\"" false COMPARES
   a s" test/fixtures/odata/keys-v2.xml" MODEL {: k:^ :}
   k s" DateTime" s\" \"1500-03-01T09:00:00.5Z\""
   s\" \"/Date(-14825775599500+0000)/\"" false V2-COMPARES
   k s" DateTime" s\" \"2026-12-14\"" s\" \"/Date(1797206400001)/\""
   true V2-COMPARES
   k s" Time" s\" \"PT9H\"" s\" \"09:00:00.5\"" false V2-COMPARES
   k s" Time" s\" \"PT9H\"" s\" \"09:00:01\"" true V2-COMPARES
   T-LABEL-CLEAR
   a ARENA:RELEASE ;

: TEST-MAIN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW LINK !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WHOLE !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PIECED !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DOC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW AFTER !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WIDE !
   HEAP:ALLOCATOR VEC:NEW-BYTES PAGE-SAID !
   HEAP:ALLOCATOR VEC:NEW-BYTES FILL-SAID !
   HEAP:ALLOCATOR VEC:NEW-BYTES DRAWN-PAGE !
   HEAP:ALLOCATOR VEC:NEW-BYTES DRAWN-ENVELOPE !
   TEST-V2
   TEST-V4
   TEST-EXPAND
   TEST-FILTER
   TEST-DERIVED
   TEST-SINGLETON-TARGET
   TEST-REJECTIONS
   TEST-REPEATED-TYPE
   TEST-REPEATED-CONTENT
   TEST-PROLOG-PLACE
   TEST-UTF16
   TEST-STARTS
   TEST-DECLARED
   TEST-FILL-THROWS
   TEST-CONSTANT-RESTRICTION
   TEST-VALUELESS-TERM
   TEST-SETTABLE
   TEST-SETTABLE-SETS
   TEST-SETLESS
   TEST-READ-RULES
   TEST-METADATA-SITE-TEXTS
   TEST-RESOLVE-SITE-TEXTS
   TEST-PAGES
   TEST-ARRAY-PAGE
   TEST-PIECE-PAGES
   TEST-PIECE-PLACES
   TEST-PIECE-THROWS
   TEST-DRAWN-PAGES
   TEST-RECORDS
   TEST-RESPONSE-REJECTIONS
   TEST-RESPONSE-SITE-TEXTS
   TEST-NULL-NAVIGATION
   TEST-EXPANDED-CALLS
   TEST-EXPANDED
   TEST-EXPANDED-RECORD
   TEST-CUT-LIST
   TEST-DEEP-CUT
   TEST-ENTITY-REJECTION
   TEST-DEEP-RECORD
   TEST-KEYS
   TEST-SHARED-NAMES
   TEST-REFORM-CALENDAR
   TEST-DATE-TIME
   TEST-TIME-OF-DAY
   TEST-COPY-KEY
   TEST-FOREIGN-NAVIGATION
   TEST-UNREACHED-PAIR
   TEST-SOURCES
   TEST-LOOKUPS
   TEST-WIRE-ROUND-TRIP
   TEST-WIRE-FORMS
   TEST-TARGET-TYPE
   TEST-DEEP-WIRE
   TEST-WIRE-REJECTIONS
   TEST-EACH-WIRED
   TEST-EACH-REJECTIONS
   TEST-MISSING-SAP
   TEST-MISSING-OVERRIDE
   TEST-OPERATIONS
   TEST-ACTION-FOR
   TEST-TYPE-FACTS
   TEST-BATCH-BODY
   TEST-BATCH-RESPONSES
   TEST-BATCH-PARTS
   TEST-PART-REJECTIONS
   TEST-OTHER-VALUE
   OUT @ VEC:DELETE
   LINK @ VEC:DELETE
   WHOLE @ VEC:DELETE
   PIECED @ VEC:DELETE
   DOC @ VEC:DELETE
   AFTER @ VEC:DELETE
   WIDE @ VEC:DELETE
   PAGE-SAID @ VEC:DELETE
   FILL-SAID @ VEC:DELETE
   DRAWN-PAGE @ VEC:DELETE
   DRAWN-ENVELOPE @ VEC:DELETE
   T-REPORT
   s" odata-test: ok" type cr ;

TEST-MAIN

;package
