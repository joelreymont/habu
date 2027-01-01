\ odata.f - package ODATA: an OData V2 or V4 service's $metadata document read
\ into a model of its entity sets, entity types, properties, keys, navigation
\ properties, annotations, and operations and their parameters, and its JSON
\ responses read by that model, its $batch requests written and their
\ responses read.
\ METADATA reads the document once and resolves every name it gives to the
\ record it names, so the accessors answer without checking. METADATA-INPUT
\ does the same for a document its fill gives, a quotation called with ctx and
\ a span as XML:INIT-INPUT calls it: it writes bytes into the span and answers
\ their count, 0 at the document's end; a count below 0 or past the span is
\ XML:E-RANGE, and a throw of the fill passes on. Below, METADATA is either
\ word. The version comes
\ from the Edmx namespace: V2 takes the CSDL 1.0, 1.1 and 2.0 namespaces, V4
\ Edmx Version 4.0 and 4.01; V3 is rejected. Complex types are kept as types
\ no set names; a singleton is read past but for its name and type, a V4
\ ActionImport or FunctionImport but for its name and target, and a V2
\ FunctionImport and a V4 Action or Function are kept as operations, so
\ ENTITY-SET answers none for a singleton's or an import's name. An
\ annotation is a namespace, a name and a text, kept on
\ entity types and properties, and on entity sets for a V2 attribute: a V2
\ attribute outside the CSDL namespaces, or a V4 Annotation whose value is one
\ constant or path attribute, or that has no value and no child element (its
\ text empty), inline or in an `<Annotations Target>` block,
\ its term's alias resolved through edmx:Include or a Schema's Alias. An
\ annotation with a Qualifier is not kept, nor one whose value is a Record, a
\ Collection or an element, but for a V4 Parameter's Core.OptionalParameter
\ (Org.OData.Core.V1) with no value attribute, inline or in an
\ `<Annotations>` block whose Target is the operation's qualified name, `/`
\ and the parameter's: for every overload, or with an overload's types in
\ parentheses after the name, aliases resolved, for that one, a bound
\ action's binding type, none for an unbound action and for a function each
\ parameter's in order, the binding one first; types no overload has
\ match none. An entity set's Capabilities.FilterRestrictions,
\ SortRestrictions, ReadRestrictions, UpdateRestrictions and
\ InsertRestrictions with no Qualifier, inline or in an `<Annotations>` block
\ whose Target is the container and the set, a V2 document's included, are
\ read for FILTERABLE?, SORTABLE?, READABLE?, UPDATABLE?, CREATABLE?,
\ FILTER-REQUIRED?, REQUIRED-IN-FILTER? and EACH-MISSING: each one's
\ Filterable, Sortable, Readable or Updatable, its
\ NonFilterableProperties, NonSortableProperties, NonUpdatableProperties or
\ NonInsertableProperties paths, FilterRestrictions' RequiresFilter and
\ RequiredProperties paths and InsertRestrictions' RequiredProperties paths,
\ every other member read past; so are, for EACH-MISSING, the
\ InsertRestrictions of each entry of the set's
\ Capabilities.NavigationRestrictions RestrictedProperties, for the navigation
\ its NavigationProperty names, as an attribute or an element, an entry naming
\ none read past. A set's restrictions of one term, and its entries' of one
\ navigation, combine member by member; a member given twice, by one of them
\ or two, is rejected. UPDATABLE? and CREATABLE? given no set, as for a
\ record a contained navigation holds, read no set's terms: the property's
\ own sap: attribute and Core terms decide.
\ A rejected document is E-METADATA with REASON text `L:C: expected X, found
\ Y; fix`: L:C is the line and byte column in the document, from 1, counted
\ as the XML reader counts its own, and a name, value or namespace URI from the
\ document is made visible, a name or value cut at 32 bytes with `...` after
\ it.
\ Duplicate names, names that resolve to nothing, an entity set whose type
\ has no Key and a key property of a type the version's key predicate cannot
\ hold are rejected; V4's holds an enumeration type and a type definition over
\ a type it holds. A binding or an association set End naming a set whose
\ type is outside the inheritance tree of the navigation's or the End's type
\ is rejected. A V4 key property whose type the document does not declare
\ loads, and KEY rejects any value for it. An import's target and a binding
\ parameter's type that resolve to nothing load, and OPERATION finds nothing
\ by them; a parameter of a type the document does not declare loads, and
\ CALL-ARGS and CALL-BODY reject any value for it. A body the XML reader rejects
\ throws the reader's code with its text, where METADATA-INPUT's found token
\ may end early in `...`, as an input reader's does when the bytes given so far
\ end in the token. In a document declared US-ASCII, METADATA rejects a byte
\ above 127 before any other fault, METADATA-INPUT the fault it reads first.
\ A rejected JSON response is
\ E-RESPONSE with text of the same form, L:C counted in the text JSON:PARSE
\ was given, or for EACH-RECORD as below.
\ No count, size or depth is limited but by memory, a count past 18 digits
\ aside.
\ A navigation's target depends on the source set: NAVIGATION-TARGET takes a
\ set and a navigation property of its type. A V4 binding's Target names an
\ entity set or a singleton; a binding to a singleton or along a containment
\ path leads to no set, and NAVIGATION-TARGET answers none for it.
\ TARGET-TYPE takes the navigation alone and answers the entity type of its
\ rows, the type WIRE-ENTITY writes a deep insert's rows of it by.
\ EACH-SOURCE calls a quotation with each set and navigation whose target is a
\ given set, in set then navigation order.
\ METADATA rejects a set, singleton, property or navigation name that is empty
\ or holds a byte other than an ASCII letter, a digit, `_` or a byte above 127.
\ PAGE reads a collection response by the model's version: V2
\ `{"d":[...]}` or `{"d":{"results":[...],"__count":"N","__next":"url"}}`,
\ V4 `{"value":[...],"@odata.count":N,"@odata.nextLink":"url"}`, 4.01's
\ `@count` and `@nextLink` the same members as `@odata.count` and
\ `@odata.nextLink`; other members are read past. It answers the records
\ array, the decoded next link written into the caller's vector, left empty
\ for none, and the count, none when absent. EACH-RECORD reads the same page
\ from a fill, which it calls with the given context as XML:INIT-INPUT calls
\ its own, a count outside its span being XML:E-RANGE, and runs a quotation on
\ each value of the records array, in order, parsed alone and lent for that
\ call; then it answers the link and the count as PAGE does, wherever in the
\ page they stand. It rejects what JSON:PARSE and PAGE reject, with their
\ codes, and passes a throw of the fill or the quotation on. A fault before
\ the records is thrown before the first is given, a later one after the
\ records before it. The L:C of a repeated name outside the records, and of a
\ fault PAGE rejects, is counted in the envelope, the page's text without what
\ stands between the records array's brackets. That of a fault in a record is
\ counted in the record's text: any past the first byte of an object, an array
\ or a string, and a malformed number, such as `1.` or `01`, or a literal cut
\ short, that white space, a comma or `]` follows. That of any other syntax
\ fault, which JSON:FEED rejects, is
\ counted in the page. A syntax fault's found part may be cut short.
\ COUNT-OPTION$ answers the query
\ option that asks for that count: V2 `$inlinecount=allpages`, V4
\ `$count=true`. V2? answers whether the model is a V2 service's.
\ EXPAND appends the $expand value of comma-separated paths of /-separated
\ navigation names: V2 the paths as given; V4 one tree, each navigation once
\ under its parent in the order first given,
\ `name($select=<children>;$expand=<children>)` for a navigation with
\ children, whose `$select` trims each record a path passes through as V2's
\ `$select` of the same paths does, left out when a path ends at it, and the
\ bare name for one with none. No name is checked against the model.
\ RECORD answers the record of a single-entity response: V2 `d`, V4 the
\ body. Both reject a missing records member, and PAGE a count that is no
\ non-negative integer and a V4 count or next link under both its names.
\ COPY-ENTITY writes the plain form of one record of a type. V2: `__metadata`
\ and `{"__deferred":...}` navigations are dropped, an expanded navigation's
\ `{"results":[...]}` is written as its array, and `/Date(ms)/`,
\ `/Date(ms+mmmm)/` or `/Date(ms-mmmm)/` in a member the type declares
\ Edm.DateTime or Edm.DateTimeOffset becomes UTC `YYYY-MM-DDThh:mm:ssZ` in the
\ reform calendar (Julian before 1582-10-15, Gregorian from it), as SAP writes
\ it, `.fff` before the Z when ms is no whole second, the offset's minutes taken
\ off; such a member holding anything else but null is rejected. In a member
\ the type declares Edm.Time, `PT[nH][nM][n[.f]S]`, one part at least, 24
\ hours at most, becomes the time of day `hh:mm:ss`, the seconds' fraction as
\ given, and the end of the day `24:00:00`; SAP's blank time, hours, minutes
\ and seconds in spaces and zeros with a space among them (`PT0 H  M  S`),
\ becomes null; such a member holding anything else but null is rejected.
\ V4: every member whose name holds `@` is dropped. An expanded record is
\ written by its navigation's target type, and a complex value, or each of a
\ collection of them, by its complex type; a complex member holding anything
\ else but null is rejected. Members the type does not declare are copied as
\ they stand. A record that is no object is rejected. A list the service cut
\ short is rejected, here and by EACH-EXPANDED for its navigation: a V2
\ results object holding `__next`, or a V4 record holding
\ `<list>@odata.nextLink` or 4.01 `<list>@nextLink`. V2 and V4 bodies of the
\ same records give the same members; a value both versions write in one JSON
\ form gives the same bytes.
\ COPY-KEY writes one record's key object, each key property of its type
\ once, in key order, with a string of the text KEY reads for it: a V2
\ Edm.DateTime, Edm.DateTimeOffset or Edm.Time member's text as COPY-ENTITY
\ writes it, another string decoded, a number or boolean as its JSON text;
\ other members are read past, and a record that is no object, a key member it
\ lacks or holds as null, an object or an array, and such a V2 member holding
\ a value COPY-ENTITY rejects or reads as null are rejected.
\ EACH-EXPANDED calls a quotation with each record a record's expanded
\ navigation holds, in order: none for an absent or null member or a V2
\ `{"__deferred":...}`, the object of a to-one navigation, and each element of
\ a to-many one's array of records or of a V2 one's `{"results":[...]}`. A
\ member holding anything else, an element that is no object included, is
\ rejected with the text COPY-ENTITY gives it, after the calls for the
\ elements before it; a record given that is no object is rejected as `an
\ object for the record`.
\ KEY appends to a vector an entity's key predicate from its key values'
\ text, each checked against its property's type and written in the version's
\ literal form, a V4 enumeration value as the type's qualified name and the
\ member names in single quotes, a V2 Edm.Time value as the time of day
\ `hh:mm[:ss[.f]]`: a value that does not fit its type is E-KEY, with REASON
\ text naming the property, its type and, for a type the document declares,
\ the value, thrown straight after the callback that gave it; a rejection
\ leaves the vector as it was.
\ WIRE-ENTITY writes the wire form of one plain record of a type, a request
\ body in the form the type's version writes each value (response.f cites the
\ JSON formats): V2 Edm.Int64, Edm.Decimal, Edm.Double, Edm.Single, Edm.Guid
\ and Edm.Time as strings, Edm.Byte, Edm.SByte, Edm.Int16 and Edm.Int32 as
\ numbers (Byte and SByte against the V2 JSON format, as SAP Gateway reads and
\ writes them: it rejects the string), `YYYY-MM-DDThh:mm:ss[.fff]Z` or a date
\ alone, midnight UTC, of an Edm.DateTime or Edm.DateTimeOffset member as
\ `/Date(ms)/` in the reform calendar, and `hh:mm:ss[.f]` of an Edm.Time one
\ as `PThhHmmMss[.f]S`; V4 every integer, decimal and floating type as a
\ number (the body of a request that does not set IEEE754Compatible=true),
\ INF, -INF and NaN as strings. An integer is taken as a number or a string
\ of its digits, a decimal or floating value as a number or a string of one;
\ other values are written as given once checked: Edm.String and
\ Edm.Boolean, Edm.Binary as standard base64 in V2 and base64url in V4,
\ Edm.Guid, and V4 Edm.Date, Edm.DateTimeOffset, Edm.TimeOfDay, Edm.Duration
\ and an enumeration's member name, a flags type's names joined by `,`. A
\ type definition's value is its underlying type's. A complex value is
\ written by its complex type, a collection's array element by element, and
\ a navigation's object, or a to-many one's array of objects, as a deep
\ insert of its target type, in V2 too as an array. Null is written for a
\ single-valued property not declared Nullable="false", and for an element
\ of a primitive collection whose property is not declared so. A member the
\ type lacks; a property of Edm.Stream, a geography or geometry type or
\ another type the version has no kind for here, or of a type the document
\ does not declare; null for a collection, for a property declared
\ Nullable="false", for a navigation and for an element of an array of
\ records; a value of the wrong JSON kind or one that does not parse as its
\ type; a navigation holding anything but what its multiplicity allows; and
\ a record that is no object are E-BODY, with REASON text `expected X, found
\ Y; fix` naming the member, its type and, for a value read, the value's
\ JSON text, cut at 32 bytes. A rejection leaves in the writer the
\ unfinished text written before it.
\ EACH-WIRED runs a quotation on each property a plain record of a set
\ names, at any depth, in text order, each nested record taken by the
\ type WIRE-ENTITY writes it by: given the property, the entity or complex
\ type of the record or complex value naming it, the set of the record it
\ belongs to, and the property's place. The set is the given one at the
\ root; for a record a navigation holds, the one NAVIGATION-TARGET answers
\ from the set of the record naming it, none when it answers none, as for
\ a V4 containment or a V2 association with no AssociationSet, or that
\ record has no set; none for a member of a complex value, and the complex
\ property itself has its record's. The place is valid only while the
\ quotation runs: the names of the navigations and
\ complex properties from the record down to it and the property's name,
\ joined by `.`, each one holding an array followed by `[i]`, i the
\ element's index from 0 (`Parent.Lines[1].Qty`). A navigation is not
\ given; a complex property is given, then each property its value names.
\ It rejects the record as WIRE-ENTITY does, with the same codes and texts,
\ after the calls for the members before the rejected one: a member
\ rejected by its name is not given, one rejected by its value is.
\ EACH-MISSING runs a quotation on each member a plain record of a set, a
\ create's body, leaves out that its record's list names, walking it as
\ EACH-WIRED does, with its rejections: the root's list is its set's
\ InsertRestrictions' RequiredProperties; a record a navigation holds takes
\ the navigation's own InsertRestrictions' RequiredProperties in the
\ NavigationRestrictions of the set of the record naming it, where they are
\ given, an empty Collection among them, else those of the set
\ NAVIGATION-TARGET answers from that set, by a V4 NavigationPropertyBinding
\ or a V2 AssociationSet; a complex value, and a record held by a record of
\ no set, have none.
\ Each is given at its record's close, after the calls for the records inside
\ it, in its list's order: the property, and the record's place as EACH-WIRED
\ forms it (`Lines[0]`), empty at the root, valid only while the quotation
\ runs. A path naming no property of the record's type, a navigation or a path
\ of several segments among them, is not given, nor is a member the record
\ holds as null.
\ KEY, WIRE-ENTITY, CALL-ARGS and CALL-BODY reject a string longer than the
\ MaxLength of its property or parameter, or else of the type definition
\ typing it, counted in Unicode code points, as a value that does not fit
\ its type.
\ DATE-TIME>MS answers the UTC milliseconds of a V2 Edm.DateTime or
\ Edm.DateTimeOffset JSON text, `/Date(ms)/`, `/Date(ms+mmmm)/` or
\ `/Date(ms-mmmm)/`, the offset's minutes taken off, and none for any other
\ text or a date outside the years 0 to 9999; MS>DATE-TIME appends
\ `/Date(ms)/`, the text V2 reads for them.
\ OTHER-VALUE? answers whether two JSON values of a property are known to
\ differ as values of its type, false whenever that is not known. Two nulls
\ are one, and a null and a value other. Edm.Byte, SByte, Int16, Int32 and
\ Int64 compare as the integers WIRE-ENTITY reads, a JSON number or a string
\ of one, so an Int32 1.0 is not known; Edm.Decimal by exact value, a JSON
\ number or a string of one, so 1, 1.0 and "1.000" are one; Edm.Boolean
\ exactly, Edm.String exactly once decoded and Edm.Guid in any ASCII case.
\ Edm.Date, DateTime and DateTimeOffset compare by the instant to the
\ millisecond, a digit past it dropped: `/Date(ms)/` as DATE-TIME>MS reads
\ it, an ISO 8601 text in V2 as WIRE-ENTITY reads it, in the reform
\ calendar, and in V4 a date at its midnight UTC or a timestamp with
\ seconds, its offset applied, in the Gregorian; a V4 timestamp without
\ seconds is not known. Edm.Time and TimeOfDay compare by the whole
\ second: V2's duration as COPY-ENTITY reads it, or `hh:mm[:ss[.f]]`,
\ `24:00:00` the end of the day. A text its type's reading rejects is not
\ known, nor is a value of any other type: Edm.Double and Single, Duration,
\ Binary, an enumeration, a complex type and a type the document does not
\ declare. A type definition's values compare as its underlying type's.
\ FILTER-PATHS runs a quotation on each property path a V2 or V4 $filter
\ value, decoded, names, in text order, a path named twice given twice; it
\ reads no model. A path is names joined by `/`, given as written: a segment
\ holding `.` is a type cast, and a token of one segment holding `.` a
\ qualified name, no path. A string `'...'` (`''` a quote in it), a typed
\ literal's prefix before its string (`datetime'...'`), a name before `(` (a
\ function, whose path before its last `/` is named), the words `eq ne gt ge
\ lt le and or not add sub mul div divby mod has in null true false INF -INF
\ NaN`, a number, date or time and a GUID are no paths. A lambda
\ `path/any(v:e)` or `path/all(v:e)` names path, and in e a path starting
\ with v names it with v replaced by path; `$it/X` names X, and `X/$count`
\ names X. An unterminated string, unbalanced parentheses, a lambda with no
\ `v:`, a `$` name but `$it` or a path's last `$count`, an alias `@name`,
\ whose value, a query option of its own, may name any path, and any byte
\ those rules do not read are E-FILTER, with REASON text
\ `1:C: expected X, found Y; fix`, C the byte column from 1, after the paths
\ before it were given.
\ OPERATION answers an operation by its name: V2 the function import, given
\ no type; V4 the action or function, its name simple or qualified by its
\ Schema's namespace or alias, bound to the given entity type or else to its
\ nearest base type that has one, or, given none, the one the import of that
\ name targets, else the unbound one of that name; none when no operation,
\ or more than one, has that name and binding, as overloads of an unbound
\ function do, asked for by their own name or an import's.
\ COLLECTION-OPERATION answers, by the same names and rules, the operation
\ bound to a collection of the given entity type or else of its nearest base
\ type that has one. A V4 bound operation's first parameter binds it: one of
\ a collection to the collection's element type, which only
\ COLLECTION-OPERATION finds it by; one of a complex type, or of a type the
\ document does not declare, to no type either is given.
\ OPERATION-METHOD$ answers its HTTP method: V2 its m:HttpMethod, GET when
\ absent; V4 POST for an action, GET for a function.
\ ACTION-FOR answers the entity type a V2 function import's sap:action-for
\ names, resolved as an entity set's EntityType is: the type of the one
\ record the import acts on, whose key its parameters give. It answers none
\ for an import without the attribute or with it empty, and for a V4
\ operation, whose binding is its first parameter. A sap:action-for naming
\ no entity type the document declares, or a complex type, is rejected.
\ EACH-PARAMETER calls a quotation with each parameter but the binding one,
\ in declared order; PARAMETER-NAME$, PARAMETER-TYPE$ and
\ PARAMETER-NULLABLE? answer its Name, Type and Nullable; absent, Nullable is
\ true in V4 and false in V2, whose CSDL gives a Parameter none and whose SAP
\ services mark an optional one Nullable="true".
\ ENTITY-TYPE-NAME$ answers an entity or complex type's Name, unqualified.
\ TOKENED? answers whether a property of a type or of a base type, a key
\ property included, is declared ConcurrencyMode="Fixed", V2's mark of a
\ property its ETag covers; V4 marks those in a set's
\ Core.OptimisticConcurrency, which is not read.
\ CALL-ARGS appends a V2 function import's arguments as a query
\ `Name=literal&...`, or a V4 function's as `(Name=literal,...)`, from an
\ object of parameter names to plain values as WIRE-ENTITY takes them: each
\ value given, in the parameters' order, and for a V4 function `null` for
\ each parameter not given but one annotated Core.OptionalParameter, which
\ OData 4.01 alone lets a call leave out, and which is left out; each value
\ in its type's URI literal form as KEY writes it, percent-encoded, an
\ integer in its shortest form, a V2 Edm.DateTime or Edm.DateTimeOffset date
\ alone as its midnight, and null as `null`. A V2 function import's nullable
\ parameter not given is left out. CALL-BODY writes a V4 action's body, an
\ object of the values given in the parameters' order, each as WIRE-ENTITY
\ writes a property of its parameter's type; a parameter not given that is
\ nullable or annotated Core.OptionalParameter is left out. A value not of
\ its type is rejected with WIRE-ENTITY's text;
\ so are, with E-BODY and text of the same form, a value that is no object,
\ a member naming no parameter, a missing parameter that is not nullable or
\ is a V4 function's of a collection type, unless a V4 one annotated
\ Core.OptionalParameter, CALL-ARGS of a V4 action or of a value of a
\ complex, collection, entity, Edm.Stream, geography or geometry type, and
\ CALL-BODY of anything but a V4 action or of a value of an entity,
\ Edm.Stream, geography or geometry type. A rejection by CALL-ARGS leaves
\ the vector as it was;
\ CALL-BODY rejects all but a value before writing, and a value as
\ WIRE-ENTITY does.
\ BATCH-BODY appends a $batch request body of one changeset holding a
\ vector's parts in order, each a `part` of a method, a path relative to the
\ service root, a JSON body and an If-Match value, the last two empty for
\ none: each an `application/http` request with `Content-Transfer-Encoding:
\ binary` and a Content-ID of its index from 1, sending `Accept:
\ application/json`, `Content-Type: application/json` and its Content-Length
\ with a body, and If-Match where given, in the multipart/mixed form V2 and
\ V4 share. The caller sends `Content-Type: multipart/mixed; boundary=` and
\ the boundary it gave, which must be 1 to 59 ASCII letters, digits and
\ `'+-._`, so that it and the changeset's stand unquoted within RFC 2046's
\ 70 bytes, and stand in no part's path or body; nothing checks it. The
\ changeset's boundary is the given one with `changeset_` before it,
\ `_changeset_` for one starting with `c`. An empty vector, and a method but
\ POST, PATCH, MERGE, PUT and DELETE, are E-BODY with text of WIRE-ENTITY's
\ form, thrown before anything is written.
\ EACH-BATCH-RESPONSE reads a $batch response from the number of parts its
\ request sent, its Content-Type and body, and calls a quotation with each
\ response's request number, HTTP status, ETag, empty for none, and body, in
\ the body's order, which a V4 service need not keep: one call per part of
\ its one changeset, numbered by the Content-ID header in the part's own
\ head, 0 for none, or one, numbered 0, for the single response a failed
\ changeset is answered with. A Content-ID in an embedded HTTP response's
\ head is not read, and nothing checks that every part has one. It reads the
\ whole response before the first call; one of another form, a changeset
\ part's Content-ID that is not digits for a number from 1 to the number of
\ parts sent, or that two parts share, among them, is E-RESPONSE, L:C
\ counted in the body, and none for the Content-Type.
\ EACH-BATCH-PART reads a $batch response as EACH-BATCH-RESPONSE does and
\ gives each response's head, the header lines of its HTTP response after
\ the status line, as sent, in place of its ETag.
\ PART-HEADER answers the trimmed value of the first header in such a head
\ whose name is the given one in any case, and true, or an empty text and
\ false for none; a line that is no `name: value` header, a folded one included,
\ or a value holding CR, LF or NUL is E-RESPONSE, L:C counted in the head.
\ STORAGE CLASS. CALLER-OWNED: the model lives in the arena METADATA is given
\ and is freed with it; a rejection leaves partial records there until the
\ caller resets or releases it. METADATA's scratch, its table of names and its
\ XML reader are freed before it returns on every path. Of the document they
\ hold only names and places; METADATA-INPUT holds the bytes the fill has
\ given from about the last tag or text on, twice, and never the whole
\ document. EACH-PROPERTY's and EACH-NAVIGATION's scratch, a cell for the type and
\ each base type, and NAVIGATION-TARGET's, two cells, are freed before they
\ return on every path, the callback's throw included. The model also holds,
\ in the caller's arena, an index of the names of its sets and members, at
\ most 16 cells for each set and member and 9 more, and a map of navigation
\ targets sized once by its bindings and association set Ends, the 32-byte
\ SHA-256 of each type's and set's content, and for each
\ operation a complex type record no Schema declares, which owns its
\ parameters' property records, and a V2 import's sap:action-for text;
\ ACTION-FOR, ENTITY-TYPE-NAME$ and TOKENED? take no scratch. The model is
\ read-only once METADATA returns, so tasks may read it together; the arena's
\ one-task rule covers METADATA. The source bytes are not kept.
\ PAGE and RECORD answer values of the caller's body, which borrow its text;
\ PAGE's scratch, COPY-ENTITY's and COPY-KEY's are freed before they return
\ on every path. EACH-RECORD's, a piece of 16 KiB, the longest record and the
\ page's text outside the records, whose other members it holds whole, is
\ freed before it returns on every path, a throw of the fill or the quotation
\ included. So are WIRE-ENTITY's, its frames and a vector for the
\ texts it writes, CALL-BODY's, the same as WIRE-ENTITY's, and
\ CALL-ARGS's, the key predicate's record and a vector for the texts it
\ reads. EACH-WIRED's scratch, and EACH-MISSING's, WIRE-ENTITY's, a writer
\ whose text holds one event's at a time and the place's text, is freed
\ before it returns on every path, the quotation's throw included: each
\ keeps a frame and a part of the place for each open container, and no
\ text for a record.
\ EXPAND takes no scratch; its work grows with the square of the paths'
\ count times their depth and length. FILTER-PATHS's scratch, a
\ byte and a cell for each open parenthesis and one cell more, each open
\ lambda's variable, `:` and path, and the path being given, which lives
\ until the quotation returns, is freed before it returns on every path, the
\ quotation's throw included. BATCH-BODY takes no scratch.
\ EACH-BATCH-RESPONSE and EACH-BATCH-PART take a byte for each part sent
\ from the heap, freed before they return on every path, the quotation's
\ throw included; the ETag, head and body they give borrow the body's text,
\ and PART-HEADER's value the head's. OTHER-VALUE? takes from the heap
\ each escaped string's decoded text, an Edm.Decimal's two numbers and a V2
\ date's text written back, freed before it returns on every path. No
\ module state.
require src/lib/odata/metadata.f
require src/lib/odata/response.f
require src/lib/odata/key.f
require src/lib/odata/expand.f
require src/lib/odata/filter.f

package ODATA
seal-package
;package
