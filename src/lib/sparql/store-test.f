\ The store description's rejections through READ-STORE, each with its
\ place and fix.

require src/lib/test/assert.f
require src/lib/reason.f
require src/lib/sparql/store.f
require src/lib/vector.f
require src/lib/json/read.f

package SPARQL

\ Reads the description text, which must outlive the store.
: READ-STORE ( str ^ARENA:arena -- ^store )
   {: text:str arena :}
   arena ARENA:NEW-IN {: work:^ :}
   [: text arena work READ-IN ;] [: work ARENA:RELEASE ;] finally ;

: ST-PART ( ^VEC:vector<u8> str -- ) {: out:^ text:str :}
   text out VEC:APPEND ;

: ST-TEXT ( ^VEC:vector<u8> -- str ) {: out:^ :}
   out 0 VEC:AT out VEC:COUNT >str ;

: ST-NEW ( ^ARENA:arena -- ^VEC:vector<u8> )
   ARENA:ALLOCATOR 0 [type] u8 VEC:NEW ;

: ST-READ-REJECTS ( str str ^ARENA:arena -- )
   {: text:str want:str arena :}
   [: text arena READ-STORE drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER REASON:TEXT$ want T$=
   REASON:RELEASE ;

\ The source text inside a description with one shape, `id`.
: ST-SOURCE-REJECTS ( str str ^ARENA:arena -- )
   {: text:str want:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\"," ST-PART
   out s\" \"out\": \"o\"}}, \"sources\": [" ST-PART
   out text ST-PART  out s" ]}" ST-PART
   out ST-TEXT want arena ST-READ-REJECTS ;

: TEST-STORE-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a missing member is rejected at the object's end" T-LABEL
   s\" {\"shapes\": {}, \"sources\": []}"
   s" 1:29: expected a member `bytes`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s" bytes is a whole number above 0" T-LABEL
   s\" {\"bytes\": 0, \"shapes\": {}, \"sources\": []}"
   s" 1:11: expected a whole number of bytes above 0, found `0`; give the largest answer in bytes"
   arena ST-READ-REJECTS
   s\" {\"bytes\": \"1\", \"shapes\": {}, \"sources\": []}"
   s\" 1:11: expected a whole number of bytes above 0, found `\"1\"`; give the largest answer in bytes"
   arena ST-READ-REJECTS
   s" a shape's in is a string" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": 1, \"out\": \"o\"}}, \"sources\": []}"
   s" 1:38: expected a string, found `1`; write the value as a JSON string"
   arena ST-READ-REJECTS ;

\ The shapes text inside a description with no sources.
: ST-SHAPES-REJECT ( str str ^ARENA:arena -- )
   {: text:str want:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {" ST-PART
   out text ST-PART  out s\" }, \"sources\": []}" ST-PART
   out ST-TEXT want arena ST-READ-REJECTS ;

: TEST-HOLDS-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" holds is uri or an array of datatype IRIs" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"iri\"}"
   s\" 1:64: expected `uri` or an array of datatype IRIs, found `\"iri\"`; write \"uri\" or list the datatypes the shape holds"
   arena ST-SHAPES-REJECT
   s" a held datatype is an IRI" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": [\"x:d\", \"a\\\"b\"]}"
   s\" 1:72: expected a datatype IRI, found `\"a\\\"b\"`; write the IRI without spaces, control bytes or any of \" \\ < > { } | ^ `"
   arena ST-SHAPES-REJECT ;

: TEST-WITHIN-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a part is within a declared shape" T-LABEL
   s\" \"p\": {\"within\": \"no\"}"
   s\" 1:41: expected the name of a shape in `shapes`, found `\"no\"`; declare the shape in `shapes` or name a declared one"
   arena ST-SHAPES-REJECT
   s" a chain of within ends" T-LABEL
   s\" \"p\": {\"within\": \"q\"}, \"q\": {\"within\": \"p\"}"
   s\" 1:41: expected the name of a shape whose chain of `within` ends, found `\"q\"`; break the cycle of `within` the name leads into"
   arena ST-SHAPES-REJECT
   s\" \"p\": {\"within\": \"p\"}"
   s\" 1:41: expected the name of a shape whose chain of `within` ends, found `\"p\"`; break the cycle of `within` the name leads into"
   arena ST-SHAPES-REJECT ;

\ Parts named before their parents.
: TEST-NESTED ( ^ARENA:arena -- ) {: arena :}
   s" a part may be within a part" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"a\": {\"within\": \"b\"}, \"b\": {\"within\": \"c\"}, \"c\": {\"in\": \"i\", \"out\": \"o\", \"type\": \"t\", \"day\": \"d\"}}, \"sources\": []}"
   arena READ-STORE STORE-SHAPES @ {: shapes:^ :}
   shapes 0 VEC:AT {: a:^ :}
   a SHAPE-PARENT @ 1 T=  a SHAPE-ROOT @ 2 T=
   a SHAPE-IN @ s" i" T$=  a SHAPE-OUT @ s" o" T$=
   a SHAPE-TYPE @ s" t" T$=  a SHAPE-DAY @ s" d" T$=
   shapes 1 VEC:AT SHAPE-ROOT @ 2 T=
   shapes 2 VEC:AT SHAPE-PARENT @ -1 T= ;

: TEST-SLOT-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a source's from is a string" T-LABEL
   s\" {\"from\": 1}"
   s" 1:77: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a slot has one of col, term and cols" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {}}"
   s" 1:103: expected one of `col`, `term` and `cols`, found `}`; give a column with `col` and `shape`, a constant `term`, or columns in `cols`"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s" 1:167: expected one of `col`, `term` and `cols`, found `}`; give a column with `col` and `shape`, a constant `term`, or columns in `cols`"
   arena ST-SOURCE-REJECTS
   s" a column has a shape" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\"}}"
   s" 1:113: expected a `shape` beside `col`, found `}`; name the column's shape in `shape`"
   arena ST-SOURCE-REJECTS
   s" a column is a string" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": 1, \"shape\": \"id\"}}"
   s" 1:110: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a slot's shape is declared" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"no\"}}"
   s\" 1:124: expected the name of a shape in `shapes`, found `\"no\"`; declare the shape in `shapes` or name a declared one"
   arena ST-SOURCE-REJECTS
   s" a slot's unique is a boolean" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"unique\": 1}}"
   s" 1:140: expected true or false, found `1`; write the value as a JSON boolean"
   arena ST-SOURCE-REJECTS
   s" a slot's notnull is a boolean" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"notnull\": 1}}"
   s" 1:141: expected true or false, found `1`; write the value as a JSON boolean"
   arena ST-SOURCE-REJECTS
   s" a slot is an object" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": 1}"
   s" 1:102: expected an object, found `1`; write it as a JSON object"
   arena ST-SOURCE-REJECTS
   s" a term slot has no shape, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"shape\": \"id\"}}"
   s\" 1:151: expected no `shape` on a term slot, found `\"id\"`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"shape\": \"id\", \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s\" 1:112: expected no `shape` on a term slot, found `\"id\"`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" a term slot has no unique, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"unique\": true}}"
   s" 1:152: expected no `unique` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"unique\": true, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s" 1:113: expected no `unique` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" a term slot has no notnull, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"notnull\": true}}"
   s" 1:153: expected no `notnull` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"notnull\": true, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s" 1:114: expected no `notnull` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" a term slot has no key, in either order" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s" 1:194: expected no `key` on a term slot, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"key\": {\"col\": \"k\", \"set\": \"k\"}, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}]}"
   s" 1:155: expected no `key` on a term slot, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS ;

: TEST-COLS-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" cols has no col or term beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"cols\": []}}"
   s\" 1:110: expected no `col` or `term` beside `cols`, found `\"c\"`; remove it: `cols` names each column"
   arena ST-SOURCE-REJECTS
   s" cols has no key beside it" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"key\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:167: expected no `key` beside `cols`, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s" cols has no unique beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"unique\": true}}"
   s" 1:125: expected no `unique` beside `cols`, found `true`; remove `unique`: it belongs on a column slot or a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" cols has no notnull beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"notnull\": true}}"
   s" 1:126: expected no `notnull` beside `cols`, found `true`; remove `notnull`: it belongs on a column slot"
   arena ST-SOURCE-REJECTS
   s" cols has no shape beside it, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"shape\": \"id\"}}"
   s\" 1:124: expected no `shape` beside `cols`, found `\"id\"`; remove it: each column of `cols` names its shape"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"shape\": \"id\", \"cols\": []}}"
   s\" 1:112: expected no `shape` beside `cols`, found `\"id\"`; remove it: each column of `cols` names its shape"
   arena ST-SOURCE-REJECTS
   s" cols is an array of two columns or more" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": 1}}"
   s" 1:111: expected an array of columns, found `1`; list the columns as objects with `col` and `shape`"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\", \"shape\": \"id\"}]}}"
   s" 1:111: expected at least two columns, found `[`; give one column as a slot with `col` and `shape`"
   arena ST-SOURCE-REJECTS
   s" a column of cols has col and shape" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\"}, 1]}}"
   s\" 1:123: expected a column with `col` and `shape`, found `}`; write the column as {\"col\": c, \"shape\": name}"
   arena ST-SOURCE-REJECTS
   s" a column of cols has no key" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"c\", \"set\": \"s\"}}, 1]}}]}"
   s" 1:192: expected no `key` in a column of `cols`, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s" a column of cols has no notnull" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\", \"shape\": \"id\", \"notnull\": true}, 1]}}"
   s" 1:151: expected no `notnull` in a column of `cols`, found `true`; remove `notnull`: a column of `cols` is NULL where another holds the value"
   arena ST-SOURCE-REJECTS
   s" a column slot has no only" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"only\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:183: expected no `only` outside a column of `cols`, found `{`; remove `only`: it belongs on a column of `cols`"
   arena ST-READ-REJECTS
   s" cols has no only beside it" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"only\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:168: expected no `only` beside `cols`, found `{`; remove `only`: it belongs on a column of `cols`"
   arena ST-READ-REJECTS
   s" a column slot has no pair" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"pair\": {\"col\": \"c\", \"call\": \"f\"}}}"
   s" 1:138: expected no `pair` outside a column of `cols`, found `{`; remove `pair`: it belongs on a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" cols has no pair beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"pair\": {\"col\": \"c\", \"call\": \"f\"}}}"
   s" 1:123: expected no `pair` beside `cols`, found `{`; remove `pair`: it belongs on a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" a column's only names a declared key set" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"only\": {\"col\": \"k\", \"set\": \"no\"}}, {\"col\": \"b\", \"shape\": \"id\"}]}}]}"
   s\" 1:213: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS ;

: TEST-NOTNULL ( ^ARENA:arena -- ) {: arena :}
   s" a column's notnull is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"notnull\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": false}}]}"
   arena READ-STORE STORE-SOURCES @ 0 VEC:AT {: src:^ :}
   src SOURCE-S @ @ SLOT-NOTNULL? TTRUE
   src SOURCE-O @ @ SLOT-NOTNULL? TFALSE ;

: TEST-UNSCOPED ( ^ARENA:arena -- ) {: arena :}
   s" a source's unscoped is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}"
   arena READ-STORE STORE-SOURCES @ 0 VEC:AT
   SOURCE-ORIGIN @ ORIGIN-UNSCOPED @ s" u" T$=
   s" a source's unscoped is a string" T-LABEL
   s\" {\"from\": \"f\", \"unscoped\": 1}"
   s" 1:94: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" the sources of one from give one unscoped" T-LABEL
   s\" {\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"f\", \"unscoped\": \"v\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:363: expected the `unscoped` of the other sources of its `from`, found `}`; give every source of this `from` the same `unscoped`, or none"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:346: expected the `unscoped` of the other sources of its `from`, found `}`; give every source of this `from` the same `unscoped`, or none"
   arena ST-SOURCE-REJECTS
   s" sources of one from between another's agree" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"g\", \"unscoped\": \"w\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}"
   arena READ-STORE STORE-SOURCES @ 2 VEC:AT
   SOURCE-ORIGIN @ ORIGIN-UNSCOPED @ s" u" T$=
   s" sources of one from between another's differ" T-LABEL
   s\" {\"from\": \"f\", \"unscoped\": \"u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"g\", \"unscoped\": \"w\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"f\", \"unscoped\": \"v\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:512: expected the `unscoped` of the other sources of its `from`, found `}`; give every source of this `from` the same `unscoped`, or none"
   arena ST-SOURCE-REJECTS ;

: TEST-ROWS-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a source's rows is an object" T-LABEL
   s\" {\"from\": \"f\", \"rows\": 1}"
   s\" 1:90: expected an object {\"from\": F, \"where\": c}, found `1`; write `rows` as a JSON object"
   arena ST-SOURCE-REJECTS
   s" a rows member is a string that is not empty" T-LABEL
   s\" {\"from\": \"f\", \"rows\": {\"from\": \"\", \"where\": \"ok\"}}"
   s\" 1:99: expected an object {\"from\": F, \"where\": c} of two strings that are not empty, found `\"\"`; give `rows` a FROM item in `from` and its boolean column in `where`"
   arena ST-SOURCE-REJECTS ;

: TEST-TERM-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a graph is null or a uri term" T-LABEL
   s\" {\"from\": \"f\", \"graph\": 1}"
   s" 1:91: expected null or a term of type `uri`, found `1`; write null for the default graph or a uri term"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": {\"type\": \"literal\", \"value\": \"g\"}}"
   s" 1:91: expected null or a term of type `uri`, found `{`; write null for the default graph or a uri term"
   arena ST-SOURCE-REJECTS
   s" a term is a uri or a literal" T-LABEL
   s\" {\"from\": \"f\", \"graph\": {\"type\": \"bnode\", \"value\": \"g\"}}"
   s\" 1:100: expected `uri` or `literal`, found `\"bnode\"`; write a uri or a literal term"
   arena ST-SOURCE-REJECTS
   s" a term's value is a string" T-LABEL
   s\" {\"from\": \"f\", \"graph\": {\"type\": \"uri\", \"value\": 1}}"
   s" 1:116: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a term's string holds no U+0000" T-LABEL
   s\" {\"from\": \"f\", \"graph\": {\"type\": \"uri\", \"value\": \"a\\u0000\"}}"
   s\" 1:116: expected a string without U+0000, found `\"a\\u0000\"`; remove U+0000 from the string: PostgreSQL text cannot hold it"
   arena ST-SOURCE-REJECTS
   s" a literal has one of datatype and xml:lang" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"d\", \"xml:lang\": \"en\"}}}"
   s" 1:178: expected a literal with one of `datatype` and `xml:lang`, found `}`; remove one of the two"
   arena ST-SOURCE-REJECTS
   s" a literal's datatype is a string" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": 1}}}"
   s" 1:157: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a literal's datatype is not xsd:string" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#string\"}}}"
   s\" 1:157: expected a datatype other than xsd:string, found `\"http://www.w3.org/2001/XMLSchem...`; remove `datatype`: a plain literal is an xsd:string"
   arena ST-SOURCE-REJECTS
   s" a literal's datatype is an IRI" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"a\\\"b\"}}}"
   s\" 1:157: expected a datatype IRI, found `\"a\\\"b\"`; write the IRI without spaces, control bytes or any of \" \\ < > { } | ^ `"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"a\\\\b\"}}}"
   s\" 1:157: expected a datatype IRI, found `\"a\\\\b\"`; write the IRI without spaces, control bytes or any of \" \\ < > { } | ^ `"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"a b\"}}}"
   s\" 1:157: expected a datatype IRI, found `\"a b\"`; write the IRI without spaces, control bytes or any of \" \\ < > { } | ^ `"
   arena ST-SOURCE-REJECTS
   s" a literal's xml:lang is in lower case" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"xml:lang\": \"EN\"}}}"
   s\" 1:157: expected a language tag in lower case, found `\"EN\"`; write it in lower case"
   arena ST-SOURCE-REJECTS
   s" a literal's datatype is not rdf:langString" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"datatype\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#langString\"}}}"
   s\" 1:157: expected a datatype other than rdf:langString, found `\"http://www.w3.org/1999/02/22-rd...`; replace `datatype` with `xml:lang`: a literal with a language has no datatype"
   arena ST-SOURCE-REJECTS
   s" a literal's xml:lang is a language tag" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"xml:lang\": \"e1-us\"}}}"
   s\" 1:157: expected a language tag: letters, then letters or digits after each -, found `\"e1-us\"`; write a tag such as en or en-gb"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\", \"xml:lang\": \"en-\"}}}"
   s\" 1:157: expected a language tag: letters, then letters or digits after each -, found `\"en-\"`; write a tag such as en or en-gb"
   arena ST-SOURCE-REJECTS
   s" a uri has no datatype or xml:lang" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\", \"datatype\": \"d\"}}}"
   s\" 1:153: expected no `datatype` or `xml:lang` on a uri, found `\"d\"`; remove it: a literal has one, a uri none"
   arena ST-SOURCE-REJECTS
   s" a term has no other member" T-LABEL
   s\" {\"from\": \"f\", \"graph\": {\"type\": \"uri\", \"value\": \"v\", \"note\": \"x\"}}"
   s\" 1:121: expected `type`, `value`, `datatype` or `xml:lang`, found `\"note\"`; remove the member: a term has no other"
   arena ST-SOURCE-REJECTS ;

\ A source whose `p` is the term text.
: ST-P-SOURCE ( ^VEC:vector<u8> str -- ) {: out:^ term:str :}
   out s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\"," ST-PART
   out s\" \"shape\": \"id\"}, \"p\": {\"term\": " ST-PART
   out term ST-PART
   out s\" }, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}" ST-PART ;

\ Records of two sources whose `p` terms are a and b give one `p` text.
: ST-SAME-P ( str str ^ARENA:arena -- ) {: a:str b:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\"," ST-PART
   out s\" \"out\": \"o\"}}, \"sources\": [" ST-PART
   out a ST-P-SOURCE  out s" , " ST-PART  out b ST-P-SOURCE
   out s" ]}" ST-PART
   out ST-TEXT arena READ-STORE {: store:^ :}
   store 0 P-TEXT store 1 P-TEXT T$= ;

\ A term with an escape is written by WRITTEN-TERM$, one without by
\ PLAIN-TERM$; terms are one exactly when their texts are equal.
: TEST-ESCAPED-TERMS ( ^ARENA:arena -- ) {: arena :}
   s" a uri with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"uri\", \"value\": \"urn:ab\"}"
   s\" {\"type\": \"uri\", \"value\": \"urn:a\\u0062\"}"
   arena ST-SAME-P
   s" a literal's escapes of one byte give one text" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"a\\nb\"}"
   s\" {\"type\": \"literal\", \"value\": \"a\\u000ab\"}"
   arena ST-SAME-P
   s" a tagged literal with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"ab\", \"xml:lang\": \"en\"}"
   s\" {\"type\": \"literal\", \"value\": \"a\\u0062\", \"xml:lang\": \"en\"}"
   arena ST-SAME-P
   s" a typed literal with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"12\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}"
   s\" {\"type\": \"literal\", \"value\": \"1\\u0032\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}"
   arena ST-SAME-P ;

: TEST-KEY-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" keys is an object" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": 1, \"sources\": []}"
   s" 1:36: expected an object of key sets, found `1`; name each key set in `keys`"
   arena ST-READ-REJECTS
   s" a key set is an object" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": 1}, \"sources\": []}"
   s" 1:42: expected a key set, found `1`; give the key set as an object with `type` and `values`"
   arena ST-READ-REJECTS
   s" a key set has a type and values" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"values\": {}}}, \"sources\": []}"
   s" 1:55: expected a member `type`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\"}}, \"sources\": []}"
   s" 1:54: expected a member `values`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s" a key set's values is an object of strings" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": 1}}, \"sources\": []}"
   s" 1:66: expected an object of constants and their keys, found `1`; map each IRI or string to the SQL array literal of its keys"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": 1}}}, \"sources\": []}"
   s" 1:76: expected a string, found `1`; write the value as a JSON string"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{\\u0000}\"}}}, \"sources\": []}"
   s\" 1:76: expected a string without U+0000, found `\"{\\u0000}\"`; remove U+0000 from the string: PostgreSQL text cannot hold it"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"ab}\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"ab}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{a\\\\}\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{a\\\\}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{ }\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{ }\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{{1}}\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{{1}}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{a,}\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{a,}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{a}b\"}}}, \"sources\": []}"
   s\" 1:76: expected a one-dimensional SQL array literal, found `\"{a}b\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-READ-REJECTS
   s" a key set's values hold one-dimensional array literals" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:a\": \"{\\\"a,\\\\\\\"}\\\",c}\"}}}, \"sources\": []}"
   arena READ-STORE STORE-KEYS @ 0 VEC:AT s" urn:a" KEYS$ s\" {\"a,\\\"}\",c}" T$=
   s" a key's set is declared" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"k\", \"set\": \"no\"}}}]}"
   s\" 1:202: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS
   s" a keyed slot's shape holds IRIs or literals" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s" 1:182: expected no `key` on a slot whose shape holds any term, found `{`; give the slot a shape that holds IRIs or literals"
   arena ST-READ-REJECTS ;

\ Members the format does not name, out of order or repeated, each
\ rejected at its key.
: TEST-MEMBER-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" an unknown top-level member is rejected" T-LABEL
   s\" {\"bytes\": 1, \"shape\": {}, \"sources\": []}"
   s\" 1:14: expected `bytes`, `shapes`, `keys` or `sources`, found `\"shape\"`; remove the member: a description has no other"
   arena ST-READ-REJECTS
   s" an unknown source member is rejected" T-LABEL
   s\" {\"form\": \"f\"}"
   s\" 1:69: expected `from`, `unscoped`, `rows`, `graph`, `s`, `p` or `o`, found `\"form\"`; remove the member: a source has no other"
   arena ST-SOURCE-REJECTS
   s" an unknown slot member is rejected" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"uniq\": true}}"
   s\" 1:130: expected `col`, `shape`, `term`, `cols`, `key`, `only`, `pair`, `unique` or `notnull`, found `\"uniq\"`; remove the member: a slot has no other"
   arena ST-SOURCE-REJECTS
   s" sources comes after shapes" T-LABEL
   s\" {\"bytes\": 1, \"sources\": [], \"shapes\": {}}"
   s\" 1:14: expected `shapes` before `sources`, found `\"sources\"`; move `shapes` before `sources`: a source names its shapes"
   arena ST-READ-REJECTS
   s" keys comes before sources" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"sources\": [], \"keys\": {}}"
   s\" 1:43: expected `keys` and `shapes` before `sources`, found `\"keys\"`; move the member before `sources`: a source names its shapes and key sets"
   arena ST-READ-REJECTS
   s" a repeated member is rejected" T-LABEL
   s\" {\"bytes\": 1, \"bytes\": 2, \"shapes\": {}, \"sources\": []}"
   s\" 1:14: expected each member once, found `\"bytes\"`; remove the repeated member, keeping one"
   arena ST-READ-REJECTS
   s" a repeated key set name is rejected" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {}}, \"k\": {\"type\": \"t\", \"values\": {}}}, \"sources\": []}"
   s\" 1:71: expected each member once, found `\"k\"`; remove the repeated member, keeping one"
   arena ST-READ-REJECTS
   s" a key set's first repeated constant is rejected at its second place" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\", \"values\": {\"urn:b\": \"{1}\", \"urn:a\": \"{2}\", \"urn:b\": \"{3}\", \"urn:a\": \"{4}\"}}}, \"sources\": []}"
   s\" 1:99: expected each member once, found `\"urn:b\"`; remove the repeated member, keeping one"
   arena ST-READ-REJECTS
   s" a repeated shape name is rejected" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"id\": {\"in\": \"i\", \"out\": \"o\"}"
   s\" 1:56: expected each member once, found `\"id\"`; remove the repeated member, keeping one"
   arena ST-SHAPES-REJECT
   s" bytes has no fraction or exponent" T-LABEL
   s\" {\"bytes\": 1e6, \"shapes\": {}, \"sources\": []}"
   s" 1:11: expected a whole number of bytes above 0, found `1e6`; give the largest answer in bytes"
   arena ST-READ-REJECTS ;

: TEST-STORE ( -- )
   [: TEST-STORE-REJECTS ;] ARENA:WITH
   [: TEST-HOLDS-REJECTS ;] ARENA:WITH
   [: TEST-WITHIN-REJECTS ;] ARENA:WITH
   [: TEST-NESTED ;] ARENA:WITH
   [: TEST-SLOT-REJECTS ;] ARENA:WITH
   [: TEST-COLS-REJECTS ;] ARENA:WITH
   [: TEST-NOTNULL ;] ARENA:WITH
   [: TEST-UNSCOPED ;] ARENA:WITH
   [: TEST-ROWS-REJECTS ;] ARENA:WITH
   [: TEST-TERM-REJECTS ;] ARENA:WITH
   [: TEST-ESCAPED-TERMS ;] ARENA:WITH
   [: TEST-KEY-REJECTS ;] ARENA:WITH
   [: TEST-MEMBER-REJECTS ;] ARENA:WITH ;

TEST-STORE

;package

T-REPORT
