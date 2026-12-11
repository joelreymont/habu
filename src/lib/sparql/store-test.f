\ The store description's rejections through READ-STORE, and the keys
\ text's through its reader, each with its place and fix.

require src/lib/test/assert.f
require src/lib/reason.f
require src/lib/sparql/store.f
require src/lib/vector.f
require src/lib/json/read.f
require src/lib/string-option.f

package SPARQL

\ Reads the keys text on the description's store.
: ST-READ-KEYS ( str str ^ARENA:arena -- )
   {: text:str keys:str arena :}
   text arena READ-STORE {: st:^ :}
   [: >r keys st arena r> READ-MEMBERS drop drop ;] ARENA:WITH ;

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

\ A description declaring the key sets k and j.
: ST-KEYED ( -- str )
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": \"t\", \"j\": \"t\"}, \"sources\": []}" ;

\ The keys text on ST-KEYED's store.
: ST-KEYS-REJECT ( str str ^ARENA:arena -- )
   {: keys:str want:str arena :}
   [: ST-KEYED keys arena ST-READ-KEYS ;] JSON:E-MEMBER TTHROWSQ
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

\ The source text inside a description with the shapes `id`, holding IRIs,
\ and `txt`, holding strings.
: ST-TXT-REJECTS ( str str ^ARENA:arena -- )
   {: text:str want:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}, " ST-PART
   out s\" \"txt\": {\"in\": \"i\", \"out\": \"o\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [" ST-PART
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
   s\" {\"bytes\": 9223372036854775808, \"shapes\": {}, \"sources\": []}"
   s" 1:11: expected a whole number of bytes above 0, found `9223372036854775808`; give the largest answer in bytes"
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
   s\" {\"bytes\": 1, \"shapes\": {\"a\": {\"within\": \"b\"}, \"b\": {\"within\": \"c\"}, \"c\": {\"in\": \"i\", \"out\": \"o\", \"type\": \"text\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"day\": \"d\"}}, \"sources\": []}"
   arena READ-STORE STORE-SHAPES @ {: shapes:^ :}
   shapes 0 VEC:AT {: a:^ :}
   a SHAPE-PARENT @ 1 T=  a SHAPE-ROOT @ 2 T=
   a SHAPE-IN @ s" i" T$=  a SHAPE-OUT @ s" o" T$=
   a SHAPE-TYPE @ s" text" T$=  a SHAPE-DAY @ s" d" T$=
   a SHAPE-CLASS @ CLASS-STRINGS CLASS-EQ TTRUE
   shapes 1 VEC:AT SHAPE-ROOT @ 2 T=
   shapes 2 VEC:AT SHAPE-PARENT @ -1 T= ;

\ A part's `values` are kept sorted and decoded; a part within it without
\ its own takes them.
: TEST-VALUES ( ^ARENA:arena -- ) {: arena :}
   s" a part lists its values, and a part of it takes them" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"a\": {\"within\": \"b\"}, \"b\": {\"within\": \"c\", \"values\": [\"z\", \"x\\u0041\", \"y\"]}, \"c\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": []}"
   arena READ-STORE STORE-SHAPES @ {: shapes:^ :}
   shapes 1 VEC:AT SHAPE-VALUES @ {: values :}
   values MATCH nullable
      none OF false TTRUE ENDOF
      some OF {: list:^ :}
         list VEC:COUNT 3 T=
         list 0 VEC:AT MEMBER-NAME @ s" xA" T$=
         list 1 VEC:AT MEMBER-NAME @ s" y" T$=
         list 2 VEC:AT MEMBER-NAME @ s" z" T$=
      ENDOF
   ;MATCH
   shapes 0 VEC:AT SHAPE-VALUES @ values = TTRUE
   shapes 2 VEC:AT SHAPE-VALUES @ NULLABLE:NONE = TTRUE ;

: TEST-VALUES-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a value is a string" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": [1]}"
   s" 1:89: expected a string, found `1`; write the value as a JSON string"
   arena ST-SHAPES-REJECT
   s" a value holds no U+0000" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": [\"a\\u0000\"]}"
   s\" 1:89: expected a string without U+0000, found `\"a\\u0000\"`; remove U+0000 from the string: PostgreSQL text cannot hold it"
   arena ST-SHAPES-REJECT
   s" a value is listed once" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": [\"b\", \"a\", \"b\"]}"
   s\" 1:99: expected each member once, found `\"b\"`; remove the repeated member, keeping one"
   arena ST-SHAPES-REJECT
   s" values is a non-empty array" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": []}"
   s" 1:88: expected a non-empty array of constants' texts, found `[`; list the text of each IRI or string the part holds"
   arena ST-SHAPES-REJECT
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": \"a\"}"
   s\" 1:88: expected a non-empty array of constants' texts, found `\"a\"`; list the text of each IRI or string the part holds"
   arena ST-SHAPES-REJECT
   s" only a part has values" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\", \"values\": [\"a\"]}"
   s" 1:65: expected a `within` beside `values`, found `[`; make the shape a part with `within`, or remove `values`"
   arena ST-SHAPES-REJECT
   s" a part lists only texts its parent lists" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"p\": {\"within\": \"id\", \"values\": [\"a\", \"b\"]}, \"q\": {\"within\": \"p\", \"values\": [\"a\", \"c\"]}"
   s" 1:132: expected only texts the nearest `values` up its `within` chain lists, found `[`; remove `c`: the nearest `values` up its `within` chain does not list it"
   arena ST-SHAPES-REJECT ;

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
   s" a slot's indexed is a boolean" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"indexed\": 1}}"
   s" 1:141: expected true or false, found `1`; write the value as a JSON boolean"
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
   s" a term slot has no indexed, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"indexed\": true}}"
   s" 1:153: expected no `indexed` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"indexed\": true, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s" 1:114: expected no `indexed` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" a term slot has no notnull, in either order" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"notnull\": true}}"
   s" 1:153: expected no `notnull` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"notnull\": true, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}"
   s" 1:114: expected no `notnull` on a term slot, found `true`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" a term slot has no key, in either order" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s" 1:170: expected no `key` on a term slot, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"key\": {\"col\": \"k\", \"set\": \"k\"}, \"term\": {\"type\": \"uri\", \"value\": \"v\"}}}]}"
   s" 1:131: expected no `key` on a term slot, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s" an s or p column's shape holds no literal, in cols too" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"txt\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s\" 1:227: expected a shape that lists no datatype in `holds`, found `\"txt\"`; name a shape whose `holds` is `uri`: an RDF subject or predicate is an IRI"
   arena ST-TXT-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"txt\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s\" 1:261: expected a shape that lists no datatype in `holds`, found `\"txt\"`; name a shape whose `holds` is `uri`: an RDF subject or predicate is an IRI"
   arena ST-TXT-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\"}, {\"col\": \"b\", \"shape\": \"txt\"}]}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s\" 1:266: expected a shape that lists no datatype in `holds`, found `\"txt\"`; name a shape whose `holds` is `uri`: an RDF subject or predicate is an IRI"
   arena ST-TXT-REJECTS ;

: TEST-COLS-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" cols has no col or term beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"cols\": []}}"
   s\" 1:110: expected no `col` or `term` beside `cols`, found `\"c\"`; remove it: `cols` names each column"
   arena ST-SOURCE-REJECTS
   s" cols has no key beside it" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"key\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:143: expected no `key` beside `cols`, found `{`; remove `key`: a key belongs on a column slot"
   arena ST-READ-REJECTS
   s" cols has no unique beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"unique\": true}}"
   s" 1:125: expected no `unique` beside `cols`, found `true`; remove `unique`: it belongs on a column slot or a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" cols has no indexed beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"indexed\": true}}"
   s" 1:126: expected no `indexed` beside `cols`, found `true`; remove `indexed`: it belongs on a column slot or a column of `cols`"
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
   s" a column of an s slot's cols has no key" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"c\", \"set\": \"s\"}}, 1]}}]}"
   s" 1:168: expected no `key` in a column of an `s` or `p` slot, found `{`; remove `key`: it belongs on a column slot or a column of an `o` slot's `cols`"
   arena ST-READ-REJECTS
   s" a column of cols has no notnull" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"c\", \"shape\": \"id\", \"notnull\": true}, 1]}}"
   s" 1:151: expected no `notnull` in a column of `cols`, found `true`; move `notnull` beside `cols`: a column of `cols` is NULL where another holds the value"
   arena ST-SOURCE-REJECTS
   s" a column slot has no only" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"only\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:159: expected no `only` outside a column of `cols`, found `{`; remove `only`: it belongs on a column of `cols`"
   arena ST-READ-REJECTS
   s" cols has no only beside it" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"s\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"only\": {\"col\": \"c\", \"set\": \"s\"}}}]}"
   s" 1:144: expected no `only` beside `cols`, found `{`; remove `only`: it belongs on a column of `cols`"
   arena ST-READ-REJECTS
   s" a column slot has no pair" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"pair\": {\"col\": \"c\", \"call\": \"f\"}}}"
   s" 1:138: expected no `pair` outside a column of `cols`, found `{`; remove `pair`: it belongs on a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" cols has no pair beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"pair\": {\"col\": \"c\", \"call\": \"f\"}}}"
   s" 1:123: expected no `pair` beside `cols`, found `{`; remove `pair`: it belongs on a column of `cols`"
   arena ST-SOURCE-REJECTS
   s" a column of an s slot's cols has no guard" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"guard\": \"g\"}, {\"col\": \"b\", \"shape\": \"id\"}]}}"
   s\" 1:149: expected no `guard` in a column of an `s` or `p` slot, found `\"g\"`; remove `guard`: it belongs on a column of an `o` slot's `cols`"
   arena ST-SOURCE-REJECTS
   s" cols has no guard beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"guard\": \"g\"}}"
   s\" 1:124: expected no `guard` beside `cols`, found `\"g\"`; remove `guard`: it belongs on a column of an `o` slot's `cols`"
   arena ST-SOURCE-REJECTS
   s" a column slot has no guard" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"guard\": \"g\"}}"
   s\" 1:139: expected no `guard` outside a column of `cols`, found `\"g\"`; remove `guard`: it belongs on a column of an `o` slot's `cols`"
   arena ST-SOURCE-REJECTS
   s" a column's only names a declared key set" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"only\": {\"col\": \"k\", \"set\": \"no\"}}, {\"col\": \"b\", \"shape\": \"id\"}]}}]}"
   s\" 1:189: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS ;

: TEST-NOTNULL ( ^ARENA:arena -- ) {: arena :}
   s" a column's notnull is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"notnull\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": false}}]}"
   arena READ-STORE STORE-SOURCES @ 0 VEC:AT {: src:^ :}
   src SOURCE-S @ SLOT-NOTNULL? TTRUE
   src SOURCE-O @ SLOT-NOTNULL? TFALSE ;

: TEST-READ-DIGEST ( ^ARENA:arena -- ) {: arena :}
   s" a column's and a column of cols's digest is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"digest\": \"md5\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"digest\": \"h\"}, {\"col\": \"b\", \"shape\": \"id\"}]}}]}"
   arena READ-STORE STORE-SOURCES @ {: list:^ :}
   list 0 VEC:AT SOURCE-S @ SLOT-DIGEST @ s" md5" T$=
   list 0 VEC:AT SOURCE-O @ SLOT-DIGEST @ s" h" T$=
   list 1 VEC:AT SOURCE-O @ SLOT-DIGEST @ s" " T$=
   s" a digest is a string that is not empty" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"digest\": \"\"}}"
   s\" 1:140: expected a SQL function name, found `\"\"`; name the function the column is indexed through"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"digest\": 1}}"
   s" 1:140: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a term slot has no digest" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"digest\": \"md5\"}}"
   s\" 1:152: expected no `digest` on a term slot, found `\"md5\"`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" cols has no digest beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"digest\": \"md5\"}}"
   s\" 1:125: expected no `digest` beside `cols`, found `\"md5\"`; remove `digest`: it belongs on a column slot or a column of `cols`"
   arena ST-SOURCE-REJECTS ;

: TEST-READ-FRAGMENTS ( ^ARENA:arena -- ) {: arena :}
   s" a column's and a column of cols's fragments is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"fragments\": \"g\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"fragments\": \"h\"}, {\"col\": \"b\", \"shape\": \"id\"}]}}]}"
   arena READ-STORE STORE-SOURCES @ {: list:^ :}
   list 0 VEC:AT SOURCE-S @ SLOT-FRAGMENTS @ s" g" T$=
   list 0 VEC:AT SOURCE-O @ SLOT-FRAGMENTS @ s" h" T$=
   list 1 VEC:AT SOURCE-O @ SLOT-FRAGMENTS @ s" " T$=
   s" a term slot has no fragments" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"fragments\": \"g\"}}"
   s\" 1:155: expected no `fragments` on a term slot, found `\"g\"`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" cols has no fragments beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"fragments\": \"g\"}}"
   s\" 1:128: expected no `fragments` beside `cols`, found `\"g\"`; remove `fragments`: it belongs on a column slot or a column of `cols`"
   arena ST-SOURCE-REJECTS ;

\ A column slot's and a column of cols's `present`, empty for none.
: TEST-READ-PRESENT ( ^ARENA:arena -- ) {: arena :}
   s" a column's and a column of cols's present is read" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"present\": \"has_s\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"present\": \"has_a\"}, {\"col\": \"b\", \"shape\": \"id\"}]}}]}"
   arena READ-STORE STORE-SOURCES @ {: list:^ :}
   list 0 VEC:AT SOURCE-S @ SLOT-PRESENT @ s" has_s" T$=
   list 0 VEC:AT SOURCE-P @ SLOT-PRESENT @ s" " T$=
   list 0 VEC:AT SOURCE-O @ SLOT-PRESENT @ s" has_a" T$=
   list 1 VEC:AT SOURCE-O @ SLOT-PRESENT @ s" " T$=
   s" a present is a column name that is not empty" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"present\": \"\"}}"
   s\" 1:141: expected a SQL column name, found `\"\"`; name the boolean column of `from` true where the slot's column holds a value"
   arena ST-SOURCE-REJECTS
   s" a term slot has no present" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"v\"}, \"present\": \"h\"}}"
   s\" 1:153: expected no `present` on a term slot, found `\"h\"`; remove it: a term slot holds its `term` alone"
   arena ST-SOURCE-REJECTS
   s" cols has no present beside it" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [], \"present\": \"h\"}}"
   s\" 1:126: expected no `present` beside `cols`, found `\"h\"`; move `present` into each column of `cols`: it tests that column's value"
   arena ST-SOURCE-REJECTS ;

\ The names a description lists in `ordered`, none where it has none.
: TEST-READ-ORDERED ( ^ARENA:arena -- ) {: arena :}
   s" ordered's names are read" T-LABEL
   s\" {\"bytes\": 1, \"ordered\": [\"f\", \"g\"], \"shapes\": {}, \"sources\": []}"
   arena READ-STORE STORE-ORDERED @ {: names:^ :}
   names VEC:COUNT 2 T=
   names 0 VEC:AT @ s" f" T$=  names 1 VEC:AT @ s" g" T$=
   s\" {\"bytes\": 1, \"shapes\": {}, \"sources\": []}"
   arena READ-STORE STORE-ORDERED @ VEC:COUNT 0 T=
   s" ordered is an array" T-LABEL
   s\" {\"bytes\": 1, \"ordered\": \"f\", \"shapes\": {}, \"sources\": []}"
   s\" 1:25: expected an array of SQL function names, found `\"f\"`; list the digests that keep order in an array"
   arena ST-READ-REJECTS ;

\ The key sets `parameterized` names, before or after `keys`; none where it
\ has none.
: TEST-READ-PARAMETERIZED ( ^ARENA:arena -- ) {: arena :}
   s" parameterized's key sets are marked" T-LABEL
   s\" {\"bytes\": 1, \"parameterized\": [\"b\"], \"keys\": {\"a\": \"t\", \"b\": \"t\"}, \"shapes\": {}, \"sources\": []}"
   arena READ-STORE STORE-KEYS @ {: sets:^ :}
   sets 0 VEC:AT KEY-SET-PARAMETERIZED @ TFALSE
   sets 1 VEC:AT KEY-SET-PARAMETERIZED @ TTRUE
   s\" {\"bytes\": 1, \"keys\": {\"a\": \"t\"}, \"shapes\": {}, \"sources\": []}"
   arena READ-STORE STORE-KEYS @ 0 VEC:AT KEY-SET-PARAMETERIZED @ TFALSE
   s" parameterized names a declared key set" T-LABEL
   s\" {\"bytes\": 1, \"keys\": {\"a\": \"t\"}, \"parameterized\": [\"no\"], \"shapes\": {}, \"sources\": []}"
   s\" 1:52: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS
   s" parameterized is an array" T-LABEL
   s\" {\"bytes\": 1, \"keys\": {\"a\": \"t\"}, \"parameterized\": \"a\", \"shapes\": {}, \"sources\": []}"
   s\" 1:51: expected an array of key set names, found `\"a\"`; list the parameterized key sets in an array"
   arena ST-READ-REJECTS
   s" parameterized's names are strings" T-LABEL
   s\" {\"bytes\": 1, \"keys\": {\"a\": \"t\"}, \"parameterized\": [1], \"shapes\": {}, \"sources\": []}"
   s" 1:52: expected a string, found `1`; write the value as a JSON string"
   arena ST-READ-REJECTS ;

\ The `from` and `on` of the column slot's key's lookup, empty for none.
: ST-LOOKUP ( ^slot -- str str )
   SLOT-KEY @ MATCH nullable
      none OF s" " s" " ENDOF
      some OF {: x:^ :} x KEY-FROM @ x KEY-ON @ ENDOF
   ;MATCH ;

\ A description declaring key set k, with one source whose `p` and the
\ members after it are text.
: ST-WITH-P ( str ^ARENA:arena -- str ) {: text:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"," ST-PART
   out s\"  \"holds\": \"uri\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\"," ST-PART
   out s\"  \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": " ST-PART
   out text ST-PART  out s" }]}" ST-PART  out ST-TEXT ;

: TEST-READ-LOOKUP ( ^ARENA:arena -- ) {: arena :}
   s" a key's lookup is read" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}"
   arena ST-WITH-P arena READ-STORE STORE-SOURCES @ 0 VEC:AT
   SOURCE-P @ ST-LOOKUP s" id" T$= s" t.pl" T$=
   s" a lookup names its on" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\"}}}"
   arena ST-WITH-P
   s" 1:260: expected a member `on`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s" a lookup has only from and on" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"at\": \"id\"}}}"
   arena ST-WITH-P
   s\" 1:262: expected `from` or `on`, found `\"at\"`; remove the member: a lookup has no other"
   arena ST-READ-REJECTS
   s" an only has no lookup" T-LABEL
   s\" {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"only\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}}, {\"col\": \"b\", \"shape\": \"id\"}]}"
   arena ST-WITH-P
   s\" 1:246: expected `col` or `set`, found `\"lookup\"`; remove the member: a key has no other"
   arena ST-READ-REJECTS
   s" a key has only col, set and lookup" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"value\": \"v\"}}"
   arena ST-WITH-P
   s\" 1:235: expected `col`, `set` or `lookup`, found `\"value\"`; remove the member: a key has no other"
   arena ST-READ-REJECTS
   s" a column of an o slot's cols takes a key" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\"}, {\"col\": \"b\", \"shape\": \"id\", \"guard\": \"g\", \"key\": {\"col\": \"bk\", \"set\": \"k\"}}]}"
   arena ST-WITH-P arena READ-STORE STORE-SOURCES @ 1 VEC:AT
   SOURCE-O @ SLOT-KEY @ MATCH nullable
      none OF s" " ENDOF
      some OF KEY-COL @ ENDOF
   ;MATCH s" bk" T$=
   s" a column of cols has no lookup" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\"}, {\"col\": \"b\", \"shape\": \"id\", \"key\": {\"col\": \"bk\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}}]}"
   arena ST-WITH-P
   s" 1:317: expected no `lookup` in a column of `cols`, found `{`; remove `lookup`: a column of `cols` is a column of `from`"
   arena ST-READ-REJECTS
   s" a subject slot has no lookup" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"key\": {\"col\": \"sid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}"
   s" 1:211: expected no `lookup` on a subject slot, found `{`; remove `lookup`: a subject's `col` is a column of `from`"
   arena ST-READ-REJECTS ;

: TEST-LOOKUP-APART ( ^ARENA:arena -- ) {: arena :}
   s" a lookup's on keeps two slots apart" T-LABEL
   s\" {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}, {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id2\"}}}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}"
   arena ST-WITH-P arena READ-STORE STORE-SOURCES @ 1 VEC:AT
   SOURCE-P @ ST-LOOKUP s" id2" T$= s" t.pl" T$= ;

\ A source's graph and id-shaped slots, from its `,` to its `}`.
: ST-SLOTS ( -- str )
   s\" , \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}" ;

\ The origin of the one source of a description whose source reads
\ through rows, the text of its `rows` object.
: ST-ROWS-ORIGIN ( str ^ARENA:arena -- ^origin ) {: rows:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\"," ST-PART
   out s\" \"out\": \"o\"}}, \"sources\": [{\"rows\": " ST-PART
   out rows ST-PART  out ST-SLOTS ST-PART  out s" ]}" ST-PART
   out ST-TEXT arena READ-STORE STORE-SOURCES @ 0 VEC:AT
   SOURCE-ORIGIN @ ;

: TEST-SCOPE ( ^ARENA:arena -- ) {: arena :}
   s" a scoped rows source reads its rows and theirs" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\", \"scope\": \"d\"}"
   arena ST-ROWS-ORIGIN {: org:^ :}
   org ORIGIN-FROM @ s" (SELECT * FROM f AS u WHERE u.c AND u.d)" T$=
   org ORIGIN-UNSCOPED @ s" (SELECT * FROM f AS u WHERE u.c)" T$=
   org ORIGIN-SCOPE @ s" d" T$=
   s" a rows source without scope reads its rows" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\"}"
   arena ST-ROWS-ORIGIN {: one:^ :}
   one ORIGIN-FROM @ s" (SELECT * FROM f AS u WHERE u.c)" T$=
   one ORIGIN-UNSCOPED @ s" " T$=
   s" a source has no unscoped" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\"}, \"unscoped\": \"u\"}"
   s\" 1:106: expected `from`, `rows`, `table`, `graph`, `s`, `p` or `o`, found `\"unscoped\"`; remove the member: a source has no other"
   arena ST-SOURCE-REJECTS
   s" a source gives from or rows, not both, in either order" T-LABEL
   s\" {\"from\": \"f\", \"rows\": {\"from\": \"t\", \"where\": \"c\"}}"
   s\" 1:82: expected `from` or `rows`, not both, found `\"rows\"`; remove `from`: `rows` gives the source's FROM item"
   arena ST-SOURCE-REJECTS
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\"}, \"from\": \"f\"}"
   s\" 1:106: expected `from` or `rows`, not both, found `\"from\"`; remove `from`: `rows` gives the source's FROM item"
   arena ST-SOURCE-REJECTS
   s" a source gives from or rows" T-LABEL
   s\" {\"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:184: expected a member `from` or `rows`, found `}`; give a source `from`, or `rows` for a source reading one SQL table"
   arena ST-SOURCE-REJECTS
   s" a rows scope is a string" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scope\": 1}}"
   s" 1:114: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a rows scope is not empty" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scope\": \"\"}}"
   s\" 1:114: expected a SQL column name, found `\"\"`; name the scope column of `rows` in `scope`, or remove `scope`"
   arena ST-SOURCE-REJECTS ;

: TEST-IMPLIES ( ^ARENA:arena -- ) {: arena :}
   s" a rows source's implies lists its columns" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\", \"implies\": [\"a\", \"b\"]}"
   arena ST-ROWS-ORIGIN ORIGIN-IMPLIES @ {: names:^ :}
   names VEC:COUNT 2 T=
   names 0 VEC:AT @ s" a" T$=  names 1 VEC:AT @ s" b" T$=
   s\" {\"from\": \"f\", \"where\": \"c\"}"
   arena ST-ROWS-ORIGIN ORIGIN-IMPLIES @ VEC:COUNT 0 T=
   s" a rows implies is an array" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"implies\": \"a\"}}"
   s\" 1:116: expected an array of SQL column names, found `\"a\"`; list in an array the boolean columns of `rows` that its `where` and `scope` make true"
   arena ST-SOURCE-REJECTS
   s" a rows implies lists strings" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"implies\": [1]}}"
   s" 1:117: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a rows implies lists no empty string" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"implies\": [\"a\", \"\"]}}"
   s\" 1:122: expected a SQL column name, found `\"\"`; name a boolean column of `rows` that its `where` and `scope` make true"
   arena ST-SOURCE-REJECTS ;

\ A source of rows F t, where c, scope d, whose `follows` lists o and then
\ k, and ST-SLOTS.
: ST-FOLLOWS ( str ^ARENA:arena -- str ) {: k:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scope\": \"d\", \"follows\": [\"o\", \"" ST-PART
   out k ST-PART  out s\" \"]}" ST-PART  out ST-SLOTS ST-PART  out ST-TEXT ;

: TEST-FOLLOWS ( ^ARENA:arena -- ) {: arena :}
   s" a rows source's follows lists its columns" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\", \"scope\": \"d\", \"follows\": [\"p\", \"o\"]}"
   arena ST-ROWS-ORIGIN ORIGIN-FOLLOWS @ {: names:^ :}
   names VEC:COUNT 2 T=
   names 0 VEC:AT @ s" p" T$=  names 1 VEC:AT @ s" o" T$=
   s\" {\"from\": \"f\", \"where\": \"c\"}"
   arena ST-ROWS-ORIGIN ORIGIN-FOLLOWS @ VEC:COUNT 0 T=
   s" a follows column is not the subject slot's" T-LABEL
   s" s" arena ST-FOLLOWS
   s\" 1:136: expected a `follows` column other than the subject slot's, found `\"s\"`; remove the column from `follows`: the subject column places its rows in scope already"
   arena ST-SOURCE-REJECTS
   s" a follows column is one the source's p or o reads" T-LABEL
   s" x" arena ST-FOLLOWS
   s\" 1:136: expected a `follows` column that the source's `p` or `o` reads, found `\"x\"`; remove the column from `follows`, or read it in the source's `p` or `o`"
   arena ST-SOURCE-REJECTS
   s" a follows list is on a rows source with scope" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"follows\": [\"o\"]}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s\" 1:117: expected `follows` columns only in a `rows` with `scope`, found `\"o\"`; name the scope column of `rows` in `scope`, or remove `follows`"
   arena ST-SOURCE-REJECTS ;

\ Sources a and b, in order, each closed by ST-SLOTS.
: ST-SCANS ( str str ^ARENA:arena -- str ) {: a:str b:str arena :}
   arena ST-NEW {: out:^ :}
   out a ST-PART out ST-SLOTS ST-PART out s" , " ST-PART
   out b ST-PART out ST-SLOTS ST-PART out ST-TEXT ;

: TEST-SCAN ( ^ARENA:arena -- ) {: arena :}
   s" a rows source keeps its scan" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\", \"scan\": \"s\"}"
   arena ST-ROWS-ORIGIN ORIGIN-SCAN @ s" s" T$=
   s\" {\"from\": \"f\", \"where\": \"c\"}"
   arena ST-ROWS-ORIGIN ORIGIN-SCAN @ s" " T$=
   s" a rows scan is a string" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scan\": 1}}"
   s" 1:113: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" sources of one rows F name one scan" T-LABEL
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scan\": \"s\"}"
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"d\", \"scan\": \"q\"}"
   arena ST-SCANS
   s" 1:403: expected one `scan`, or none, for every source reading one F, found `}`; give each source reading this F, by `from` or `rows`, the same `scan`, or none"
   arena ST-SOURCE-REJECTS
   s" a from source and a rows source of one F name one scan" T-LABEL
   s\" {\"from\": \"t\"" s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scan\": \"s\"}"
   arena ST-SCANS
   s" 1:366: expected one `scan`, or none, for every source reading one F, found `}`; give each source reading this F, by `from` or `rows`, the same `scan`, or none"
   arena ST-SOURCE-REJECTS
   s\" {\"rows\": {\"from\": \"t\", \"where\": \"c\", \"scan\": \"s\"}" s\" {\"from\": \"t\""
   arena ST-SCANS
   s" 1:366: expected one `scan`, or none, for every source reading one F, found `}`; give each source reading this F, by `from` or `rows`, the same `scan`, or none"
   arena ST-SOURCE-REJECTS ;

: TEST-TABLE ( ^ARENA:arena -- ) {: arena :}
   s" a source names its table" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\"}, \"table\": \"t\""
   arena ST-ROWS-ORIGIN ORIGIN-TABLE @ s" t" T$=
   s" a source without table is of its from's" T-LABEL
   s\" {\"from\": \"f\", \"where\": \"c\"}" arena ST-ROWS-ORIGIN
   ORIGIN-TABLE @ s" (SELECT * FROM f AS u WHERE u.c)" T$=
   s" a table is a string" T-LABEL
   s\" {\"from\": \"f\", \"table\": 1}"
   s" 1:91: expected a string, found `1`; write the value as a JSON string"
   arena ST-SOURCE-REJECTS
   s" a table is not empty" T-LABEL
   s\" {\"from\": \"f\", \"table\": \"\"}"
   s\" 1:91: expected a table name that is not empty, found `\"\"`; name the table the source's rows come from in `table`, or remove `table`"
   arena ST-SOURCE-REJECTS ;

: TEST-ROWS-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a source's rows is an object" T-LABEL
   s\" {\"rows\": 1}"
   s\" 1:77: expected an object {\"from\": F, \"where\": c, \"scope\": d, \"implies\": [c1, ...], \"follows\": [k1, ...], \"scan\": S}, found `1`; write `rows` as a JSON object"
   arena ST-SOURCE-REJECTS
   s" a rows member is a string that is not empty" T-LABEL
   s\" {\"rows\": {\"from\": \"\", \"where\": \"ok\"}}"
   s\" 1:86: expected a SQL FROM item, found `\"\"`; name the FROM item `rows` reads in `from`"
   arena ST-SOURCE-REJECTS ;

: TEST-EMPTY-NAME ( ^ARENA:arena -- ) {: arena :}
   s" a SQL name is a string that is not empty and holds no U+0000" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"\", \"shape\": \"id\"}}"
   s\" 1:110: expected a SQL column name, found `\"\"`; name the slot's column of `from` in `col`"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"\"}"
   s\" 1:77: expected a SQL FROM item, found `\"\"`; name the FROM item the source reads in `from`"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"cols\": [{\"col\": \"a\", \"shape\": \"id\", \"pair\": {\"col\": \"k\", \"call\": \"\"}}, {\"col\": \"b\", \"shape\": \"id\"}]}}"
   s\" 1:169: expected a SQL function name, found `\"\"`; name the pair's function in `call`"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\\u0000\"}"
   s\" 1:77: expected a string without U+0000, found `\"f\\u0000\"`; remove U+0000 from the string: PostgreSQL text cannot hold it"
   arena ST-SOURCE-REJECTS ;

: TEST-HOST-REFERENCES ( ^ARENA:arena -- ) {: arena :}
   s" host SQL holds no parameter reference" T-LABEL
   s\" {\"from\": \"(SELECT $1)\"}"
   s\" 1:77: expected a SQL FROM item without a parameter reference, found `\"(SELECT $1)\"`; remove `$1`: the compile numbers the statement's parameters"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"(SELECT $0)\"}"
   s\" 1:77: expected a SQL FROM item without a parameter reference, found `\"(SELECT $0)\"`; remove `$0`: the compile numbers the statement's parameters"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"(SELECT $18446744073709551616)\"}"
   s\" 1:77: expected a SQL FROM item without a parameter reference, found `\"(SELECT $18446744073709551616)\"`; remove `$18446744073709551616`: the compile numbers the statement's parameters"
   arena ST-SOURCE-REJECTS ;

: TEST-HOST-UNCLOSED ( ^ARENA:arena -- ) {: arena :}
   s" host SQL closes each quote and comment it opens" T-LABEL
   s\" {\"from\": \"t.a /* /* */\"}"
   s\" 1:77: expected a SQL FROM item that closes each quote and comment it opens, found `\"t.a /* /* */\"`; close the quote or comment it leaves open: the statement continues after it"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"t.a '\"}"
   s\" 1:77: expected a SQL FROM item that closes each quote and comment it opens, found `\"t.a '\"`; close the quote or comment it leaves open: the statement continues after it"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"t.a -- c\"}"
   s\" 1:77: expected a SQL FROM item that closes each quote and comment it opens, found `\"t.a -- c\"`; close the quote or comment it leaves open: the statement continues after it"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"t.a /*\"}, {\"from\": \"t.b '*/ $7 '\"}"
   s\" 1:77: expected a SQL FROM item that closes each quote and comment it opens, found `\"t.a /*\"`; close the quote or comment it leaves open: the statement continues after it"
   arena ST-SOURCE-REJECTS ;

\ The FROM item of the one source of a description whose `from` is the
\ JSON string.
: ST-FROM ( str ^ARENA:arena -- str ) {: from:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\"," ST-PART
   out s\" \"out\": \"o\"}}, \"sources\": [{\"from\": " ST-PART
   out from ST-PART  out ST-SLOTS ST-PART  out s" ]}" ST-PART
   out ST-TEXT arena READ-STORE STORE-SOURCES @ 0 VEC:AT
   SOURCE-ORIGIN @ ORIGIN-FROM @ ;

\ The rejection of host SQL naming `name`, unqualified, in `from`.
: ST-HIDDEN ( str str ^ARENA:arena -- ) {: from:str name:str arena :}
   arena ST-NEW {: want:^ :}
   want s" 1:77: expected a SQL FROM item that names no relation the statement names, found `" ST-PART
   want from ST-PART  want s" `; qualify `" ST-PART  want name ST-PART
   want s" ` with its schema, as `public." ST-PART  want name ST-PART
   want s" `, or rename it: the statement names its own relations `t`, a number and at most one of `p`, `r`, `s` and `w`" ST-PART
   arena ST-NEW {: text:^ :}
   text s\" {\"from\": " ST-PART  text from ST-PART  text s" }" ST-PART
   text ST-TEXT want ST-TEXT arena ST-SOURCE-REJECTS ;

: TEST-HOST-HIDDEN ( ^ARENA:arena -- ) {: arena :}
   s" host SQL names no relation a relation of the statement's own hides" T-LABEL
   s\" \"t2\"" s" t2" arena ST-HIDDEN
   s\" \"T2\"" s" T2" arena ST-HIDDEN
   s\" \"\\\"t2\\\"\"" s\" \"t2\"" arena ST-HIDDEN
   s\" \"t12w\"" s" t12w" arena ST-HIDDEN
   s\" \"(SELECT * FROM t3 x)\"" s" t3" arena ST-HIDDEN
   s\" \"hns.f(t4.v0)\"" s" t4" arena ST-HIDDEN
   s\" {\"from\": \"U&\\\"\\\\0074\\\\0032\\\"\"}"
   s\" 1:77: expected a SQL FROM item without a U& quoted name, found `\"U&\\\"\\\\0074\\\\0032\\\"\"`; write `U&\"\\0074\\0032\"` as a quoted name without escapes: the read does not decode them"
   arena ST-SOURCE-REJECTS
   s" a function a shape names is no relation of the statement's own" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"t2\", \"out\": \"o\"}}, \"sources\": []}"
   arena READ-STORE STORE-SHAPES @ 0 VEC:AT SHAPE-IN @ s" t2" T$=
   s" host SQL may name a qualified, quoted or other relation" T-LABEL
   s\" \"public.t2\"" arena ST-FROM s" public.t2" T$=
   s\" \"x.t2\"" arena ST-FROM s" x.t2" T$=
   s\" \"x. t2\"" arena ST-FROM s" x. t2" T$=
   s\" \"\\\"T2\\\"\"" arena ST-FROM s\" \"T2\"" T$=
   s\" \"t2x\"" arena ST-FROM s" t2x" T$=
   s\" \"tt2\"" arena ST-FROM s" tt2" T$=
   s\" \"(SELECT 't2')\"" arena ST-FROM s" (SELECT 't2')" T$=
   s\" \"x -- t2\\n\"" arena ST-FROM s\" x -- t2\n" T$=
   s\" \"(SELECT $$t2$$)\"" arena ST-FROM s" (SELECT $$t2$$)" T$=
   s\" \"x./**/t2\"" arena ST-FROM s" x./**/t2" T$=
   s\" \"x.-- c\\nt2\"" arena ST-FROM s\" x.-- c\nt2" T$=
   s" a column, written after its relation's alias, may be named t2" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"t2\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}"
   arena READ-STORE STORE-SOURCES @ 0 VEC:AT SOURCE-S @ SLOT-COL @ s" t2" T$= ;

\ A description whose one shape `id` has the members m.
: ST-SHAPE ( str ^ARENA:arena -- str ) {: m:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", " ST-PART
   out m ST-PART  out s\" }}, \"sources\": []}" ST-PART  out ST-TEXT ;

\ A description whose one source's `s` column is the JSON string.
: ST-COLUMN ( str ^ARENA:arena -- str ) {: col:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, " ST-PART
   out s\" \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": " ST-PART
   out col ST-PART
   out s\" , \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}" ST-PART
   out ST-TEXT ;

: TEST-HOST-FORMS ( ^ARENA:arena -- ) {: arena :}
   s" a column name is one name" T-LABEL
   s\" \"v0 + 1\"" arena ST-COLUMN
   s\" 1:111: expected a SQL column name that is one name, found `\"v0 + 1\"`; name one column of the FROM item; give an expression as a column of the FROM item, as `(SELECT …, <expression> AS c FROM …)`"
   arena ST-READ-REJECTS
   s\" \"\\\"\\\"\"" arena ST-COLUMN
   s\" 1:111: expected a SQL column name that is one name, found `\"\\\"\\\"\"`; name one column of the FROM item; give an expression as a column of the FROM item, as `(SELECT …, <expression> AS c FROM …)`"
   arena ST-READ-REJECTS
   s\" \"\\\"Odd Col\\\"\"" arena ST-COLUMN arena READ-STORE
   STORE-SOURCES @ 0 VEC:AT SOURCE-S @ SLOT-COL @ s\" \"Odd Col\"" T$=
   s" a function name is a name, its parts joined by ." T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"f(x)\", \"out\": \"o\"}}, \"sources\": []}"
   s\" 1:38: expected a SQL function name that is a name, its parts joined by `.`, found `\"f(x)\"`; name the function alone, as `schema.f`: the statement writes the call"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"s.\\\"f\\\"\", \"out\": \"o\"}}, \"sources\": []}"
   arena READ-STORE STORE-SHAPES @ 0 VEC:AT SHAPE-IN @ s\" s.\"f\"" T$=
   s" a type name is a name, a size and array brackets" T-LABEL
   s\" \"type\": \"bigint) + (v0\"" arena ST-SHAPE
   s\" 1:63: expected a SQL type name that is a name, then optionally a size and any `[]`, found `\"bigint) + (v0\"`; write the type by its name, as `timestamptz`, `float8` or `numeric(10,2)`, with `[]` for an array"
   arena ST-READ-REJECTS
   s\" \"type\": \"numeric(10,2)[]\"" arena ST-SHAPE arena READ-STORE
   STORE-SHAPES @ 0 VEC:AT SHAPE-TYPE @ s" numeric(10,2)[]" T$= ;

\ Whether WRITES-NAME? holds of a SQL text of a description whose one source
\ reads `from`, its `s` from column col and its `p` the IRI, each a JSON string.
: ST-NAMES? ( str str str ^ARENA:arena -- bool )
   {: from:str col:str iri:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, " ST-PART
   out s\" \"sources\": [{\"from\": " ST-PART  out from ST-PART
   out s\" , \"graph\": null, \"s\": {\"col\": " ST-PART  out col ST-PART
   out s\" , \"shape\": \"id\"}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": " ST-PART
   out iri ST-PART
   out s\" }}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}" ST-PART
   out ST-TEXT arena READ-STORE STORE-NAMES @ ;

: TEST-WRITES-NAMES ( ^ARENA:arena -- ) {: arena :}
   s" a store notes a SQL text that writes a name of the plan's form" T-LABEL
   s\" \"f.t1\"" s\" \"s\"" s\" \"urn:p\"" arena ST-NAMES? TTRUE
   s\" \"f\"" s\" \"\\\"t1\\\"\"" s\" \"urn:p\"" arena ST-NAMES? TTRUE
   s" a store notes no quoted literal, other name or IRI" T-LABEL
   s\" \"f('t1')\"" s\" \"s\"" s\" \"urn:p\"" arena ST-NAMES? TFALSE
   s\" \"f\"" s\" \"t01\"" s\" \"urn:p\"" arena ST-NAMES? TFALSE
   s\" \"f\"" s\" \"s\"" s\" \"urn:v1\"" arena ST-NAMES? TFALSE
   s" a store notes a SQL text that ends inside quotes" T-LABEL
   s\" \"f\"" s\" \"\\\"a'b\\\"\"" s\" \"urn:p\"" arena ST-NAMES? TTRUE ;

\ The head of record k's origin.
: ST-HEAD ( ^store n -- n ) {: store:^ k:n :}
   store STORE-SOURCES @ k VEC:AT SOURCE-ORIGIN @ ORIGIN-HEAD @ ;

: TEST-HEADS ( ^ARENA:arena -- ) {: arena :}
   s" a name or a call of literals is written where it is read" T-LABEL
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [" ST-PART
   out s\" {\"from\": \"t.facts\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"f('x')\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"f(1, 'a'::text)\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"\\\"t\\\".\\\"facts\\\"\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"\\\"f\\\"('x')\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"f('x'::numeric(10,2))\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"(SELECT * FROM t.facts)\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"(SELECT * FROM t.facts)\", \"on\": \"id\"}}}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}" ST-PART
   out s\" , {\"from\": \"(SELECT * FROM t.facts)\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"from\": \"f(v0)\"" ST-PART  out ST-SLOTS ST-PART
   out s\" , {\"rows\": {\"from\": \"(SELECT * FROM t.facts WHERE ok)\", \"where\": \"c\"}" ST-PART
   out ST-SLOTS ST-PART  out s" ]}" ST-PART
   out ST-TEXT arena READ-STORE {: store:^ :}
   store 0 ST-HEAD -1 T=  store 1 ST-HEAD -1 T=  store 2 ST-HEAD -1 T=
   store 3 ST-HEAD -1 T=  store 4 ST-HEAD -1 T=  store 5 ST-HEAD -1 T=
   s" one text in sources and a lookup takes one place" T-LABEL
   store 6 ST-HEAD 0 T=  store 7 ST-HEAD 0 T=
   store STORE-SOURCES @ 6 VEC:AT SOURCE-P @ SLOT-KEY @ MATCH nullable
      none OF -2 ENDOF
      some OF KEY-LOOKUP-HEAD @ ENDOF
   ;MATCH 0 T=
   s" a call with a name argument and a rows F take places of their own" T-LABEL
   store 8 ST-HEAD 1 T=  store 9 ST-HEAD 2 T=
   store STORE-HEADS @ {: heads:^ :}
   heads VEC:COUNT 3 T=
   heads 0 VEC:AT @ s" (SELECT * FROM t.facts)" T$=
   heads 1 VEC:AT @ s" f(v0)" T$=
   heads 2 VEC:AT @ s" (SELECT * FROM t.facts WHERE ok)" T$=
   s" host SQL closes each parenthesis it opens and no other" T-LABEL
   s\" {\"from\": \"t) SELECT (1\"}"
   s\" 1:77: expected a SQL FROM item that closes each parenthesis it opens and no other, found `\"t) SELECT (1\"`; balance its parentheses: the statement continues after it"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"(SELECT 1))\"}"
   s\" 1:77: expected a SQL FROM item that closes each parenthesis it opens and no other, found `\"(SELECT 1))\"`; balance its parentheses: the statement continues after it"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"(SELECT (1)\"}"
   s\" 1:77: expected a SQL FROM item that closes each parenthesis it opens and no other, found `\"(SELECT (1)\"`; balance its parentheses: the statement continues after it"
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
   s" an s or p term is a uri" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"term\": {\"type\": \"literal\", \"value\": \"v\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:145: expected a term of type `uri`, found `{`; write a uri term: an RDF subject or predicate is an IRI"
   arena ST-SOURCE-REJECTS
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"term\": {\"type\": \"literal\", \"value\": \"v\"}}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}"
   s" 1:111: expected a term of type `uri`, found `{`; write a uri term: an RDF subject or predicate is an IRI"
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

\ A source whose `o` is the term text.
: ST-O-SOURCE ( ^VEC:vector<u8> str -- ) {: out:^ term:str :}
   out s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\"," ST-PART
   out s\" \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}," ST-PART
   out s\"  \"o\": {\"term\": " ST-PART
   out term ST-PART  out s" }}" ST-PART ;

\ The text of record k's `o` term.
: ST-O-TEXT ( ^store n -- str ) {: store:^ k:n :}
   store STORE-SOURCES @ k VEC:AT SOURCE-O @ SLOT-TEXT @ ;

\ Records of two sources whose `o` terms are a and b give one `o` text.
: ST-SAME-O ( str str ^ARENA:arena -- ) {: a:str b:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\"," ST-PART
   out s\" \"out\": \"o\"}}, \"sources\": [" ST-PART
   out a ST-O-SOURCE  out s" , " ST-PART  out b ST-O-SOURCE
   out s" ]}" ST-PART
   out ST-TEXT arena READ-STORE {: store:^ :}
   store 0 ST-O-TEXT store 1 ST-O-TEXT T$= ;

\ A term with an escape is written by WRITTEN-TERM$, one without by
\ PLAIN-TERM$; terms are one exactly when their texts are equal.
: TEST-ESCAPED-TERMS ( ^ARENA:arena -- ) {: arena :}
   s" a uri with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"uri\", \"value\": \"urn:ab\"}"
   s\" {\"type\": \"uri\", \"value\": \"urn:a\\u0062\"}"
   arena ST-SAME-O
   s" a literal's escapes of one byte give one text" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"a\\nb\"}"
   s\" {\"type\": \"literal\", \"value\": \"a\\u000ab\"}"
   arena ST-SAME-O
   s" a tagged literal with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"ab\", \"xml:lang\": \"en\"}"
   s\" {\"type\": \"literal\", \"value\": \"a\\u0062\", \"xml:lang\": \"en\"}"
   arena ST-SAME-O
   s" a typed literal with an escape has the text of one without" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"12\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}"
   s\" {\"type\": \"literal\", \"value\": \"1\\u0032\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}"
   arena ST-SAME-O ;

: TEST-KEY-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" keys is an object" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": 1, \"sources\": []}"
   s" 1:36: expected an object of key sets, found `1`; name each key set in `keys`"
   arena ST-READ-REJECTS
   s" a key set is its array type, a string" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": 1}, \"sources\": []}"
   s" 1:42: expected a string, found `1`; write the value as a JSON string"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": {\"type\": \"t\"}}, \"sources\": []}"
   s" 1:42: expected a string, found `{`; write the value as a JSON string"
   arena ST-READ-REJECTS
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": \"\"}, \"sources\": []}"
   s\" 1:42: expected a SQL array type name, found `\"\"`; name the set's SQL array type in `keys`"
   arena ST-READ-REJECTS
   s" the keys text is an object" T-LABEL
   s" 1"
   s" 1:1: expected an object of key sets, found `1`; name each key set in an object"
   arena ST-KEYS-REJECT
   s" a keys text's set is an object of strings" T-LABEL
   s\" {\"k\": 1}"
   s" 1:7: expected an object of constants and their keys, found `1`; map each IRI or string to the SQL array literal of its keys"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": 1}}"
   s" 1:17: expected a string, found `1`; write the value as a JSON string"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{\\u0000}\"}}"
   s\" 1:17: expected a string without U+0000, found `\"{\\u0000}\"`; remove U+0000 from the string: PostgreSQL text cannot hold it"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"ab}\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"ab}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{a\\\\}\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{a\\\\}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{ }\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{ }\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{{1}}\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{{1}}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{a,}\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{a,}\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{a}b\"}}"
   s\" 1:17: expected a one-dimensional SQL array literal, found `\"{a}b\"`; write the keys as PostgreSQL writes an array, such as {1,2}"
   arena ST-KEYS-REJECT
   s" a key set holds no NULL" T-LABEL
   s\" {\"k\": {\"urn:a\": \"{700,nUlL}\"}}"
   s\" 1:17: expected keys without NULL, found `\"{700,nUlL}\"`; remove the NULL: a key set holds no NULL"
   arena ST-KEYS-REJECT
   s\" {\"k\": {\"urn:a\": \"{NULL}\"}}"
   s\" 1:17: expected keys without NULL, found `\"{NULL}\"`; remove the NULL: a key set holds no NULL"
   arena ST-KEYS-REJECT
   s" a keys text names declared sets" T-LABEL
   s\" {\"k\": {}, \"no\": {}}"
   s\" 1:11: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-KEYS-REJECT
   s" a keys text names a set once" T-LABEL
   s\" {\"k\": {}, \"j\": {}, \"k\": {}}"
   s\" 1:20: expected each member once, found `\"k\"`; remove the repeated member, keeping one"
   arena ST-KEYS-REJECT
   s" a set's first repeated constant is rejected at its second place" T-LABEL
   s\" {\"k\": {\"urn:b\": \"{1}\", \"urn:a\": \"{2}\", \"urn:b\": \"{3}\", \"urn:a\": \"{4}\"}}"
   s\" 1:40: expected each member once, found `\"urn:b\"`; remove the repeated member, keeping one"
   arena ST-KEYS-REJECT
   s" a set's members hold one-dimensional array literals" T-LABEL
   ST-KEYED arena READ-STORE {: st:^ :}
   s\" {\"j\": {\"urn:a\": \"{\\\"a,\\\\\\\"}\\\",c}\"}}" {: keys:str :}
   [: >r keys st arena r> READ-MEMBERS drop ;] ARENA:WITH {: lists:^ :}
   lists 1 VEC:AT @ 0 VEC:AT MEMBER-KEYS @ s\" {\"a,\\\"}\",c}" T$=
   s" a set the keys text leaves out lists none" T-LABEL
   lists 0 VEC:AT @ VEC:COUNT 0 T=
   s" a key's set is declared" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"k\", \"set\": \"no\"}}}]}"
   s\" 1:178: expected the name of a key set in `keys`, found `\"no\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS
   s" a keyed slot's shape holds no term but IRIs and strings" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s\" 1:145: expected a shape holding only IRIs or only xsd:string literals beside `key`, found `\"id\"`; give the slot a shape holding only IRIs or only xsd:string literals, or remove `key`: a key set lists only IRIs and strings"
   arena ST-READ-REJECTS
   s" a keyed slot's shape holds no typed literal" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"number\": {\"in\": \"i\", \"out\": \"o\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\"]}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"o\": {\"col\": \"c\", \"shape\": \"number\", \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s\" 1:204: expected a shape holding only IRIs or only xsd:string literals beside `key`, found `\"number\"`; give the slot a shape holding only IRIs or only xsd:string literals, or remove `key`: a key set lists only IRIs and strings"
   arena ST-READ-REJECTS
   s" a keyed part listing values of a root holding any term" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\"}, \"word\": {\"within\": \"id\", \"values\": [\"x\"]}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"word\", \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   s\" 1:188: expected a shape holding only IRIs or only xsd:string literals beside `key`, found `\"word\"`; give the slot a shape holding only IRIs or only xsd:string literals, or remove `key`: a key set lists only IRIs and strings"
   arena ST-READ-REJECTS
   s" a keyed part listing values holds only strings of a mixed root" T-LABEL
   s\" {\"bytes\": 1, \"shapes\": {\"text\": {\"in\": \"i\", \"out\": \"o\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\", \"http://www.w3.org/1999/02/22-rdf-syntax-ns#langString\"]}, \"word\": {\"within\": \"text\", \"values\": [\"x\", \"y\"]}, \"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [{\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"}, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"c\", \"shape\": \"word\", \"key\": {\"col\": \"k\", \"set\": \"k\"}}}]}"
   arena READ-STORE STORE-SOURCES @ VEC:COUNT 1 T= ;

\ Set s's fans in a keys text's, none where the text gives none.
: ST-SET-FANS ( nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>> n
      -- nullable<VEC:vector<nullable<fan>>> )
   {: all s:n :}
   all MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF s VEC:AT @ ENDOF
   ;MATCH ;

\ Member k's fan in a set's fans, -1 each where it has none, which no count
\ is.
: ST-FAN ( nullable<VEC:vector<nullable<fan>>> n -- n n ) {: es k:n :}
   es MATCH nullable
      none OF -1 -1 ENDOF
      some OF k VEC:AT @ MATCH nullable
            none OF -1 -1 ENDOF
            some OF {: e:^ :} e FAN-ROWS @ e FAN-SUBJECTS @ ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: TEST-KEY-FANS ( ^ARENA:arena -- ) {: arena :}
   ST-KEYED arena READ-STORE {: st:^ :}
   s\" {\"j\": {\"urn:b\": \"{1,2}\", \"urn:c\": {\"ends\": [7, 0], \"keys\": \"{1,2}\"}, \"urn:a\": {\"keys\": \"{1,2}\", \"ends\": [6, 3]}}}"
   {: keys:str :}
   [: >r keys st arena r> READ-MEMBERS ;] ARENA:WITH {: lists:^ all :}
   lists 1 VEC:AT @ {: ms:^ :}
   all 1 ST-SET-FANS {: es :}
   s" a constant's object reads the keys its string would" T-LABEL
   ms 0 VEC:AT MEMBER-KEYS @ ms 1 VEC:AT MEMBER-KEYS @ T$=
   ms 2 VEC:AT MEMBER-KEYS @ ms 1 VEC:AT MEMBER-KEYS @ T$=
   s" a constant's object keeps its fan, its members in any order" T-LABEL
   es 0 ST-FAN {: r:n s:n :}  r 6 T=  s 3 T=
   es 2 ST-FAN {: r2:n s2:n :}  r2 7 T=  s2 0 T=
   s" a constant's string keeps no fan" T-LABEL
   es 1 ST-FAN {: r3:n s3:n :}  r3 -1 T=  s3 -1 T=
   s" a set the keys text gives no fan has none" T-LABEL
   all 0 ST-SET-FANS NULLABLE:SOME? TFALSE
   s" a keys text that gives no fan has none" T-LABEL
   s\" {\"j\": {\"urn:b\": \"{1,2}\"}}" {: plain:str :}
   [: >r plain st arena r> READ-MEMBERS nip ;] ARENA:WITH
   NULLABLE:SOME? TFALSE
   s" a set after one with a fan has none where the text gives none" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, 2]}}, \"j\": {\"urn:b\": \"{2}\"}}"
   {: after:str :}
   [: >r after st arena r> READ-MEMBERS nip ;] ARENA:WITH {: one :}
   one 0 ST-SET-FANS 0 ST-FAN {: r4:n s4:n :}  r4 1 T=  s4 2 T=
   one 1 ST-SET-FANS NULLABLE:SOME? TFALSE
   s" each set keeps its own fans" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, 2]}}, \"j\": {\"urn:b\": {\"keys\": \"{2}\", \"ends\": [4, 5]}}}"
   {: each:str :}
   [: >r each st arena r> READ-MEMBERS nip ;] ARENA:WITH {: two :}
   two 0 ST-SET-FANS 0 ST-FAN {: r5:n s5:n :}  r5 1 T=  s5 2 T=
   two 1 ST-SET-FANS 0 ST-FAN {: r6:n s6:n :}  r6 4 T=  s6 5 T=
   s" a constant's object lacking `keys` is rejected at its end" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"ends\": [1, 1]}}}"
   s" 1:32: expected a member `keys`, found `}`; add the member to the object"
   arena ST-KEYS-REJECT
   s" a constant's object lacking `ends` is rejected at its end" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\"}}}"
   s" 1:31: expected a member `ends`, found `}`; add the member to the object"
   arena ST-KEYS-REJECT
   s" a constant's object member repeated is rejected" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"keys\": \"{2}\", \"ends\": [1, 1]}}}"
   s\" 1:33: expected each member once, found `\"keys\"`; remove the repeated member, keeping one"
   arena ST-KEYS-REJECT
   s" a constant's object has no other member" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"rows\": 1}}}"
   s\" 1:33: expected `keys` or `ends`, found `\"rows\"`; remove the member: a constant's entry has no other"
   arena ST-KEYS-REJECT
   s" a constant's object's keys are checked as its string's" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{NULL}\", \"ends\": [1, 1]}}}"
   s\" 1:26: expected keys without NULL, found `\"{NULL}\"`; remove the NULL: a key set holds no NULL"
   arena ST-KEYS-REJECT
   s" a constant's `ends` are an array" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": 3}}}"
   s" 1:41: expected an array of two whole numbers from 0, found `3`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT
   s" a constant's `ends` are whole numbers" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, 1.5]}}}"
   s" 1:45: expected an array of two whole numbers from 0, found `1.5`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT
   s" a constant's `ends` are from 0" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, -1]}}}"
   s" 1:45: expected an array of two whole numbers from 0, found `-1`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT
   s" a constant's `ends` fit a cell" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, 9223372036854775808]}}}"
   s" 1:45: expected an array of two whole numbers from 0, found `9223372036854775808`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT
   s" a constant's `ends` are no fewer than two" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1]}}}"
   s" 1:43: expected an array of two whole numbers from 0, found `]`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT
   s" a constant's `ends` are no more than two" T-LABEL
   s\" {\"k\": {\"urn:a\": {\"keys\": \"{1}\", \"ends\": [1, 1, 1]}}}"
   s" 1:48: expected an array of two whole numbers from 0, found `1`; write the constant's rows and distinct subjects as [r, s]"
   arena ST-KEYS-REJECT ;

\ Members the format does not name, out of order or repeated, each
\ rejected at its key.
: TEST-MEMBER-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" an unknown top-level member is rejected" T-LABEL
   s\" {\"bytes\": 1, \"shape\": {}, \"sources\": []}"
   s\" 1:14: expected `bytes`, `shapes`, `keys`, `ordered`, `parameterized` or `sources`, found `\"shape\"`; remove the member: a description has no other"
   arena ST-READ-REJECTS
   s" an unknown source member is rejected" T-LABEL
   s\" {\"form\": \"f\"}"
   s\" 1:69: expected `from`, `rows`, `table`, `graph`, `s`, `p` or `o`, found `\"form\"`; remove the member: a source has no other"
   arena ST-SOURCE-REJECTS
   s" an unknown slot member is rejected" T-LABEL
   s\" {\"from\": \"f\", \"graph\": null, \"s\": {\"col\": \"c\", \"shape\": \"id\", \"uniq\": true}}"
   s\" 1:130: expected `col`, `shape`, `term`, `cols`, `key`, `only`, `pair`, `unique`, `indexed`, `notnull`, `digest`, `fragments`, `present`, `carries` or `guard`, found `\"uniq\"`; remove the member: a slot has no other"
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
   s\" {\"bytes\": 1, \"shapes\": {}, \"keys\": {\"k\": \"t\", \"k\": \"t\"}, \"sources\": []}"
   s\" 1:47: expected each member once, found `\"k\"`; remove the repeated member, keeping one"
   arena ST-READ-REJECTS
   s" a repeated shape name is rejected" T-LABEL
   s\" \"id\": {\"in\": \"i\", \"out\": \"o\"}, \"id\": {\"in\": \"i\", \"out\": \"o\"}"
   s\" 1:56: expected each member once, found `\"id\"`; remove the repeated member, keeping one"
   arena ST-SHAPES-REJECT
   s" bytes has no fraction or exponent" T-LABEL
   s\" {\"bytes\": 1e6, \"shapes\": {}, \"sources\": []}"
   s" 1:11: expected a whole number of bytes above 0, found `1e6`; give the largest answer in bytes"
   arena ST-READ-REJECTS ;

\ text with its first `from` replaced by `to`.
: ST-REPLACE ( str str str ^ARENA:arena -- str )
   {: text:str from:str to:str arena :}
   arena ST-NEW {: out:^ :}
   text from STR:FIND-SUB MATCH option
      none OF 0 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: at:n :}
   out text STR:DATA at >str ST-PART  out to ST-PART
   out text STR:DATA at + from STR:LEN +  text STR:LEN at - from STR:LEN -
   >str ST-PART
   out ST-TEXT ;

\ A store of key set k with a fact source of t.f stating `carries` on s,
\ the type source's text first.
: ST-CARRIES ( str str ^ARENA:arena -- str )
   {: ty:str carries:str arena :}
   arena ST-NEW {: out:^ :}
   out s\" {\"bytes\": 1, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"t\"}, \"sources\": [" ST-PART
   out ty ST-PART
   out s\" , {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"carries\": " ST-PART
   out carries ST-PART
   out s\" }, \"p\": {\"col\": \"p\", \"shape\": \"id\"}, \"o\": {\"col\": \"o\", \"shape\": \"id\"}}]}" ST-PART
   out ST-TEXT ;

\ A type source of t.n: s unique, p rdf:type, o keyed on kind in set k.
: ST-TYPE ( -- str )
   s\" {\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"k\"}}}" ;

\ A `carries` of rdf:type keyed on s_kind in set k.
: ST-TYPE-CARRY ( -- str )
   s\" {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"k\"}}" ;

\ The member `graph` naming urn:g.
: ST-GRAPH ( -- str )
   s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}" ;

\ ST-TYPE-CARRY after the member `graph` given.
: ST-GRAPH-CARRY ( str ^ARENA:arena -- str )
   {: graph:str arena :}
   arena ST-NEW {: out:^ :}
   out s" {" ST-PART  out graph ST-PART  out s" , " ST-PART
   ST-TYPE-CARRY s" {" out ST-TEXT arena ST-REPLACE ;

: TEST-CARRIES-REJECTS ( ^ARENA:arena -- ) {: arena :}
   s" a carries naming a type source's predicate reads" T-LABEL
   ST-TYPE ST-TYPE-CARRY arena ST-CARRIES arena READ-STORE drop
   s" a carries naming a predicate no type source has is rejected" T-LABEL
   ST-TYPE ST-TYPE-CARRY s\" {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}" s\" {\"type\": \"uri\", \"value\": \"urn:x\"}" arena ST-REPLACE
   arena ST-CARRIES
   s" 1:434: expected the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column, found `{`; name such a type source's predicate and graph, or remove `carries`"
   arena ST-READ-REJECTS
   s" a carries naming a source whose s is not unique is rejected" T-LABEL
   ST-TYPE s\" , \"unique\": true" s" " arena ST-REPLACE
   ST-TYPE-CARRY arena ST-CARRIES
   s" 1:418: expected the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column, found `{`; name such a type source's predicate and graph, or remove `carries`"
   arena ST-READ-REJECTS
   s" a carries naming a source of another graph is rejected" T-LABEL
   ST-TYPE s\" \"graph\": null" s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}" arena ST-REPLACE
   ST-TYPE-CARRY arena ST-CARRIES
   s" 1:463: expected the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column, found `{`; name such a type source's predicate and graph, or remove `carries`"
   arena ST-READ-REJECTS
   s" a carries naming the graph of a type source reads" T-LABEL
   ST-TYPE s\" \"graph\": null" ST-GRAPH arena ST-REPLACE
   ST-GRAPH arena ST-GRAPH-CARRY arena ST-CARRIES arena READ-STORE drop
   s" a carries naming a graph whose type sources lack its p is rejected at the graph" T-LABEL
   ST-TYPE ST-GRAPH arena ST-GRAPH-CARRY arena ST-CARRIES
   s" 1:438: expected the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column, found `{`; name such a type source's predicate and graph, or remove `carries`"
   arena ST-READ-REJECTS
   s" a carries graph is null or a uri term" T-LABEL
   ST-TYPE s\" \"graph\": \"urn:g\"" arena ST-GRAPH-CARRY arena ST-CARRIES
   s\" 1:438: expected null or a term of type `uri`, found `\"urn:g\"`; write null for the default graph or a uri term"
   arena ST-READ-REJECTS
   s" a carries key's set is in keys" T-LABEL
   ST-TYPE ST-TYPE-CARRY s\" \"set\": \"k\"" s\" \"set\": \"j\"" arena ST-REPLACE
   arena ST-CARRIES
   s\" 1:543: expected the name of a key set in `keys`, found `\"j\"`; declare the key set in `keys` or name a declared one"
   arena ST-READ-REJECTS
   s" a carries has a p and a key" T-LABEL
   ST-TYPE s\" {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}" arena ST-CARRIES
   s" 1:509: expected a member `key`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s" a carries with only a key is rejected" T-LABEL
   ST-TYPE s\" {\"key\": {\"col\": \"p_kind\", \"set\": \"k\"}}" arena ST-CARRIES
   s" 1:465: expected a member `p`, found `}`; add the member to the object"
   arena ST-READ-REJECTS
   s" a carries is on no term slot" T-LABEL
   ST-TYPE ST-TYPE-CARRY arena ST-CARRIES
   s\" \"p\": {\"col\": \"p\", \"shape\": \"id\"}" s\" \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"p_kind\", \"set\": \"k\"}}}" arena ST-REPLACE
   s" 1:611: expected no `carries` on a term slot, found `{`; remove it: a term slot holds its `term` alone"
   arena ST-READ-REJECTS
   s" a carries is in no column of cols" T-LABEL
   ST-TYPE ST-TYPE-CARRY arena ST-CARRIES
   s\" \"o\": {\"col\": \"o\", \"shape\": \"id\"}" s\" \"o\": {\"cols\": [{\"col\": \"o\", \"shape\": \"id\", \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"k\"}}}, {\"col\": \"o_text\", \"shape\": \"id\"}]}" arena ST-REPLACE
   s" 1:639: expected no `carries` in a column of `cols`, found `{`; move `carries` beside `cols`: it holds for the slot's value, whichever column holds it"
   arena ST-READ-REJECTS
   s" a carries beside cols naming no type source is rejected" T-LABEL
   ST-TYPE ST-TYPE-CARRY arena ST-CARRIES
   s\" \"o\": {\"col\": \"o\", \"shape\": \"id\"}" s\" \"o\": {\"cols\": [{\"col\": \"o\", \"shape\": \"id\"}, {\"col\": \"o_text\", \"shape\": \"id\"}], \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"urn:x\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"k\"}}}" arena ST-REPLACE
   s" 1:681: expected the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column, found `{`; name such a type source's predicate and graph, or remove `carries`"
   arena ST-READ-REJECTS ;

: TEST-STORE ( -- )
   [: TEST-STORE-REJECTS ;] ARENA:WITH
   [: TEST-HOLDS-REJECTS ;] ARENA:WITH
   [: TEST-WITHIN-REJECTS ;] ARENA:WITH
   [: TEST-NESTED ;] ARENA:WITH
   [: TEST-VALUES ;] ARENA:WITH
   [: TEST-VALUES-REJECTS ;] ARENA:WITH
   [: TEST-SLOT-REJECTS ;] ARENA:WITH
   [: TEST-COLS-REJECTS ;] ARENA:WITH
   [: TEST-NOTNULL ;] ARENA:WITH
   [: TEST-READ-DIGEST ;] ARENA:WITH [: TEST-READ-FRAGMENTS ;] ARENA:WITH
   [: TEST-READ-PRESENT ;] ARENA:WITH
   [: TEST-READ-ORDERED ;] ARENA:WITH
   [: TEST-READ-PARAMETERIZED ;] ARENA:WITH
   [: TEST-READ-LOOKUP ;] ARENA:WITH
   [: TEST-LOOKUP-APART ;] ARENA:WITH
   [: TEST-SCOPE ;] ARENA:WITH
   [: TEST-IMPLIES ;] ARENA:WITH
   [: TEST-FOLLOWS ;] ARENA:WITH
   [: TEST-SCAN ;] ARENA:WITH
   [: TEST-TABLE ;] ARENA:WITH
   [: TEST-ROWS-REJECTS ;] ARENA:WITH
   [: TEST-EMPTY-NAME ;] ARENA:WITH
   [: TEST-HOST-REFERENCES ;] ARENA:WITH
   [: TEST-HOST-UNCLOSED ;] ARENA:WITH
   [: TEST-HOST-HIDDEN ;] ARENA:WITH
   [: TEST-HOST-FORMS ;] ARENA:WITH
   [: TEST-WRITES-NAMES ;] ARENA:WITH
   [: TEST-HEADS ;] ARENA:WITH
   [: TEST-TERM-REJECTS ;] ARENA:WITH
   [: TEST-ESCAPED-TERMS ;] ARENA:WITH
   [: TEST-KEY-REJECTS ;] ARENA:WITH
   [: TEST-KEY-FANS ;] ARENA:WITH
   [: TEST-MEMBER-REJECTS ;] ARENA:WITH
   [: TEST-CARRIES-REJECTS ;] ARENA:WITH ;

TEST-STORE

;package

T-REPORT
