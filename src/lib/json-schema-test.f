\ json-schema-test.f - schemas through JSON-SCHEMA:COMPILE: the shapes the
\ consumers register and each rejected schema's text; through
\ JSON-SCHEMA:COMPILE-ASSERTING: format date, and other formats read past;
\ values through JSON-SCHEMA:VALID?, each violation's text, definitions by
\ $ref among them; through JSON-SCHEMA:ADMIT, the text with each number an
\ integer place takes written as its digits.
\ Run: bin/hb --load src/lib/json-schema-test.f

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/json.f
require src/lib/json-schema.f
require src/lib/json/value.f

package JSON-SCHEMA-TEST

: PARSED ( str ^ARENA:arena -- JSON-SCHEMA:schema ) {: t:str a:^ :}
   t JSON:PARSE a JSON-SCHEMA:COMPILE ;

: ASSERTED ( str ^ARENA:arena -- JSON-SCHEMA:schema ) {: t:str a:^ :}
   t JSON:PARSE a JSON-SCHEMA:COMPILE-ASSERTING ;

: COMPILE-ONLY ( str -- )
   [: PARSED drop ;] ARENA:WITH ;

: ACCEPTS ( str -- ) {: t:str :}
   [: t COMPILE-ONLY ;] catch 0 T= ;

\ The schema is rejected with exactly the text given.
: REJECTS ( str str -- ) {: t:str w:str :}
   [: t COMPILE-ONLY ;] JSON-SCHEMA:E-SCHEMA TTHROWSQ
   JSON-SCHEMA:E-SCHEMA REASON:TEXT$ w T$=
   REASON:RELEASE ;

\ The schema is rejected, format asserted, with exactly the text given.
: ASSERTED-REJECTS ( str str -- ) {: t:str w:str :}
   [: t [: ASSERTED drop ;] ARENA:WITH ;] JSON-SCHEMA:E-SCHEMA TTHROWSQ
   JSON-SCHEMA:E-SCHEMA REASON:TEXT$ w T$=
   REASON:RELEASE ;

: TAKEN ( -- )
   s" COMPILE takes a Tender shape: a type array, enum, items, minimum" T-LABEL
   s\" {\"type\":\"object\",\"properties\":{\"limit\":{\"type\":[\"integer\",\"null\"],\"minimum\":1},\"state\":{\"type\":\"string\",\"enum\":[\"open\",\"closed\"]},\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}},\"required\":[\"state\"]}" ACCEPTS
   s" COMPILE takes a Maki shape: anyOf, pattern, maxProperties, lengths, number" T-LABEL
   s\" {\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\",\"pattern\":\"^[a-z][a-z0-9-]*$\",\"minLength\":1,\"maxLength\":64},\"weight\":{\"type\":\"number\",\"minimum\":0.5,\"maximum\":1e3},\"target\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"integer\"}]},\"labels\":{\"type\":\"object\",\"maxProperties\":8}},\"additionalProperties\":false}" ACCEPTS
   s" COMPILE takes a Zen shape: $schema, oneOf, format, uniqueItems, {}, enum with null" T-LABEL
   s\" {\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"type\":\"object\",\"description\":\"A step\",\"properties\":{\"when\":{\"type\":\"string\",\"format\":\"date-time\"},\"step\":{\"oneOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]},\"ids\":{\"type\":\"array\",\"items\":{\"type\":\"string\"},\"uniqueItems\":true,\"minItems\":1,\"maxItems\":10},\"extra\":{},\"mode\":{\"enum\":[\"a\",null]}}}" ACCEPTS ;

: REJECTED ( -- )
   s" COMPILE rejects an unknown keyword, listing the keywords" T-LABEL
   s\" {\"type\":\"integer\",\"multipleOf\":2}"
   s\" 1:19: expected one of `$schema`, `type`, `enum`, `minimum`, `maximum`, `minLength`, `maxLength`, `pattern`, `properties`, `required`, `additionalProperties`, `maxProperties`, `items`, `minItems`, `maxItems`, `uniqueItems`, `anyOf`, `oneOf`, `description`, `title`, `default`, `examples`, `deprecated`, `readOnly`, `writeOnly`, `$comment`, `format`, `$ref`, `$defs`, found `\"multipleOf\"`; rename the member to one of those, or remove it"
   REJECTS
   s" COMPILE rejects `$schema` in a sub-schema" T-LABEL
   s\" {\"items\":{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\"}}"
   s\" 1:11: expected one of `type`, `enum`, `minimum`, `maximum`, `minLength`, `maxLength`, `pattern`, `properties`, `required`, `additionalProperties`, `maxProperties`, `items`, `minItems`, `maxItems`, `uniqueItems`, `anyOf`, `oneOf`, `description`, `title`, `default`, `examples`, `deprecated`, `readOnly`, `writeOnly`, `$comment`, `format`, `$ref`, found `\"$schema\"`; rename the member to one of those, or remove it"
   REJECTS
   s" COMPILE rejects `$schema` naming another dialect" T-LABEL
   s\" {\"$schema\":\"http://json-schema.org/draft-07/schema#\"}"
   s\" 1:12: expected `$schema` as `https://json-schema.org/draft/2020-12/schema`, found `\"http://json-schema.org/draft-07...`; name the 2020-12 dialect, or remove `$schema`"
   REJECTS
   s" COMPILE rejects an unknown type name" T-LABEL
   s\" {\"type\":\"text\"}"
   s\" 1:9: expected `type` as one of `null`, `boolean`, `object`, `array`, `number`, `string` and `integer`, found `\"text\"`; write one of those type names"
   REJECTS
   s" COMPILE rejects an empty type array at its `[`" T-LABEL
   s\" {\"type\":[]}"
   s\" 1:9: expected `type` as an array of one type name or more, found `[`; name a type, or remove `type`"
   REJECTS
   s" COMPILE rejects a repeated type at its second copy" T-LABEL
   s\" {\"type\":[\"string\",\"null\",\"string\"]}"
   s\" 1:26: expected `type` naming each type once, found `\"string\"`; remove the repeated type name"
   REJECTS
   s" COMPILE rejects an empty enum at its `[`" T-LABEL
   s\" {\"enum\":[ ]}"
   s\" 1:9: expected `enum` as an array of one value or more, found `[`; list the values allowed in an array"
   REJECTS
   s" COMPILE rejects a negative minLength" T-LABEL
   s\" {\"minLength\":-1}"
   s\" 1:14: expected `minLength` as an integer from 0 to 9223372036854775807, found `-1`; write an integer in that range"
   REJECTS
   s" COMPILE rejects a fractional minLength" T-LABEL
   s\" {\"minLength\":1.5}"
   s\" 1:14: expected `minLength` as an integer from 0 to 9223372036854775807, found `1.5`; write an integer in that range"
   REJECTS
   s" COMPILE rejects a minimum written as a string" T-LABEL
   s\" {\"minimum\":\"0\"}"
   s\" 1:12: expected `minimum` as a number, found `\"0\"`; write a number, with no quotes"
   REJECTS
   s" COMPILE rejects a pattern REGEX rejects, with REGEX's text" T-LABEL
   s\" {\"type\":\"string\",\"pattern\":\"(a\"}"
   s\" 1:28: expected a pattern the dialect takes, found `\"(a\"`; pattern column 3: expected `)` to close a group, found the end of the pattern; close each `(` with `)`; rewrite the pattern as its text says"
   REJECTS
   s" COMPILE rejects properties that are no object" T-LABEL
   s\" {\"properties\":[\"a\"]}"
   s\" 1:15: expected `properties` as an object of schema objects, found `[`; write an object mapping each property name to its schema"
   REJECTS
   s" COMPILE rejects a required name that is no string" T-LABEL
   s\" {\"required\":[\"a\",1]}"
   s\" 1:18: expected `required` as an array of property names, found `1`; write the names as strings in an array"
   REJECTS
   s" COMPILE rejects a required name repeated at its second copy" T-LABEL
   s\" {\"required\":[\"a\",\"b\",\"a\"]}"
   s\" 1:22: expected `required` naming each property once, found `\"a\"`; remove the repeated name"
   REJECTS
   s" COMPILE rejects additionalProperties a number" T-LABEL
   s\" {\"additionalProperties\":1}"
   s\" 1:25: expected `additionalProperties` as `true`, `false` or a schema object, found `1`; write a schema object, `{}` for any value"
   REJECTS
   s" COMPILE rejects items `true`" T-LABEL
   s\" {\"type\":\"array\",\"items\":true}"
   s\" 1:25: expected `items` as a schema object, found `true`; write a schema object, `{}` for any value"
   REJECTS
   s" COMPILE rejects an empty anyOf at its `[`" T-LABEL
   s\" {\"anyOf\":[]}"
   s\" 1:10: expected `anyOf` as an array of one schema object or more, found `[`; list the alternatives' schemas in an array"
   REJECTS
   s" COMPILE rejects uniqueItems beside object items, at its `true`" T-LABEL
   s\" {\"type\":\"array\",\"uniqueItems\":true,\"items\":{\"type\":\"object\"}}"
   s\" 1:31: expected `uniqueItems` beside `items` whose `type` names scalar types only, found `true`; remove `uniqueItems`, or give `items` a `type` of scalars only"
   REJECTS
   s" COMPILE rejects a minimum whose exponent leaves a cell" T-LABEL
   s\" {\"minimum\":1e99999999999999999999}"
   s\" 1:12: expected `minimum` as a number whose exponent a signed 64-bit cell holds, found `1e99999999999999999999`; write the bound with a smaller exponent"
   REJECTS
   s" COMPILE rejects an enum number whose exponent leaves a cell" T-LABEL
   s\" {\"enum\":[1e99999999999999999999]}"
   s\" 1:10: expected `enum` values whose exponents a signed 64-bit cell holds, found `1e99999999999999999999`; write each number with a smaller exponent"
   REJECTS
   s" COMPILE rejects an enum number nested in a value, at the number" T-LABEL
   s\" {\"enum\":[{\"a\":[1,1e99999999999999999999]}]}"
   s\" 1:18: expected `enum` values whose exponents a signed 64-bit cell holds, found `1e99999999999999999999`; write each number with a smaller exponent"
   REJECTS
   s" COMPILE rejects a $ref naming no definition" T-LABEL
   s\" {\"properties\":{\"a\":{\"$ref\":\"#/$defs/b\"}},\"$defs\":{\"c\":{}}}"
   s\" 1:28: expected `$ref` naming a definition in the root's `$defs`, found `\"#/$defs/b\"`; add the definition it names to `$defs`, or name one `$defs` holds"
   REJECTS
   s" COMPILE rejects a $ref of another form" T-LABEL
   s\" {\"$ref\":\"#/definitions/a\"}"
   s\" 1:9: expected `$ref` as `#/$defs/` and a definition's name holding no `/`, `~` or `%`, found `\"#/definitions/a\"`; refer to a definition in the root's `$defs` by its name"
   REJECTS
   s" COMPILE rejects a $ref beside a keyword that states a rule" T-LABEL
   s\" {\"type\":\"string\",\"$ref\":\"#/$defs/a\",\"$defs\":{\"a\":{}}}"
   s\" 1:25: expected `$ref` beside no keyword that states a rule, found `\"#/$defs/a\"`; move the keywords beside it into the definition it names, or remove `$ref`"
   REJECTS
   s" COMPILE rejects a definition that judges its own value by itself" T-LABEL
   s\" {\"$defs\":{\"a\":{\"anyOf\":[{\"type\":\"null\"},{\"$ref\":\"#/$defs/a\"}]}}}"
   s\" 1:49: expected `$ref` leading to no definition that comes back to itself through `$ref`, `anyOf` and `oneOf` alone, found `\"#/$defs/a\"`; move that definition's `$ref` below `properties`, `additionalProperties` or `items`, or name another definition"
   REJECTS ;

\ Each cell holds a vector, NULL-PTR while it is not made.
TYPED-VARIABLE VIOLATION ^VEC:vector<u8>
TYPED-VARIABLE NESTED ^VEC:vector<u8>

: MAKE ( ^^VEC:vector<u8> -- ) {: c:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW c ! ;

: UNMAKE ( ^^VEC:vector<u8> -- ) {: c:^ :}
   c @ VEC:DELETE  NULL-PTR c ! ;

: VIOLATION$ ( -- str ) VIOLATION @ VEC:BYTES ;

: CHECKED ( str str bool ^ARENA:arena -- bool )
   {: v:str s:str asserts:bool a:^ :}
   asserts if s a ASSERTED else s a PARSED then {: sc :}
   v JSON:PARSE sc VIOLATION @ JSON-SCHEMA:VALID? ;

\ The value v checked against the schema s, the vector cleared first,
\ format asserted when asserts.
: JUDGED ( str str bool -- bool ) {: s:str v:str asserts:bool :}
   VIOLATION @ 0 VEC:RESIZE
   v s asserts [: CHECKED ;] ARENA:WITH ;

: VERDICT ( str str -- bool ) false JUDGED ;

: PASSES ( str str -- )
   VERDICT TTRUE  VIOLATION$ s" " T$= ;

\ The value fails with exactly the text given.
: FAILS ( str str str -- ) {: s:str v:str w:str :}
   s v VERDICT TFALSE  VIOLATION$ w T$= ;

: ASSERTED-PASSES ( str str -- )
   true JUDGED TTRUE  VIOLATION$ s" " T$= ;

\ The value fails, format asserted, with exactly the text given.
: ASSERTED-FAILS ( str str str -- ) {: s:str v:str w:str :}
   s v true JUDGED TFALSE  VIOLATION$ w T$= ;

: SAPD$ ( -- str )
   s\" {\"type\":\"object\",\"properties\":{\"filter\":{\"type\":\"string\"},\"top\":{\"type\":\"integer\",\"minimum\":0,\"maximum\":500},\"key\":{\"type\":\"object\",\"additionalProperties\":{\"type\":\"string\"}}},\"required\":[\"filter\"],\"additionalProperties\":false}" ;

: SAPD ( -- )
   s" VALID? takes sapd's arguments" T-LABEL
   SAPD$ s\" {\"filter\":\"x\",\"top\":5,\"key\":{\"a\":\"b\"}}" PASSES
   s" VALID? rejects a root of the wrong type" T-LABEL
   SAPD$ s" []"
   s" : expected a value of type `object`, found `[]`; send an object with member `filter`"
   FAILS
   s" VALID? names the member an object of the wrong type needs" T-LABEL
   s\" {\"type\":\"object\",\"required\":[\"mm\"],\"properties\":{\"mm\":{\"type\":\"number\"}}}"
   s" 1"
   s" : expected a value of type `object`, found `1`; send an object with member `mm`"
   FAILS
   s" VALID? names the members an object of the wrong type needs" T-LABEL
   s\" {\"type\":\"object\",\"required\":[\"x\",\"y\"],\"properties\":{\"x\":{\"type\":\"number\"},\"y\":{\"type\":\"number\"}}}"
   s" 1"
   s" : expected a value of type `object`, found `1`; send an object with members `x` and `y`"
   FAILS
   s" VALID? rejects a member properties does not name, listing them" T-LABEL
   SAPD$ s\" {\"filters\":\"x\"}"
   s" : expected only the members `filter`, `top` and `key`, found `filters`; rename it to one of those or remove it"
   FAILS
   s" VALID? rejects a fraction where an integer belongs" T-LABEL
   SAPD$ s\" {\"filter\":\"x\",\"top\":1.5}"
   s" .top: expected a value of type `integer`, found `1.5`; send a whole number"
   FAILS
   s" VALID? rejects a number above the maximum" T-LABEL
   SAPD$ s\" {\"filter\":\"x\",\"top\":501}"
   s" .top: expected a number of at most `500`, found `501`; send a number in that range"
   FAILS
   s" VALID? rejects a number below the minimum" T-LABEL
   SAPD$ s\" {\"filter\":\"x\",\"top\":-1}"
   s" .top: expected a number of at least `0`, found `-1`; send a number in that range"
   FAILS
   s" VALID? rejects a member additionalProperties' schema rejects" T-LABEL
   SAPD$ s\" {\"filter\":\"x\",\"key\":{\"a\":1}}"
   s" .key.a: expected a value of type `string`, found `1`; send a value of that type"
   FAILS
   s" VALID? rejects a missing required member" T-LABEL
   SAPD$ s\" {\"top\":5}"
   s" : expected a member `filter`, found none; add `filter`"
   FAILS
   s" VALID? finds nine members and required names past a map's growth" T-LABEL
   s\" {\"properties\":{\"p1\":{},\"p2\":{},\"p3\":{},\"p4\":{},\"p5\":{},\"p6\":{},\"p7\":{},\"p8\":{},\"p9\":{}},\"required\":[\"p9\",\"p8\",\"p7\",\"p6\",\"p5\",\"p4\",\"p3\",\"p2\",\"p1\"],\"additionalProperties\":false}"
   s\" {\"p7\":1,\"p2\":1,\"p9\":1,\"p1\":1,\"p6\":1,\"p3\":1,\"p8\":1,\"p5\":1}"
   s" : expected a member `p4`, found none; add `p4`"
   FAILS ;

: VALUES ( -- )
   s" VALID? rejects an exponent past a cell at a bound" T-LABEL
   s\" {\"type\":\"number\",\"minimum\":0}" s" 1e99999999999999999999"
   s" : expected a number whose exponent a signed 64-bit cell holds, found `1e99999999999999999999`; write the number with a smaller exponent"
   FAILS
   s" VALID? types a whole number a cell holds as integer, whatever its spelling" T-LABEL
   s\" {\"type\":\"integer\"}" s" 1.0" PASSES
   s\" {\"type\":\"integer\"}" s" 1e2" PASSES
   s\" {\"type\":\"integer\"}" s" -9223372036854775808" PASSES
   s\" {\"type\":\"integer\"}" s" 9223372036854775807" PASSES
   s\" {\"type\":\"integer\"}" s" 12345678901234567890"
   s" : expected a value of type `integer`, found `12345678901234567890`; send a whole number from -9223372036854775808 to 9223372036854775807"
   FAILS
   s\" {\"type\":\"integer\"}" s" 1e99999999999999999999"
   s" : expected a value of type `integer`, found `1e99999999999999999999`; send a whole number from -9223372036854775808 to 9223372036854775807"
   FAILS
   s\" {\"type\":\"integer\"}" s" 1e-1"
   s" : expected a value of type `integer`, found `1e-1`; send a whole number"
   FAILS
   s" VALID? names two types with or" T-LABEL
   s\" {\"type\":[\"integer\",\"null\"]}" s\" \"x\""
   s\" : expected a value of type `integer` or `null`, found `\"x\"`; send a value of one of those types"
   FAILS
   s" VALID? names three types in the schema's order" T-LABEL
   s\" {\"type\":[\"string\",\"number\",\"null\"]}" s" true"
   s" : expected a value of type `string`, `number` or `null`, found `true`; send a value of one of those types"
   FAILS
   s" VALID? takes a value the enum lists" T-LABEL
   s\" {\"enum\":[\"open\",\"closed\"]}" s\" \"open\"" PASSES
   s" VALID? rejects a value the enum does not list" T-LABEL
   s\" {\"enum\":[\"open\",\"closed\"]}" s\" \"shut\""
   s\" : expected one of `[\"open\",\"closed\"]`, found `\"shut\"`; send one of those values"
   FAILS
   s" VALID? checks enum before an object's members" T-LABEL
   s\" {\"enum\":[{\"a\":1}],\"properties\":{\"a\":{\"type\":\"string\"}}}"
   s\" {\"a\":2}"
   s\" : expected one of `[{\"a\":1}]`, found `{\"a\":2}`; send one of those values"
   FAILS
   s" VALID? checks an object's members after enum takes it" T-LABEL
   s\" {\"enum\":[{\"a\":1}],\"properties\":{\"a\":{\"type\":\"string\"}}}"
   s\" {\"a\":1}"
   s" .a: expected a value of type `string`, found `1`; send a value of that type"
   FAILS
   s" VALID? compares enum numbers by value" T-LABEL
   s\" {\"enum\":[1]}" s" 1.0" PASSES
   s" VALID? counts minLength in characters" T-LABEL
   s\" {\"minLength\":2}" s\" \"é\""
   s\" : expected a string of at least 2 characters, found `\"é\"`; send a longer string"
   FAILS
   s" VALID? counts maxLength in characters" T-LABEL
   s\" {\"maxLength\":1}" s\" \"é\"" PASSES
   s" VALID? rejects a string over maxLength, one character" T-LABEL
   s\" {\"maxLength\":1}" s\" \"éé\""
   s\" : expected a string of at most 1 character, found `\"éé\"`; send a shorter string"
   FAILS
   s" VALID? takes a string the pattern matches" T-LABEL
   s\" {\"pattern\":\"^[a-z]+$\"}" s\" \"abc\"" PASSES
   s" VALID? rejects a string the pattern does not match" T-LABEL
   s\" {\"pattern\":\"^[a-z]+$\"}" s\" \"Abc\""
   s\" : expected a string the pattern `^[a-z]+$` matches, found `\"Abc\"`; send a string it matches"
   FAILS
   s" VALID? rejects any member when additionalProperties is false alone" T-LABEL
   s\" {\"additionalProperties\":false}" s\" {\"a\":1}"
   s" : expected no members, found `a`; remove it"
   FAILS
   s" VALID? shows a hidden character in a member name" T-LABEL
   s\" {\"additionalProperties\":false}" s\" {\"a\\u202eb\":1}"
   s" : expected no members, found `aU+202Eb`; remove it"
   FAILS
   s" VALID? names the one member properties allows" T-LABEL
   s\" {\"properties\":{\"filter\":{}},\"additionalProperties\":false}"
   s\" {\"filtre\":1}"
   s" : expected only the member `filter`, found `filtre`; rename it to `filter` or remove it"
   FAILS
   s" VALID? rejects members past maxProperties" T-LABEL
   s\" {\"maxProperties\":1}" s\" {\"a\":1,\"b\":2}"
   s" : expected at most 1 member, found 2 members; remove a member"
   FAILS
   s" VALID? cuts a long value at 32 bytes" T-LABEL
   s\" {\"type\":\"integer\"}" s\" \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\""
   s\" : expected a value of type `integer`, found `\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...`; send a value of that type"
   FAILS
   s" VALID? cuts a long member name in the place" T-LABEL
   s\" {\"properties\":{\"abcdefghijklmnopqrstuvwxyz0123456789ABCD\":{\"type\":\"string\"}}}"
   s\" {\"abcdefghijklmnopqrstuvwxyz0123456789ABCD\":1}"
   s" .abcdefghijklmnopqrstuvwxyz012345...: expected a value of type `string`, found `1`; send a value of that type"
   FAILS ;

: STRINGS$ ( -- str )
   s\" {\"type\":\"array\",\"items\":{\"type\":\"string\"}}" ;

: UNIQUE-STRINGS$ ( -- str )
   s\" {\"type\":\"array\",\"items\":{\"type\":\"string\"},\"uniqueItems\":true}" ;

: ARRAYS ( -- )
   s" VALID? rejects an element items rejects, at its index" T-LABEL
   STRINGS$ s\" [\"a\",1]"
   s" [1]: expected a value of type `string`, found `1`; send a value of that type"
   FAILS
   s" VALID? places an element below a member" T-LABEL
   s\" {\"properties\":{\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}}}"
   s\" {\"tags\":[1]}"
   s" .tags[0]: expected a value of type `string`, found `1`; send a value of that type"
   FAILS
   s" VALID? takes an array of minItems" T-LABEL
   s\" {\"minItems\":1}" s" [0]" PASSES
   s" VALID? rejects an array under minItems" T-LABEL
   s\" {\"minItems\":1}" s" []"
   s" : expected at least 1 item, found 0 items; add an item"
   FAILS
   s" VALID? takes an array of maxItems" T-LABEL
   s\" {\"maxItems\":2}" s" [0,1]" PASSES
   s" VALID? rejects an array over maxItems" T-LABEL
   s\" {\"maxItems\":2}" s" [0,1,2]"
   s" : expected at most 2 items, found 3 items; remove an item"
   FAILS
   s" VALID? reports a broken count after the array's path, at each level" T-LABEL
   s\" {\"properties\":{\"p\":{\"items\":{\"minItems\":2,\"items\":{\"maxItems\":0,\"items\":{\"type\":\"string\"}}}}}}"
   s\" {\"p\":[[[1]]]}"
   s" .p[0]: expected at least 2 items, found 1 item; add an item"
   FAILS
   s" VALID? takes elements that differ in kind or value" T-LABEL
   s\" {\"items\":{\"type\":[\"string\",\"number\",\"boolean\",\"null\"]},\"uniqueItems\":true}"
   s\" [\"1\",1,1.5,true,false,null,\"a\"]" PASSES
   s" VALID? rejects strings equal once decoded" T-LABEL
   UNIQUE-STRINGS$ s\" [\"a\",\"\\u0061\"]"
   s\" : expected items that differ, found `\"\\u0061\"` at [0] and [1]; remove one of the two"
   FAILS
   s" VALID? rejects numbers equal by value" T-LABEL
   s\" {\"items\":{\"type\":\"number\"},\"uniqueItems\":true}" s" [1,1.0]"
   s" : expected items that differ, found `1.0` at [0] and [1]; remove one of the two"
   FAILS
   s" VALID? reports the repeat whose second copy comes first" T-LABEL
   UNIQUE-STRINGS$ s\" [\"b\",\"a\",\"a\",\"b\"]"
   s\" : expected items that differ, found `\"a\"` at [1] and [2]; remove one of the two"
   FAILS
   s" VALID? rejects an exponent past a cell under uniqueItems" T-LABEL
   s\" {\"items\":{\"type\":\"number\"},\"uniqueItems\":true}"
   s" [1,1e99999999999999999999]"
   s" [1]: expected a number whose exponent a signed 64-bit cell holds, found `1e99999999999999999999`; write the number with a smaller exponent"
   FAILS ;

100000 constant DEPTH

: ADD-TIMES ( str n -- ) {: s:str k:n :}
   k 0 ?do s NESTED @ VEC:APPEND loop ;

\ o DEPTH times, m, then c DEPTH times; answers the vector's count after.
: NEST ( str str str -- n ) {: o:str m:str c:str :}
   o DEPTH ADD-TIMES  m 1 ADD-TIMES  c DEPTH ADD-TIMES
   NESTED @ VEC:COUNT ;

\ The schema, the value it takes and the two it rejects, one after another
\ in one vector: spans into it hold only once it stops growing.
: DEEP ( -- )
   s" COMPILE and VALID? walk a schema and a value 100000 levels deep" T-LABEL
   NESTED MAKE
   s\" {\"maxItems\":1,\"items\":" s\" {\"type\":\"string\"}" s" }" NEST {: a:n :}
   s" [" s\" \"a\"" s" ]" NEST {: b:n :}
   s" [" s" 1" s" ]" NEST {: c:n :}
   s" [" s" 1" s" ,0]" NEST drop
   NESTED @ VEC:BYTES {: all:str :}
   all STR:DATA {: t:^ :}
   t a >str  t a +  b a - >str  PASSES
   t a >str  t b +  c b - >str  VERDICT TFALSE
   VIOLATION$ {: w:str :}
   w STR:DATA 6 >str s" [0][0]" T$=  w STR:LEN 300073 T=
   t a >str  t c +  all STR:LEN c - >str
   s" : expected at most 1 item, found 2 items; remove an item" FAILS
   NESTED UNMAKE ;

: CHOICE-LEVEL$ ( -- str )
   s\" : expected a value one schema of `anyOf` takes, found `\"a\"`; meet one of them:\n  [0]" ;

: INNERMOST$ ( -- str )
   s\" [0]: expected a value of type `integer`, found `\"a\"`; send a value of that type" ;

\ Each level's text, then the innermost alternative's violation.
: DEEP-CHOICES ( -- )
   s" VALID? judges anyOf nested 100000 levels deep" T-LABEL
   NESTED MAKE
   s\" {\"anyOf\":[" s\" {\"type\":\"integer\"}" s" ]}" NEST drop
   NESTED @ VEC:BYTES {: t:str :}
   t s" 1" PASSES
   t s\" \"a\"" VERDICT TFALSE
   VIOLATION$ {: w:str :}
   CHOICE-LEVEL$ {: h:str :}  INNERMOST$ {: m:str :}
   w STR:DATA h STR:LEN >str h T$=
   w STR:DATA w STR:LEN + m STR:LEN -  m STR:LEN >str  m T$=
   w STR:LEN  h STR:LEN DEPTH *  m STR:LEN + 3 -  T=
   NESTED UNMAKE ;

: CHOICES ( -- )
   s" VALID? takes anyOf's second alternative after the first fails" T-LABEL
   s\" {\"anyOf\":[{\"type\":\"string\"},{\"type\":\"integer\"}]}" s" 5"
   PASSES
   s" VALID? takes a container's second anyOf alternative after the first fails deep" T-LABEL
   s\" {\"anyOf\":[{\"items\":{\"items\":{\"type\":\"string\"}}},{\"items\":{\"type\":\"array\"}}]}"
   s" [[1]]" PASSES
   s" VALID? lists each anyOf alternative's violation" T-LABEL
   s\" {\"anyOf\":[{\"type\":\"string\"},{\"type\":\"object\",\"required\":[\"a\"]}]}"
   s" {}"
   s\" : expected a value one schema of `anyOf` takes, found `{}`; meet one of them:\n  [0]: expected a value of type `string`, found `{}`; send a value of that type\n  [1]: expected a member `a`, found none; add `a`"
   FAILS
   s" VALID? places an anyOf member's alternatives below it" T-LABEL
   s\" {\"properties\":{\"x\":{\"anyOf\":[{\"type\":\"string\"},{\"properties\":{\"y\":{\"type\":\"integer\"}}}]}}}"
   s\" {\"x\":{\"y\":\"z\"}}"
   s\" .x: expected a value one schema of `anyOf` takes, found `{\"y\":\"z\"}`; meet one of them:\n  [0]: expected a value of type `string`, found `{\"y\":\"z\"}`; send a value of that type\n  [1].y: expected a value of type `integer`, found `\"z\"`; send a value of that type"
   FAILS
   s" VALID? lists each oneOf alternative's violation when none passes" T-LABEL
   s\" {\"oneOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}" s" 1"
   s\" : expected a value exactly one schema of `oneOf` takes, found `1`; meet one of them:\n  [0]: expected a value of type `string`, found `1`; send a value of that type\n  [1]: expected a value of type `null`, found `1`; send a value of that type"
   FAILS
   s" VALID? takes a value one oneOf alternative takes" T-LABEL
   s\" {\"oneOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}" s" null"
   PASSES
   s" VALID? names the oneOf alternatives that both take a value" T-LABEL
   s\" {\"oneOf\":[{\"type\":\"integer\"},{\"type\":\"number\"},{\"type\":\"string\"}]}"
   s" 1"
   s" : expected a value exactly one schema of `oneOf` takes, found `1`, which schemas [0] and [1] take; send a value only one of them takes"
   FAILS
   s" VALID? reuses an element's lanes, a nested anyOf's text in them" T-LABEL
   s\" {\"items\":{\"anyOf\":[{\"anyOf\":[{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]},{\"type\":\"boolean\"}]},{\"type\":\"integer\"}]}}"
   s" [1,{}]"
   s\" [1]: expected a value one schema of `anyOf` takes, found `{}`; meet one of them:\n  [0]: expected a value one schema of `anyOf` takes, found `{}`; meet one of them:\n  [0]: expected a value one schema of `anyOf` takes, found `{}`; meet one of them:\n  [0]: expected a value of type `string`, found `{}`; send a value of that type\n  [1]: expected a value of type `null`, found `{}`; send a value of that type\n  [1]: expected a value of type `boolean`, found `{}`; send a value of that type\n  [1]: expected a value of type `integer`, found `{}`; send a value of that type"
   FAILS
   s" VALID? names the three oneOf alternatives that take a value" T-LABEL
   s\" {\"oneOf\":[{},{\"type\":\"string\"},{},{}]}" s" 0"
   s" : expected a value exactly one schema of `oneOf` takes, found `0`, which schemas [0], [2] and [3] take; send a value only one of them takes"
   FAILS ;

\ The value against the schema: ADMIT's verdict and text.
: ADMITTED ( str str ^ARENA:arena -- str bool ) {: v:str s:str a:^ :}
   v JSON:PARSE  s a PARSED  VIOLATION @ JSON-SCHEMA:ADMIT ;

\ The value is admitted with exactly the text given.
: ADMITS ( str str str -- ) {: s:str v:str w:str :}
   VIOLATION @ 0 VEC:RESIZE
   v s [: ADMITTED ;] ARENA:WITH TTRUE  w T$= ;

\ The value is not admitted: no text, and VALID?'s violation.
: UNADMITTED ( str str str -- ) {: s:str v:str w:str :}
   VIOLATION @ 0 VEC:RESIZE
   v s [: ADMITTED ;] ARENA:WITH TFALSE  s" " T$=  VIOLATION$ w T$= ;

\ The value, sent after a blank, is admitted with exactly the text given, after
\ `arguments` in the vector: the value's own text, the vector as it was, when
\ own; else the text appended after `arguments`.
: ADMITS-AT ( str str str bool -- ) {: s:str v:str w:str own:bool :}
   VIOLATION @ 0 VEC:RESIZE  s" arguments" VIOLATION @ VEC:APPEND
   v s [: ADMITTED ;] ARENA:WITH TTRUE {: t:str :}
   t w T$=
   own if
      t STR:DATA v STR:DATA - 1 T=  VIOLATION @ VEC:COUNT 9 T=
   else
      t STR:DATA VIOLATION$ STR:DATA - 9 T=
      VIOLATION @ VEC:COUNT  9 w STR:LEN +  T=
   then ;

: OWN-TEXT ( -- )
   s" ADMIT gives a value no integer place rewrites as its own text" T-LABEL
   s\" {\"type\":\"object\",\"properties\":{\"content\":{\"type\":\"string\"}}}"
   s\"  {\"content\":\"x\",\"n\":1.0}"  s\" {\"content\":\"x\",\"n\":1.0}"  true ADMITS-AT
   s" ADMIT appends a value an integer place rewrites to the vector" T-LABEL
   s\" {\"type\":\"integer\"}" s"  1.0" s" 1" false ADMITS-AT ;

: DIGITS ( -- )
   s" ADMIT writes an integer member as digits, a number member as sent" T-LABEL
   s\" {\"properties\":{\"n\":{\"type\":\"integer\"},\"e\":{\"type\":\"integer\"},\"m\":{\"type\":\"integer\"},\"z\":{\"type\":\"integer\"},\"x\":{\"type\":\"number\"}}}"
   s\" {\"n\": 56265.0, \"e\":1e3,\"m\":5.62650e4,\"z\":-0.0,\"x\":2.0}"
   s\" {\"n\": 56265, \"e\":1000,\"m\":56265,\"z\":0,\"x\":2.0}"
   ADMITS
   s" ADMIT writes an integer element as digits" T-LABEL
   s\" {\"type\":\"array\",\"items\":{\"type\":\"integer\"}}"
   s" [56265.0, 7]" s" [56265, 7]" ADMITS
   s" ADMIT writes a number of type integer or null as digits, null as sent" T-LABEL
   s\" {\"type\":[\"integer\",\"null\"]}" s" 7.0" s" 7" ADMITS
   s\" {\"type\":[\"integer\",\"null\"]}" s" null" s" null" ADMITS
   s" ADMIT keeps a number an anyOf alternative types number" T-LABEL
   s\" {\"anyOf\":[{\"type\":\"integer\"},{\"type\":\"number\"}]}"
   s" 2.0" s" 2.0" ADMITS
   s" ADMIT rejects a fraction at an integer place as VALID? does" T-LABEL
   s\" {\"type\":\"integer\"}" s" 5.5"
   s" : expected a value of type `integer`, found `5.5`; send a whole number"
   UNADMITTED
   s" ADMIT reads anyOf and oneOf by the alternatives that pass" T-LABEL
   s\" {\"properties\":{\"c\":{\"type\":\"integer\",\"anyOf\":[{\"minimum\":0}]},\"d\":{\"oneOf\":[{\"type\":\"integer\"},{\"type\":\"string\"}]}},\"anyOf\":[{\"properties\":{\"a\":{\"type\":\"integer\"},\"b\":{\"type\":\"integer\"}}},{\"properties\":{\"b\":{\"type\":\"integer\"}}},{\"properties\":{\"b\":{\"type\":\"number\"}},\"required\":[\"z\"]}]}"
   s\" {\"a\":1.0,\"b\":2.0,\"c\":3.0,\"d\":4.0}"
   s\" {\"a\":1.0,\"b\":2,\"c\":3,\"d\":4}"
   ADMITS ;

\ Zen's drawing reply schema, its src/document/distill-pdf.f DS-SCHEMA$.
: DRAWING$ ( -- str )
   S\" {\qtype\q:\qobject\q,\qadditionalProperties\q:false,\qrequired\q:[\qreadings\q],\qproperties\q:{\qreadings\q:{\qtype\q:\qarray\q,\qitems\q:{\qtype\q:\qobject\q,\qadditionalProperties\q:false,\qrequired\q:[\qn\q,\qmeasure\q,\qrange\q,\qof\q,\qat\q],\qproperties\q:{\qn\q:{\qtype\q:\qinteger\q},\qmeasure\q:{\qenum\q:[\qlength\q,\qwidth\q,\qheight\q,\qdepth\q,\qthickness\q,\qdistance\q,\qangle\q,\qdiameter\q,\qradius\q,\qtolerance\q,\qnumber\q]},\qrange\q:{\qanyOf\q:[{\qtype\q:\qnull\q},{\qtype\q:\qobject\q,\qadditionalProperties\q:false,\qrequired\q:[\qleast\q,\qgreatest\q],\qproperties\q:{\qleast\q:{\qtype\q:\qstring\q},\qgreatest\q:{\qtype\q:\qstring\q}}}]},\qof\q:{\qanyOf\q:[{\qtype\q:\qnull\q},{\q$ref\q:\q#/$defs/one_line\q}]},\qat\q:{\qanyOf\q:[{\qtype\q:\qnull\q},{\q$ref\q:\q#/$defs/one_line\q}]}}}}},\q$defs\q:{\qone_line\q:{\qtype\q:\qstring\q,\qpattern\q:\q^[^\\\\r\\\\n]*\\\\S[^\\\\r\\\\n]*$\q}}}" ;

: TREE$ ( -- str )
   s\" {\"$ref\":\"#/$defs/tree\",\"$defs\":{\"tree\":{\"type\":\"object\",\"additionalProperties\":false,\"required\":[\"name\"],\"properties\":{\"name\":{\"type\":\"string\"},\"kids\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/tree\"}}}}}}" ;

\ The shape of the part of Zen's page reply schema: a definition that
\ refers to itself through anyOf and items.
: PARTS$ ( -- str )
   s\" {\"type\":\"object\",\"required\":[\"parts\"],\"properties\":{\"parts\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/part\"}}},\"$defs\":{\"part\":{\"anyOf\":[{\"type\":\"integer\",\"minimum\":1},{\"type\":\"object\",\"additionalProperties\":false,\"required\":[\"over\",\"under\"],\"properties\":{\"over\":{\"type\":\"array\",\"minItems\":1,\"items\":{\"$ref\":\"#/$defs/part\"}},\"under\":{\"type\":\"array\",\"minItems\":1,\"items\":{\"$ref\":\"#/$defs/part\"}}}}]}}}" ;

: REFS ( -- )
   s" VALID? takes Zen's drawing reply, its $defs after its $refs" T-LABEL
   DRAWING$
   s\" {\"readings\":[{\"n\":1,\"measure\":\"length\",\"range\":null,\"of\":\"wall\",\"at\":null}]}"
   PASSES
   s" VALID? judges a member at a $ref by its definition" T-LABEL
   DRAWING$
   s\" {\"readings\":[{\"n\":1,\"measure\":\"length\",\"range\":null,\"of\":5,\"at\":null}]}"
   s\" .readings[0].of: expected a value one schema of `anyOf` takes, found `5`; meet one of them:\n  [0]: expected a value of type `null`, found `5`; send a value of that type\n  [1]: expected a value of type `string`, found `5`; send a value of that type"
   FAILS
   s" VALID? takes a tree a definition states of itself" T-LABEL
   TREE$ s\" {\"name\":\"a\",\"kids\":[{\"name\":\"b\",\"kids\":[{\"name\":\"c\"}]}]}"
   PASSES
   s" VALID? places a violation deep in a recursive definition" T-LABEL
   TREE$ s\" {\"name\":\"a\",\"kids\":[{\"name\":\"b\",\"kids\":[{\"name\":1}]}]}"
   s" .kids[0].kids[0].name: expected a value of type `string`, found `1`; send a value of that type"
   FAILS
   s" VALID? takes parts a definition nests through anyOf" T-LABEL
   PARTS$ s\" {\"parts\":[1,{\"over\":[2],\"under\":[{\"over\":[3],\"under\":[4]}]}]}"
   PASSES
   s" COMPILE takes a definition that refers to itself below properties alone" T-LABEL
   s\" {\"$defs\":{\"thing\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"object\",\"properties\":{\"in\":{\"$ref\":\"#/$defs/thing\"}}}]}}}" ACCEPTS
   s" COMPILE-ASSERTING rejects a date format beside a $ref" T-LABEL
   s\" {\"format\":\"date\",\"$ref\":\"#/$defs/s\",\"$defs\":{\"s\":{\"type\":\"string\"}}}"
   s\" 1:25: expected `$ref` beside no keyword that states a rule, found `\"#/$defs/s\"`; move the keywords beside it into the definition it names, or remove `$ref`"
   ASSERTED-REJECTS ;

: DATE$ ( -- str ) s\" {\"type\":\"string\",\"format\":\"date\"}" ;

: DATES ( -- )
   s" COMPILE-ASSERTING takes a day that exists" T-LABEL
   DATE$ s\" \"2024-02-29\"" ASSERTED-PASSES
   s" COMPILE-ASSERTING rejects a day that does not exist" T-LABEL
   DATE$ s\" \"2026-02-30\""
   s\" : expected a date as YYYY-MM-DD, found `\"2026-02-30\"`; send a day that exists as YYYY-MM-DD"
   ASSERTED-FAILS
   s" COMPILE-ASSERTING rejects a string that is no date" T-LABEL
   DATE$ s\" \"yesterday\""
   s\" : expected a date as YYYY-MM-DD, found `\"yesterday\"`; send a day that exists as YYYY-MM-DD"
   ASSERTED-FAILS
   s" COMPILE-ASSERTING places a date below its member" T-LABEL
   s\" {\"properties\":{\"dated\":{\"type\":\"string\",\"format\":\"date\"}}}"
   s\" {\"dated\":\"2026-02-30\"}"
   s\" .dated: expected a date as YYYY-MM-DD, found `\"2026-02-30\"`; send a day that exists as YYYY-MM-DD"
   ASSERTED-FAILS
   s" COMPILE-ASSERTING reads a format other than date past" T-LABEL
   s\" {\"type\":\"string\",\"format\":\"date-time\"}"
   s\" \"not a date-time\"" ASSERTED-PASSES
   s" COMPILE reads format past" T-LABEL
   DATE$ s\" \"yesterday\"" PASSES ;

: RUN ( -- )
   T-RESET
   TAKEN REJECTED
   VIOLATION MAKE
   SAPD VALUES ARRAYS DEEP DEEP-CHOICES CHOICES DIGITS OWN-TEXT REFS DATES
   VIOLATION UNMAKE
   T-REPORT ;

RUN

;package
