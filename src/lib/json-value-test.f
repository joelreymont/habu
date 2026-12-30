\ json-value-test.f - JSON:PARSE, JSON:TEXT$ and JSON:WALK on a drawn value
\ written with white space in every gap: the value as written without the
\ white space around it and the events in text order. The reader's rejections
\ with their place, a repeated member name rejected at any depth, and a
\ cursor's depth mapping released. JSON:GET, JSON:FIND and JSON:AT: lookups,
\ their rejections placed in the document, and pointers that name nothing. The
\ kind tests, the walks and the scalar readers, and their wrong-kind rejections
\ with the document's place. JSON:WALK's events, its early stop and a walk 100000
\ levels deep. JSON:REJECT's rejection of a value at its place. JSON:CONTAINS?
\ by each jsonb `@>` rule, its scalar-in-array case and objects in arrays.
\ JSON:STRING= and JSON:MEMBER= against a string, false for another kind.
\ JSON:INDEXED: its value's walks, lookups and rejections answer as PARSE's,
\ walks at 8 times the depth take under 22 times the time, it takes one block
\ from the arena, and a JSON:value stays three cells.
\ Run: bin/hb --load src/lib/json-value-test.f

require src/lib/error.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/test/assert.f
require src/lib/vector.f
require src/lib/json.f
require src/lib/test/mapped.f
require src/lib/test/counting-allocator.f
require src/lib/test/timing.f
require src/lib/json/value.f
require src/lib/json/read.f
require src/lib/json/pointer.f
require src/lib/property.f
require src/lib/fmt.f

package JSON-VALUE-TEST
private

: SAID ( n str -- ) {: code:n ws:str :}
   code REASON:TEXT$ ws T$=
   REASON:RELEASE ;

: TEXT-OF ( str -- str )
   JSON:PARSE JSON:TEXT$ ;

: PARSED ( str -- )
   TEXT-OF drop ;

: TEST-MALFORMED ( -- )
   s" PARSE rejects a text that is not one JSON value with the reader's code" T-LABEL
   [: s\" {\"a\":}" PARSED ;] E-JSON-READ-MALFORMED TTHROWSQ
   E-JSON-READ-MALFORMED
   s" 1:6: expected a value, found `}`; write the member's value"
   SAID
   [: s" 1 2" PARSED ;] E-JSON-READ-TRAILING TTHROWSQ
   [: s" " PARSED ;] E-JSON-READ-EOF TTHROWSQ
   [: s"  " PARSED ;] E-JSON-READ-EOF TTHROWSQ ;

: TEST-REPEAT ( -- )
   s" PARSE rejects a repeated member name at the repeat, at any depth" T-LABEL
   [: s\" {\"a\":1,\"b\":{\"c\":1,\"c\":2}}" PARSED ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:19: expected a member name not used before in this object, found `\"c\"`; remove the repeated member"
   SAID
   [: s\" {\"a\":1,\"a\":2}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:8: expected a member name not used before in this object, found `\"a\"`; remove the repeated member"
   SAID
   s" PARSE rejects the repeat earliest in the text, not the first found" T-LABEL
   [: s\" {\"a\":1,\"a\":{\"x\":1,\"x\":2}}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:8: expected a member name not used before in this object, found `\"a\"`; remove the repeated member"
   SAID
   [: s\" {\"a\":{\"x\":1,\"x\":2},\"a\":3}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:13: expected a member name not used before in this object, found `\"x\"`; remove the repeated member"
   SAID
   [: s\" {\"a\":1,\"b\":{\"c\":1,\"d\":2,\"c\":3}}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:25: expected a member name not used before in this object, found `\"c\"`; remove the repeated member"
   SAID
   s" PARSE checks an object of many keys inside another" T-LABEL
   [: s\" {\"a\":{\"a\":0,\"k1\":1,\"k2\":2,\"k3\":3,\"k4\":4,\"k5\":5,\"k6\":6,\"k7\":7,\"k8\":8},\"a\":1}" PARSED ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:70: expected a member name not used before in this object, found `\"a\"`; remove the repeated member"
   SAID
   [: s\" {\"a\":1,\"b\":{\"k0\":0,\"k1\":1,\"k2\":2,\"k3\":3,\"k4\":4,\"k5\":5,\"k6\":6,\"k7\":7,\"k3\":9}}" PARSED ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:69: expected a member name not used before in this object, found `\"k3\"`; remove the repeated member"
   SAID
   s" PARSE rejects a repeat that one spelling escapes" T-LABEL
   [: s\" {\"a\":1,\"\\u0061\":2}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:8: expected a member name not used before in this object, found `\"\\u0061\"`; remove the repeated member"
   SAID
   [: s\" {\"\\u0061\":1,\"a\":2}" PARSED ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s\" 1:13: expected a member name not used before in this object, found `\"a\"`; remove the repeated member"
   SAID ;

: GOT ( str str -- str ) {: t:str n:str :}
   t JSON:PARSE n JSON:GET JSON:TEXT$ ;

\ The text of a found value, or `none`, which no JSON text is.
: OPTION$ ( option<JSON:value> -- str )
   MATCH option
     none OF s" none" ENDOF
     some OF JSON:TEXT$ ENDOF
   ;MATCH ;

: FOUND$ ( str str -- str ) {: t:str n:str :}
   t JSON:PARSE n JSON:FIND OPTION$ ;

: POINTED$ ( str -- str ) {: s:str :}
   s\" {\"a\":[1,2],\"a/b\":3}" JSON:PARSE s JSON:AT OPTION$ ;

: NESTED$ ( -- str )
   s\" {\n \"a\": {\n  \"b\": {\"c\":1}\n }\n}" ;

: DEEP-MISSING ( -- )
   NESTED$ JSON:PARSE s" a" JSON:GET s" b" JSON:GET s" x" JSON:GET
   JSON:TEXT$ drop ;

: TEST-GET ( -- )
   s" GET answers a member's value, through two objects" T-LABEL
   s\" {\"a\":1,\"b\":2}" s" b" GOT s" 2" T$=
   s\" {\"a\":{\"b\":[true]}}" JSON:PARSE s" a" JSON:GET s" b" JSON:GET
   JSON:TEXT$ s" [true]" T$=
   s" GET steps over strings holding brackets and escaped quotes" T-LABEL
   s\" {\"a\":\"]}\\\"{[\",\"b\":[\"\\\\\",{\"c\":\"}\"}],\"d\":3}"
   s" d" GOT s" 3" T$=
   s" GET and EACH step over white space around a colon and a comma" T-LABEL
   s\" { \"a\" : [ 1 , 2 ] , \"b\" : 3 }" s" b" GOT s" 3" T$=
   0 s\" [ 1 , 2 ]" JSON:PARSE [: JSON:>N + ;] JSON:EACH 3 T=
   s" GET rejects a missing member at its object's place" T-LABEL
   [: s\" {\"a\":{}}" JSON:PARSE s" a" JSON:GET s" x" JSON:GET
      JSON:TEXT$ drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:6: expected a member `x`, found none; add the member to the object"
   SAID
   s" GET counts a deep value's place from the document's first line" T-LABEL
   [: DEEP-MISSING ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 3:8: expected a member `x`, found none; add the member to the object"
   SAID
   s" GET rejects a member of an array" T-LABEL
   [: s\" {\"a\":[1]}" JSON:PARSE s" a" JSON:GET s" b" JSON:GET
      JSON:TEXT$ drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:6: expected an object, found an array; write an object here"
   SAID ;

\ 31 ASCII bytes, then a two-byte character across REASON:QUOTE-MOST.
: LONG-NAME$ ( -- str )  s" abcdefghijklmnopqrstuvwxyz01234é56789" ;

: TEST-LONG-NAME ( -- )
   s" GET shows a long missing name cut on a character's first byte" T-LABEL
   [: s" {}" LONG-NAME$ GOT drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected a member `abcdefghijklmnopqrstuvwxyz01234...`, found none; add the member to the object"
   SAID ;

: TEST-FIND ( -- )
   s" FIND answers some member or none" T-LABEL
   s\" {\"a\":1}" s" a" FOUND$ s" 1" T$=
   s\" {\"a\":1}" s" b" FOUND$ s" none" T$=
   s" FIND compares a member's decoded name" T-LABEL
   s\" {\"a\\u0062\":1}" s" ab" FOUND$ s" 1" T$=
   s\" {\"a\\nb\":1}" s" a\nb" FOUND$ s" none" T$=
   s" FIND rejects a member of an array" T-LABEL
   [: s" [1]" s" a" FOUND$ drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected an object, found an array; write an object here"
   SAID ;

: TEST-MEMBER ( -- )
   s" MEMBER? answers whether an object has a member" T-LABEL
   s\" {\"a\":1}" JSON:PARSE s" a" JSON:MEMBER? TTRUE
   s\" {\"a\":1}" JSON:PARSE s" b" JSON:MEMBER? TFALSE
   s" MEMBER? rejects a member of an array" T-LABEL
   [: s" [1]" JSON:PARSE s" a" JSON:MEMBER? drop ;] JSON:E-MEMBER TTHROWSQ ;

: TEST-AT ( -- )
   s" AT answers the value a pointer names, or none" T-LABEL
   s" " POINTED$ s\" {\"a\":[1,2],\"a/b\":3}" T$=
   s" /a/1" POINTED$ s" 2" T$=
   s" /a~1b" POINTED$ s" 3" T$=
   s" /x" POINTED$ s" none" T$=
   s" /a/9" POINTED$ s" none" T$=
   s" /a/-" POINTED$ s" none" T$=
   s" AT rejects a malformed pointer" T-LABEL
   [: s" a" POINTED$ drop ;] E-JSON-POINTER TTHROWSQ ;

\ 100 levels: 64 inline, the rest in the mapping.
100 constant DEPTH
create DEEP-BUF DEPTH 2 * allot

: DEEP$ ( -- str )
   DEPTH 0 ?do [char] [ DEEP-BUF i + c! loop
   DEPTH 0 ?do [char] ] DEEP-BUF DEPTH + i + c! loop
   DEEP-BUF DEPTH 2 * >str ;

: DEEP ( -- )
   DEEP$ TEXT-OF DEEP$ T$= ;

: TEST-DEEP ( -- )
   s" PARSE reads 100 levels and releases the depth mapping" T-LABEL
   \ The first call maps the scope's pooled chunk, which the pool keeps.
   DEEP
   [: DEEP ;] MAPPED:RELEASED? TTRUE ;

: SEEN-NEW ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ Appends the text and a `;`.
: SEE ( ^VEC:vector<u8> str -- ^VEC:vector<u8> ) {: seen s:str :}
   s seen VEC:APPEND  s" ;" seen VEC:APPEND  seen ;

\ Checks the text seen, then deletes the vector.
: SEEN= ( ^VEC:vector<u8> str -- ) {: seen s:str :}
   seen VEC:BYTES s T$=  seen VEC:DELETE ;

: SEE-TEXT ( ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> )
   JSON:TEXT$ SEE ;

: DROP-VALUE ( JSON:value -- ) {: v :} ;

: SEE-MEMBER
   ( ^VEC:vector<u8> JSON:value JSON:value -- ^VEC:vector<u8> )
   {: name value :}
   name SEE-TEXT value SEE-TEXT ;

: TEST-KINDS ( -- )
   s" the kind tests read a value's first byte" T-LABEL
   s"  {} " JSON:PARSE JSON:OBJECT? TTRUE
   s" []" JSON:PARSE JSON:OBJECT? TFALSE
   s" []" JSON:PARSE JSON:ARRAY? TTRUE
   s" {}" JSON:PARSE JSON:ARRAY? TFALSE
   s\" \"a\"" JSON:PARSE JSON:STRING? TTRUE
   s" 1" JSON:PARSE JSON:STRING? TFALSE
   s" -1" JSON:PARSE JSON:NUMBER? TTRUE
   s" 0.5" JSON:PARSE JSON:NUMBER? TTRUE
   s\" \"1\"" JSON:PARSE JSON:NUMBER? TFALSE
   s" null" JSON:PARSE JSON:NULL? TTRUE
   s" false" JSON:PARSE JSON:NULL? TFALSE
   s" true" JSON:PARSE JSON:BOOL? TTRUE
   s" false" JSON:PARSE JSON:BOOL? TTRUE
   s" null" JSON:PARSE JSON:BOOL? TFALSE
   s\" \"true\"" JSON:PARSE JSON:BOOL? TFALSE
   s" 0" JSON:PARSE JSON:BOOL? TFALSE ;

: EACH-OBJECT ( -- )
   s\" \n {\"b\":2}" JSON:PARSE [: DROP-VALUE ;] JSON:EACH ;

: TEST-EACH ( -- )
   s" EACH hands each element of an array, in order" T-LABEL
   SEEN-NEW s\" [1,\"a\",{\"b\":2}]" JSON:PARSE [: SEE-TEXT ;] JSON:EACH
   s\" 1;\"a\";{\"b\":2};" SEEN=
   s" EACH carries the stack under its body" T-LABEL
   0 s" [1,2,3]" JSON:PARSE [: JSON:>N + ;] JSON:EACH 6 T=
   s" EACH rejects an object at its place in the document" T-LABEL
   [: EACH-OBJECT ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 2:2: expected an array, found an object; walk only an array with JSON:EACH"
   SAID ;

: TEST-EACH-MEMBER ( -- )
   s" EACH-MEMBER hands each member's name as written and its value" T-LABEL
   SEEN-NEW s\" {\"a\":1,\"b\\\"c\":[2]}" JSON:PARSE
   [: SEE-MEMBER ;] JSON:EACH-MEMBER
   s\" \"a\";1;\"b\\\"c\";[2];" SEEN=
   s" EACH-MEMBER carries the stack under its body" T-LABEL
   0 s\" {\"a\":1,\"b\":2}" JSON:PARSE
   [: DROP-VALUE DROP-VALUE 1+ ;] JSON:EACH-MEMBER 2 T=
   [: s" [1]" JSON:PARSE [: DROP-VALUE DROP-VALUE ;] JSON:EACH-MEMBER ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected an object, found an array; walk only an object with JSON:EACH-MEMBER"
   SAID ;

: UNTIL-2 ( n JSON:value -- n bool ) {: k:n v :}
   k 1+  v JSON:>N 2 <> ;

: TEST-EACH-WHILE ( -- )
   s" EACH-WHILE stops after the body that answers false" T-LABEL
   0 s" [1,2,3]" JSON:PARSE [: UNTIL-2 ;] JSON:EACH-WHILE 2 T=
   s" EACH-WHILE walks to the end while the body answers true" T-LABEL
   0 s" [1,3,4]" JSON:PARSE [: UNTIL-2 ;] JSON:EACH-WHILE 3 T=
   s" EACH-WHILE rejects an object, naming itself" T-LABEL
   [: s" {}" JSON:PARSE [: DROP-VALUE true ;] JSON:EACH-WHILE ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected an array, found an object; walk only an array with JSON:EACH-WHILE"
   SAID ;

: UNTIL-B ( n JSON:value JSON:value -- n bool )
   {: k:n name v :}
   k 1+  name s" b" JSON:STRING= 0= ;

: TEST-EACH-MEMBER-WHILE ( -- )
   s" EACH-MEMBER-WHILE stops after the body that answers false" T-LABEL
   0 s\" {\"a\":1,\"b\":2,\"c\":3}" JSON:PARSE
   [: UNTIL-B ;] JSON:EACH-MEMBER-WHILE 2 T=
   s" EACH-MEMBER-WHILE walks to the end while the body answers true" T-LABEL
   0 s\" {\"a\":1,\"c\":3,\"d\":4}" JSON:PARSE
   [: UNTIL-B ;] JSON:EACH-MEMBER-WHILE 3 T=
   s" EACH-MEMBER-WHILE rejects an array, naming itself" T-LABEL
   [: s" [1]" JSON:PARSE
      [: DROP-VALUE DROP-VALUE true ;] JSON:EACH-MEMBER-WHILE ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected an object, found an array; walk only an object with JSON:EACH-MEMBER-WHILE"
   SAID ;

\ Appends the value's text and its listed index, each with a `;`.
: SEE-LISTED ( ^VEC:vector<u8> JSON:value n -- ^VEC:vector<u8> )
   {: seen v k:n :}
   seen v SEE-TEXT  s" 0123456789" STR:DATA k + 1 >str SEE ;

\ EACH-LISTED over the text by the list, each member seen.
: LISTED-SEEN ( str str -- ^VEC:vector<u8> ) {: text:str list:str :}
   SEEN-NEW text JSON:PARSE list [: SEE-LISTED ;] JSON:EACH-LISTED ;

\ EACH-LISTED over the text's member `sap` by the list throws E-MEMBER with
\ the text ws.
: LISTED-SAYS ( str str str -- ) {: text:str list:str ws:str :}
   [: text JSON:PARSE s" sap" JSON:GET
      list [: drop DROP-VALUE ;] JSON:EACH-LISTED ;]
   JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER ws SAID ;

: TEST-EACH-LISTED ( -- )
   s" EACH-LISTED hands each listed member's value and index in text order" T-LABEL
   s\" {\"user\":\"u\",\"system\":\"s\",\"host\":\"h\"}" s" host user system"
   LISTED-SEEN s\" \"u\";1;\"s\";2;\"h\";0;" SEEN=
   s" EACH-LISTED admits an object without an optional member" T-LABEL
   s\" {\"host\":\"h\"}" s" host port?" LISTED-SEEN s\" \"h\";0;" SEEN=
   s" EACH-LISTED matches an escaped name by its decoded text" T-LABEL
   s\" {\"\\u0068ost\":1}" s" host" LISTED-SEEN s" 1;0;" SEEN=
   s" EACH-LISTED rejects an unknown member at its name" T-LABEL
   s\" {\"sap\":{\"host\":\"a\",\"colour\":1}}" s" host user system"
   s\" 1:20: expected one of `host`, `user`, `system`, found `\"colour\"`; rename the member to one of those, or remove it"
   LISTED-SAYS
   s" EACH-LISTED under `*` skips an unknown member" T-LABEL
   s\" {\"host\":\"a\",\n \"colour\":1}" s" host *" LISTED-SEEN
   s\" \"a\";0;" SEEN=
   s" EACH-LISTED rejects a missing member at the object's `}`" T-LABEL
   s\" {\"sap\":{\"host\":\"a\"\n}}" s" host user"
   s" 2:1: expected the member `user`, found `}`; add the member to the object"
   LISTED-SAYS
   s" EACH-LISTED rejects an array" T-LABEL
   s\" {\"sap\":[1]}" s" host"
   s" 1:8: expected an object, found an array; write an object here"
   LISTED-SAYS ;

\ Appends the tag, the value's text and a `;`.
: TAGGED ( ^VEC:vector<u8> str JSON:value -- ^VEC:vector<u8> )
   {: seen s:str v :}
   s seen VEC:APPEND  seen v SEE-TEXT ;

: SEE-EVENT ( ^VEC:vector<u8> JSON:event -- ^VEC:vector<u8> bool )
   {: seen e :}
   e MATCH JSON:event
      open-object OF seen s" {" SEE ENDOF
      open-array OF seen s" [" SEE ENDOF
      name OF {: v :} seen s" name " v TAGGED ENDOF
      scalar OF {: v :} seen s" scalar " v TAGGED ENDOF
      close OF {: v :} seen s" close " v TAGGED ENDOF
   ;MATCH true ;

: CLOSE? ( JSON:event -- bool ) {: e :}
   e MATCH JSON:event
      open-object OF false ENDOF
      open-array OF false ENDOF
      name OF DROP-VALUE false ENDOF
      scalar OF DROP-VALUE false ENDOF
      close OF DROP-VALUE true ENDOF
   ;MATCH ;

: TO-CLOSE ( ^VEC:vector<u8> JSON:event -- ^VEC:vector<u8> bool )
   {: seen e :}
   seen e SEE-EVENT drop  e CLOSE? 0= ;

: TEST-WALK ( -- )
   s" WALK stops after the event the body answers false" T-LABEL
   SEEN-NEW s" [[1],2]" JSON:PARSE [: TO-CLOSE ;] JSON:WALK
   s" [;[;scalar 1;close [1];" SEEN= ;

\ ---- PARSE, TEXT$ and WALK against a drawn value ----------------------------
\ A value is drawn with a depth budget into DOC, a white-space run in every gap,
\ and the events WALK should give for it into WANT, each event's text the bytes
\ of DOC it was drawn as. Member k's name starts with the k-th letter, so an
\ object's names differ while names repeat across objects.

500 constant ROUND-CASES
3 constant ROUND-DEPTH
6 constant ROUND-MOST
8 constant TAIL-MOST
TYPED-VARIABLE ROUND-RUN PROP:config
TYPED-VARIABLE DOC ^VEC:vector<u8>
TYPED-VARIABLE WANT ^VEC:vector<u8>
TYPED-VARIABLE WALKED ^VEC:vector<u8>

: DOC-C+ ( n -- )  >U8 DOC @ VEC:PUSH c! ;
: DOC-LEN ( -- n )  DOC @ VEC:COUNT ;

\ Appends the tag, DOC's bytes from `from` to its end, and a `;` to WANT.
: WANT+ ( str n -- ) {: tag:str from:n :}
   tag WANT @ VEC:APPEND
   DOC @ VEC:BYTES STR:DATA from +  DOC-LEN from -  >str
   WANT @ VEC:APPEND
   s" ;" WANT @ VEC:APPEND ;

\ A run of space, tab, LF and CR.
: DRAW-BLANKS ( -- )
   begin 3 PROP:MORE? while
      4 PROP:RND% s\"  \t\n\r" STR:DATA + c@ DOC-C+
   repeat ;

: DRAW-DIGIT ( -- )  10 PROP:RND% 48 + DOC-C+ ;

\ One digit or more.
: DRAW-DIGITS ( -- )
   DRAW-DIGIT  begin 2 PROP:MORE? while DRAW-DIGIT repeat ;

\ A number: sign, integer, fraction and exponent, each part drawn.
: DRAW-NUMBER ( -- )
   2 PROP:RND% 0<> if 45 DOC-C+ then
   10 PROP:RND% {: d:n :}
   d 48 + DOC-C+
   d 0<> if begin 2 PROP:MORE? while DRAW-DIGIT repeat then
   2 PROP:RND% 0<> if 46 DOC-C+ DRAW-DIGITS then
   2 PROP:RND% 0= if exit then
   2 PROP:RND% 0= if 101 else 69 then DOC-C+
   3 PROP:RND% {: sign:n :}
   sign 1 = if 43 DOC-C+ then  sign 2 = if 45 DOC-C+ then
   DRAW-DIGITS ;

: DRAW-LITERAL ( -- )
   3 PROP:RND% {: k:n :}
   k 0= if s" null" DOC @ VEC:APPEND exit then
   k 1 = if s" true" DOC @ VEC:APPEND exit then
   s" false" DOC @ VEC:APPEND ;

\ A scalar: printable ASCII, a control, a quote, a backslash or a slash, DEL,
\ or one of two, three or four UTF-8 bytes.
: DRAW-SCALAR ( -- n )
   7 PROP:RND% {: kind:n :}
   kind 0= if 95 PROP:RND% 32 + exit then
   kind 1 = if 32 PROP:RND% exit then
   kind 2 = if 3 PROP:RND% s\" \"\\/" STR:DATA + c@ exit then
   kind 3 = if 127 exit then
   kind 4 = if $780 PROP:RND% $80 + exit then
   kind 6 = if $100000 PROP:RND% $10000 + exit then
   \ Three bytes, the surrogates skipped.
   $F000 PROP:RND% $800 +  dup $D800 >= if $800 + then ;

\ The continuation byte holding bits shift..shift+5 of c.
: CONT ( n n -- n ) {: c:n shift:n :}
   c shift rshift $3F and $80 or ;

: UTF8+ ( n -- ) {: c:n :}
   c $80 < if c DOC-C+ exit then
   c $800 < if c 6 rshift $C0 or DOC-C+  c 0 CONT DOC-C+ exit then
   c $10000 < if
      c 12 rshift $E0 or DOC-C+
   else
      c 18 rshift $F0 or DOC-C+  c 12 CONT DOC-C+
   then
   c 6 CONT DOC-C+  c 0 CONT DOC-C+ ;

\ The letter that escapes c after a backslash, 0 for none.
: ESCAPE-LETTER ( n -- n ) {: c:n :}
   c 8 = if 98 exit then
   c 9 = if 116 exit then
   c 10 = if 110 exit then
   c 12 = if 102 exit then
   c 13 = if 114 exit then
   c 34 =  c 92 =  or  c 47 =  or if c exit then
   0 ;

\ One hex digit, a letter in either case.
: HEX+ ( n -- ) {: v:n :}
   v 10 < if v 48 + DOC-C+ exit then
   v 10 -  2 PROP:RND% 0= if 97 else 65 then +  DOC-C+ ;

: U4+ ( n -- ) {: u:n :}
   92 DOC-C+  117 DOC-C+
   4 0 do u 3 i - 4 * rshift $F and HEX+ loop ;

\ c as \u escapes, a surrogate pair above the BMP.
: UESC+ ( n -- ) {: c:n :}
   c $10000 < if c U4+ exit then
   c $10000 - {: v:n :}
   v 10 rshift $D800 + U4+
   v $3FF and $DC00 + U4+ ;

\ c raw where a string may hold it, else by its letter escape where it has
\ one, else by \u escapes, as the way drawn picks.
: SPELL ( n -- ) {: c:n :}
   3 PROP:RND% {: way:n :}
   c $20 >=  c 34 <>  and  c 92 <>  and {: raw:bool :}
   way 0=  raw  and if c UTF8+ exit then
   c ESCAPE-LETTER {: l:n :}
   way 2 <  l 0<>  and if 92 DOC-C+  l DOC-C+ exit then
   c UESC+ ;

: DRAW-TAIL ( -- )
   0 begin dup TAIL-MOST <  3 PROP:MORE?  and while
      DRAW-SCALAR SPELL  1+
   repeat drop ;

: DRAW-STRING ( -- )  34 DOC-C+  DRAW-TAIL  34 DOC-C+ ;

\ Member k's name, written as a `name` event.
: DRAW-NAME ( n -- ) {: k:n :}
   DOC-LEN {: from:n :}
   34 DOC-C+  k 97 + SPELL  DRAW-TAIL  34 DOC-C+
   s" name " from WANT+ ;

: DRAW-LEAF ( -- )
   DOC-LEN {: from:n :}
   3 PROP:RND% {: kind:n :}
   kind 0= if DRAW-LITERAL then
   kind 1 = if DRAW-NUMBER then
   kind 2 = if DRAW-STRING then
   s" scalar " from WANT+ ;

\ Member k's name and its `:`, white space around the colon.
: DRAW-MEMBER-NAME ( n -- )
   DRAW-NAME  DRAW-BLANKS  58 DOC-C+  DRAW-BLANKS ;

\ A value with d levels of containers at most: a scalar, or an array or
\ object of up to ROUND-MOST elements or members.
: DRAW-VALUE ( n -- ) {: d:n :}
   d 0= if DRAW-LEAF exit then
   3 PROP:RND% {: kind:n :}
   kind 0= if DRAW-LEAF exit then
   kind 2 = {: obj:bool :}
   DOC-LEN {: from:n :}
   obj if 123 s" {;" else 91 s" [;" then
   WANT @ VEC:APPEND {: open:n :}
   open DOC-C+  DRAW-BLANKS
   0 begin dup ROUND-MOST <  4 PROP:MORE?  and while
      dup 0 > if 44 DOC-C+  DRAW-BLANKS then
      obj if dup DRAW-MEMBER-NAME then
      d 1- RECURSE  DRAW-BLANKS
      1+
   repeat drop
   open 2 + DOC-C+
   s" close " from WANT+ ;

\ PARSE reads the drawn text, TEXT$ answers it without the white space around
\ it, and WALK gives the events drawn beside it.
: ROUND-OK? ( -- bool )
   DOC @ 0 VEC:RESIZE  WANT @ 0 VEC:RESIZE  WALKED @ 0 VEC:RESIZE
   DRAW-BLANKS  DOC-LEN {: at:n :}
   ROUND-DEPTH DRAW-VALUE
   DOC-LEN {: end:n :}
   DRAW-BLANKS
   DOC @ VEC:BYTES {: t:str :}
   t PROP:NOTE
   t JSON:PARSE {: v :}
   v JSON:TEXT$  t STR:DATA at +  end at -  >str  STR:=
   WALKED @ v [: SEE-EVENT ;] JSON:WALK VEC:BYTES
   WANT @ VEC:BYTES  STR:=
   and ;

: TEST-ROUND ( -- )
   s" PARSE, TEXT$ and WALK read a drawn value with white space in every gap" T-LABEL
   ROUND-RUN [: ROUND-OK? ;] PROP:CHECK TTRUE ;

\ 100000 levels: a recursive walker overflows the machine stack and one that
\ rescans each child takes the depth squared.
100000 constant FAR
variable LEVEL
variable PEAK
variable CLOSES

: NEST$ ( -- ^VEC:vector<u8> )
   SEEN-NEW {: buf :}
   FAR 0 ?do [char] [ buf VEC:PUSH c! loop
   FAR 0 ?do [char] ] buf VEC:PUSH c! loop
   buf ;

: COUNT-LEVEL ( JSON:event -- bool ) {: e :}
   e MATCH JSON:event
      open-object OF ENDOF
      open-array OF 1 LEVEL +!  LEVEL @ PEAK @ max PEAK ! ENDOF
      name OF DROP-VALUE ENDOF
      scalar OF DROP-VALUE ENDOF
      close OF DROP-VALUE -1 LEVEL +!  1 CLOSES +! ENDOF
   ;MATCH true ;

: TEST-WALK-FAR ( -- )
   s" WALK reads 100000 levels in one pass" T-LABEL
   0 LEVEL !  0 PEAK !  0 CLOSES !
   NEST$ {: buf :}
   buf VEC:BYTES JSON:PARSE [: COUNT-LEVEL ;] JSON:WALK
   buf VEC:DELETE
   PEAK @ FAR T=  CLOSES @ FAR T=  LEVEL @ 0 T= ;

: TEST-STRING= ( -- )
   s" STRING= compares a string's decoded bytes" T-LABEL
   s\" \"aé\"" JSON:PARSE s" aé" JSON:STRING= TTRUE
   s\" \"a\\u00e9\"" JSON:PARSE s" aé" JSON:STRING= TTRUE
   s\" \"aé\"" JSON:PARSE s" a" JSON:STRING= TFALSE
   s" 1" JSON:PARSE s" 1" JSON:STRING= TFALSE ;

: TEST-MEMBER= ( -- )
   s" MEMBER= tests an object's member against a string" T-LABEL
   s\" {\"a\":\"x\"}" JSON:PARSE s" a" s" x" JSON:MEMBER= TTRUE
   s\" {\"a\":\"x\"}" JSON:PARSE s" a" s" y" JSON:MEMBER= TFALSE
   s\" {\"a\":\"x\"}" JSON:PARSE s" b" s" x" JSON:MEMBER= TFALSE
   s\" {\"a\":1}" JSON:PARSE s" a" s" 1" JSON:MEMBER= TFALSE
   s\" [\"x\"]" JSON:PARSE s" a" s" x" JSON:MEMBER= TFALSE ;

: DISCARD ( str -- )  drop ;

: WITH-NUMBER ( -- )
   s" 42" JSON:PARSE [: DISCARD ;] JSON:WITH-STRING ;

: TEST-WITH-STRING ( -- )
   s" WITH-STRING lends a string's decoded text" T-LABEL
   s\" \"plain\"" JSON:PARSE [: s" plain" T$= ;] JSON:WITH-STRING
   s\" \"a\\nb\\u00e9\"" JSON:PARSE
   [: s\" a\nbé" T$= ;] JSON:WITH-STRING
   [: WITH-NUMBER ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected a string, found an integer; write a string" SAID ;

\ Appends the string to a vector holding `x`, then checks the vector.
: APPENDED ( str str -- ) {: t:str w:str :}
   SEEN-NEW {: out :}
   s" x" out VEC:APPEND
   t JSON:PARSE out JSON:APPEND-STRING
   out w SEEN= ;

: APPEND-NUMBER ( -- )
   SEEN-NEW {: out :}
   [: s" 42" JSON:PARSE out JSON:APPEND-STRING ;]
   [: out VEC:DELETE ;] finally ;

\ The vector holds its own JSON text with no room to spare, so the growth for
\ the escaped string moves the text and fills the old block.
: APPEND-OWN ( -- )
   ALLOC-TEST:MOVING 0 [type] u8 VEC:NEW {: out :}
   s\" \"\\nabcdefghijklmnop\"" out VEC:APPEND
   out VEC:BYTES JSON:PARSE out JSON:APPEND-STRING
   out s\" \"\\nabcdefghijklmnop\"\nabcdefghijklmnop" SEEN= ;

: TEST-APPEND-STRING ( -- )
   s" APPEND-STRING appends a string's decoded bytes" T-LABEL
   s\" \"plain\"" s" xplain" APPENDED
   s\" \"a\\nb\\u00e9\\ud83d\\ude00\""
   s\" xa\nbé😀" APPENDED
   s\" \"\"" s" x" APPENDED
   APPEND-OWN
   [: APPEND-NUMBER ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected a string, found an integer; write a string" SAID ;

: N-OF ( str -- n )  JSON:PARSE JSON:>N ;

\ INTEGER? is true and >N answers want.
: WHOLE ( str n -- )
   {: s:str want:n :}
   s JSON:PARSE JSON:INTEGER? TTRUE
   s N-OF want T= ;

\ INTEGER? is false and >N rejects the value.
: NOT-WHOLE ( str -- )
   {: s:str :}
   s JSON:PARSE JSON:INTEGER? TFALSE
   [: s N-OF drop ;] JSON:E-MEMBER TTHROWSQ ;

: TEST->N ( -- )
   s" >N reads a whole number that fits in a cell, as INTEGER? says" T-LABEL
   s" 42" 42 WHOLE
   s" 1.0" 1 WHOLE
   s" 1e2" 100 WHOLE
   s" 10E-1" 1 WHOLE
   s" -0" 0 WHOLE
   s" 0e99999999999999999999" 0 WHOLE
   s" 9223372036854775807" MEM-MAX-N WHOLE
   s" -9223372036854775808" MEM-MAX-N negate 1- WHOLE
   s" 9.223372036854775807e18" MEM-MAX-N WHOLE
   s" 1.5" NOT-WHOLE
   JSON:E-MEMBER
   s" 1:1: expected a whole number from -9223372036854775808 to 9223372036854775807, found `1.5`; write a whole number in that range"
   SAID
   s" 9223372036854775808" NOT-WHOLE
   s" -9223372036854775809" NOT-WHOLE
   s" 1e19" NOT-WHOLE
   s" 1e99999999999999999999" NOT-WHOLE
   s\" \"1\"" NOT-WHOLE
   s" true" NOT-WHOLE ;

: INTEGRAL ( str -- )  JSON:PARSE JSON:INTEGRAL? TTRUE ;
: NOT-INTEGRAL ( str -- )  JSON:PARSE JSON:INTEGRAL? TFALSE ;

: TEST-INTEGRAL? ( -- )
   s" INTEGRAL? is true for a number with no fraction, any size" T-LABEL
   s" 12" INTEGRAL
   s" -0" INTEGRAL
   s" 1.0" INTEGRAL
   s" 1e30" INTEGRAL
   s" 0e5" INTEGRAL
   s" 123456789012345678901234" INTEGRAL
   s" 1e99999999999999999999" INTEGRAL
   s" 1.5" NOT-INTEGRAL
   s" 1e-1" NOT-INTEGRAL
   s" 1e-99999999999999999999" NOT-INTEGRAL
   s\" \"1\"" NOT-INTEGRAL
   s" true" NOT-INTEGRAL ;

: BOOL-OF ( str -- bool )  JSON:PARSE JSON:>BOOL ;

: TEST->BOOL ( -- )
   s" >BOOL reads true and false" T-LABEL
   s" true" BOOL-OF TTRUE
   s" false" BOOL-OF TFALSE
   [: s" null" BOOL-OF drop ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:1: expected true or false, found `null`; write true or false" SAID ;

\ The `1` on the third line of NESTED$.
: NESTED-REJECT ( -- )
   NESTED$ JSON:PARSE s" a" JSON:GET s" b" JSON:GET s" c" JSON:GET
   s" a count above 1" s" write a count of 2 or more" JSON:REJECT ;

: OBJECT-REJECT ( -- )
   s\" {\"a\":{\"b\":1}}" JSON:PARSE s" a" JSON:GET
   s" a number" s" write the limit as a number" JSON:REJECT ;

: TEST-REJECT ( -- )
   s" REJECT rejects a value at its place in the document" T-LABEL
   [: NESTED-REJECT ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 3:13: expected a count above 1, found `1`; write a count of 2 or more"
   SAID
   s" REJECT shows an object's `{` as found" T-LABEL
   [: OBJECT-REJECT ;] JSON:E-MEMBER TTHROWSQ
   JSON:E-MEMBER
   s" 1:6: expected a number, found `{`; write the limit as a number" SAID ;

\ ---- INDEXED ----------------------------------------------------------------

\ Every kind of value with white space in every gap: containers empty, nested
\ and last in others, and brackets and quotes inside strings and names. It
\ holds 18 containers.
: MIXED$ ( -- str )
   s\" \n{ \"a\" : [ 1 , { \"b\" : [ 2 , [ 3 , { \"c\" : \"x]\" } ] ] ,\n  \"d\" : { } } , [ ] ] ,\n \"e\\\"f\" : { \"g\" : { \"h\" : [ { \"i\" : true } , [ [ ] ] ] } } ,\n \"s\" : \"[{\\\"\" , \"n\" : null ,\n \"t\" : { \"host\" : \"h\" , \"user\" : [ \"u\" ] } ,\n \"z\" : [ { } ] }\n" ;

18 constant MIXED-NESTS

\ Sees a member's name and answers its value.
: SEE-NAME ( ^VEC:vector<u8> JSON:value JSON:value -- ^VEC:vector<u8> JSON:value )
   {: name item :}
   name SEE-TEXT item ;

\ Sees the value, then what it holds at every depth through EACH and
\ EACH-MEMBER.
: SEE-ALL ( ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> ) {: v :}
   v SEE-TEXT
   v JSON:ARRAY? if v [: RECURSE ;] JSON:EACH exit then
   v JSON:OBJECT? if v [: SEE-NAME RECURSE ;] JSON:EACH-MEMBER then ;

\ Sees elements up to the first container.
: TO-CONTAINER ( ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> bool ) {: v :}
   v SEE-TEXT  v JSON:ARRAY? v JSON:OBJECT? or 0= ;

\ Sees members up to the first whose value is an object.
: TO-OBJECT ( ^VEC:vector<u8> JSON:value JSON:value -- ^VEC:vector<u8> bool )
   {: name item :}
   name SEE-TEXT item SEE-TEXT  item JSON:OBJECT? 0= ;

: SEE-FLAG ( ^VEC:vector<u8> bool -- ^VEC:vector<u8> )
   if s" yes" else s" no" then SEE ;

: SEE-FOUND ( ^VEC:vector<u8> option<JSON:value> -- ^VEC:vector<u8> )
   OPTION$ SEE ;

\ Sees an object's members `d` and `b` by EACH-LISTED and its `b` by GET, or
\ any other value's text.
: SEE-INNER ( ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> ) {: v :}
   v JSON:OBJECT? 0= if v SEE-TEXT exit then
   v s" d b" [: SEE-LISTED ;] JSON:EACH-LISTED
   v s" b" JSON:GET SEE-TEXT ;

\ Each lookup word and stopping walk on MIXED$'s value.
: SEE-LOOKUPS ( ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> ) {: v :}
   v s" a" JSON:GET [: TO-CONTAINER ;] JSON:EACH-WHILE
   v [: TO-OBJECT ;] JSON:EACH-MEMBER-WHILE
   v s" a" JSON:GET [: SEE-INNER ;] JSON:EACH
   v s\" e\"f" JSON:GET s" g" JSON:GET s" h" JSON:GET [: SEE-TEXT ;] JSON:EACH
   v s" t" JSON:GET s" user" JSON:GET SEE-TEXT
   v s" t" JSON:GET s" host" s" h" JSON:MEMBER= SEE-FLAG
   v s" t" JSON:GET s" user" s" u" JSON:MEMBER= SEE-FLAG
   v s" s" s\" [{\"" JSON:MEMBER= SEE-FLAG
   v s" z" JSON:MEMBER? SEE-FLAG
   v s" q" JSON:MEMBER? SEE-FLAG
   v s" z" JSON:FIND SEE-FOUND
   v s" q" JSON:FIND SEE-FOUND
   v s" n" JSON:FIND SEE-FOUND
   v s" t" JSON:GET s" user host" [: SEE-LISTED ;] JSON:EACH-LISTED
   v s" n z a *" [: SEE-LISTED ;] JSON:EACH-LISTED ;

\ What see answers on the text's value from INDEXED equals what it answers
\ on PARSE's.
: SAME-SEEN ( str [ ^VEC:vector<u8> JSON:value -- ^VEC:vector<u8> ] -- )
   {: text:str see :}
   ARENA:NEW {: a:^ :}
   SEEN-NEW text JSON:PARSE see execute {: want:^ :}
   SEEN-NEW text a JSON:INDEXED see execute {: got:^ :}
   got VEC:BYTES want VEC:BYTES T$=
   got VEC:DELETE  want VEC:DELETE  a ARENA:RELEASE ;

: TEST-INDEXED-SAME ( -- )
   s" an INDEXED value's walks at every depth answer as the PARSE value's" T-LABEL
   MIXED$ [: SEE-ALL ;] SAME-SEEN
   s" an INDEXED value's lookups and stopping walks answer as the PARSE value's" T-LABEL
   MIXED$ [: SEE-LOOKUPS ;] SAME-SEEN
   s" INDEXED answers a scalar as PARSE does" T-LABEL
   s\"  \"[{\" " [: SEE-ALL ;] SAME-SEEN ;

\ E-MEMBER's rejection text, copied, with a `;`.
: REJECTION ( -- ^VEC:vector<u8> )
   SEEN-NEW JSON:E-MEMBER REASON:TEXT$ SEE  REASON:RELEASE ;

\ The body rejects MIXED$'s value from INDEXED in the words and at the place
\ it rejects the value from PARSE.
: SAME-PLACE ( [ JSON:value -- ] -- ) {: body :}
   ARENA:NEW {: a:^ :}
   [: MIXED$ JSON:PARSE body execute ;] JSON:E-MEMBER TTHROWSQ
   REJECTION {: want:^ :}
   [: MIXED$ a JSON:INDEXED body execute ;] JSON:E-MEMBER TTHROWSQ
   REJECTION {: got:^ :}
   got VEC:BYTES want VEC:BYTES T$=
   got VEC:DELETE  want VEC:DELETE  a ARENA:RELEASE ;

: DROP-PAIR ( JSON:value JSON:value -- ) {: name v :} ;

: DROP-LISTED ( JSON:value n -- ) {: v k:n :} ;

: TEST-INDEXED-PLACES ( -- )
   s" an INDEXED container's rejections are placed as the PARSE value's" T-LABEL
   [: [: DROP-VALUE ;] JSON:EACH ;] SAME-PLACE
   [: s" t" JSON:GET [: DROP-VALUE true ;] JSON:EACH-WHILE ;] SAME-PLACE
   [: s" a" JSON:GET [: DROP-PAIR ;] JSON:EACH-MEMBER ;] SAME-PLACE
   [: s" z" JSON:GET [: DROP-PAIR true ;] JSON:EACH-MEMBER-WHILE ;] SAME-PLACE
   [: s" a" JSON:GET s" b" JSON:GET DROP-VALUE ;] SAME-PLACE
   [: s" a" JSON:GET s" b" JSON:FIND OPTION$ drop ;] SAME-PLACE
   [: s" t" JSON:GET s" x" JSON:GET DROP-VALUE ;] SAME-PLACE
   [: s\" e\"f" JSON:GET s" g" JSON:GET s" h" JSON:GET s" k" JSON:GET
      DROP-VALUE ;] SAME-PLACE
   [: s\" e\"f" JSON:GET s" g" JSON:GET
      s" a number" s" write a number" JSON:REJECT ;] SAME-PLACE
   [: s" t" JSON:GET s" host" [: DROP-LISTED ;] JSON:EACH-LISTED ;] SAME-PLACE
   [: s" t" JSON:GET s" host user port" [: DROP-LISTED ;] JSON:EACH-LISTED ;]
   SAME-PLACE
   [: s" a" JSON:GET s" host" [: DROP-LISTED ;] JSON:EACH-LISTED ;] SAME-PLACE
   s" a plain value of an INDEXED text is rejected at its place" T-LABEL
   [: s" n" JSON:GET JSON:>N drop ;] SAME-PLACE ;

\ Arrays n deep around a 1.
: ARRAYS ( n -- ^VEC:vector<u8> ) {: n:n :}
   SEEN-NEW {: buf:^ :}
   n 0 ?do [char] [ buf VEC:PUSH c! loop
   [char] 1 buf VEC:PUSH c!
   n 0 ?do [char] ] buf VEC:PUSH c! loop
   buf ;

\ Objects n deep, each the member `a` of the one around it, around a 1.
: OBJECTS ( n -- ^VEC:vector<u8> ) {: n:n :}
   SEEN-NEW {: buf:^ :}
   n 0 ?do s\" {\"a\":" buf VEC:APPEND loop
   [char] 1 buf VEC:PUSH c!
   n 0 ?do [char] } buf VEC:PUSH c! loop
   buf ;

\ k plus the arrays around the innermost value, by a word that calls itself
\ through EACH.
: DIVE ( n JSON:value -- n ) {: k:n v :}
   v JSON:ARRAY? 0= if k exit then
   k 1+ v [: RECURSE ;] JSON:EACH ;

\ k plus the objects around the innermost value, by GET.
: DESCEND ( n JSON:value -- n ) {: k:n v :}
   v JSON:OBJECT? 0= if k exit then
   k 1+ v s" a" JSON:GET RECURSE ;

\ The least of five walks of each value, in nanoseconds.
: WALK-LEASTS ( JSON:value JSON:value [ n JSON:value -- n ] -- n n )
   {: low high walk :}
   [: 0 low walk execute drop ;] [: 0 high walk execute drop ;] TIMING:LEASTS ;

\ The depth steps 8 times because a VM's thread CPU clock moves a linear ratio up to 2 times:
\ a walk linear in the text grows about 8 times and one that reads each child for every
\ level above it 64 times, so the bound 22 is about 2.8 times from each.

\ Texts 500 and 4000 deep that text makes, read by make into values walk walks: whether the
\ deeper walk takes under 22 times the time.
: DEPTH-TIME? ( [ n -- ^VEC:vector<u8> ] [ str ^ARENA:arena -- JSON:value ]
                [ n JSON:value -- n ] -- bool )
   {: text make walk :}
   500 text execute {: low:^ :}  4000 text execute {: high:^ :}
   ARENA:NEW {: a:^ :}
   low VEC:BYTES a make execute  high VEC:BYTES a make execute {: vl vh :}
   0 vl walk execute 500 T=  0 vh walk execute 4000 T=
   vl vh walk WALK-LEASTS {: tl:n th:n :}
   a ARENA:RELEASE  high VEC:DELETE  low VEC:DELETE
   th  tl 22 *  < ;

: TEST-INDEXED-DEPTH ( -- )
   s" INDEXED arrays 8 times as deep walk through EACH in under 22 times the time" T-LABEL
   [: ARRAYS ;] [: JSON:INDEXED ;] [: DIVE ;] DEPTH-TIME? TTRUE
   s" INDEXED objects 8 times as deep walk through GET in under 22 times the time" T-LABEL
   [: OBJECTS ;] [: JSON:INDEXED ;] [: DESCEND ;] DEPTH-TIME? TTRUE ;

\ A block under 16 KiB comes from the arena's chain, whose positions run on,
\ so a MARK's growth is the bytes taken since the last.
: TEST-INDEXED-ARENA ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:MARK {: m0:n :}
   s" INDEXED takes nothing from the arena for a text PARSE rejects" T-LABEL
   [: s" [[1]," a JSON:INDEXED DROP-VALUE ;] E-JSON-READ-EOF TTHROWSQ
   a ARENA:MARK m0 T=
   s" INDEXED without large arrays takes a directory cell, text and 24 bytes per container" T-LABEL
   MIXED$ a JSON:INDEXED DROP-VALUE
   a ARENA:MARK m0 -
   MIXED$ STR:LEN 1 cells 1- + 1 cells negate and  MIXED-NESTS 24 * +  1 cells + T=
   a ARENA:RELEASE ;

\ An indexed pointer and a plain pointer name the same bytes or no value.
: SAME-AT ( JSON:value JSON:value str -- ) {: plain indexed pointer:str :}
   indexed pointer JSON:AT OPTION$ plain pointer JSON:AT OPTION$ T$= ;

: TEST-INDEXED-POINTERS ( -- )
   s" INDEXED pointers keep nested records and decode keys as plain pointers" T-LABEL
   ARENA:NEW {: a:^ :}
   s\"  {\"a/b\": [{\"x~y\": [true, null, \"escaped\\\"\"]}],\"\": 0} " {: text:str :}
   text JSON:PARSE text a JSON:INDEXED {: plain indexed :}
   plain indexed s" " SAME-AT
   plain indexed s" /a~1b/0/x~0y" SAME-AT
   plain indexed s" /a~1b/0/x~0y/2" SAME-AT
   plain indexed s" /a~1b/00" SAME-AT
   plain indexed s" /a~1b/-" SAME-AT
   plain indexed s" /a~1b/999999999999999999999999999" SAME-AT
   plain indexed s" /a~1b/0/x~0y/0/missing" SAME-AT
   plain indexed s" /" SAME-AT
   [: indexed s" /a~2" JSON:AT OPTION$ drop ;] E-JSON-POINTER TTHROWSQ
   a ARENA:RELEASE ;

\ Accounts for checkpoint boundaries, mixtures of scalars and nested
\ subtrees, and escaped member names. Each chosen width and element kind
\ comes from the property's generator.
: DRAW-POINTER-ARRAY ( n ^VEC:vector<u8> -- ) {: n:n buf:^ :}
   s" [" buf VEC:APPEND
   n 0 ?do
      i 0 > if s" , " buf VEC:APPEND then
      4 PROP:RND% {: kind:n :}
      kind 0= if i FMT:INT$ buf VEC:APPEND else
      kind 1 = if s\" {\"x/y\": [false, null]}" buf VEC:APPEND else
      kind 2 = if s\" \"a,]\\\"b\"" buf VEC:APPEND else
      s" [[1],[],{}]" buf VEC:APPEND then then then
   loop s" ]" buf VEC:APPEND ;

: POINTER-DRAW? ( -- bool )
   145 PROP:RND% {: width:n :}
   SEEN-NEW {: text:^ :}
   width text DRAW-POINTER-ARRAY
   ARENA:NEW {: a:^ :}
   text VEC:BYTES JSON:PARSE text VEC:BYTES a JSON:INDEXED {: plain indexed :}
   SEEN-NEW {: pointer:^ :}
   width 2 + 0 ?do
      pointer 0 VEC:RESIZE
      s" /" pointer VEC:APPEND i FMT:INT$ pointer VEC:APPEND
      plain indexed pointer VEC:BYTES SAME-AT
      s" /x~1y/0" pointer VEC:APPEND
      plain indexed pointer VEC:BYTES SAME-AT
   loop
   pointer VEC:DELETE a ARENA:RELEASE text VEC:DELETE true ;

\ Multiple wide siblings and a nested wide array have distinct directory rows.
: NESTED-ARRAY-DRAW? ( -- bool )
   SEEN-NEW {: text:^ :}
   s" [" text VEC:APPEND  65 text DRAW-POINTER-ARRAY
   s" ,[" text VEC:APPEND  97 text DRAW-POINTER-ARRAY
   s" ]," text VEC:APPEND  33 text DRAW-POINTER-ARRAY
   s" ]" text VEC:APPEND
   ARENA:NEW {: a:^ :}
   text VEC:BYTES JSON:PARSE text VEC:BYTES a JSON:INDEXED {: plain indexed :}
   plain indexed s" /0/64" SAME-AT
   plain indexed s" /0/65" SAME-AT
   plain indexed s" /1/0/96" SAME-AT
   plain indexed s" /1/0/97" SAME-AT
   plain indexed s" /2/32" SAME-AT
   plain indexed s" /2/33" SAME-AT
   plain indexed s" /1/0/32/x~1y/0" SAME-AT
   a ARENA:RELEASE text VEC:DELETE true ;

: TEST-INDEXED-POINTER-DRAWS ( -- )
   s" INDEXED pointer lookup matches plain for drawn mixed arrays" T-LABEL
   100 ROUND-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED ROUND-RUN PROP-CONFIG:SEED !
   ROUND-RUN [: POINTER-DRAW? ;] PROP:CHECK TTRUE
   ROUND-RUN [: NESTED-ARRAY-DRAW? ;] PROP:CHECK TTRUE ;

\ An indexed pointer near the end must not scale like the number of items.
: NUMBERS ( n -- ^VEC:vector<u8> ) {: count:n :}
   SEEN-NEW {: text:^ :}
   s" [" text VEC:APPEND
   count 0 ?do
      i 0 > if s" ," text VEC:APPEND then
      i FMT:INT$ text VEC:APPEND
   loop s" ]" text VEC:APPEND text ;

: POINTED-SUM ( JSON:value str -- n ) {: v pointer:str :}
   0 200 0 ?do
      v pointer JSON:AT MATCH option
         none OF -1 ENDOF
         some OF JSON:>N ENDOF
      ;MATCH +
   loop ;

: TEST-INDEXED-POINTER-SCALE ( -- )
   ARENA:NEW {: a:^ :}
   1024 NUMBERS {: low:^ :} 4096 NUMBERS {: high:^ :}
   low VEC:BYTES a JSON:INDEXED high VEC:BYTES a JSON:INDEXED {: vl vh :}
   vl s" /1023" POINTED-SUM 1023 200 * T=
   vh s" /4095" POINTED-SUM 4095 200 * T=
   \ Allow clock variation while rejecting the former fourfold scan.
   [: vl s" /1023" POINTED-SUM drop ;]
   [: vh s" /4095" POINTED-SUM drop ;] TIMING:LEASTS
   {: tl:n th:n :}
   th 2 * tl 5 * < TTRUE
   high VEC:DELETE low VEC:DELETE a ARENA:RELEASE ;

\ A fourth cell cost flat walks 6.35% instructions (d848a687).
: TEST-INDEXED-WIDTH ( -- )
   s" a JSON:value is three cells" T-LABEL
   [type] JSON:value width>n 3 cells T= ;

: HOLDS ( str str -- )  JSON:CONTAINS? TTRUE ;
: LACKS ( str str -- )  JSON:CONTAINS? TFALSE ;

: TEST-CONTAINS-SCALAR ( -- )
   s" CONTAINS? holds between scalars that VALUE= equates" T-LABEL
   s" 3" s" 3.0" HOLDS
   s\" \"a\"" s\" \"\\u0061\"" HOLDS
   s" null" s" null" HOLDS
   s" 1" s\" \"1\"" LACKS
   s" true" s" false" LACKS
   s" 1" s" [1]" LACKS ;

: TEST-CONTAINS-OBJECT ( -- )
   s" CONTAINS? holds when each member of b is in a's of its name" T-LABEL
   s\" {\"id\":7,\"unit\":\"mm\",\"n\":3}"
   s\" {\"n\":3.0,\"unit\":\"mm\"}" HOLDS
   s\" {\"a\":1}" s" {}" HOLDS
   s" {}" s" {}" HOLDS
   s\" {\"a\\u0062\":1}" s\" {\"ab\":1}" HOLDS
   s\" {\"unit\":\"mm\"}" s\" {\"unit\":\"cm\"}" LACKS
   s\" {\"a\":1}" s\" {\"b\":1}" LACKS
   s" {}" s" []" LACKS
   s\" {\"a\":{\"b\":1,\"c\":2}}" s\" {\"a\":{\"c\":2}}" HOLDS
   s\" {\"foo\":{\"bar\":1}}" s\" {\"bar\":1}" LACKS
   s\" {\"ab\":1}" s\" {\"a\\u0062\":1}" HOLDS ;

: TEST-CONTAINS-ARRAY ( -- )
   s" CONTAINS? holds when each element of b is in some element of a"
   T-LABEL
   s" [1,2,3]" s" [3,1]" HOLDS
   s" [1,2]" s" [1,1]" HOLDS
   s" [1]" s" []" HOLDS
   s" [1,2]" s" [4]" LACKS
   s" []" s" {}" LACKS
   s" [1,[2,3]]" s" [[3]]" HOLDS
   s" [1,2,[1,3]]" s" [1,3]" LACKS ;

: TEST-CONTAINS-TOP ( -- )
   s" CONTAINS? finds a scalar in an array at the top only" T-LABEL
   s\" [\"foo\",\"bar\"]" s\" \"foo\"" HOLDS
   s" [1,2]" s" 2.0" HOLDS
   s\" [\"foo\"]" s\" \"baz\"" LACKS
   s" [[1,2]]" s" 1" LACKS
   s" [[1,2]]" s" [1]" LACKS
   s\" {\"a\":[1,2]}" s\" {\"a\":1}" LACKS
   s\" {\"a\":1}" s" 1" LACKS ;

: TEST-CONTAINS-NESTED ( -- )
   s" CONTAINS? matches objects inside arrays element by element" T-LABEL
   s\" [{\"a\":1,\"b\":2},{\"a\":1,\"b\":3}]" s\" [{\"a\":1,\"b\":3}]"
   HOLDS
   s\" [{\"id\":1,\"unit\":\"mm\"},{\"id\":2,\"unit\":\"cm\"}]"
   s\" [{\"id\":1,\"unit\":\"cm\"}]" LACKS
   s\" {\"goods\":[{\"id\":1,\"unit\":\"mm\",\"n\":3},{\"id\":2}]}"
   s\" {\"goods\":[{\"id\":2},{\"unit\":\"mm\",\"n\":3}]}" HOLDS
   s\" {\"goods\":[{\"id\":1,\"unit\":\"mm\",\"n\":3},{\"id\":2}]}"
   s\" {\"goods\":[{\"id\":2,\"n\":3}]}" LACKS
   s\" [{\"k\":1e99999999999999999999}]" s" [1]" LACKS ;

public

: RUN ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DOC !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WANT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WALKED !
   ROUND-CASES ROUND-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED ROUND-RUN PROP-CONFIG:SEED !
   TEST-ROUND
   TEST-MALFORMED
   TEST-REPEAT
   TEST-DEEP
   TEST-GET
   TEST-LONG-NAME
   TEST-FIND
   TEST-MEMBER
   TEST-AT
   TEST-KINDS
   TEST-EACH
   TEST-EACH-MEMBER
   TEST-EACH-WHILE
   TEST-EACH-MEMBER-WHILE
   TEST-EACH-LISTED
   TEST-WALK
   TEST-WALK-FAR
   TEST-STRING=
   TEST-MEMBER=
   TEST-WITH-STRING
   TEST-APPEND-STRING
   TEST->N
   TEST-INTEGRAL?
   TEST->BOOL
   TEST-REJECT
   TEST-CONTAINS-SCALAR
   TEST-CONTAINS-OBJECT
   TEST-CONTAINS-ARRAY
   TEST-CONTAINS-TOP
   TEST-CONTAINS-NESTED
   TEST-INDEXED-SAME
   TEST-INDEXED-POINTERS
   TEST-INDEXED-POINTER-DRAWS
   TEST-INDEXED-POINTER-SCALE
   TEST-INDEXED-PLACES
   TEST-INDEXED-DEPTH
   TEST-INDEXED-ARENA
   TEST-INDEXED-WIDTH
   WALKED @ VEC:DELETE  WANT @ VEC:DELETE  DOC @ VEC:DELETE ;

;package

T-RESET
JSON-VALUE-TEST:RUN
T-REPORT
s" json-value-test: ok" type cr
