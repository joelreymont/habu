\ functions.f - JMESPath's built-in functions: a call's visit evaluates its
\ arguments in order, an expression argument aside, checks each against its
\ function's signature, runs the expression argument over each element of
\ the array argument, then answers the function's result. A file of package
\ JMESPATH (src/lib/jmespath.f).
\
\ Strings are read decoded: they compare, sort and match by UTF-8 bytes,
\ which order as their code points do, and length and reverse count code
\ points. Numbers stay the lexemes they were read as wherever the result is
\ one of them or an integer worked out from one: abs drops a sign, ceil and
\ floor cut the digits after the point, max, min and the sorts compare by
\ JSON:NUMBER-COMPARE, to_number answers a string's number as written. sum
\ adds as jmespath.py's Python does: numbers written as integers exactly,
\ in DECIMAL, until an addend written with a point or an exponent; from
\ there in binary64. avg divides that sum in binary64. A binary64 result
\ is written as the shortest decimal that reads back (F64-TEXT:FORMAT).

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/sort.f
require src/lib/decimal.f
require src/lib/f64-text.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/json/write.f
require src/lib/jmespath/signature.f
require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f
require src/lib/jmespath/engine.f

package JMESPATH
private

\ ---- values ---------------------------------------------------------------

: ARG ( ^visit n -- JSON:value ) {: j:^ i:n :}
   j VISIT-ITEMS @ i VEC:AT @ ;

: NEW-TEXT ( ^engine -- ^VEC:vector<u8> )
   ENGINE-ARENA @ ARENA:ALLOCATOR VEC:NEW-BYTES ;

\ A string's decoded bytes, in the arena.
: DECODED ( ^engine JSON:value -- str ) {: g:^ v :}
   g NEW-TEXT {: out:^ :}
   v out JSON:APPEND-STRING
   out VEC:BYTES ;

\ The JSON string of the bytes, in the arena.
: STRING-VALUE ( ^engine str -- JSON:value ) {: g:^ t:str :}
   g NEW-TEXT {: out:^ :}
   g ENGINE-WRITER out JSON:OPEN t JSON:WRITE-STRING JSON:CLOSE
   out VEC:BYTES JSON:PARSE ;

: INTEGER-VALUE ( ^engine n -- JSON:value ) {: g:^ k:n :}
   k FMT:INT$ g ENGINE-ARENA @ ARENA:COPY JSON:PARSE ;

: LIST ( ^engine ^VEC:vector<JSON:value> -- JSON:value ) {: g:^ vs:^ :}
   g s" [" OPEN-OUT {: out:^ :}
   vs VEC:COUNT 0 ?do vs i VEC:AT @ out ADD loop
   out s" ]" CLOSED ;

: COUNT-ITEMS ( JSON:value -- n ) {: v :} 0 v [: drop 1+ ;] JSON:EACH ;

: COUNT-MEMBERS ( JSON:value -- n ) {: v :}
   0 v [: drop drop 1+ ;] JSON:EACH-MEMBER ;

\ ---- types ----------------------------------------------------------------

: TYPE-BIT ( JSON:value -- n ) {: v :}
   v JSON:STRING? if T-STRING exit then
   v JSON:ARRAY? if T-ARRAY exit then
   v JSON:OBJECT? if T-OBJECT exit then
   v JSON:NULL? if T-NULL exit then
   v JSON:BOOL? if T-BOOLEAN exit then
   T-NUMBER ;

: TYPE-NAME$ ( n -- str ) {: bit:n :}
   bit T-NUMBER = if s" a number" exit then
   bit T-STRING = if s" a string" exit then
   bit T-BOOLEAN = if s" a boolean" exit then
   bit T-ARRAY = if s" an array" exit then
   bit T-OBJECT = if s" an object" exit then
   bit T-NULL = if s" null" exit then
   bit T-EXPRESSION = if s" an expression" exit then
   bit T-NUMBERS = if s" an array of numbers" exit then
   s" an array of strings" ;

\ The types of an array's elements, one bit each.
: ELEMENT-BITS ( JSON:value -- n ) {: v :} 0 v [: TYPE-BIT or ;] JSON:EACH ;

\ The element types an argument of these types takes in an array.
: ELEMENT-MASK ( n -- n ) {: mask:n :}
   0
   mask T-NUMBERS and 0<> if T-NUMBER + then
   mask T-STRINGS and 0<> if T-STRING + then ;

\ Whether an argument of these types, an expression aside, takes the value.
: TAKES? ( n JSON:value -- bool ) {: mask:n v :}
   mask v TYPE-BIT and 0<> if true exit then
   v JSON:ARRAY? 0= if false exit then
   v ELEMENT-BITS {: bits:n :}
   mask T-NUMBERS and 0<>  bits T-NUMBER = bits 0= or  and if true exit then
   mask T-STRINGS and 0<>  bits T-STRING = bits 0= or  and ;

\ The types joined by `or`, as a reason's part.
: SAY-TYPES ( n -- ) {: mask:n :}
   mask T-ANY = if s" a value" REASON:APPEND exit then
   false
   TYPE-BITS 0 ?do
      1 i lshift {: bit:n :}
      mask bit and 0<> if
         if s"  or " REASON:APPEND then
         bit TYPE-NAME$ REASON:APPEND  true
      then
   loop drop ;

: STRAY-STEP ( n n n -- n bool ) {: none:n bit:n ok:n :}
   bit ok and 0<> if none true exit then
   bit false ;

\ The type of the first element of the array not of the types ok, 0 for
\ none.
: STRAY ( n JSON:value -- n ) {: ok:n v :}
   0 v [: TYPE-BIT ok STRAY-STEP ;] JSON:EACH-WHILE ;

\ The type of a value an argument of these types does not take, as a
\ reason's part: an array names an element that does not belong.
: SAY-FOUND ( n JSON:value -- ) {: mask:n v :}
   mask ELEMENT-MASK {: ok:n :}
   v JSON:ARRAY? ok 0<> and 0= if
      v TYPE-BIT TYPE-NAME$ REASON:APPEND exit
   then
   ok v STRAY {: odd:n :}
   odd 0= if s" an array of numbers and strings" REASON:APPEND exit then
   s" an array holding " REASON:APPEND  odd TYPE-NAME$ REASON:APPEND ;

\ Opens a reason `at N: expected ` at the call's function name.
: OPEN-CALL ( ^node -- ) NODE-OFFSET @ OPEN-AT REASON:EXPECTED ;

\ Opens the reason `at N: expected <types> as argument i of f, found `; i
\ counts from 0.
: SAY-ARGUMENT ( ^node n n -- ) {: call:^ i:n mask:n :}
   call OPEN-CALL  mask SAY-TYPES
   s"  as argument " REASON:APPEND  i 1+ FMT:INT$ REASON:APPEND
   s"  of " REASON:APPEND  call NODE-BUILTIN @ NAME$ REASON:APPEND
   REASON:FOUND ;

\ Rejects argument i of the call, the node, its value v unless the node is
\ an expression reference, when its function's signature does not take it.
: CHECK ( ^node n ^node JSON:value -- ) {: call:^ i:n nd:^ v :}
   call NODE-BUILTIN @ i PARAMETER {: mask:n :}
   nd NODE-KIND @ KIND-EXPREF KIND-EQ {: ref:bool :}
   mask T-EXPRESSION = {: wants:bool :}
   wants ref and if exit then
   wants ref or 0= if mask v TAKES? if exit then then
   call i mask SAY-ARGUMENT
   ref if s" an expression" REASON:APPEND else mask v SAY-FOUND then
   E-INVALID-TYPE REASON:STOP ;

: CHECK-ARGUMENTS ( ^visit -- ) {: j:^ :}
   j VISIT-NODE @ {: call:^ :}
   call NODE-FIRST @
   j VISIT-ITEMS @ VEC:COUNT 0 ?do
      {: nd:^ :}
      call i nd j i ARG CHECK
      nd NODE-NEXT @
   loop drop ;

\ Rejects a key of a type the call's expression may not answer: the types
\ are what it takes there.
: KEY-REJECT ( ^node n n -- ) {: call:^ mask:n found:n :}
   call OPEN-CALL  mask SAY-TYPES
   s"  from the expression of " REASON:APPEND
   call NODE-BUILTIN @ NAME$ REASON:APPEND
   REASON:FOUND  found TYPE-NAME$ REASON:APPEND
   E-INVALID-TYPE REASON:STOP ;

\ Whether the call's keys are numbers; they must be all numbers or all
\ strings.
: KEY-TYPES ( ^node ^VEC:vector<JSON:value> -- bool ) {: call:^ keys:^ :}
   keys VEC:COUNT 0= if true exit then
   keys 0 VEC:AT @ TYPE-BIT {: first:n :}
   first T-NUMBER = first T-STRING = or 0= if
      call T-NUMBER T-STRING + first KEY-REJECT
   then
   keys VEC:COUNT 1 ?do
      keys i VEC:AT @ TYPE-BIT {: t:n :}
      t first <> if call first t KEY-REJECT then
   loop
   first T-NUMBER = ;

\ ---- order ----------------------------------------------------------------

\ Rejects a number past the range its arithmetic holds, which e names.
: RANGE-REJECT ( str -- ) {: e:str :}
   REASON:OPEN  REASON:EXPECTED  e REASON:APPEND
   s" , found one past it" REASON:APPEND
   E-INVALID-VALUE REASON:STOP ;

\ A number whose exponent no cell holds has no order here.
: UNORDERED ( -- n ) s" a number whose exponent a cell holds" RANGE-REJECT ;

: NUMBER-ORDER ( str str -- n )
   JSON:NUMBER-COMPARE MATCH option
      some OF ENDOF
      none OF UNORDERED ENDOF
   ;MATCH ;

\ 0 when the texts hold one value, else 1. JSON:VALUE= reads a number whose
\ exponent no cell holds as no value, as NUMBER-ORDER does.
: DIFFERS ( str str -- n ) {: a:str b:str :}
   [: a b JSON:VALUE= ;] catch {: same code:n :}
   code 0= if same if 0 else 1 then exit then
   code E-JSON-READ-NUMBER <> if code throw then
   UNORDERED ;

\ What a key is compared by: a number's lexeme, a string's decoded bytes.
: KEY-TEXTS ( ^engine ^VEC:vector<JSON:value> -- ^VEC:vector<str> )
   {: g:^ keys:^ :}
   g ENGINE-ARENA @ ARENA:ALLOCATOR 0 [type] str VEC:NEW {: texts:^ :}
   keys VEC:COUNT 0 ?do
      keys i VEC:AT @ {: k :}
      k JSON:STRING? if g k DECODED else k JSON:TEXT$ then
      texts VEC:PUSH !
   loop
   texts ;

\ -1, 0 or 1 as key i is below, equal to or above key j.
: KEY-ORDER ( n n ^VEC:vector<str> bool -- n )
   {: i:n k:n texts:^ num:bool :}
   texts i VEC:AT @  texts k VEC:AT @ {: a:str b:str :}
   num if a b NUMBER-ORDER exit then
   a b STR:< if -1 exit then
   b a STR:< if 1 exit then
   0 ;

\ The index of the first greatest key when sign is 1, least when -1.
: BEST ( ^VEC:vector<str> bool n -- n ) {: texts:^ num:bool sign:n :}
   0  texts VEC:COUNT 1 ?do
      i over texts num KEY-ORDER sign = if drop i then
   loop ;

\ The elements in their keys' order, equal keys in the elements' order.
: SORTED ( ^engine ^VEC:vector<JSON:value> ^VEC:vector<str> bool
   -- JSON:value ) {: g:^ vs:^ texts:^ num:bool :}
   g ENGINE-ARENA @ ARENA:ALLOCATOR 0 [type] n VEC:NEW {: order:^ :}
   vs VEC:COUNT 0 ?do i order VEC:PUSH ! loop
   order VEC:COUNT 0= if g vs LIST exit then
   order 0 VEC:AT  order VEC:COUNT
   [: texts num KEY-ORDER 0< ;] SORT:STABLE-SORT!
   g s" [" OPEN-OUT {: out:^ :}
   order VEC:COUNT 0 ?do vs  order i VEC:AT @  VEC:AT @ out ADD loop
   out s" ]" CLOSED ;

\ ---- numbers --------------------------------------------------------------

\ The byte at i, -1 past the end.
: BYTE@ ( str n -- n ) {: t:str i:n :}
   i t STR:LEN < if t STR:DATA i + c@ exit then
   -1 ;

: DIGITS-END ( str n -- n ) {: t:str i:n :}
   i begin t over BYTE@ STR:DIGIT? while 1+ repeat ;

\ The offset of the first of the bytes x and y from i, or the text's end.
: SEEK ( str n n n -- n ) {: t:str i:n x:n y:n :}
   i begin
      dup t STR:LEN < if t over BYTE@ dup x <> swap y <> and else false then
   while 1+ repeat ;

\ Whether a number is written as an integer: no point, no exponent.
: INTEGER-LEXEME? ( JSON:value -- bool ) {: v :}
   v JSON:TEXT$ {: t:str :}
   t 0 [char] . [char] e SEEK  t 0 [char] E [char] E SEEK  min
   t STR:LEN = ;

: OUT-OF-RANGE ( -- ) s" a number binary64 holds" RANGE-REJECT ;

: >FLOAT ( JSON:value -- r )
   JSON:TEXT$ F64-TEXT:PARSE MATCH result
      ok OF true ENDOF
      err OF drop 0.0 false ENDOF
   ;MATCH 0= if OUT-OF-RANGE then ;

: FLOAT-VALUE ( ^engine r -- JSON:value ) {: g:^ x:r :}
   g ENGINE-ARENA @ F64-TEXT:MAX-BYTES ARENA:ALLOC drop {: buf:^ :}
   x buf F64-TEXT:MAX-BYTES F64-TEXT:FORMAT MATCH result
      ok OF true ENDOF
      err OF drop 0 false ENDOF
   ;MATCH 0= if OUT-OF-RANGE then {: len:n :}
   buf len >str JSON:PARSE ;

\ A number without its sign.
: ABSOLUTE ( JSON:value -- JSON:value ) {: v :}
   v JSON:TEXT$ {: t:str :}
   t STR:DATA c@ [char] - <> if v exit then
   t 1 t STR:LEN 1- STR:SLICE JSON:PARSE ;

\ The number's text, in the arena.
: DECIMAL$ ( ^engine ^DECIMAL:number -- str ) {: g:^ d:^ :}
   g NEW-TEXT {: out:^ :}
   d out DECIMAL:TEXT+
   out VEC:BYTES ;

\ The nearest binary64, as Python's int converts.
: DECIMAL>FLOAT ( ^engine ^DECIMAL:number -- r ) {: g:^ d:^ :}
   g d DECIMAL$ F64-TEXT:PARSE MATCH result
      ok OF true ENDOF
      err OF drop 0.0 false ENDOF
   ;MATCH 0= if OUT-OF-RANGE then ;

\ acc gains the integer t, through tmp. DECIMAL holds integers of up to
\ PostgreSQL numeric's 131072 digits; it rejects a longer one or sum.
: EXACT-ADD ( ^DECIMAL:number ^DECIMAL:number str -- )
   {: acc:^ tmp:^ t:str :}
   [: t tmp DECIMAL:SET  acc tmp DECIMAL:ADD ;] catch {: c:n :}
   c 0= if exit then
   c DECIMAL:E-TEXT = c DECIMAL:E-OVERFLOW = or if
      s" an integer DECIMAL holds" RANGE-REJECT
   then
   c throw ;

\ One addend: while every addend so far is written as an integer acc is
\ their exact sum; from the first that is not, x is the binary64 sum and
\ the flag is set.
: SUM-STEP ( ^DECIMAL:number r bool JSON:value ^engine ^DECIMAL:number
   -- ^DECIMAL:number r bool ) {: acc:^ x:r fl:bool v g:^ tmp:^ :}
   fl 0= v INTEGER-LEXEME? and if
      acc tmp v JSON:TEXT$ EXACT-ADD
      acc x false exit
   then
   fl if x else g acc DECIMAL>FLOAT then  v >FLOAT f+ {: y:r :}
   acc y true ;

\ The sum of an array of numbers, as jmespath.py's Python adds them.
: ADDED ( ^engine JSON:value -- ^DECIMAL:number r bool ) {: g:^ v :}
   g ENGINE-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al DECIMAL:NEW {: tmp:^ :}
   al DECIMAL:NEW 0.0 false v [: g tmp SUM-STEP ;] JSON:EACH ;

: SUMMED ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   g v ADDED {: acc:^ x:r fl:bool :}
   fl if g x FLOAT-VALUE exit then
   g acc DECIMAL$ JSON:PARSE ;

: AVERAGE ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v COUNT-ITEMS {: count:n :}
   count 0= if g NULL exit then
   g v ADDED {: acc:^ x:r fl:bool :}
   g  fl if x else g acc DECIMAL>FLOAT then  count s>f f/  FLOAT-VALUE ;

\ ---- ceil and floor -------------------------------------------------------

1000000000000000 constant EXP-CAP   \ beyond any count of digits in memory

\ The exponent a number lexeme states from its mantissa's end m, held
\ within EXP-CAP either way.
: EXPONENT ( str n -- n ) {: t:str m:n :}
   m t STR:LEN >= if 0 exit then
   t m 1+ BYTE@ {: b:n :}
   b [char] - = b [char] + = or if m 2 + else m 1+ then {: at:n :}
   0  t at DIGITS-END at ?do
      10 *  t i BYTE@ [char] 0 - +  EXP-CAP min
   loop
   b [char] - = if negate then ;

\ The digits of a number lexeme's magnitude before its point, the point
\ placed where the exponent moves it, at most every digit there is.
: WHOLE-DIGITS ( ^engine str -- ^VEC:vector<u8> ) {: g:^ t:str :}
   t 0 BYTE@ [char] - = if 1 else 0 then {: s0:n :}
   t s0 [char] e [char] E SEEK {: m:n :}
   t s0 [char] . [char] . SEEK m min {: dot:n :}
   m s0 -  dot m < if 1- then {: count:n :}
   dot s0 -  t m EXPONENT +  0 max  count min {: want:n :}
   g NEW-TEXT {: out:^ :}
   s0 begin out VEC:COUNT want < while
      t over BYTE@ {: b:n :}
      b [char] . <> if b out VEC:PUSH c! then
      1+
   repeat drop
   out ;

\ The decimal digits plus one.
: INCREMENT ( ^VEC:vector<u8> -- ) {: v:^ :}
   v VEC:COUNT begin dup 0 > while
      1- v over VEC:AT {: d:^ :}
      d c@ [char] 9 <> if d c@ 1+ d c! drop exit then
      [char] 0 d c!
   repeat drop
   v VEC:COUNT 0= if [char] 1 v VEC:PUSH c! exit then
   [char] 1 v 0 VEC:AT c!
   [char] 0 v VEC:PUSH c! ;

\ The integer of the digits, negative when the flag is set and they are
\ not all zero.
: INTEGER-TEXT ( ^engine bool ^VEC:vector<u8> -- JSON:value )
   {: g:^ neg:bool ds:^ :}
   ds VEC:BYTES {: t:str :}
   0 begin dup t STR:LEN 1- < if t over BYTE@ [char] 0 = else false then
   while 1+ repeat {: z:n :}
   g NEW-TEXT {: out:^ :}
   neg  t z BYTE@ [char] 0 <>  and if s" -" out VEC:APPEND then
   t z  t STR:LEN z -  STR:SLICE out VEC:APPEND
   out VEC:BYTES JSON:PARSE ;

\ ceil when up is true, else floor: an integral number as it is, else the
\ digits before the point, one more in magnitude where that rounds away
\ from zero.
: ROUNDED ( ^engine JSON:value bool -- JSON:value ) {: g:^ v up:bool :}
   v JSON:INTEGRAL? if v exit then
   v JSON:TEXT$ {: t:str :}
   t STR:DATA c@ [char] - = {: neg:bool :}
   g t WHOLE-DIGITS {: ds:^ :}
   up bool>n neg bool>n <> if ds INCREMENT then
   ds VEC:COUNT 0= if [char] 0 ds VEC:PUSH c! then
   g neg ds INTEGER-TEXT ;

\ ---- strings --------------------------------------------------------------

: CODE-POINTS ( str -- n ) {: t:str :}
   0  t STR:LEN 0 ?do t STR:DATA i + c@ $C0 and $80 <> if 1+ then loop ;

\ The bytes' code points in reverse order.
: REVERSED ( str ^VEC:vector<u8> -- ) {: t:str out:^ :}
   t STR:LEN begin dup 0 > while
      dup {: e:n :}
      1- begin t over BYTE@ $C0 and $80 = while 1- repeat {: s:n :}
      t s e s - STR:SLICE out VEC:APPEND
      s
   repeat drop ;

\ The value's text without the white space between its tokens.
: COMPACT-BYTE ( bool bool n ^VEC:vector<u8> -- bool bool )
   {: quoted:bool escaped:bool b:n out:^ :}
   escaped if b out VEC:PUSH c! true false exit then
   quoted if
      b out VEC:PUSH c!
      b $5C = if true true exit then
      b $22 <> false exit
   then
   b WS? if false false exit then
   b out VEC:PUSH c!
   b $22 = false ;

: COMPACT ( ^engine JSON:value -- str ) {: g:^ v :}
   v JSON:TEXT$ {: t:str :}
   g NEW-TEXT {: out:^ :}
   false false
   t STR:LEN 0 ?do t STR:DATA i + c@ out COMPACT-BYTE loop
   drop drop
   out VEC:BYTES ;

\ ---- the functions --------------------------------------------------------

\ Whether the element is the value of the text, and false to stop then.
: HIT-STEP ( bool JSON:value str -- bool bool ) {: none:bool e want:str :}
   e JSON:TEXT$ want DIFFERS 0= {: hit:bool :}
   hit hit 0= ;

: CONTAINS ( ^engine JSON:value JSON:value -- JSON:value ) {: g:^ v x :}
   v JSON:ARRAY? if
      g  false v [: x JSON:TEXT$ HIT-STEP ;] JSON:EACH-WHILE  BOOL exit
   then
   x JSON:STRING? 0= if g false BOOL exit then
   g v DECODED  g x DECODED  STR:FIND-SUB MATCH option
      some OF drop true ENDOF
      none OF false ENDOF
   ;MATCH {: found:bool :}
   g found BOOL ;

: STARTS ( ^engine JSON:value JSON:value -- JSON:value ) {: g:^ v x :}
   g  g v DECODED g x DECODED STR:STARTS-WITH?  BOOL ;

: ENDS ( ^engine JSON:value JSON:value -- JSON:value ) {: g:^ v x :}
   g  g v DECODED g x DECODED STR:ENDS-WITH?  BOOL ;

: JOIN-STEP ( bool JSON:value str ^VEC:vector<u8> -- bool )
   {: first:bool v sep:str out:^ :}
   first 0= if sep out VEC:APPEND then
   v out JSON:APPEND-STRING
   false ;

: JOINED ( ^engine JSON:value JSON:value -- JSON:value ) {: g:^ glue vs :}
   g glue DECODED {: sep:str :}
   g NEW-TEXT {: out:^ :}
   true vs [: sep out JOIN-STEP ;] JSON:EACH drop
   g out VEC:BYTES STRING-VALUE ;

: KEYS-OF ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   g s" [" OPEN-OUT {: out:^ :}
   v [: drop out ADD ;] JSON:EACH-MEMBER
   out s" ]" CLOSED ;

: LENGTH-OF ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v JSON:STRING? if g  g v DECODED CODE-POINTS  INTEGER-VALUE exit then
   v JSON:ARRAY? if g v COUNT-ITEMS INTEGER-VALUE exit then
   g v COUNT-MEMBERS INTEGER-VALUE ;

\ Each member's name as written and its value, in order across the objects.
: MEMBERS-OF ( ^engine ^VEC:vector<JSON:value>
   -- ^VEC:vector<JSON:value> ^VEC:vector<JSON:value> ) {: g:^ os:^ :}
   g NEW-ITEMS {: names:^ :}
   g NEW-ITEMS {: vals:^ :}
   os VEC:COUNT 0 ?do
      os i VEC:AT @
      [: vals VEC:PUSH !  names VEC:PUSH ! ;] JSON:EACH-MEMBER
   loop
   names vals ;

\ Writes member i's name with its key's latest value, at the key's first
\ member: there the latest's own entry in last turns -1, which the key's
\ later members find.
: MERGE-MEMBER ( ^VEC:vector<JSON:value> ^VEC:vector<JSON:value>
   ^VEC:vector<n> ^VEC:vector<u8> n -- )
   {: names:^ vals:^ last:^ out:^ i:n :}
   last i VEC:AT @ {: w:n :}
   w 0< if exit then
   last w VEC:AT {: lw:^ :}
   lw @ 0< if exit then
   -1 lw !
   names i VEC:AT @ out ADD
   s" :" out VEC:APPEND
   vals w VEC:AT @ JSON:TEXT$ out VEC:APPEND ;

\ Each key in the order it first appears, with its last value. A value
\ repeats no name in one object (JSON:PARSE rejects it), so a later
\ object's member is the one that wins.
: MERGED ( ^engine ^VEC:vector<JSON:value> -- JSON:value ) {: g:^ os:^ :}
   g os MEMBERS-OF {: names:^ vals:^ :}
   g ENGINE-ARENA @  g names KEY-TEXTS  LATEST {: last:^ :}
   g s" {" OPEN-OUT {: out:^ :}
   names VEC:COUNT 0 ?do names vals last out i MERGE-MEMBER loop
   out s" }" CLOSED ;

: FIRST-SOME ( ^engine ^VEC:vector<JSON:value> -- JSON:value )
   {: g:^ vs:^ :}
   vs VEC:COUNT 0 ?do
      vs i VEC:AT @ {: v :}
      v JSON:NULL? 0= if v unloop exit then
   loop
   g NULL ;

: REVERSE-OF ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v JSON:STRING? if
      g NEW-TEXT {: out:^ :}
      g v DECODED out REVERSED
      g out VEC:BYTES STRING-VALUE exit
   then
   g v ELEMENTS {: vs:^ :}
   g s" [" OPEN-OUT {: out:^ :}
   vs VEC:COUNT 0 ?do vs VEC:COUNT 1- i - vs swap VEC:AT @ out ADD loop
   out s" ]" CLOSED ;

\ The greatest element when sign is 1, the least when -1; null for none.
: EXTREME ( ^engine JSON:value n -- JSON:value ) {: g:^ v sign:n :}
   g v ELEMENTS {: vs:^ :}
   vs VEC:COUNT 0= if g NULL exit then
   vs 0 VEC:AT @ JSON:NUMBER? {: num:bool :}
   vs  g vs KEY-TEXTS num sign BEST  VEC:AT @ ;

: SORT-OF ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   g v ELEMENTS {: vs:^ :}
   vs VEC:COUNT 0= if v exit then
   g vs  g vs KEY-TEXTS  vs 0 VEC:AT @ JSON:NUMBER?  SORTED ;

: TO-ARRAY ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v JSON:ARRAY? if v exit then
   g s" [" OPEN-OUT {: out:^ :}
   v out ADD
   out s" ]" CLOSED ;

\ A string's number when the string is one JSON number, nothing around it.
: TO-NUMBER ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v JSON:NUMBER? if v exit then
   v JSON:STRING? 0= if g NULL exit then
   g v DECODED {: t:str :}
   [: t JSON:PARSE ;] catch {: x code:n :}
   code 0= if
      x JSON:NUMBER?  x JSON:TEXT$ STR:LEN t STR:LEN =  and if x exit then
      g NULL exit
   then
   code JSON:INPUT-FAULT? if g NULL exit then
   code throw ;

: TO-STRING ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   v JSON:STRING? if v exit then
   g  g v COMPACT  STRING-VALUE ;

: TYPE-OF ( JSON:value -- JSON:value ) {: v :}
   v TYPE-BIT {: bit:n :}
   bit T-NUMBER = if s\" \"number\"" JSON:PARSE exit then
   bit T-STRING = if s\" \"string\"" JSON:PARSE exit then
   bit T-BOOLEAN = if s\" \"boolean\"" JSON:PARSE exit then
   bit T-ARRAY = if s\" \"array\"" JSON:PARSE exit then
   bit T-OBJECT = if s\" \"object\"" JSON:PARSE exit then
   s\" \"null\"" JSON:PARSE ;

: VALUES-OF ( ^engine JSON:value -- JSON:value ) {: g:^ v :}
   g s" [" OPEN-OUT {: out:^ :}
   v [: out ADD drop ;] JSON:EACH-MEMBER
   out s" ]" CLOSED ;

\ ---- the functions that take an expression --------------------------------

\ The element whose key is greatest when sign is 1, least when -1.
: EXTREME-BY ( ^engine ^visit n -- JSON:value ) {: g:^ j:^ sign:n :}
   j VISIT-ELEMENTS @ {: vs:^ :}
   vs VEC:COUNT 0= if g NULL exit then
   j VISIT-NODE @  j VISIT-KEYS @  KEY-TYPES {: num:bool :}
   vs  g j VISIT-KEYS @ KEY-TEXTS num sign BEST  VEC:AT @ ;

: SORT-BY ( ^engine ^visit -- JSON:value ) {: g:^ j:^ :}
   j VISIT-NODE @  j VISIT-KEYS @  KEY-TYPES {: num:bool :}
   g j VISIT-ELEMENTS @  g j VISIT-KEYS @ KEY-TEXTS  num SORTED ;

\ ---- the call -------------------------------------------------------------

: APPLY ( ^engine ^visit -- JSON:value ) {: g:^ j:^ :}
   j 0 ARG {: a :}
   j VISIT-NODE @ NODE-BUILTIN @ MATCH builtin
      abs OF a ABSOLUTE ENDOF
      avg OF g a AVERAGE ENDOF
      ceil OF g a true ROUNDED ENDOF
      contains OF g a j 1 ARG CONTAINS ENDOF
      ends-with OF g a j 1 ARG ENDS ENDOF
      floor OF g a false ROUNDED ENDOF
      join OF g a j 1 ARG JOINED ENDOF
      keys OF g a KEYS-OF ENDOF
      length OF g a LENGTH-OF ENDOF
      map OF g j VISIT-KEYS @ LIST ENDOF
      max OF g a 1 EXTREME ENDOF
      max-by OF g j 1 EXTREME-BY ENDOF
      merge OF g j VISIT-ITEMS @ MERGED ENDOF
      min OF g a -1 EXTREME ENDOF
      min-by OF g j -1 EXTREME-BY ENDOF
      not-null OF g j VISIT-ITEMS @ FIRST-SOME ENDOF
      reverse OF g a REVERSE-OF ENDOF
      sort OF g a SORT-OF ENDOF
      sort-by OF g j SORT-BY ENDOF
      starts-with OF g a j 1 ARG STARTS ENDOF
      sum OF g a SUMMED ENDOF
      to-array OF g a TO-ARRAY ENDOF
      to-number OF g a TO-NUMBER ENDOF
      to-string OF g a TO-STRING ENDOF
      type OF a TYPE-OF ENDOF
      values OF g a VALUES-OF ENDOF
   ;MATCH ;

\ Whether the function takes an expression, which runs over the elements
\ of its array argument.
: EXPRESSIVE? ( builtin -- bool )
   SIGNATURE {: count:n first:n second:n :}
   first T-EXPRESSION =  second T-EXPRESSION =  or ;

\ The node of the call's expression argument, the operand of its &.
: KEY-EXPRESSION ( ^visit -- ^node ) {: j:^ :}
   j VISIT-NODE @ NODE-FIRST @
   begin dup NODE-KIND @ KIND-EXPREF KIND-EQ 0= while NODE-NEXT @ repeat
   NODE-A @ ;

\ The array argument's index: the one argument that is not the expression.
: LIST-ARGUMENT ( builtin -- n ) 0 PARAMETER T-ARRAY = if 0 else 1 then ;

\ Runs the expression over the next element, or answers the result.
: NEXT-KEY ( ^engine ^visit -- ) {: g:^ j:^ :}
   j VISIT-IDX @ {: k:n :}
   k j VISIT-ELEMENTS @ VEC:COUNT < if
      1 j VISIT-IDX +!
      g j 2 j KEY-EXPRESSION j VISIT-ELEMENTS @ k VEC:AT @ DESCEND exit
   then
   g  g j APPLY  RETURN ;

\ With every argument in: the result, once each key is.
: CALLED ( ^engine ^visit -- ) {: g:^ j:^ :}
   j CHECK-ARGUMENTS
   j VISIT-NODE @ NODE-BUILTIN @ {: b :}
   b EXPRESSIVE? 0= if g  g j APPLY  RETURN exit then
   g  j b LIST-ARGUMENT ARG  ELEMENTS j VISIT-ELEMENTS !
   g NEW-ITEMS j VISIT-KEYS !
   0 j VISIT-IDX !
   g j NEXT-KEY ;

\ Whether the node, if any, is an expression reference.
: EXPREF? ( ^node -- bool ) {: nd:^ :}
   nd NULL-PTR = if false exit then
   nd NODE-KIND @ KIND-EXPREF KIND-EQ ;

\ Evaluates the next argument; an expression reference is not evaluated
\ and holds null's place.
: NEXT-ARGUMENT ( ^engine ^visit -- ) {: g:^ j:^ :}
   j VISIT-CHILD @ begin dup EXPREF? while
      g NULL j VISIT-ITEMS @ VEC:PUSH !  NODE-NEXT @
   repeat {: nd:^ :}
   nd j VISIT-CHILD !
   nd NULL-PTR = if g j CALLED exit then
   g j 1 nd j INPUT DESCEND ;

\ A call: step 0 starts its arguments, step 1 takes an argument's value,
\ step 2 a key the expression answered.
: FUNCTION-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ {: s:n :}
   s 0= if
      g NEW-ITEMS j VISIT-ITEMS !
      j VISIT-NODE @ NODE-FIRST @ j VISIT-CHILD !
      g j NEXT-ARGUMENT exit
   then
   s 1 = if
      g RESULT j VISIT-ITEMS @ VEC:PUSH !
      j VISIT-CHILD @ NODE-NEXT @ j VISIT-CHILD !
      g j NEXT-ARGUMENT exit
   then
   g RESULT j VISIT-KEYS @ VEC:PUSH !
   g j NEXT-KEY ;

;package
