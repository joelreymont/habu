\ node.f - the tree JMESPATH:COMPILE builds and JMESPATH:SEARCH reads, the
\ package's error codes, and LATEST, which finds the member or pair of a
\ name that replaces the others. A file of package JMESPATH
\ (src/lib/jmespath.f).

require src/lib/error.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/adt/option.f
require src/lib/json/value.f
require src/lib/jmespath/signature.f

package JMESPATH
private

-10180 constant E-FIRST
-10189 constant E-LAST

public

\ One code per error kind the specification names, and E-LIMIT for SEARCH's
\ budget.
-10180 s" the expression is not JMESPath"
ERROR:CODE E-SYNTAX
-10181 s" a value of a type the expression does not take"
ERROR:CODE E-INVALID-TYPE
-10182 s" a value the expression does not take"
ERROR:CODE E-INVALID-VALUE
-10183 s" a function called with a number of arguments it does not take"
ERROR:CODE E-INVALID-ARITY
-10184 s" a call of a function JMESPath does not have"
ERROR:CODE E-UNKNOWN-FUNCTION
-10185 s" a search that would ask its scratch for more bytes than its budget"
ERROR:CODE E-LIMIT

private

\ lookup is a field. identity is `@`, and what a projection with nothing
\ after it applies. chain runs b on what a answers, null included: a
\ sub-expression, a pipe, and an index or slice after an expression.
\ projection, values and filter run b on each element of a list, the
\ values of an object, and the elements c holds for. multi-list and
\ multi-hash are the multi-select list and hash; pair is one element of a
\ multi-hash. either, both and negation are `||`, `&&` and `!`.
ENUM kind DERIVE eq
   identity lookup literal index slice chain projection values filter
   flatten either both negation compare multi-list multi-hash pair
   function expref
;ENUM

ENUM relation equal unequal less less-equal greater greater-equal ;ENUM

\ a, b: the operands; c: a filter's condition. first: the first element
\ of a multi-list, multi-hash or function call, each linked by next. name:
\ a field's or a function's name, a pair's key, decoded. value: a
\ literal's value, a pair's key as a JSON string. hidden: a pair after
\ the first of its key. latest: on a key's first pair, the place among
\ the hash's pairs, from 0, of the key's last, whose result the key
\ takes. step: a slice's, 1 when none is given. builtin: the function a
\ call names, once COMPILE has found it. offset: the byte offset in the
\ text of a call's function name or of a comparison's operator.
STRUCTURE node DERIVE addr
   FIELD kind kind
   FIELD a ^node
   FIELD b ^node
   FIELD c ^node
   FIELD first ^node
   FIELD next ^node
   FIELD name str
   FIELD value JSON:value
   FIELD relation relation
   FIELD index n
   FIELD start option<n>
   FIELD stop option<n>
   FIELD step n
   FIELD hidden bool
   FIELD latest n
   FIELD builtin builtin
   FIELD offset n
;STRUCTURE

ARENA NODES node

\ ---- repeated keys ---------------------------------------------------------

\ The indexes 0 to len - 1, from the allocator.
: INDEXES ( ^ALLOC:allocator n -- ^VEC:vector<n> ) {: al:^ len:n :}
   al len [type] n VEC:NEW {: v:^ :}
   len 0 ?do i v i VEC:AT ! loop
   v ;

: KEY< ( n n ^VEC:vector<str> -- bool ) {: i:n k:n keys:^ :}
   keys i VEC:AT @  keys k VEC:AT @  STR:< ;

\ The last index of key k's run, given w, the last of the run after k in
\ the sorted order, or -1 when k is the sort's last.
: RUN-LAST ( n n ^VEC:vector<str> -- n ) {: k:n w:n keys:^ :}
   w 0< if k exit then
   keys k VEC:AT @  keys w VEC:AT @  STR:= if w exit then
   k ;

\ For each key, the index of the last key equal to it: a later member or
\ pair replaces an earlier one of its name. The indexes are sorted stable
\ by key, so each run of equal keys keeps their order and ends in the
\ last; the walk goes from the end, meeting each run's last first.
: LATEST ( ^ALLOC:allocator ^VEC:vector<str> -- ^VEC:vector<n> )
   {: al:^ keys:^ :}
   keys VEC:COUNT {: len:n :}
   al len INDEXES {: order:^ :}
   al len INDEXES {: last:^ :}
   len 0= if last exit then
   order 0 VEC:AT len [: keys KEY< ;] SORT:STABLE-SORT!
   len 1-  -1
   begin over 0 >= while
      {: idx:n w:n :}
      order idx VEC:AT @ {: k:n :}
      k w keys RUN-LAST {: win:n :}
      win last k VEC:AT !
      idx 1-  win
   repeat drop drop
   last ;

public

STRUCTURE expr OPAQUE
   FIELD root ^node
;STRUCTURE

;package
