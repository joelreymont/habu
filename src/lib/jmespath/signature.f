\ signature.f - JMESPath's built-in functions by name, and the types and
\ count of the arguments each takes, as the specification states them. A
\ file of package JMESPATH (src/lib/jmespath.f).

require src/lib/string.f
require src/lib/adt/option.f

package JMESPATH
private

\ In the order of their names.
ENUM builtin DERIVE eq DERIVE tag
   abs avg ceil contains ends-with floor join keys length map max max-by
   merge min min-by not-null reverse sort sort-by starts-with sum to-array
   to-number to-string type values
;ENUM

26 constant BUILTINS

: NAME$ ( builtin -- str )
   MATCH builtin
      abs OF s" abs" ENDOF  avg OF s" avg" ENDOF  ceil OF s" ceil" ENDOF
      contains OF s" contains" ENDOF  ends-with OF s" ends_with" ENDOF
      floor OF s" floor" ENDOF  join OF s" join" ENDOF
      keys OF s" keys" ENDOF  length OF s" length" ENDOF
      map OF s" map" ENDOF  max OF s" max" ENDOF
      max-by OF s" max_by" ENDOF  merge OF s" merge" ENDOF
      min OF s" min" ENDOF  min-by OF s" min_by" ENDOF
      not-null OF s" not_null" ENDOF  reverse OF s" reverse" ENDOF
      sort OF s" sort" ENDOF  sort-by OF s" sort_by" ENDOF
      starts-with OF s" starts_with" ENDOF  sum OF s" sum" ENDOF
      to-array OF s" to_array" ENDOF  to-number OF s" to_number" ENDOF
      to-string OF s" to_string" ENDOF  type OF s" type" ENDOF
      values OF s" values" ENDOF
   ;MATCH ;

: NAMED ( str -- option<builtin> ) {: name:str :}
   BUILTINS 0 ?do
      i BUILTIN-TAG> {: b :}
      b NAME$ name STR:= if b OPTION:SOME unloop exit then
   loop
   OPTION:NONE ;

\ The types an argument takes, one bit each; a set of them is their sum.
\ T-NUMBERS and T-STRINGS are arrays whose elements are all of that type.
1 constant T-NUMBER
2 constant T-STRING
4 constant T-BOOLEAN
8 constant T-ARRAY
16 constant T-OBJECT
32 constant T-NULL
64 constant T-EXPRESSION
128 constant T-NUMBERS
256 constant T-STRINGS
63 constant T-ANY
9 constant TYPE-BITS

\ The count of arguments, and the types of the first and the second; a
\ function VARIADIC? takes any more of its last argument's type.
: SIGNATURE ( builtin -- n n n )
   MATCH builtin
      abs OF 1 T-NUMBER 0 ENDOF
      avg OF 1 T-NUMBERS 0 ENDOF
      ceil OF 1 T-NUMBER 0 ENDOF
      contains OF 2 T-ARRAY T-STRING + T-ANY ENDOF
      ends-with OF 2 T-STRING T-STRING ENDOF
      floor OF 1 T-NUMBER 0 ENDOF
      join OF 2 T-STRING T-STRINGS ENDOF
      keys OF 1 T-OBJECT 0 ENDOF
      length OF 1 T-STRING T-ARRAY + T-OBJECT + 0 ENDOF
      map OF 2 T-EXPRESSION T-ARRAY ENDOF
      max OF 1 T-NUMBERS T-STRINGS + 0 ENDOF
      max-by OF 2 T-ARRAY T-EXPRESSION ENDOF
      merge OF 1 T-OBJECT 0 ENDOF
      min OF 1 T-NUMBERS T-STRINGS + 0 ENDOF
      min-by OF 2 T-ARRAY T-EXPRESSION ENDOF
      not-null OF 1 T-ANY 0 ENDOF
      reverse OF 1 T-STRING T-ARRAY + 0 ENDOF
      sort OF 1 T-NUMBERS T-STRINGS + 0 ENDOF
      sort-by OF 2 T-ARRAY T-EXPRESSION ENDOF
      starts-with OF 2 T-STRING T-STRING ENDOF
      sum OF 1 T-NUMBERS 0 ENDOF
      to-array OF 1 T-ANY 0 ENDOF
      to-number OF 1 T-ANY 0 ENDOF
      to-string OF 1 T-ANY 0 ENDOF
      type OF 1 T-ANY 0 ENDOF
      values OF 1 T-OBJECT 0 ENDOF
   ;MATCH ;

: VARIADIC? ( builtin -- bool ) {: b :}
   b BUILTIN-MERGE BUILTIN-EQ  b BUILTIN-NOT-NULL BUILTIN-EQ  or ;

: ARITY ( builtin -- n ) SIGNATURE drop drop ;

\ The types argument i, from 0, takes.
: PARAMETER ( builtin n -- n ) {: b i:n :}
   b SIGNATURE {: count:n first:n second:n :}
   i 0= if first exit then
   i 1 = count 2 = and if second exit then
   first ;

;package
