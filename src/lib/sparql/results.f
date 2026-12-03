\ Reads SPARQL 1.1 Query Results JSON.

require src/lib/json/value.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/adt/option.f

package SPARQL
public

\ The value of the binding's variable, decoded into the arena; empty when
\ the binding leaves the variable unbound.
: VALUE$ ( JSON:value str ^ARENA:arena -- str )
   {: b name:str a:^ :}
   b name JSON:FIND MATCH option
      none OF s" " ENDOF
      some OF
         s" value" JSON:GET
         a ARENA:ALLOCATOR VEC:NEW-BYTES {: v t:^ :}
         v t JSON:APPEND-STRING t VEC:BYTES
      ENDOF
   ;MATCH ;

;package
