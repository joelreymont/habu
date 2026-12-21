\ module.f - a module as src/lib/word-docs-test.f reads it from disk: a header,
\ its requires, a public section that re-exports a word, a private section and
\ a public word with its comment and effect.

require src/lib/string.f

package WDT-MODULE

public

EXPORT STR:TRIM

private

$80 constant WDT-LIMIT

: WDT-STEP ( n -- n ) 1+ ;

public

\ Whether two spans hold the same bytes.
: WDT-SAME= ( str str -- bool )
   {: left:str right:str :}
   left right STR:= ;

;package
