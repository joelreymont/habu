\ table.f - binary search over sorted tables of Unicode entries. An entry is a
\ fixed number of cells whose first cell is its sort key; a range entry's
\ first two cells are an inclusive range, disjoint from every other entry's.
\ A generated table's file loads its cells with ENTRIES and its bytes with
\ BYTES.
\
\ STORAGE CLASS. No state; any task may call.

require src/lib/error.f
require src/lib/sort.f
require src/lib/string.f

package UNICODE-TABLE

public

-9190 constant E-UT-FIRST
-9199 constant E-UT-LAST
-9190 s" a table entry is not a decimal number that fits where it is stored: regenerate the table with its tools/unicode generator"
   ERROR:CODE E-ENTRY

private

$7FFFFFFFFFFFFFFF constant CELL-MAX

: ENTRY ( ^n n n -- ^n )
   {: table:^ idx:n width:n :}
   table idx width * cells + ;

\ The last entry whose first cell is at most cp, and whether there is one.
: AT-MOST ( n ^n n n -- ^n bool )
   {: cp:n table:^ count:n width:n :}
   0 count [: table swap width ENTRY @ cp <= ;] SORT:PARTITION-POINT
   {: at:n :}
   at 0= if table false exit then
   table at 1- width ENTRY true ;

\ acc with the decimal digit c appended, refusing a non-digit or a value
\ past max.
: DIGIT+ ( n n n -- n )
   {: acc:n c:n max:n :}
   c STR:DIGIT? 0= if E-ENTRY throw then
   c STR:DIGIT-VALUE {: d:n :}
   acc max d - 10 / > if E-ENTRY throw then
   acc 10 * d + ;

\ The value of a token of decimal digits, at most max.
: >SCALAR ( str n -- n )
   {: s:str max:n :}
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ max DIGIT+
   loop ;

\ Whether a token is neither the source's end nor end.
: MORE? ( str str -- bool )
   {: s:str end:str :}
   s STR:LEN 0<> s end STR:= 0= and ;

\ Stores each token before end, a decimal number of at most max, with
\ store from at, and answers what the last store answered. It reads raw
\ tokens: a load checks and interprets each top-level token, which costs
\ far more per entry.
: TOKENS ( ^a [ ^a n -- ^a ] str n -- ^a )
   {: store end:str max:n :}
   begin parse-name dup end MORE? while
      max >SCALAR store execute
   repeat drop ;

public

\ Stores each number before `;ENTRIES` in the next cell from at, and
\ answers the cell after the last.
: ENTRIES ( ^n -- ^n )
   [: ( ^n n -- ^n ) over ! cell+ ;] s" ;ENTRIES" CELL-MAX TOKENS ;
parses-through: ENTRIES 0 ( ;ENTRIES )

\ Stores each number before `;BYTES` in the next byte from at, and
\ answers the byte after the last.
: BYTES ( ^u8 -- ^u8 )
   [: ( ^u8 n -- ^u8 ) >U8 over c! 1+ ;] s" ;BYTES" 255 TOKENS ;
parses-through: BYTES 0 ( ;BYTES )

\ The entry of width cells whose range holds cp, and true; else any
\ address and false.
: RANGE-ENTRY ( n ^n n n -- ^n bool )
   {: cp:n table:^ count:n width:n :}
   cp table count width AT-MOST 0= if false exit then
   dup cell+ @ cp >= ;

\ Whether a two-cell range holds cp.
: IN-RANGES? ( n ^n n -- bool )
   2 RANGE-ENTRY nip ;

\ The second cell of the two-cell entry whose first cell is cp, and
\ true; else 0 and false.
: PAIR ( n ^n n -- n bool )
   {: cp:n pairs:^ count:n :}
   cp pairs count 2 AT-MOST 0= if drop 0 false exit then
   {: pair:^ :}
   pair @ cp <> if 0 false exit then
   pair cell+ @ true ;

;package
