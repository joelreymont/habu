\ table.f - binary search over sorted tables of Unicode entries. An entry is a
\ fixed number of cells whose first cell is its sort key; a range entry's
\ first two cells are an inclusive range, disjoint from every other entry's.
\
\ STORAGE CLASS. No state; any task may call.

require src/lib/sort.f

package UNICODE-TABLE

private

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

public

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
