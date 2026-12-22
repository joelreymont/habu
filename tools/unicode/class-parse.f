\ class-parse.f - checked parser for pinned Unicode character-class inputs.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/error.f

package UNICODE-CLASS-TOOL

public

-7800 s" a pinned Unicode data file has a row this parser does not read" ERROR:FAULT E-SYNTAX
-7801 s" a Unicode data range is reversed, outside the scalars, in the surrogates, out of order or overlapping another, or a table index is out of range"
   ERROR:FAULT E-RANGE
-7805 s" a Unicode data file cannot be read or its SHA-256 is not the pinned one: restore the pinned file" ERROR:FAULT E-DIGEST

private

$10FFFF constant SCALAR-MAX
$D800 constant SURROGATE-FIRST
$DFFF constant SURROGATE-LAST
10 constant LINE-FEED
59 constant SEMICOLON
35 constant HASH
46 constant DOT
1 constant CLASS-LETTER
2 constant CLASS-NUMBER
3 constant CLASS-LETTER-NUMBER
4 constant CLASS-UPPERCASE
5 constant CLASS-MARK
6 constant CLASS-MATH-SYMBOL
7 constant CLASS-OTHER-SYMBOL
8 constant CLASS-HIDDEN
9 constant CLASS-DIGIT
10 constant CLASS-PUNCTUATION
\ Sc and Sk; Sm and So have their own classes.
11 constant CLASS-SYMBOL
111 constant OPEN-TYPE
99 constant CLOSE-TYPE

\ Each table holds entry k's two cells at 2k and 2k+1: a range's first and
\ last scalar, or a bracket and its pair.
DYNAMIC-BUFFER LETTER-RANGES n
DYNAMIC-BUFFER NUMBER-RANGES n
DYNAMIC-BUFFER DIGIT-RANGES n
DYNAMIC-BUFFER SPACE-RANGES n
DYNAMIC-BUFFER NL-RANGES n
DYNAMIC-BUFFER OTHER-RANGES n
DYNAMIC-BUFFER UPPER-RANGES n
DYNAMIC-BUFFER OTHER-UPPER-RANGES n
DYNAMIC-BUFFER MARK-RANGES n
DYNAMIC-BUFFER MATH-RANGES n
DYNAMIC-BUFFER SO-RANGES n
DYNAMIC-BUFFER PUNCT-RANGES n
DYNAMIC-BUFFER SYMBOL-RANGES n
DYNAMIC-BUFFER HIDDEN-RANGES n
DYNAMIC-BUFFER IGNORABLE-RANGES n
DYNAMIC-BUFFER OPEN-PAIRS n
DYNAMIC-BUFFER CLOSE-PAIRS n
variable LETTER-N
variable NUMBER-N
variable DIGIT-N
variable SPACE-N
variable NL-N
variable OTHER-N
variable UPPER-N
variable OTHER-UPPER-N
variable MARK-N
variable MATH-N
variable SO-N
variable PUNCT-N
variable SYMBOL-N
variable HIDDEN-N
variable IGNORABLE-N
variable OPEN-N
variable CLOSE-N

variable SOURCE-PREV
variable PENDING
variable PENDING-LO
variable PENDING-CLASS
TYPED-VARIABLE PENDING-NAME-A ^u8
variable PENDING-NAME-U

: FALSE-VALUE ( -- bool )   0 0= 0= ;
: TRUE-VALUE ( -- bool )    0 0= ;

: HEX-DIGIT ( n -- n bool ) {: c:n :}
   c 48 >= c 57 <= and if c 48 - TRUE-VALUE exit then
   c 65 >= c 70 <= and if c 55 - TRUE-VALUE exit then
   c 97 >= c 102 <= and if c 87 - TRUE-VALUE exit then
   0 FALSE-VALUE ;

: HEX-FOLD ( str n n -- n ) {: s:str pos:n acc:n :}
   pos s STR:LEN >= if acc exit then
   s STR:DATA pos + c@ HEX-DIGIT 0= if drop E-SYNTAX throw then {: digit:n :}
   s pos 1+ acc 16 * digit + recurse ;

: BYTE-INDEX ( str n -- n ) {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

public

: PARSE-HEX ( str -- n ) {: s:str :}
   s STR:LEN 0= s STR:LEN 6 > or if E-SYNTAX throw then
   s 0 0 HEX-FOLD ;

: SCALAR-RANGE ( n n -- ) {: lo:n hi:n :}
   lo 0 < hi lo < or hi SCALAR-MAX > or if E-RANGE throw then
   lo SURROGATE-LAST <= hi SURROGATE-FIRST >= and if E-RANGE throw then ;

\ The `;`-separated field that starts at a cursor, and the next cursor.
: NEXT-FIELD ( str n -- str n ) {: s:str start:n :}
   s SEMICOLON start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
   valid 0= next s STR:LEN > or if E-SYNTAX throw then
   f next ;

private

: CATEGORY-SECOND? ( n str -- bool ) {: c:n allowed:str :}
   allowed c BYTE-INDEX allowed STR:LEN < ;

: SYMBOL-CLASS ( n -- n ) {: c:n :}
   c s" mcko" CATEGORY-SECOND? 0= if E-SYNTAX throw then
   c 109 = if CLASS-MATH-SYMBOL exit then
   c 111 = if CLASS-OTHER-SYMBOL exit then
   CLASS-SYMBOL ;

: OTHER-CLASS ( n -- n ) {: c:n :}
   c s" cfson" CATEGORY-SECOND? 0= if E-SYNTAX throw then
   c 99 = c 102 = or if CLASS-HIDDEN exit then
   0 ;

: SEPARATOR-CLASS ( n -- n ) {: c:n :}
   c s" slp" CATEGORY-SECOND? 0= if E-SYNTAX throw then
   c 108 = c 112 = or if CLASS-HIDDEN exit then
   0 ;

: CATEGORY ( str -- n ) {: s:str :}
   s STR:LEN 2 <> if E-SYNTAX throw then
   s STR:DATA c@ 76 = if
      s STR:DATA 1+ c@ s" ultmo" CATEGORY-SECOND? 0= if E-SYNTAX throw then
      s STR:DATA 1+ c@ 117 = if CLASS-UPPERCASE else CLASS-LETTER then exit
   then
   s STR:DATA c@ 78 = if
      s STR:DATA 1+ c@ s" dlo" CATEGORY-SECOND? 0= if E-SYNTAX throw then
      s STR:DATA 1+ c@ 108 = if CLASS-LETTER-NUMBER exit then
      s STR:DATA 1+ c@ 100 = if CLASS-DIGIT exit then
      CLASS-NUMBER exit
   then
   s STR:DATA c@ 77 = if s STR:DATA 1+ c@ s" nce" CATEGORY-SECOND? 0= if E-SYNTAX throw then CLASS-MARK exit then
   s STR:DATA c@ 80 = if s STR:DATA 1+ c@ s" cdseifo" CATEGORY-SECOND? 0= if E-SYNTAX throw then CLASS-PUNCTUATION exit then
   s STR:DATA c@ 83 = if s STR:DATA 1+ c@ SYMBOL-CLASS exit then
   s STR:DATA c@ 90 = if s STR:DATA 1+ c@ SEPARATOR-CLASS exit then
   s STR:DATA c@ 67 = if s STR:DATA 1+ c@ OTHER-CLASS exit then
   E-SYNTAX throw ;

: FIRST-NAME? ( str -- bool )
   s" , First>" STR:ENDS-WITH? ;

: LAST-NAME? ( str -- bool )
   s" , Last>" STR:ENDS-WITH? ;

: SAME-RANGE-NAME? ( str -- bool ) {: s:str :}
   s STR:LEN 7 < PENDING-NAME-U @ 8 < or if FALSE-VALUE exit then
   s STR:DATA s STR:LEN 7 - >str
   PENDING-NAME-A @ PENDING-NAME-U @ 8 - >str STR:= ;

: RANGE-APPEND ( n n [ n -- ^n ] [ n -- ] ^n -- )
   {: lo:n hi:n at grow countp:^ :}
   lo hi SCALAR-RANGE
   countp @ {: count:n :}
   count 0 > if
      count 2 * 1- at execute @ {: prev-hi:n :}
      lo prev-hi <= if E-RANGE throw then
      prev-hi SCALAR-MAX < lo prev-hi 1+ = and if
         hi count 2 * 1- at execute !
         exit
      then
   then
   count 1+ 2 * grow execute
   lo count 2 * at execute !
   hi count 2 * 1+ at execute !
   count 1+ countp ! ;

: CLASS+ ( n n n -- ) {: lo:n hi:n class:n :}
   class CLASS-UPPERCASE = if
      lo hi [: UPPER-RANGES ;] [: UPPER-RANGES-RESERVE ;] UPPER-N RANGE-APPEND
   then
   class CLASS-LETTER = class CLASS-UPPERCASE = or if
      lo hi [: LETTER-RANGES ;] [: LETTER-RANGES-RESERVE ;] LETTER-N RANGE-APPEND
      exit
   then
   class CLASS-MARK = if
      lo hi [: MARK-RANGES ;] [: MARK-RANGES-RESERVE ;] MARK-N RANGE-APPEND
      exit
   then
   class CLASS-PUNCTUATION = if
      lo hi [: PUNCT-RANGES ;] [: PUNCT-RANGES-RESERVE ;] PUNCT-N RANGE-APPEND
      exit
   then
   class CLASS-MATH-SYMBOL = if
      lo hi [: MATH-RANGES ;] [: MATH-RANGES-RESERVE ;] MATH-N RANGE-APPEND
   then
   class CLASS-OTHER-SYMBOL = if
      lo hi [: SO-RANGES ;] [: SO-RANGES-RESERVE ;] SO-N RANGE-APPEND
   then
   class CLASS-SYMBOL = class CLASS-MATH-SYMBOL = or
   class CLASS-OTHER-SYMBOL = or if
      lo hi [: SYMBOL-RANGES ;] [: SYMBOL-RANGES-RESERVE ;] SYMBOL-N RANGE-APPEND
      exit
   then
   class CLASS-HIDDEN = if
      lo hi [: HIDDEN-RANGES ;] [: HIDDEN-RANGES-RESERVE ;] HIDDEN-N RANGE-APPEND
      exit
   then
   class CLASS-LETTER-NUMBER = if
      lo hi [: NL-RANGES ;] [: NL-RANGES-RESERVE ;] NL-N RANGE-APPEND
   then
   class CLASS-DIGIT = if
      lo hi [: DIGIT-RANGES ;] [: DIGIT-RANGES-RESERVE ;] DIGIT-N RANGE-APPEND
   then
   class CLASS-NUMBER = class CLASS-LETTER-NUMBER = or class CLASS-DIGIT = or if
      lo hi [: NUMBER-RANGES ;] [: NUMBER-RANGES-RESERVE ;] NUMBER-N RANGE-APPEND
   then ;

: SOURCE-ORDER ( n -- ) {: cp:n :}
   cp 0 < cp SCALAR-MAX > or if E-RANGE throw then
   cp SOURCE-PREV @ <= if E-RANGE throw then ;

: OPEN-RANGE ( n str n -- ) {: cp:n name:str class:n :}
   cp SOURCE-ORDER
   cp SOURCE-PREV !
   TRUE-VALUE PENDING !
   cp PENDING-LO !
   class PENDING-CLASS !
   name STR:DATA PENDING-NAME-A !
   name STR:LEN PENDING-NAME-U ! ;

: CLOSE-RANGE ( n str n -- ) {: cp:n name:str class:n :}
   PENDING @ 0= if E-SYNTAX throw then
   cp SOURCE-ORDER
   name SAME-RANGE-NAME? 0= if E-SYNTAX throw then
   class PENDING-CLASS @ <> if E-SYNTAX throw then
   PENDING-LO @ cp class CLASS+
   cp SOURCE-PREV !
   FALSE-VALUE PENDING ! ;

: UNICODE-ROW ( str -- ) {: line:str :}
   line STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row SEMICOLON STR:COUNT-CHAR 14 <> if E-SYNTAX throw then
   row 0 NEXT-FIELD {: code:str next1:n :}
   row next1 NEXT-FIELD {: name:str next2:n :}
   row next2 NEXT-FIELD {: cat:str next3:n :}
   next3 drop
   code STR:TRIM PARSE-HEX {: cp:n :}
   cat STR:TRIM CATEGORY {: class:n :}
   PENDING @ if
      name LAST-NAME? 0= if E-SYNTAX throw then
      cp name class CLOSE-RANGE
      exit
   then
   name LAST-NAME? if E-SYNTAX throw then
   name FIRST-NAME? if
      cp name class OPEN-RANGE
      exit
   then
   cp SOURCE-ORDER
   cp SOURCE-PREV !
   cp cp class CLASS+ ;

: SCAN-UNICODE ( str -- ) {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if E-SYNTAX throw then
      line UNICODE-ROW
      next
   repeat drop
   PENDING @ if E-SYNTAX throw then ;

: RANGE-PART ( str -- n n ) {: s:str :}
   s DOT BYTE-INDEX {: pos:n :}
   pos s STR:LEN = if s STR:TRIM PARSE-HEX dup exit then
   pos 0= pos 1+ s STR:LEN >= or if E-SYNTAX throw then
   s STR:DATA pos + 1+ c@ DOT <> if E-SYNTAX throw then
   s STR:DATA pos >str STR:TRIM PARSE-HEX
   s STR:DATA pos 2 + + s STR:LEN pos 2 + - >str STR:TRIM PARSE-HEX ;

: RANGE-ROW ( str [ n n str -- ] -- )
   {: line:str q :}
   line HASH BYTE-INDEX {: comment:n :}
   line STR:DATA comment >str STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row 0 NEXT-FIELD {: range:str next:n :}
   range STR:TRIM RANGE-PART
   row STR:DATA next + row STR:LEN next - >str STR:TRIM q execute ;

public

\ Calls q with the first and last scalar and the trimmed value of each
\ `XXXX ; Value` or `XXXX..YYYY ; Value` row of a UCD file, skipping blank
\ and comment text.
: RANGE-ROWS ( str [ n n str -- ] -- ) {: s:str q :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if E-SYNTAX throw then
      line q RANGE-ROW
      next
   repeat drop ;

private

: SPACE-PROPERTY? ( str -- bool )
   STR:TRIM s" White_Space" STR:= ;

: PROP+ ( n n str -- ) {: lo:n hi:n prop:str :}
   prop s" Other_Uppercase" STR:= if
      lo hi [: OTHER-UPPER-RANGES ;] [: OTHER-UPPER-RANGES-RESERVE ;] OTHER-UPPER-N RANGE-APPEND exit
   then
   prop s" Other_Alphabetic" STR:= if
      lo hi [: OTHER-RANGES ;] [: OTHER-RANGES-RESERVE ;] OTHER-N RANGE-APPEND exit
   then
   prop SPACE-PROPERTY? 0= if lo hi SCALAR-RANGE exit then
   lo hi [: SPACE-RANGES ;] [: SPACE-RANGES-RESERVE ;] SPACE-N RANGE-APPEND ;

: SCAN-PROPS ( str -- )
   [: PROP+ ;] RANGE-ROWS ;

: DERIVED+ ( n n str -- ) {: lo:n hi:n prop:str :}
   prop s" Default_Ignorable_Code_Point" STR:= 0= if lo hi SCALAR-RANGE exit then
   lo hi [: IGNORABLE-RANGES ;] [: IGNORABLE-RANGES-RESERVE ;] IGNORABLE-N RANGE-APPEND ;

\ A table of scalar and paired-bracket cells, kept strictly ascending by scalar.
: PAIR-APPEND ( n n [ n -- ^n ] [ n -- ] ^n -- )
   {: cp:n pair:n at grow countp:^ :}
   cp cp SCALAR-RANGE
   pair pair SCALAR-RANGE
   countp @ {: count:n :}
   count 0 > if
      count 1- 2 * at execute @ cp >= if E-RANGE throw then
   then
   count 1+ 2 * grow execute
   cp count 2 * at execute !
   pair count 2 * 1+ at execute !
   count 1+ countp ! ;

\ The pinned file lists only Open and Close rows; a None row is rejected.
: BRACKET+ ( n n n -- ) {: cp:n pair:n type:n :}
   type OPEN-TYPE = if
      cp pair [: OPEN-PAIRS ;] [: OPEN-PAIRS-RESERVE ;] OPEN-N PAIR-APPEND exit
   then
   type CLOSE-TYPE = if
      cp pair [: CLOSE-PAIRS ;] [: CLOSE-PAIRS-RESERVE ;] CLOSE-N PAIR-APPEND exit
   then
   E-SYNTAX throw ;

: BRACKET-ROW ( str -- ) {: line:str :}
   line HASH BYTE-INDEX {: comment:n :}
   line STR:DATA comment >str STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row 0 NEXT-FIELD {: code:str next1:n :}
   row next1 NEXT-FIELD {: pair:str next2:n :}
   row STR:DATA next2 + row STR:LEN next2 - >str STR:TRIM {: t:str :}
   t STR:LEN 1 <> if E-SYNTAX throw then
   code STR:TRIM PARSE-HEX pair STR:TRIM PARSE-HEX
   t STR:DATA c@ BRACKET+ ;

: SCAN-BRACKETS ( str -- ) {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if E-SYNTAX throw then
      line BRACKET-ROW
      next
   repeat drop ;

: VALID-INDEX ( n n -- n ) {: idx:n count:n :}
   idx 0 < idx count >= or if E-RANGE throw then
   idx ;

: RANGE@ ( n [ n -- ^n ] n -- n n ) {: idx:n at count:n :}
   idx count VALID-INDEX 2 * {: k:n :}
   k at execute @ k 1+ at execute @ ;

public

: RESET ( -- )
   0 LETTER-N !
   0 NUMBER-N !
   0 DIGIT-N !
   0 SPACE-N ! 0 NL-N ! 0 OTHER-N ! 0 UPPER-N ! 0 OTHER-UPPER-N ! 0 MARK-N !
   0 MATH-N ! 0 SO-N ! 0 PUNCT-N ! 0 SYMBOL-N ! 0 HIDDEN-N ! 0 IGNORABLE-N !
   0 OPEN-N ! 0 CLOSE-N ! ;

: PARSE-UNICODE ( str -- )
   0 LETTER-N ! 0 NUMBER-N ! 0 DIGIT-N ! 0 NL-N ! 0 UPPER-N ! 0 MARK-N !
   0 MATH-N ! 0 SO-N ! 0 PUNCT-N ! 0 SYMBOL-N ! 0 HIDDEN-N !
   -1 SOURCE-PREV ! FALSE-VALUE PENDING !
   SCAN-UNICODE ;

: PARSE-PROPERTIES ( str -- )
   0 SPACE-N ! 0 OTHER-N ! 0 OTHER-UPPER-N !
   SCAN-PROPS ;

\ The Default_Ignorable_Code_Point rows of DerivedCoreProperties.txt.
: PARSE-DERIVED ( str -- )
   0 IGNORABLE-N !
   [: DERIVED+ ;] RANGE-ROWS ;

: PARSE-BRACKETS ( str -- )
   0 OPEN-N ! 0 CLOSE-N !
   SCAN-BRACKETS ;

: LETTER-COUNT ( -- n )   LETTER-N @ ;
: NUMBER-COUNT ( -- n )   NUMBER-N @ ;
: DIGIT-COUNT ( -- n )    DIGIT-N @ ;
: SPACE-COUNT ( -- n )    SPACE-N @ ;
: LETTER-NUMBER-COUNT ( -- n ) NL-N @ ;
: OTHER-ALPHABETIC-COUNT ( -- n ) OTHER-N @ ;

: LETTER-RANGE@ ( n -- n n )
   [: LETTER-RANGES ;] LETTER-N @ RANGE@ ;

: NUMBER-RANGE@ ( n -- n n )
   [: NUMBER-RANGES ;] NUMBER-N @ RANGE@ ;

: DIGIT-RANGE@ ( n -- n n )
   [: DIGIT-RANGES ;] DIGIT-N @ RANGE@ ;

: SPACE-RANGE@ ( n -- n n )
   [: SPACE-RANGES ;] SPACE-N @ RANGE@ ;

: LETTER-NUMBER-RANGE@ ( n -- n n )
   [: NL-RANGES ;] NL-N @ RANGE@ ;

: OTHER-ALPHABETIC-RANGE@ ( n -- n n )
   [: OTHER-RANGES ;] OTHER-N @ RANGE@ ;


: UPPERCASE-LETTER-COUNT ( -- n ) UPPER-N @ ;
: OTHER-UPPERCASE-COUNT ( -- n ) OTHER-UPPER-N @ ;


: UPPERCASE-LETTER-RANGE@ ( n -- n n )
   [: UPPER-RANGES ;] UPPER-N @ RANGE@ ;


: OTHER-UPPERCASE-RANGE@ ( n -- n n )
   [: OTHER-UPPER-RANGES ;] OTHER-UPPER-N @ RANGE@ ;

: MARK-COUNT ( -- n ) MARK-N @ ;

: MARK-RANGE@ ( n -- n n )
   [: MARK-RANGES ;] MARK-N @ RANGE@ ;

: MATH-SYMBOL-COUNT ( -- n ) MATH-N @ ;

: MATH-SYMBOL-RANGE@ ( n -- n n )
   [: MATH-RANGES ;] MATH-N @ RANGE@ ;

: OTHER-SYMBOL-COUNT ( -- n ) SO-N @ ;

: OTHER-SYMBOL-RANGE@ ( n -- n n )
   [: SO-RANGES ;] SO-N @ RANGE@ ;

: PUNCTUATION-COUNT ( -- n ) PUNCT-N @ ;

: PUNCTUATION-RANGE@ ( n -- n n )
   [: PUNCT-RANGES ;] PUNCT-N @ RANGE@ ;

: SYMBOL-COUNT ( -- n ) SYMBOL-N @ ;

: SYMBOL-RANGE@ ( n -- n n )
   [: SYMBOL-RANGES ;] SYMBOL-N @ RANGE@ ;

: HIDDEN-COUNT ( -- n ) HIDDEN-N @ ;

: HIDDEN-RANGE@ ( n -- n n )
   [: HIDDEN-RANGES ;] HIDDEN-N @ RANGE@ ;

: IGNORABLE-COUNT ( -- n ) IGNORABLE-N @ ;

: IGNORABLE-RANGE@ ( n -- n n )
   [: IGNORABLE-RANGES ;] IGNORABLE-N @ RANGE@ ;

: OPEN-BRACKET-COUNT ( -- n ) OPEN-N @ ;
: CLOSE-BRACKET-COUNT ( -- n ) CLOSE-N @ ;

\ An opening bracket and its closing pair.
: OPEN-BRACKET-PAIR@ ( n -- n n )
   [: OPEN-PAIRS ;] OPEN-N @ RANGE@ ;

\ A closing bracket and its opening pair.
: CLOSE-BRACKET-PAIR@ ( n -- n n )
   [: CLOSE-PAIRS ;] CLOSE-N @ RANGE@ ;

;package
