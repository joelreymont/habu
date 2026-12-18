\ words.f - the first file of test/file-cut-test.f: the words the test binds
\ after this file's end.
package FILECUT-INNER
: TRIPLE ( n -- n ) 3 * ;
;package

package FILECUT
public
STRUCTURE pair FIELD left n FIELD right n ;STRUCTURE
: TWICE ( n -- n ) 2 * ;
: APPLY ( n [ n -- n ] -- n ) execute ;
EXPORT FILECUT-INNER:TRIPLE
defer HOOK ( n -- n )
: BIND ( -- ) [: 1 + ;] is HOOK ;
BIND
7 constant SEVEN
variable TALLY
: CELL-OF ( n -- ) create , does> ( -- n ) @ ;
9 CELL-OF NINE
;package
