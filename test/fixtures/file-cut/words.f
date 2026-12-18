\ words.f - the first file of test/file-cut-test.f: the words the test and
\ test/fixtures/file-cut/calls.f bind after this file's end.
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
ENUM shape VARIANT dot ;VARIANT VARIANT box FIELD wide n FIELD high n ;VARIANT ;ENUM
STRUCTURE spot DERIVE addr FIELD across n FIELD down n ;STRUCTURE
2 LAYOUT-BUFFER SPOTS spot
private
ENUM mark VARIANT blank ;VARIANT VARIANT pin FIELD place n ;VARIANT ;ENUM
STRUCTURE nook DERIVE addr FIELD across n FIELD down n ;STRUCTURE
2 LAYOUT-BUFFER NOOKS nook
;package
