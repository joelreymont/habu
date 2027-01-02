\ check/nav.f - NAV owns the cell address of one entry in a checker table.
\ An index scaled by the wrong width would name another entry.

package CHECK
private
package NAV

public
: NAV-CELL ( ^^n n n -- ^n )
   {: pv:^ i:n width:n :}
   pv @ i width * cells + ;
private

;package
;package
