\ kappa.f - LCF-KAPPA's type in stack effects and a locals group.

package LCF-KAPPA
public
ENUM lcf-kind lcf-one lcf-two ;ENUM
;package

: LCF-PICK ( nullable<LCF-KAPPA:lcf-kind> -- n ) drop 0 ;
: LCF-HOLD ( n -- )
   {: k:LCF-KAPPA:lcf-kind :} ;
