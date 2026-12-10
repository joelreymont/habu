\ gamma.f - uses of LCF-ALPHA's word, and a comment and a string that are none.

package LCF-GAMMA
using LCF-ALPHA
: LCF-NEAR ( -- ) 2 LCF-SHOW ;
;using
: LCF-FAR ( -- ) 3 LCF-ALPHA:LCF-SHOW ;
\ LCF-SHOW in a comment is no use.
: LCF-QUOTED ( -- ) s" LCF-SHOW" type ;
;package
