\ gen-using.f - a using of the package a generates: definer's text makes.
package RQC-GEN-USING
public
: DEF ( -- ) parse-name {: nm:str :} s" package RQC-GEN-USED public : QW ( -- n ) 1 ; ;package" evaluate-closed nm EFFECT:EMPTY define-word postpone ; ;
generates: DEF ( -- )
;package
RQC-GEN-USING:DEF RQC-GEN-USING-FOO
using RQC-GEN-USED
QW drop
;using
