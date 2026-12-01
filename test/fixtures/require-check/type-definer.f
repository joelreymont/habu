\ type-definer.f - a definer that reads a type's spelling from the source and
\ names it by EFFECT:NAMED.
package RQC-TYPE-DEF
private
: MAKE ( str EFFECT:type -- ) {: t :}
   EFFECT:EMPTY t EFFECT:IN  t EFFECT:OUT  define-word
   postpone ; ;
public
\ ID NAME TYPE defines NAME ( TYPE -- TYPE ).
: ID ( -- ) parse-name parse-name EFFECT:NAMED MAKE ;
;package
