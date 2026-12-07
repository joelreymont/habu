\ A definition declared to leave nothing that leaves a quotation of 5000 values:
\ its rejection says every value.
s" LONG-QUOT-ARMED" type cr
: MAKE-LONG-QUOT ( -- )
   s" LONG-QUOT" EFFECT:EMPTY define-word
   s" [:" EFFECT:KEYWORD
   5000 0 do 1 literal loop
   s" ;]" EFFECT:KEYWORD
   postpone ; ;
MAKE-LONG-QUOT
