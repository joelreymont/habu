\ A definition declared to leave nothing that leaves 5000 values: its rejection
\ says every value.
s" LONG-ROW-ARMED" type cr
: MAKE-LONG-ROW ( -- )
   s" LONG-ROW" EFFECT:EMPTY define-word
   5000 0 do 1 literal loop
   postpone ; ;
MAKE-LONG-ROW
