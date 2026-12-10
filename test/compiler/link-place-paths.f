\ link-place-paths.f - the program test/compiler/link-place.f builds stripped
\ and runs on the path words, whose records call SRCLOC:SPELLED. With no
\ argument it prints yes for each answer it checks; with one, its canon answers
\ a relative path, which SOURCE-ROOT:CWD$ rejects.

: SAY ( bool -- ) if s" yes" else s" no" then type cr ;

\ A canon that answers a relative path.
: RELATIVE ( str -- str bool ) drop s" rel" true ;

\ CANON-OS, CANON and CWD$ answer good paths; CANON-OS throws E-PATH-RANGE for
\ an empty one.
: PATHS ( -- )
   s" /" SOURCE-ROOT:CANON-OS swap s" /" STR:= and SAY
   s" /" SOURCE-INPUT:CANON swap s" /" STR:= and SAY
   SOURCE-ROOT:CWD$  s" ." SOURCE-ROOT:CANON-OS drop  STR:= SAY
   [: s" " SOURCE-ROOT:CANON-OS 2drop ;] catch E-PATH-RANGE = SAY ;

: MAIN ( -- )
   SCRIPT-ARGC 0<> if
      ['] RELATIVE ['] SOURCE-ROOT:READ-OS SOURCE-INPUT:USE
      SOURCE-ROOT:CWD$ type cr exit
   then
   PATHS ;
