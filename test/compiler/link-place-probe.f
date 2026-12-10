\ link-place-probe.f - the program test/compiler/link-place.f builds stripped,
\ runs and reads the map of.

require src/lib/fs.f

: MAIN ( -- )
   s" HOME" GETENV drop STR:LEN drop  s" /" FS:EXISTS? drop  s" /" FS:TRY-LSTAT drop
   COMPILE-READS:MISS  s" probe" SOURCE-ROOT:NAMED drop STR:LEN drop ;
