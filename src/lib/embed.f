\ embed.f - EMBED: a file's bytes carried in the program that loads it.
\ `s" app.html" EMBED:FILE HTML` reads app.html, its path taken relative to the
\ directory of the source file being loaded, as that file loads, lays its bytes
\ in the dictionary after the length and defines HTML to answer them. A build
\ keeps the dictionary's data, so the program opens no file at run time. A
\ cross-build reads the file on its host, so the read uses host words only: a
\ library's FFI bindings are target words.
\ STORAGE CLASS. PROCESS-WIDE: bytes laid down at load and only read after.

package EMBED
private

\ The named file's path, in a buffer the next join overwrites.
: PATH ( str -- str )
   {: s:str :}
   SOURCE-ROOT:ACTIVE-SOURCE drop drop SOURCE-ROOT:DIRNAME
   s SOURCE-ROOT:JOIN ;


: LAY ( str -- )
   {: t:str :}
   t PATH {: path:str :}
   path PATH0 COMPILE-READS:FILE+ drop
   t path SOURCE-ROOT:STAMP-SOURCE {: sec:n ns:n size:n :}
   size 0 max {: n:n :}
   n ,
   here BYTE-VIEW {: dst:^ :}
   n allot
   t path dst sec ns size SOURCE-ROOT:READ-STAMPED ;

public

\ A file not read whole and unchanged stops the load with E-UNREADABLE-SOURCE;
\ a held name, a keyword or a number is rejected as any definer's is.
: FILE ( str -- )
   create LAY
   does> ( -- str ) dup @ >r cell+ byte-view r> >str ;

\ A raw length-prefixed data block, for tables whose caller only needs an
\ address. Like FILE, it lays immutable source bytes in the dictionary;
\ the cell at its start holds their byte length, then the bytes follow.
: DATA ( str -- ) create LAY ;

;package
