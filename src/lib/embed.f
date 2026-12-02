\ embed.f - EMBED: a file's bytes carried in the program that loads it.
\ `s" app.html" EMBED:FILE HTML` reads app.html, its path taken relative to the
\ directory of the source file being loaded, as that file loads, lays its bytes
\ in the dictionary after the length and defines HTML to answer them. A build
\ keeps the dictionary's data, so the program opens no file at run time. A
\ cross-build reads the file on its host, so the read uses host words only: a
\ library's FFI rows are target words.
\ STORAGE CLASS. PROCESS-WIDE: bytes laid down at load and only read after.

require src/lib/fs.f

package EMBED
private

\ The named file's path, in a buffer the next join overwrites.
: PATH ( str -- str )
   {: s:str :}
   SOURCE-ROOT:ACTIVE-SOURCE drop drop SOURCE-ROOT:DIRNAME
   s SOURCE-ROOT:JOIN ;


\ Rejects path, written as t, whose open or read failed with errno e.
: UNREADABLE ( str str n n -- )
   {: t:str path:str fd:n e:n :}
   fd 0 >= if fd close then
   t path e SOURCE-ROOT:UNREADABLE-SOURCE ;


: CHANGED ( str str n -- )
   {: t:str path:str fd:n :}
   fd close
   t path SOURCE-ROOT:CHANGED-SOURCE ;


\ An end before size bytes is a file that shrank since its stamp.
: FILL-STEP ( n str str n ^u8 n -- n )
   {: done:n t:str path:str fd:n dst:^ size:n :}
   fd dst done + size done - >span read {: got:n :}
   got 0 < if t path fd FS:ERRNO UNREADABLE then
   got 0= if t path fd CHANGED then
   done got + ;


1 BUFFER: PAST

: AT-END ( str str n -- )
   {: t:str path:str fd:n :}
   fd PAST 1 >span read {: got:n :}
   got 0 < if t path fd FS:ERRNO UNREADABLE then
   got 0 > if t path fd CHANGED then ;


\ The length, then the bytes. A stream is rejected before an open that would
\ block on it; a moved stamp or a byte past its size is a file that changed.
: LAY ( str -- )
   {: t:str :}
   t PATH {: path:str :}
   path PATH0 COMPILE-READS:FILE+ COMPILE-READS:STAMP {: sec:n ns:n size:n :}
   sec ns size COMPILE-READS:STABLE? 0= if t path SOURCE-ROOT:UNSTAMPED-SOURCE then
   size 0 max {: n:n :}
   n ,
   here BYTE-VIEW {: dst:^ :}
   n allot
   path PATH0 open-rd {: fd:n :}
   fd 0 < if t path fd FS:ERRNO UNREADABLE then
   size 0 < if t path fd CHANGED then
   0 begin dup n < while t path fd dst n FILL-STEP repeat drop
   t path fd AT-END
   fd close
   path PATH0 COMPILE-READS:STAMP {: sec2:n ns2:n size2:n :}
   sec sec2 = ns ns2 = and size size2 = and 0= if t path SOURCE-ROOT:CHANGED-SOURCE then ;

public

\ A file not read whole and unchanged stops the load with E-UNREADABLE-SOURCE;
\ a held name, a keyword or a number is rejected as any definer's is.
: FILE ( str -- )
   create LAY
   does> ( -- str ) dup @ >r cell+ byte-view r> >str ;

;package
