\ embed.f - EMBED: a file's bytes carried in the program that loads it.
\ `s" app.html" EMBED:FILE HTML` reads app.html, its path taken relative to the
\ directory of the source file being loaded, as that file loads, lays its bytes
\ in the dictionary after the length and defines HTML to answer them. A build
\ keeps the dictionary's data, so the program opens no file at run time.
\ STORAGE CLASS. PROCESS-WIDE: bytes laid down at load and only read after.

require src/lib/error.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/vector.f

package EMBED
private

\ The named file's path, in a buffer the next join overwrites.
: PATH ( str -- str )
   {: s:str :}
   SOURCE-ROOT:ACTIVE-SOURCE drop drop SOURCE-ROOT:DIRNAME
   s SOURCE-ROOT:JOIN ;


\ A missing file is FS:READ-FILE+'s false, which leaves the open's errno.
: READ+ ( str ^VEC:vector<u8> -- )
   {: path:str v:^ :}
   path v FS:READ-FILE+ 0= if path FS:OPEN-FAIL then ;


\ The named file's bytes in a vector the caller deletes; a failed read deletes
\ it and throws on.
: READ ( str -- ^VEC:vector<u8> )
   PATH {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: path v READ+ ;] catch {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   v ;


\ The length, then the bytes; the vector deleted.
: LAY ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v VEC:BYTES {: s:str :}
   s STR:LEN ,
   s STR:DATA here s STR:LEN BYTE-COPY
   s STR:LEN allot
   v VEC:DELETE ;

public

\ A file that cannot be read stops the load with its FS error; a held name is
\ E-DUPLICATE-DEFINITION, a keyword or a number rejected as any definer's is.
: FILE ( str -- )
   create READ LAY
   does> ( -- str ) dup @ >r cell+ byte-view r> >str ;

;package
