\ Stream an anonymous temporary file, then borrow its immutable bytes
\ from a read-only file mapping owned by the caller's arena.
require src/lib/arena.f
require src/lib/error.f
require src/lib/fs.f
require src/lib/fs-anchored.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/string.f

package SPOOL
private
CAST: >MAPPED ( ^u8 -- ^str )
: UNMAP ( ^u8 -- )
   >MAPPED @ {: data:str :}
   data STR:LEN 0<> if data STR:DATA data STR:LEN OS-FILE:UNMAP-FILE drop then ;
: IO ( -- ) OS-FILE:ERRNO FS:CAUSE! E-FS-IO throw ;
: FINISH ( fd ^ARENA:arena -- str )
   {: file:fd a:^ :}
   file FD>N 0 2 OS-FILE:LSEEK {: size:n :} \ SEEK_END
   size 0< if IO then size 0= if s" " exit then
   a [type] str width>n [: UNMAP ;] ARENA:ALLOC-DISPOSE drop >MAPPED {: mapped:^ :}
   s" " mapped !
   file FD>N size OS-FILE:MAP-READ MATCH nullable
      none OF IO ENDOF
      some OF size >str mapped ! ENDOF
   ;MATCH mapped @ ;

public
\ The writer borrows the descriptor, writes the file synchronously and
\ returns. Close even on errors. The read-only map survives the descriptor;
\ no named file or retained private copy of the contents is needed.
: MAP ( ^ARENA:arena [ fd -- ] -- str )
   {: a:^ writer :} s" habu-spool" FS:TEMP-FILE {: file:fd :}
   [: file writer execute file a FINISH ;] [: file FD>N FS:CLOSE-FD drop ;] finally ;
;package
