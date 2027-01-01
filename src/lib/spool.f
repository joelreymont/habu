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
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/span.f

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
private
16384 constant CHUNK-SIZE
public
STRUCTURE stream OPAQUE DERIVE addr
   FIELD chunk ^VEC:vector<u8>
   FIELD file option<fd>
   FIELD length n
;STRUCTURE
private
CAST: >STREAM ( ^u8 -- ^stream )
: DROP-FILE ( ^stream -- )
   {: b:^ :} b STREAM-FILE @ MATCH option
      none OF ENDOF
      some OF OPTION:NONE b STREAM-FILE ! FD>N FS:CLOSE-FD drop ENDOF
   ;MATCH ;
: DISPOSE ( ^u8 -- ) >STREAM DROP-FILE ;
public
\ A reusable bounded spool. Small writes stay in memory; larger writes use
\ an anonymous file, closed on RESET or when the owner arena is released.
: OPEN ( ^ARENA:arena -- ^stream )
   {: a:^ :}
   a [type] stream width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >STREAM {: b:^ :}
   OPTION:NONE b STREAM-FILE ! 0 b STREAM-LENGTH !
   a ARENA:ALLOCATOR VEC:NEW-BYTES b STREAM-CHUNK ! b ;
: SIZE ( ^stream -- n ) STREAM-LENGTH @ ;
private
: FILE ( ^stream -- fd )
   {: b:^ :} b STREAM-FILE @ MATCH option
      some OF ENDOF
      none OF s" habu-spool" FS:TEMP-FILE dup OPTION:SOME b STREAM-FILE ! ENDOF
   ;MATCH ;
: FLUSH ( ^stream -- )
   {: b:^ :} b STREAM-CHUNK @ {: v:^ :}
   v VEC:COUNT 0= if exit then
   b FILE v VEC:BYTES FD:WRITE-FULL v 0 VEC:RESIZE-N ;
public
: APPEND ( str ^stream -- )
   {: bytes:str b:^ :} b STREAM-CHUNK @ {: v:^ :}
   bytes STR:LEN b STREAM-LENGTH +!
   bytes STR:LEN CHUNK-SIZE v VEC:COUNT - <= if bytes v VEC:APPEND exit then
   0 begin dup bytes STR:LEN < while {: at:n :}
      v VEC:COUNT CHUNK-SIZE = if b FLUSH then
      CHUNK-SIZE v VEC:COUNT - bytes STR:LEN at - min {: n:n :}
      bytes at n STR:SLICE v VEC:APPEND at n +
   repeat drop ;
private
: READ ( fd ^stream [ str -- ] -- )
   {: file:fd b:^ sink :} b STREAM-CHUNK @ {: v:^ :}
   file 0 FD:SEEK
   b SIZE begin dup 0 > while {: left:n :}
      left CHUNK-SIZE min {: n:n :} v n VEC:RESIZE-N
      file v VEC:SPAN FD:READ-EXACT MATCH FD:fill full OF ENDOF eof OF IO ENDOF ;MATCH
      v VEC:BYTES sink execute left n -
   repeat drop ;
public
\ Replay borrowed pieces synchronously, in order. No returned slice survives
\ the callback. A failed callback leaves the spool reusable.
: EACH ( ^stream [ str -- ] -- )
   {: b:^ sink :} b STREAM-CHUNK @ {: v:^ :}
   b STREAM-FILE @ MATCH option
      none OF v VEC:COUNT 0<> if v VEC:BYTES sink execute then ENDOF
      some OF {: file:fd :}
         b FLUSH [: file b sink READ ;] [: v 0 VEC:RESIZE-N file FD>N 0 2 OS-FILE:LSEEK 0< if IO then ;] finally
      ENDOF
   ;MATCH ;
\ Borrow neither the spool's staging buffer nor its file position after a
\ positioned read. Only the caller's bounded destination is changed.
: READ-AT ( ^stream n SPAN:span<u8> -- )
   {: b:^ at:n dst:SPAN:span<u8> :}
   at 0< at b SIZE > or dst SPAN:$ STR:LEN b SIZE at - > or if E-SPAN-CAPACITY throw then
   b STREAM-FILE @ MATCH option
      none OF b STREAM-CHUNK @ VEC:BYTES STR:DATA at + dst SPAN:$ STR:DATA dst SPAN:$ STR:LEN BYTE-COPY ENDOF
      some OF {: file:fd :} b FLUSH
         [: file at FD:SEEK file dst FD:READ-EXACT MATCH FD:fill full OF ENDOF eof OF IO ENDOF ;MATCH ;]
         [: file FD>N 0 2 OS-FILE:LSEEK 0< if IO then ;] finally ENDOF
   ;MATCH ;
: RESET ( ^stream -- )
   {: b:^ :} b DROP-FILE b STREAM-CHUNK @ 0 VEC:RESIZE-N 0 b STREAM-LENGTH ! ;
\ Consume a completed spool into immutable caller-owned bytes. Small values
\ copy once; large values map the existing anonymous file without a copy.
private
: TAKE-IN ( ^stream ^ARENA:arena -- str )
   {: b:^ a:^ :} b STREAM-FILE @ MATCH option
      none OF b STREAM-CHUNK @ VEC:BYTES a ARENA:COPY ENDOF
      some OF {: file:fd :} b FLUSH file a FINISH ENDOF
   ;MATCH ;
public
: TAKE ( ^stream ^ARENA:arena -- str )
   {: b:^ a:^ :} [: b a TAKE-IN ;] [: b RESET ;] finally ;
;package
