\ Cursor over borrowed immutable bytes, including memory-mapped files.
\ The source owns the bytes; this record owns only a position. No copy,
\ buffer, allocation or implicit read. Checked bounds are input validation.
require src/lib/string.f
require src/lib/error.f

package CURSOR
public
-9480 s" byte cursor outside its source" ERROR:CODE E-RANGE
-9481 s" byte cursor reached the end of its source" ERROR:CODE E-END
STRUCTURE cursor OPAQUE DERIVE addr
   FIELD source str
   FIELD position n
;STRUCTURE

: INIT ( str ^cursor -- )
   {: bytes:str c:^ :} bytes c CURSOR-SOURCE ! 0 c CURSOR-POSITION ! ;
: POSITION ( ^cursor -- n ) CURSOR-POSITION @ ;
: SIZE ( ^cursor -- n ) CURSOR-SOURCE @ STR:LEN ;
: LEFT ( ^cursor -- n ) dup SIZE swap POSITION - ;
: SEEK ( ^cursor n -- )
   {: c:^ at:n :} at 0< at c SIZE > or if E-RANGE throw then at c CURSOR-POSITION ! ;
: SLICE ( ^cursor n n -- str )
   {: c:^ at:n len:n :}
   at 0< len 0< or at c SIZE > or if E-RANGE throw then
   len c SIZE at - > if E-RANGE throw then c CURSOR-SOURCE @ at len STR:SLICE ;
: PEEK ( ^cursor -- n )
   {: c:^ :} c LEFT 0= if -1 exit then c CURSOR-SOURCE @ STR:DATA c POSITION + c@ ;
: TAKE ( ^cursor n -- str )
   {: c:^ len:n :} c POSITION {: at:n :}
   c at len SLICE at len + c CURSOR-POSITION ! ;
: NEXT ( ^cursor -- n )
   {: c:^ :} c PEEK dup 0< if drop E-END throw then c CURSOR-POSITION dup @ 1+ swap ! ;
;package
