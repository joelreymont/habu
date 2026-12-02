\ build-out.f - where a build writes what it makes, under <out>: $HABU_OUT when set
\ and non-empty (relative to SOURCE-ROOT:CWD$), else .out under the working
\ directory. <out>/obj/<hb's stamp>/ holds the objects that hb wrote, each under the
\ name its writer gives (OBJ$). Outputs a later engine must find live under <out>
\ itself (BASE$).
\ PROCESS-WIDE: the caches are scratch, so a build leaves them out.
require src/lib/error.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/unicode/visible.f
require src/lib/engine-id.f
require src/os/env-base.f
require src/core/include.f

package BUILD-OUT

private

PATH-CAP SCRATCH-BUFFER: OUT-BUF
SCRATCH-VARIABLE OUT-U
PATH-CAP SCRATCH-BUFFER: OBJ-BUF
SCRATCH-VARIABLE OBJ-U
PATH-CAP SCRATCH-BUFFER: PATH-BUF

\ Writes the text's visible form into the record, each `\` as itself.
: EMIT-VISIBLE ( str -- ) {: s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s v UNICODE-VISIBLE:APPEND
   v VEC:BYTES REJECTION:EMIT-STR
   v VEC:DELETE ;

\ The out root in OUT-BUF. HABU_OUT is read through ENV-INPUT:CURRENT$, so its
\ value is no build input.
: OUT-ROOT ( -- n )
   s" HABU_OUT" ENV-INPUT:CURRENT$ {: v:str :}
   v STR:LEN 0= if SOURCE-ROOT:CWD$ s" .out" OUT-BUF FS:JOIN-PATH exit then
   v PATH-ABSOLUTE? 0= v PATH-ROOT-END 0<> and if
      s" E-BUILD-PATH" REJECTION:OPEN
      s" HABU_OUT `" REJECTION:EMIT-STR  v EMIT-VISIBLE
      s" ` has a root but is not absolute" REJECTION:EMIT-STR
      REJECTION:HELP
      s" give a drive and a separator, a UNC share, or a path relative to the working directory"
      REJECTION:EMIT-STR
      REJECTION:SAVE  E-BUILD-PATH REJECTION:PASS
   then
   v PATH-ABSOLUTE? 0= if SOURCE-ROOT:CWD$ v OUT-BUF FS:JOIN-PATH exit then
   v STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   v STR:DATA OUT-BUF v STR:LEN BYTE-COPY
   v STR:LEN ;

: MAKE-ROOT ( -- )
   OUT-ROOT {: outu:n :}
   OUT-BUF outu >str FS:MAKE-DIRS
   outu OUT-U ! ;

\ Read at once after the catch, before anything replaces its text or FS:ERRNO.
: OUT-WHY$ ( n -- str ) {: rc:n :}
   rc REASON:TEXT$ {: t:str :}
   t STR:LEN 0<> if t exit then
   rc E-FS-IO =  FS:ERRNO 0<>  and if FS:ERRNO FS:ERRNO$ exit then
   rc ERROR:TEXT$ ;

: OUT-FAIL ( n -- ) {: rc:n :}
   rc OUT-WHY$ {: why:str :}
   s" HABU_OUT" ENV-INPUT:CURRENT$ {: v:str :}
   s" E-BUILD-PATH" REJECTION:OPEN
   s" cannot make the out root " REJECTION:EMIT-STR
   v STR:LEN 0= if
      s" `.out` in the working directory" REJECTION:EMIT-STR
   else
      s" `" REJECTION:EMIT-STR  v EMIT-VISIBLE
      s" ` that HABU_OUT names" REJECTION:EMIT-STR
   then
   s" : " REJECTION:EMIT-STR  why REJECTION:EMIT-STR
   REJECTION:HELP
   s" point HABU_OUT at a directory hb can create" REJECTION:EMIT-STR
   v STR:LEN 0<> if s" , or unset it" REJECTION:EMIT-STR then
   REJECTION:SAVE  E-BUILD-PATH REJECTION:PASS ;

public

: BASE$ ( -- str )
   OUT-U @ 0= if
      ['] MAKE-ROOT catch {: rc:n :}
      rc E-FS-IO = rc E-FS-CAPACITY = or if rc OUT-FAIL then
      rc 0<> if rc throw then
   then
   OUT-BUF OUT-U @ >str ;

: OBJ$ ( str -- str )
   {: name:str :}
   name STR:LEN 0 <= if E-FS-PATH throw then
   OBJ-U @ 0= if
      BASE$ s" obj" PATH-BUF FS:JOIN-PATH {: obju:n :}
      PATH-BUF obju >str ENGINE-ID:KEY$ OBJ-BUF FS:JOIN-PATH {: stampu:n :}
      OBJ-BUF stampu >str FS:MAKE-DIRS
      stampu OBJ-U !
   then
   OBJ-BUF OBJ-U @ >str name PATH-BUF FS:JOIN-PATH
   PATH-BUF swap >str ;

;package
