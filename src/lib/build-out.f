\ build-out.f - where a build writes what it makes, under <out>: $HABU_OUT when set
\ and non-empty (relative to SOURCE-ROOT:CWD$), else .out under the working
\ directory. Outputs a later engine must find live under <out> itself (BASE$).
\ <out>/obj/ is locked (flock) only while a process enters it.
\ <out>/obj/<stamp>/ holds the objects of the hb with that stamp (OBJ$), and its
\ `engine` file holds that hb's path (ENGINE-ID:OWN-PATH).
\ <out>/obj/<stamp>/stage/<n>/ is one building process's stage directory
\ (STAGE$), locked for its life.
\ A process is OUT, ENTERING or IN. The first OBJ$ or STAGE$ enters: it waits
\ for obj/'s lock, the only wait. Under it, it probes each stage directory with
\ FS-LOCK:TRY and removes one it obtains, whose process has ended, and any
\ non-directory beside them; then it removes each tree but its own that holds no
\ stage directory it could not obtain or open and whose `engine` file is
\ missing or names no file whose ENGINE-ID:PATH-KEY$ is the tree's name, which
\ a file never regains. It settles: makes its own tree, makes and locks its
\ stage directory, writes `engine` through it when it differs, and closes obj/,
\ so it is IN. A removal that fails is one line on fd 2 and entering goes on.
\ Any end, in any state, leaves its locks to the kernel; what it leaves the
\ next entering reclaims, under spec/OutRoot.tla.
\ PROCESS-WIDE: the caches, all scratch, so a build leaves them out.
require src/lib/error.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-list.f
require src/lib/fs-lock.f
require src/lib/os-file.f
require src/lib/log.f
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
PATH-CAP SCRATCH-BUFFER: ROOT-BUF
SCRATCH-VARIABLE ROOT-U
PATH-CAP SCRATCH-BUFFER: TREE-BUF
SCRATCH-VARIABLE TREE-U
PATH-CAP SCRATCH-BUFFER: SUB-BUF
SCRATCH-VARIABLE SUB-U
PATH-CAP SCRATCH-BUFFER: ITEM-BUF
PATH-CAP SCRATCH-BUFFER: STAGE-BUF
SCRATCH-VARIABLE STAGE-U
SCRATCH-VARIABLE TREE-HELD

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

private

: ROOT$ ( -- str ) ROOT-BUF ROOT-U @ >str ;
: TREE$ ( -- str ) TREE-BUF TREE-U @ >str ;
: SUB$ ( -- str ) SUB-BUF SUB-U @ >str ;
: OWN$ ( -- str ) OBJ-BUF OBJ-U @ >str ;

\ One line on fd 2 for a removal that failed with the code; entering goes on.
: KEPT ( str n -- ) {: path:str rc:n :}
   rc OUT-WHY$ {: why:str :}
   LOG:WARN s" build-out" LOG:LINE
   s" cannot remove " LOG:TEXT+  path LOG:TEXT+
   s" : " LOG:TEXT+  why LOG:TEXT+
   LOG:;LINE ;

: REMOVE ( str -- ) {: path:str :}
   [: path FS:REMOVE-TREE ;] catch {: rc:n :}
   rc 0<> if path rc KEPT then ;

: PROBE-STAGE ( str -- ) {: name:str :}
   SUB$ name ITEM-BUF FS:JOIN-PATH {: u:n :}
   ITEM-BUF u >str {: item:str :}
   item FS:DIR? 0= if item REMOVE exit then
   [: item FS-LOCK:OPEN-DIR ;] catch {: rc:n :}
   rc 0<> if drop item rc KEPT  -1 TREE-HELD ! exit then
   {: f:fd :}
   [: f FS-LOCK:TRY ;] catch {: lrc:n :}
   lrc 0<> if drop f FD>N OS-FILE:CLOSE lrc throw then
   {: got:bool :}
   f FD>N OS-FILE:CLOSE
   got if item REMOVE else -1 TREE-HELD ! then ;

\ The tree's `engine` file names a file whose stamp is the tree's name.
: RECORDED? ( str -- bool ) {: name:str :}
   TREE$ s" engine" ITEM-BUF FS:JOIN-PATH {: u:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: ITEM-BUF u >str v FS:READ-FILE+ ;] catch {: rc:n :}
   rc 0<> if drop false else
      if v VEC:BYTES ENGINE-ID:PATH-KEY$ name STR:= else false then
   then
   v VEC:DELETE ;

: PROBE-TREE ( str -- ) {: name:str :}
   ROOT$ name TREE-BUF FS:JOIN-PATH TREE-U !
   TREE$ s" stage" SUB-BUF FS:JOIN-PATH SUB-U !
   0 TREE-HELD !
   SUB$ FS:DIR? if SUB$ [: PROBE-STAGE ;] FS-LIST:EACH then
   name ENGINE-ID:KEY$ STR:= if exit then
   TREE-HELD @ 0<> if exit then
   name RECORDED? if exit then
   TREE$ REMOVE ;

\ The engine file's bytes are OWN-PATH's.
: RECORD-SAME? ( str -- bool ) {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: path v FS:READ-FILE+ ;] catch {: rc:n :}
   rc 0<> if drop false else
      if v VEC:BYTES ENGINE-ID:OWN-PATH STR:= else false then
   then
   v VEC:DELETE ;

\ Writes the engine record through the stage directory stage, so a process
\ that ends mid-write leaves its temp there for the next entering to remove.
: RECORD ( str -- ) {: stage:str :}
   OWN$ s" engine" ITEM-BUF FS:JOIN-PATH {: u:n :}
   ITEM-BUF u >str {: rec:str :}
   rec RECORD-SAME? if exit then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: g:^ :}
   [: rec ENGINE-ID:OWN-PATH stage g FS:STAGE-CACHED  g FS:PUBLISH-CACHED ;]
   [: g VEC:DELETE ;] finally ;

\ A throw once the stage directory is open closes its descriptor, so the next
\ entering removes the directory.
: SETTLE ( -- )
   OWN$ FS:MAKE-DIRS
   OWN$ s" stage" SUB-BUF FS:JOIN-PATH SUB-U !
   SUB$ FS:MAKE-DIRS
   SUB$ s" p" FS:MKTEMP-DIR-IN {: dir:str :}
   dir STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   dir STR:DATA STAGE-BUF dir STR:LEN BYTE-COPY
   STAGE-BUF dir STR:LEN >str {: stage:str :}
   stage FS-LOCK:OPEN-DIR {: f:fd :}
   [: f FS-LOCK:TRY drop  stage RECORD ;] catch {: rc:n :}
   rc 0<> if f FD>N OS-FILE:CLOSE rc throw then
   dir STR:LEN STAGE-U ! ;

: RECLAIM ( -- )
   ROOT$ [: PROBE-TREE ;] FS-LIST:EACH
   SETTLE ;

\ OUT to IN under obj/'s lock, which closing its descriptor drops on every
\ path, so a caught throw leaves no other process waiting.
: ENTER ( -- )
   BASE$ s" obj" ROOT-BUF FS:JOIN-PATH ROOT-U !
   ROOT$ ENGINE-ID:KEY$ OBJ-BUF FS:JOIN-PATH OBJ-U !
   ROOT$ FS:MAKE-DIRS
   ROOT$ FS-LOCK:OPEN-DIR {: f:fd :}
   [: f FS-LOCK:WAIT RECLAIM ;] catch {: rc:n :}
   f FD>N OS-FILE:CLOSE
   rc 0<> if rc throw then ;

public

: OBJ$ ( str -- str )
   {: name:str :}
   name STR:LEN 0 <= if E-FS-PATH throw then
   STAGE-U @ 0= if ENTER then
   OWN$ name PATH-BUF FS:JOIN-PATH
   PATH-BUF swap >str ;

\ This process's stage directory, entering first if needed.
: STAGE$ ( -- str )
   STAGE-U @ 0= if ENTER then
   STAGE-BUF STAGE-U @ >str ;

;package
