\ ffi-abi.f - checked AAPCS64 and SysV FFI calls, and Microsoft x64 calls of
\ integer arguments, package FFI. AAPCS64 passes eight integer and
\ eight float registers, SysV six and eight. FUNCTION: is the named call
\ surface: its word names an entry, never an address, and the entry and staging
\ words are private. Apple block invocation has a separate fixed ABI shape. On Windows FFI:ERRNO is the Win32 last-error code, not
\ an errno number. A word has one definition; only the step the loaders'
\ calls differ in has a form per target, by `[if]`.
\ STORAGE CLASS. TASK-LOCAL: marshalling buffers and the DLSYM loader block;
\ calls nest only through a C callback, which shares them. PROCESS-WIDE:
\ entries, whose addresses, handles and failures are scratch.
\
\ FUNCTION: names a function entry here and its generated word carries the
\ entry's index, so a checked caller reaches only a symbol some declaration
\ published. Exact declarations share one entry. An entry resolves its symbol
\ on the first call and caches the address. Library 0 is the process
\ (RTLD_DEFAULT, no reference); any other index is a path dlopened once, at the
\ first call; one that does not open passes the call to the next library its
\ entry names. Entries may move when a table grows; indices stay stable.
\
\ Every call is planned over its C arguments in order; the STRUCT-RESULT
\ destination, the last input, is not one. A float takes the next free float
\ register and an integer the next free integer register, else a stack slot.
\ A record of up to 16 bytes takes its registers whole, the last one's unused
\ high bytes zero, or when too few remain its stack words whole. After that
\ spill AAPCS64 places no later input in an integer register (C.13; LLVM does
\ the same on Darwin); SysV leaves its unused registers for later arguments.
\ A larger record takes stack words on SysV. AAPCS64 passes it as a pointer,
\ an integer argument, to a private copy in the native call frame that lives
\ exactly as long as the call; the copy follows every stack argument from an
\ even cell, 16-byte aligned on the 16-byte aligned native stack.
\ SysV reserves its first integer register for a result larger than 16 bytes;
\ AAPCS64 uses x8 without consuming an argument register. A planned register
\ is its number, a stack slot is -1 less its byte offset, and a private
\ copy's place is a cell index, 0 for none.

require src/lib/ieee754.f

HB-TARGET-MACOS? HB-TARGET-IOS? or HB-TARGET-LINUX? or HB-TARGET-WINDOWS? or ?TARGET
s" src/core/exit-status.f" required
s" src/lib/error.f" required
s" src/lib/span.f" required
s" src/lib/string-option.f" required
s" src/lib/le.f" required
s" src/lib/float32.f" required
s" src/lib/adt/option.f" required
s" src/lib/adt/nullable.f" required
s" src/lib/codegen.f" required
s" src/lib/memory.f" required
require src/lib/vector.f
HB-TARGET-WINDOWS? [if]
   require src/lib/heap.f
   require src/lib/utf16.f
[then]

package FFI

EXPORT BOOT:data-base
EXPORT BOOT:ptr-cell-mark
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:cell-mark-room
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT PROVIDED-XT:ACTS-OFF
EXPORT CHECK:DEFINER-PLACE
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-TOP-ONLY
EXPORT SOURCE-ROOT:OPENED
EXPORT SOURCE-ROOT:CLOSED
EXPORT SOURCE-ROOT:NESTED-REJECT
EXPORT CHECK:NO-ACTS
HB-TARGET-WINDOWS? [if] EXPORT SOURCE-ROOT:EXE-PATH$ [then]

\ AAPCS64's integer argument registers, and both ABIs' float slots.
FFI-ABI:FBUF-BYTES 1 cells / constant REG-MAX
2 constant FFI-RTLD-NOW

: FFI-BUF ( -- ^n )
   data-base FFI-ABI:BUF-OFF + ;

: FFI-FBUF ( -- ^r )
   data-base FFI-ABI:FBUF-OFF + ;

\ A C float occupies the low half of the same FP-register slot as a double.
: FFI-F32BUF ( -- ^n )
   data-base FFI-ABI:FBUF-OFF + ;

\ A spill slot holds an integer, a float or narrower C bytes as the marshalled
\ signature says, so FFI-STACK-BUF, FFI-STACK-FBUF and FFI-STACK-BYTES declare
\ one offset at three pointees rather than one `( -- ^a )` that would let a
\ caller pick engine DATA's type.
: FFI-STACK-BUF ( -- ^n )
   data-base FFI-ABI:STACK-BUF-OFF + ;

: FFI-STACK-FBUF ( -- ^r )
   data-base FFI-ABI:STACK-BUF-OFF + ;

: FFI-STACK-BYTES ( -- ^u8 )
   data-base FFI-ABI:STACK-BUF-OFF + ;

: FFI-DLBUF ( -- ^n )
   data-base FFI-ABI:DLBUF-OFF + ;

: FFI-RELOC ( -- ^n )
   data-base FFI-ABI:RELOC-OFF + ;

\ CELL>PTR stays private: a foreign address carries no length, so only a word
\ that knows the callee's width may publish one.
: PTR>CELL ( ^a -- n ) PTR>N ;
CAST: CELL>PTR ( n -- ^u8 )
\ A nullable<u8> is its address or 0, the C argument's NULL.
CAST: NULLABLE>CELL ( nullable<u8> -- n )

\ ---- argument marshalling -------------------------------------------------
\ Integer slot 8 is x8, the AAPCS64 indirect-result register. The stack buffer
\ is addressed by byte offset and copied to the C stack exactly as prepacked.
\ Every slot and offset is a literal FUNCTION:'s planner bounds at ;FUNCTION, so
\ none is checked here.
: FFI-SLOT ( n -- ^n ) {: idx:n :}
   FFI-BUF idx cells + ;
: FFI-FSLOT ( n -- ^r ) {: idx:n :}
   FFI-FBUF idx cells + ;
: FFI-F32SLOT ( n -- ^n ) {: idx:n :}
   FFI-F32BUF idx cells + ;
: FFI-STACK-SLOT ( n -- ^n )
   {: off:n :}
   FFI-STACK-BUF off + ;
: FFI-STACK-FSLOT ( n -- ^r )
   {: off:n :}
   FFI-STACK-FBUF off + ;
: FFI-STACK-AT ( n -- ^u8 )
   {: off:n :}
   FFI-STACK-BYTES off + ;
: VALUE! ( n n -- ) {: v:n idx:n :}
   v idx FFI-SLOT ! ;
: POINTER! ( ^a n -- ) {: p:^ idx:n :}
   p PTR>CELL idx VALUE! ;
: FLOAT! ( r n -- ) {: v:r idx:n :}
   v idx FFI-FSLOT ! ;
\ A Windows variadic float in register position idx goes in both registers:
\ a variadic callee reads the integer one.
: FLOAT-BOTH! ( r n -- ) {: v:r idx:n :}
   v idx FLOAT!  v IEEE754:F64>BITS idx VALUE! ;
: FLOAT32! ( r n -- ) {: value:r idx:n :}
   value F32:NARROW idx FFI-F32SLOT ! ;
: STACK-VALUE! ( n n -- )
   {: v:n off:n :}
   v off FFI-STACK-SLOT ! ;
: STACK-FLOAT! ( r n -- )
   {: v:r off:n :}
   v off FFI-STACK-FSLOT ! ;
: STACK-U8! ( n n -- )
   {: v:n off:n :}
   v >U8 off FFI-STACK-AT c! ;
: STACK-U16! ( n n -- )
   {: v:n off:n :}
   v off FFI-STACK-AT LE:U16! ;
: STACK-U32! ( n n -- )
   {: v:n off:n :}
   v off FFI-STACK-AT LE:U32! ;
: STACK-FLOAT32! ( r n -- )
   {: value:r off:n :}
   value F32:NARROW off STACK-U32! ;
: STACK-POINTER! ( ^a n -- )
   {: value:^ off:n :}
   value PTR>CELL off STACK-VALUE! ;

\ Each struct call clears the bitmap after PRE-RESOLVE, whose loader can nest
\ a struct call, then marks each cell it stages a record copy's address in.
: RELOC-CLEAR ( -- )
   FFI-ABI:RELOC-BYTES 1 cells / 0 ?do 0 FFI-RELOC i cells + ! loop ;

: RELOC-MARK ( n -- ) {: bit:n :}
   FFI-RELOC bit 64 / cells + {: word:^ :}
   word @ 1 bit 64 mod lshift or word ! ;

\ The loader's words, and every word that resolves or calls an entry, are
\ target words: the host copy would take the target's symbols, handles and
\ flags to the build machine's loader, so a cross-build that runs one is
\ rejected by name. What top level needs, errno among it, the running engine
\ supplies (errno-cell).
target

\ The handle, or 0 and why, the loader's reason read through dlerr at once: a
\ later loader call replaces it. why is 0 when dlerr is 0 or the open succeeded.
HB-TARGET-WINDOWS? 0= [if]
\ why is dlerror's text.
: OPEN-RAW ( ^u8 n n -- n n )
   {: path:^ flags:n dlerr:n :}
   path PTR>CELL FFI-DLBUF !
   flags FFI-DLBUF CELL + !
   FFI-DLBUF 2 dlopen-entry ffi-call-n {: handle:n :}
   handle 0= dlerr 0 <> and if handle FFI-BUF 0 dlerr ffi-call-n exit then
   handle 0 ;
[then]

HB-TARGET-WINDOWS? [if]
\ LoadLibraryW takes no flags and a UTF-16LE path; converting the path with
\ its 0 byte gives the two-byte terminator. why is GetLastError's DWORD.
: OPEN-RAW ( ^u8 n n -- n n )
   nip {: path:^ dlerr:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: path dup ZLEN 1+ >str v UTF16:APPEND-UTF8>LE
      v VEC:BYTES STR:DATA PTR>CELL FFI-DLBUF !
      FFI-DLBUF 1 dlopen-entry ffi-call-n
      dup 0= dlerr 0 <> and
      if FFI-BUF 0 dlerr ffi-call-n $FFFFFFFF and else 0 then ;]
   [: v VEC:DELETE ;] finally ;
[then]

: DLOPEN-RAW ( ^u8 n -- n ) 0 OPEN-RAW drop ;

: DLSYM-RAW ( n ^u8 -- n ) {: handle:n name:^ :}
   handle FFI-DLBUF !
   name PTR>CELL FFI-DLBUF CELL + !
   FFI-DLBUF 2 dlsym-entry ffi-call-n ;
host

\ ---- declared foreign functions -------------------------------------------

0 cells constant FN-ADDR-OFF
1 cells constant FN-LIB-OFF
2 cells constant FN-SPILL-OFF
3 cells constant FN-NAME-OFF              \ the symbol's address, a pointer cell
4 cells constant FN-NAME-LEN-OFF          \ the symbol's length, its 0 byte not counted
5 cells constant FN-ENTRY-BYTES
0 cells constant LIB-LEN-OFF
1 cells constant LIB-HANDLE-OFF
2 cells constant LIB-FAILED-OFF
3 cells constant LIB-NEXT-OFF             \ the library index tried when this path does not open, or 0
4 cells constant LIB-PATH-OFF             \ the path's address, a pointer cell
5 cells constant LIB-ENTRY-BYTES
PERSISTED-TABLE-BASE FN-TABLE
PERSISTED-TABLE-BASE LIB-TABLE
variable FN-CAP
variable LIB-CAP
variable FN-N
variable LIB-N

: ALIGNED-TABLE ( n -- ^u8 )
   {: size:n :}
   align
   here BYTE-VIEW {: start:^ :}
   size allot
   start ;

: FN-GROW ( -- )
   FN-CAP @ {: oldcap:n :}
   oldcap 0= if 1 else oldcap 2 * then {: next:n :}
   here next 2 * cell-mark-room
   next FN-ENTRY-BYTES * ALIGNED-TABLE {: grown:^ :}
   next 0 ?do
      grown i FN-ENTRY-BYTES * + {: entry:^ :}
      entry FN-ADDR-OFF + scratch-cell-mark
      entry FN-NAME-OFF + ptr-cell-mark
   loop
   oldcap 0 > if
      FN-TABLE @ {: old:^ :}
      old grown FN-N @ FN-ENTRY-BYTES * BYTE-COPY
      FN-N @ 0 ?do 0 old i FN-ENTRY-BYTES * + FN-ADDR-OFF + CELL-VIEW ! loop
   then
   grown FN-TABLE !
   next FN-CAP ! ;

: LIB-GROW ( -- )
   LIB-CAP @ {: oldcap:n :}
   oldcap 0= if 1 else oldcap 2 * then {: next:n :}
   here next 3 * cell-mark-room
   next LIB-ENTRY-BYTES * ALIGNED-TABLE {: grown:^ :}
   next 0 ?do
      grown i LIB-ENTRY-BYTES * + {: entry:^ :}
      entry LIB-HANDLE-OFF + scratch-cell-mark
      entry LIB-FAILED-OFF + scratch-cell-mark
      entry LIB-PATH-OFF + ptr-cell-mark
   loop
   oldcap 0 > if
      LIB-TABLE @ {: old:^ :}
      old grown LIB-N @ LIB-ENTRY-BYTES * BYTE-COPY
      LIB-N @ 0 ?do
         old i LIB-ENTRY-BYTES * + {: entry:^ :}
         0 entry LIB-HANDLE-OFF + CELL-VIEW !
         0 entry LIB-FAILED-OFF + CELL-VIEW !
      loop
   then
   grown LIB-TABLE !
   next LIB-CAP ! ;

: FN-NEW ( -- )
   FN-N @ FN-CAP @ >= if FN-GROW then ;

: LIB-NEW ( -- )
   LIB-N @ LIB-CAP @ >= if LIB-GROW then ;

: FN-ENTRY ( n -- ^u8 )
   {: idx:n :}
   FN-TABLE @ idx FN-ENTRY-BYTES * + ;

: LIB-ENTRY ( n -- ^u8 )
   {: idx:n :}
   LIB-TABLE @ idx LIB-ENTRY-BYTES * + ;

: FN-FIELD ( n n -- ^n )
   {: idx:n off:n :}
   idx FN-ENTRY off + CELL-VIEW ;

: LIB-FIELD ( n n -- ^n )
   {: idx:n off:n :}
   idx LIB-ENTRY off + CELL-VIEW ;

: NAME-CELL ( n -- ^^u8 )
   {: idx:n :}
   idx FN-ENTRY FN-NAME-OFF + CELL-VIEW 0 ptr-field ;

: FN-NAME ( n -- ^u8 )
   {: idx:n :}
   idx NAME-CELL @ ;

: NAME-LEN ( n -- n )
   {: idx:n :}
   idx FN-NAME-LEN-OFF FN-FIELD @ ;

: FN-ADDR@ ( n -- n )
   {: idx:n :}
   idx FN-ADDR-OFF FN-FIELD @ ;

: FN-ADDR! ( n n -- )
   {: value:n idx:n :}
   value idx FN-ADDR-OFF FN-FIELD ! ;

: FN-LIB@ ( n -- n )
   {: idx:n :}
   idx FN-LIB-OFF FN-FIELD @ ;

: FN-SPILL@ ( n -- n )
   {: idx:n :}
   idx FN-SPILL-OFF FN-FIELD @ ;

: LIB-PATH-CELL ( n -- ^^u8 )
   {: idx:n :}
   idx LIB-ENTRY LIB-PATH-OFF + CELL-VIEW 0 ptr-field ;

: LIB-PATH ( n -- ^u8 )
   {: idx:n :}
   idx LIB-PATH-CELL @ ;

: LIB-LEN@ ( n -- n )
   {: idx:n :}
   idx LIB-LEN-OFF LIB-FIELD @ ;

: LIB-LEN! ( n n -- )
   {: u:n idx:n :}
   u idx LIB-LEN-OFF LIB-FIELD ! ;

: LIB-HANDLE@ ( n -- n )
   {: idx:n :}
   idx LIB-HANDLE-OFF LIB-FIELD @ ;

: LIB-HANDLE! ( n n -- )
   {: value:n idx:n :}
   value idx LIB-HANDLE-OFF LIB-FIELD ! ;

: LIB-FAILED? ( n -- bool )
   {: idx:n :}
   idx LIB-FAILED-OFF LIB-FIELD @ 0 <> ;

: LIB-FAILED! ( n n -- )
   {: value:n idx:n :}
   value idx LIB-FAILED-OFF LIB-FIELD ! ;

: LIB-NEXT@ ( n -- n )
   {: idx:n :}
   idx LIB-NEXT-OFF LIB-FIELD @ ;

: LIB-NEXT! ( n n -- )
   {: value:n idx:n :}
   value idx LIB-NEXT-OFF LIB-FIELD ! ;

\ The handle of the process's own symbols. Windows has none: ;FUNCTION rejects
\ PROCESS-SYMBOLS there, so no lib 0 function asks.
: OWN-HANDLE ( -- n ) HB-TARGET-MACOS? HB-TARGET-IOS? or if -2 exit then 0 ;

HB-TARGET-WINDOWS? 0= [if]
public
\ The handle FFI:DLSYM takes for the process's own symbols.
: PROCESS-HANDLE ( -- n ) OWN-HANDLE ;
private
[then]

\ Library index idx's path, as LIBRARY-PATH and LIB-INDEX number it (from 1).
: LIB-PATH$ ( n -- str ) 1- {: slot:n :} slot LIB-PATH slot LIB-LEN@ >str ;

\ A load failure reports when a call first resolves its symbol, in any task:
\ one write of a record built in the caller's own bytes.
: PUT ( ^u8 n str -- ^u8 n )
   {: line:^ at:n s:str :}
   s STR:DATA line at + s STR:LEN BYTE-COPY
   line at s STR:LEN + ;

: HELP-LEAD$ ( -- str ) s\" \n  = help: " ;

\ The help line h ends a record; HELP-LEN is its length.
: HELP-PUT ( ^u8 n str -- str )
   {: line:^ at:n h:str :}
   line at HELP-LEAD$ PUT h PUT s\" \n" PUT >str ;

: HELP-LEN ( n -- n ) HELP-LEAD$ STR:LEN + 1+ ;

: RECORD-BODY ( str str str str str str ^u8 NUM:alloc-byte-len -- )
   {: a:str b:str c:str d:str e:str h:str line:^ extent:NUM:alloc-byte-len :}
   line 0 a PUT b PUT c PUT d PUT e PUT
   h HELP-PUT ERROR-TEXT:TYPE ;

\ A record whose header line is the parts a to e, then the help h.
: REPORT ( str str str str str str -- )
   {: a:str b:str c:str d:str e:str h:str :}
   a b c d e h
   a STR:LEN b STR:LEN + c STR:LEN + d STR:LEN + e STR:LEN + h STR:LEN HELP-LEN + MEM:BYTES-ALLOC-LEN
   [: RECORD-BODY ;] MEM:WITH-BYTES ;

: OPEN-HEAD$ ( -- str )
   s" error[E-FFI-DLOPEN]: cannot open library '" ;

: NOTE$ ( -- str ) s\" \n  = note: tried '" ;

: OPEN-HELP$ ( -- str )
   s" install the library, or name a path the loader finds" ;

\ why, the loader's reason, goes on tried's note only: a later loader call
\ replaces it, and 0 means it kept none. REASON-PUT answers the line's end.
HB-TARGET-WINDOWS? 0= [if]
\ why is dlerror's text.
: REASON-LEN ( n -- n ) CELL>PTR ZLEN ;

: REASON-PUT ( ^u8 n n -- n )
   {: line:^ at:n why:n :}
   line at why CELL>PTR dup ZLEN >str PUT nip ;
[then]

HB-TARGET-WINDOWS? [if]
\ why is GetLastError's code, a DWORD, written in decimal.
: REASON-LEN ( n -- n ) {: why:n :}
   s" Windows error " STR:LEN why
   begin swap 1+ swap 10 / dup 0= until drop ;

\ The digits go from the line's end back, lowest first.
: REASON-PUT ( ^u8 n n -- n )
   {: line:^ at:n why:n :}
   at why REASON-LEN + {: end:n :}
   line at s" Windows error " PUT 2drop
   why end begin
      1- over 10 mod [char] 0 + >U8 over line swap + c!
      swap 10 / swap
   over 0= until 2drop end ;
[then]

: NOTE-LEN ( n n n -- n )
   {: why:n tried:n lib:n :}
   NOTE$ STR:LEN lib LIB-PATH$ STR:LEN + 1+
   why 0 <> lib tried = and if s" : " STR:LEN + why REASON-LEN + then ;

\ The notes' length from lib along next.
: NOTES-LEN ( n n n -- n )
   {: why:n tried:n lib:n :}
   lib 0= if 0 exit then
   why tried lib NOTE-LEN
   why tried lib 1 - LIB-NEXT@ RECURSE + ;

: NOTE-PUT ( ^u8 n n n n -- str )
   {: line:^ at:n why:n tried:n lib:n :}
   line at NOTE$ PUT lib LIB-PATH$ PUT s" '" PUT nip
   why 0 <> lib tried = and if line swap s" : " PUT why REASON-PUT then
   line swap >str ;

\ One note per library from lib along next.
: NOTES-PUT ( ^u8 n n n n -- str )
   {: line:^ at:n why:n tried:n lib:n :}
   lib 0= if line at >str exit then
   line at why tried lib NOTE-PUT {: s:str :}
   s STR:DATA s STR:LEN why tried lib 1 - LIB-NEXT@ RECURSE ;

: OPEN-BODY ( n n n ^u8 NUM:alloc-byte-len -- )
   {: why:n tried:n lib:n line:^ extent:NUM:alloc-byte-len :}
   line 0 OPEN-HEAD$ PUT lib LIB-PATH$ PUT s" '" PUT
   why tried lib NOTES-PUT {: s:str :}
   s STR:DATA s STR:LEN OPEN-HELP$ HELP-PUT
   ERROR-TEXT:TYPE ;

\ lib heads the chain the record names; why is tried's reason.
: OPEN-REPORT ( n n n -- )
   {: why:n tried:n lib:n :}
   why tried lib
   OPEN-HEAD$ STR:LEN lib LIB-PATH$ STR:LEN + 1+
   why tried lib NOTES-LEN + OPEN-HELP$ STR:LEN HELP-LEN + MEM:BYTES-ALLOC-LEN
   [: OPEN-BODY ;] MEM:WITH-BYTES ;

\ The library that holds the first handle from lib along next, the handle and
\ 0; or tried, 0 and why: tried the last library this walk failed to open,
\ why that open's reason, else both as given. A failed library is skipped
\ without the loader, and next always names an earlier library, so the walk
\ ends.
: OPEN-WALK ( n n n n -- n n n )
   {: dlerr:n why:n tried:n lib:n :}
   lib 0= if tried 0 why exit then
   lib 1 - {: slot:n :}
   slot LIB-HANDLE@ dup 0 <> if lib swap 0 exit then
   drop
   slot LIB-FAILED? if dlerr why tried slot LIB-NEXT@ RECURSE exit then
   slot LIB-PATH FFI-RTLD-NOW dlerr OPEN-RAW {: handle:n reason:n :}
   handle 0 <> if handle slot LIB-HANDLE! lib handle 0 exit then
   1 slot LIB-FAILED!
   dlerr reason lib slot LIB-NEXT@ RECURSE ;

\ A LIBRARY path that begins $ORIGIN/ names a file in the running program's
\ own directory, on every target: the rest of the path is the file's bare
\ name, neither empty nor holding `/` or `\`, which LIBRARY checks
\ (CHECK-ORIGIN). The open expands it from the program's own path, never the
\ loader, so its meaning does not depend on glibc; a file that does not open
\ there is E-FFI-DLOPEN naming the expanded path, with no search after it.
\ hb-build places the file beside the program it writes
\ (tools/hb-build-lib.f), from its bundle directory (docs/bootstrap.md
\ "Bundle directory"). LIBRARY makes such a library alone, never part of a
\ chain, so its open needs no walk.
: ORIGIN$ ( -- str ) s" $ORIGIN/" ;

: ORIGIN? ( str -- bool ) ORIGIN$ STR:STARTS-WITH? ;

\ The file a $ORIGIN/ path names: the path past its prefix.
: ORIGIN-FILE$ ( str -- str ) {: path:str :}
   path ORIGIN$ STR:LEN path STR:LEN ORIGIN$ STR:LEN - STR:SLICE ;

\ SELF-PATH ( ^u8 n -- n ) writes the program's path into the n bytes at the
\ address and answers its length, 0 when there is none or it does not fit;
\ SELF-CAP is the room it needs.
HB-TARGET-LINUX? [if]
: SELF-CAP ( -- n ) PATH-CAP ;

: SELF-PATH ( ^u8 n -- n ) {: buf:^ cap:n :}
   s\" /proc/self/exe\z" STR:DATA buf cap >span readlink {: u:n :}
   u 0 < u cap >= or if 0 exit then
   u ;
[then]

HB-TARGET-MACOS? [if]
\ proc_pidpath's PROC_PIDPATHINFO_MAXSIZE: the vnode's full path, which the
\ kernel's executable_path= string, as execve was given it, may not be.
4096 constant SELF-CAP

\ Not OS-PROCESS:OWN-PATH: os-process/posix.f requires this file (:7).
: SELF-PATH ( ^u8 n -- n ) {: buf:^ cap:n :}
   OWN-HANDLE s\" proc_pidpath\z" STR:DATA DLSYM-RAW {: fn:n :}
   fn 0= if 0 exit then
   getpid FFI-BUF !  buf PTR>CELL FFI-BUF CELL + !  cap FFI-BUF 2 cells + !
   FFI-BUF 3 fn ffi-call-n $FFFFFFFF and {: u:n :}
   u cap >= if 0 exit then
   u ;
[then]

HB-TARGET-IOS? [if]
4096 constant SELF-CAP

\ Public dyld entry: uint32_t capacity is in the third scratch cell.
: SELF-PATH ( ^u8 n -- n ) {: buf:^ cap:n :}
   OWN-HANDLE s\" _NSGetExecutablePath\z" STR:DATA DLSYM-RAW {: fn:n :}
   fn 0= if 0 exit then
   buf PTR>CELL FFI-BUF !
   cap FFI-BUF 2 cells + !
   FFI-BUF 2 cells + PTR>CELL FFI-BUF CELL + !
   FFI-BUF 2 fn ffi-call-n $FFFFFFFF and 0<> if 0 exit then
   buf ZLEN ;
[then]

HB-TARGET-WINDOWS? [if]
\ The image's full path, QueryFullProcessImageNameW's, which the boot lays
\ past envp (src/os/windows-x86-64/boot.f) and EXE-PATH$ reads.
: SELF-CAP ( -- n ) EXE-PATH$ STR:LEN ;

: SELF-PATH ( ^u8 n -- n ) {: buf:^ cap:n :}
   EXE-PATH$ {: s:str :}
   s STR:LEN cap > if 0 exit then
   s STR:DATA buf s STR:LEN BYTE-COPY
   s STR:LEN ;
[then]

\ The length of the n bytes' directory, through its last separator; 0 for none.
: DIR-LEN ( ^u8 n -- n ) {: buf:^ n:n :}
   n begin dup 0 > while
      dup 1- buf + c@ {: c:n :}
      c 47 = c 92 = HB-TARGET-WINDOWS? and or if exit then
      1-
   repeat ;

\ The bytes a $ORIGIN/ path of lib expands in: the program's path, the file
\ and a 0 byte.
: ORIGIN-BYTES ( n -- n ) LIB-PATH$ ORIGIN-FILE$ STR:LEN SELF-CAP + 1+ ;

\ lib's file in the program's directory, a 0 byte after it, written at the
\ address; 0 when the program's path is unknown.
: EXPAND ( n ^u8 -- n ) {: lib:n buf:^ :}
   lib LIB-PATH$ ORIGIN-FILE$ {: file:str :}
   buf SELF-CAP SELF-PATH {: u:n :}
   buf u DIR-LEN {: d:n :}
   d 0= if 0 exit then
   file STR:DATA buf d + file STR:LEN BYTE-COPY
   0 buf d + file STR:LEN + c!
   d file STR:LEN + ;

: ORIGIN-NOTE$ ( -- str ) s\" \n  = note: '" ;

: ORIGIN-MID$ ( -- str ) s" ' names a file in the program's own directory" ;

: ORIGIN-HELP$ ( -- str )
   s\" place the file beside the program; hb-build places it from its bundle directory (docs/bootstrap.md \"Bundle directory\")" ;

\ The note carries why, the loader's reason, when it is not 0.
: ORIGIN-LEN ( n str n -- n ) {: why:n path:str lib:n :}
   OPEN-HEAD$ STR:LEN path STR:LEN + 1+
   ORIGIN-NOTE$ STR:LEN + lib LIB-PATH$ STR:LEN + ORIGIN-MID$ STR:LEN +
   why 0 <> if s" : " STR:LEN + why REASON-LEN + then
   ORIGIN-HELP$ STR:LEN HELP-LEN + ;

: ORIGIN-BODY ( n str n ^u8 NUM:alloc-byte-len -- )
   {: why:n path:str lib:n line:^ extent:NUM:alloc-byte-len :}
   line 0 OPEN-HEAD$ PUT path PUT s" '" PUT
   ORIGIN-NOTE$ PUT lib LIB-PATH$ PUT ORIGIN-MID$ PUT nip {: at:n :}
   why 0 <> if line at s" : " PUT why REASON-PUT else at then {: end:n :}
   line end ORIGIN-HELP$ HELP-PUT ERROR-TEXT:TYPE ;

\ The record of lib's failed open of path, the expanded path or, when the
\ program's path is unknown, lib's own.
: ORIGIN-REPORT ( n str n -- )
   {: why:n path:str lib:n :}
   why path lib  why path lib ORIGIN-LEN MEM:BYTES-ALLOC-LEN
   [: ORIGIN-BODY ;] MEM:WITH-BYTES ;

: ORIGIN-OPEN ( n n ^u8 NUM:alloc-byte-len -- n )
   {: dlerr:n lib:n buf:^ extent:NUM:alloc-byte-len :}
   lib 1- {: slot:n :}
   lib buf EXPAND {: u:n :}
   u 0= if
      1 slot LIB-FAILED!  0 lib LIB-PATH$ lib ORIGIN-REPORT  E-FFI-DLOPEN throw
   then
   buf FFI-RTLD-NOW dlerr OPEN-RAW {: handle:n why:n :}
   handle 0 <> if handle slot LIB-HANDLE! handle exit then
   1 slot LIB-FAILED!
   why buf u >str lib ORIGIN-REPORT
   E-FFI-DLOPEN throw ;

\ lib's handle; a failed library throws again without the loader.
: ORIGIN-RESOLVE ( n n -- n )
   {: dlerr:n lib:n :}
   lib 1- {: slot:n :}
   slot LIB-HANDLE@ dup 0 <> if exit then
   drop
   slot LIB-FAILED? if E-FFI-DLOPEN throw then
   dlerr lib  lib ORIGIN-BYTES MEM:BYTES-ALLOC-LEN [: ORIGIN-OPEN ;] MEM:WITH-BYTES ;

\ The handle for lib and the library that holds it. dlerr is the loader's
\ reason function's address, or 0 while that function itself resolves. A walk
\ that opened nothing reports only when it failed an open of its own.
: LIB-RESOLVE ( n n -- n n )
   {: dlerr:n lib:n :}
   lib 0= if OWN-HANDLE 0 exit then
   lib LIB-PATH$ ORIGIN? if dlerr lib ORIGIN-RESOLVE lib exit then
   dlerr 0 0 lib OPEN-WALK {: tried:n handle:n why:n :}
   handle 0 <> if handle tried exit then
   tried 0 <> if why tried lib OPEN-REPORT then
   E-FFI-DLOPEN throw ;

: SYMBOL-HEAD$ ( -- str )
   s" error[E-FFI-DLSYM]: no C symbol '" ;

: PROCESS-HELP$ ( -- str )
   s" name the library that defines it with LIBRARY, or open it with FFI:PROCESS-WIDE" ;

: LIBRARY-HELP$ ( -- str )
   s" check the symbol's spelling against the library's exports" ;

\ lib 0 is the process's own symbols.
: SYMBOL-REPORT ( n n -- ) {: idx:n lib:n :}
   SYMBOL-HEAD$ idx FN-NAME idx NAME-LEN >str
   lib 0= if
      s" ' among the process's symbols" s" " s" " PROCESS-HELP$
      REPORT exit
   then
   s" ' in '" lib LIB-PATH$ s" '" LIBRARY-HELP$ REPORT ;

variable DLERROR-FN-CELL

: DLERROR-FN ( -- n ) DLERROR-FN-CELL @ ;

target
\ The function's address, resolved through its library at its first call. The
\ reason function resolves without one; on POSIX dlerror's library is lib 0.
: FN-RESOLVE ( n -- n ) {: idx:n :}
   idx FN-ADDR@ dup 0 <> if exit then
   drop
   idx FN-LIB@ {: lib:n :}
   idx DLERROR-FN <> lib 0 <> and if DLERROR-FN RECURSE else 0 then
   lib LIB-RESOLVE {: handle:n held:n :}
   handle idx FN-NAME DLSYM-RAW
   dup 0= if idx held SYMBOL-REPORT E-FFI-DLSYM throw then
   dup idx FN-ADDR! ;

\ A lookup gives back errno or the last error as the caller left it: the
\ loader may change it even when it succeeds.
: FN-LOOKUP ( n -- n ) {: idx:n :}
   idx FN-ADDR@ dup 0 <> if exit then
   drop
   errno-cell @ {: saved:u32 :}
   idx FN-RESOLVE {: fn:n :}
   saved errno-cell !
   fn ;

\ The function's address, its cached cell read in line, as a call reads it every
\ time; FN-LOOKUP resolves it only while the cell is 0.
: CALLEE ( n -- n ) {: idx:n :}
   FN-TABLE @ idx FN-ENTRY-BYTES * + FN-ADDR-OFF + CELL-VIEW @
   dup 0 <> if exit then
   drop idx FN-LOOKUP ;
host

public

: NOW ( -- n ) FFI-RTLD-NOW ;

\ FFI:NOW alone is RTLD_LOCAL on Linux, so PROCESS-SYMBOLS cannot see the
\ library; `FFI:NOW FFI:PROCESS-WIDE or` joins its symbols to RTLD_DEFAULT.
\ macOS opens global either way. <dlfcn.h> spells RTLD_GLOBAL 0x100 in glibc,
\ 0x8 on macOS.
: PROCESS-WIDE ( -- n ) HB-TARGET-MACOS? HB-TARGET-IOS? or if $8 else $100 then ;

: >CELL ( ^a -- n ) PTR>CELL ;

\ FFI is the only library code that writes a terminator.
private
\ A 0 byte among the bytes of s would end the C string early.
: NUL-CHECK ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ 0= if E-FFI-NUL throw then loop ;

\ The span's base once u bytes and their 0 fit in it: u < reach, which cannot
\ overflow as u+1 can.
: CSTR-FIT ( n SPAN:span<u8> -- ^u8 )
   {: u s :}
   s SPAN:$ {: buf:str :}
   u buf STR:LEN >= if E-SPAN-CAPACITY throw then
   buf STR:DATA ;

public
: CSTR-ROOM ( n -- n ) 1+ ;

: CSTR! ( n SPAN:span<u8> -- ^u8 )
   {: u s :}
   u s CSTR-FIT {: b :}
   b u >str NUL-CHECK
   0 b u + c!
   b ;

\ Every rejection comes before a byte is written, so a rejected destination keeps
\ what it held.
: CSTR ( str SPAN:span<u8> -- ^u8 )
   {: src:str s :}
   src STR:LEN s CSTR-FIT {: b :}
   src NUL-CHECK
   src s SPAN:COPY
   0 b src STR:LEN + c!
   b ;

private

\ The bytes and their 0 byte are allotted where an entry is declared and never
\ move; the entry's pointer cell reaches them across a save or a link.
: CSTR-ALLOT ( str -- ^u8 )
   {: src:str :}
   src NUL-CHECK
   here BYTE-VIEW {: b:^ :}
   src STR:LEN 1+ allot
   src STR:DATA b src STR:LEN BYTE-COPY
   0 b src STR:LEN + c!
   b ;

: REASON-BODY ( n ^VEC:vector<u8> ^u8 NUM:alloc-byte-len -- )
   {: why:n v:^ line:^ extent:NUM:alloc-byte-len :}
   line line 0 why REASON-PUT >str v VEC:APPEND ;

public

target
: DLOPEN ( ^u8 n -- n ) DLOPEN-RAW ;

\ DLOPEN's handle, or 0 with the loader's reason appended to v: dlerror's
\ text, on Windows `Windows error` and GetLastError's code. The reason function
\ resolves before the open: a loader call between them replaces the reason.
: DLOPEN-REASON ( ^u8 n ^VEC:vector<u8> -- n )
   {: path:^ flags:n v:^ :}
   path flags DLERROR-FN FN-RESOLVE OPEN-RAW {: handle:n why:n :}
   why 0 <> if
      why v why REASON-LEN MEM:BYTES-ALLOC-LEN [: REASON-BODY ;] MEM:WITH-BYTES
   then
   handle ;

: DLSYM ( n ^u8 -- n ) DLSYM-RAW ;
host

\ The file each LIBRARY $ORIGIN/<file> of this image names, given to xt in
\ the order declared; hb-build runs it in the build and places each file
\ beside the program it writes.
: EACH-ORIGIN ( [ str -- ] -- ) {: xt :}
   LIB-N @ 0 ?do
      i 1+ LIB-PATH$ {: path:str :}
      path ORIGIN? if path ORIGIN-FILE$ xt execute then
   loop ;

\ Device apps explicitly declare public system frameworks and dylibs with
\ LIBRARY. The linker records their load commands; FFI uses the same paths.
: EACH-IOS-SYSTEM-LIBRARY ( [ str -- ] -- ) {: xt :}
   LIB-N @ 0 ?do
      i 1+ LIB-PATH$ {: path:str :}
      path s" /System/Library/Frameworks/" STR:STARTS-WITH?
      path s" /usr/lib/" STR:STARTS-WITH? or
      path s" /usr/lib/libSystem.B.dylib" STR:= 0= and
      if path xt execute then
   loop ;

\ The shared C thunk every callback stub branches to: an immutable code address,
\ never a Habu xt.
EXPORT FFI:callback-entry

private

\ ---- the declared-function surface ----------------------------------------

\ Render into the caller's CODEGEN buffer; the caller owns the returned span.
\ A Windows name is MinGW-w64's, lib<base>-<v>.dll.
: LIBRARY-NAME$ ( str n ^n -- str ) {: base:str version:n buf:^ :}
   buf CODEGEN:RESET
   s" lib" buf CODEGEN:APPEND-STRING
   base buf CODEGEN:APPEND-STRING
   HB-TARGET-MACOS? HB-TARGET-IOS? or if
      s" ." buf CODEGEN:APPEND-STRING
      version buf CODEGEN:APPEND-DECIMAL
      s" .dylib" buf CODEGEN:APPEND-STRING
   else HB-TARGET-LINUX? if
      s" .so." buf CODEGEN:APPEND-STRING
      version buf CODEGEN:APPEND-DECIMAL
   else
      s" -" buf CODEGEN:APPEND-STRING
      version buf CODEGEN:APPEND-DECIMAL
      s" .dll" buf CODEGEN:APPEND-STRING
   then then
   buf CODEGEN:CONTENTS ;

: PROCESS ( -- n ) 0 ;

: LIB-INDEX ( str n -- n )
   {: path:str next:n :}
   LIB-N @ 0 ?do
      i LIB-LEN@ path STR:LEN = i LIB-NEXT@ next = and if
         path i LIB-PATH path STR:LEN >str STR:= if i 1+ unloop exit then
      then
   loop
   0 ;

: LIBRARY-PATH-OR ( str n -- n )
   {: path:str next:n :}
   path next LIB-INDEX dup 0<> if exit then drop
   path CSTR-ALLOT {: kept:^ :}
   LIB-NEW
   kept LIB-N @ LIB-PATH-CELL !
   LIB-N @ 1+ LIB-N !
   LIB-N @ {: lib:n :}
   path STR:LEN lib 1- LIB-LEN!
   0 lib 1- LIB-HANDLE!
   0 lib 1- LIB-FAILED!
   next lib 1- LIB-NEXT!
   lib ;

: LIBRARY-PATH ( str -- n ) 0 LIBRARY-PATH-OR ;

target
\ CALL-k ( x1 .. xk n -- n ): entry n's function called with the k integer
\ arguments x1..xk, x1 the first, from the data stack. A FUNCTION: word
\ calls these, never ffi-call-k, which is undefined outside FFI.
: CALL-0 ( n -- n ) CALLEE ffi-call-0 ;
: CALL-1 ( n n -- n ) CALLEE ffi-call-1 ;
: CALL-2 ( n n n -- n ) CALLEE ffi-call-2 ;
: CALL-3 ( n n n n -- n ) CALLEE ffi-call-3 ;
: CALL-4 ( n n n n n -- n ) CALLEE ffi-call-4 ;
: CALL-5 ( n n n n n n -- n ) CALLEE ffi-call-5 ;
: CALL-6 ( n n n n n n n -- n ) CALLEE ffi-call-6 ;
: CALL-7 ( n n n n n n n n -- n ) CALLEE ffi-call-7 ;
: CALL-8 ( n n n n n n n n n -- n ) CALLEE ffi-call-8 ;

\ Apple's block literal carries its C invoke address at byte 16 on ARM64.
\ https://clang.llvm.org/docs/Block-ABI-Apple.html#high-level
\ Only this fixed void (^)(id) shape is exposed, not a raw function address.
HB-TARGET-ARM64? HB-TARGET-IOS? HB-TARGET-MACOS? or and [if]
public
: CALL-OBJECT-BLOCK ( n n -- ) {: block:n object:n :}
   block object block CELL>PTR 16 + LE:U64@ ffi-call-2 drop ;
private
[then]

\ Entry idx's function called through the full ABI, with spill stack cells;
\ spill is the entry's own count, compiled in by the declaration.
: CALL-ABI ( n n -- n ) {: idx:n spill:n :}
   FFI-BUF FFI-FBUF FFI-STACK-BUF spill idx CALLEE ffi-call-abi ;

: CALL-ABI-PTR ( n n -- ^u8 ) CALL-ABI CELL>PTR ;

: CALL-ABI-R ( n n -- r ) {: idx:n spill:n :}
   FFI-BUF FFI-FBUF FFI-STACK-BUF spill idx CALLEE ffi-call-abi-r ;

: CALL-ABI-F32 ( n n -- r )
   CALL-ABI-R IEEE754:F64>BITS $FFFFFFFF and F32:WIDEN ;

\ A struct-returning declaration resolves its function before staging: a
\ first-call dlopen can run constructors that call C through this task's
\ scratch.
: PRE-RESOLVE ( n -- ) FN-LOOKUP drop ;

HB-TARGET-WINDOWS? 0= [if]
\ The two integer result registers, in address order.
: CALL-STRUCT ( n -- n n ) {: idx:n :}
   idx FN-LOOKUP {: fn:n :}
   FFI-BUF FFI-FBUF FFI-STACK-BUF idx FN-SPILL@ FFI-RELOC fn ffi-call-struct ;

: CALL-STRUCT-PTR ( n -- ^u8 ) CALL-STRUCT drop CELL>PTR ;
[then]
HB-TARGET-ARM64? [if]
: CALL-HFA ( n -- n n n n ) {: idx:n :}
   idx FN-LOOKUP {: fn:n :}
   FFI-BUF FFI-FBUF FFI-STACK-BUF idx FN-SPILL@ FFI-RELOC fn ffi-call-hfa ;
[then]
host

: REG-STORE ( n str -- ) {: v:n dst:str :}
   dst STR:LEN 0 ?do v i 8 * rshift >U8 dst STR:DATA i + c! loop ;

\ A by-value record is read at exactly its width: cell k holds bytes
\ 8k..8k+7, little-endian, and the last cell's bytes past len are zero.
: RECORD-CELL ( str n -- n ) {: src:str k:n :}
   0 src STR:LEN k 8 * - 8 min 0 ?do src STR:DATA k 8 * + i + c@ i 8 * lshift or loop ;

: RECORD-WORDS ( n -- n ) 1- 8 / 1+ ;

: RECORD-COPY ( str n -- n )
   {: src:str pay:n :}
   src STR:LEN RECORD-WORDS 0 ?do
      src i RECORD-CELL pay i + cells STACK-VALUE!
   loop
   pay cells FFI-STACK-SLOT PTR>CELL ;

\ STRUCT-ARG staging. A record of 16 bytes or fewer goes whole in consecutive
\ integer registers from reg, or in stack cells from byte offset pos, and so
\ does a larger one on SysV, always in stack cells. A larger one on AAPCS64 is
\ copied into stack cells from cell pay and passed by address in register reg
\ or the stack cell at byte offset pos.
: STRUCT-REGS! ( str n -- ) {: src:str reg:n :}
   src STR:LEN RECORD-WORDS 0 ?do src i RECORD-CELL reg i + VALUE! loop ;

: STRUCT-STACK! ( str n -- )
   {: src:str pos:n :}
   src STR:LEN RECORD-WORDS 0 ?do
      src i RECORD-CELL pos i cells + STACK-VALUE!
   loop ;

: STRUCT-COPY-REG! ( str n n -- ) {: src:str pay:n reg:n :}
   src pay RECORD-COPY reg VALUE!
   reg RELOC-MARK ;

: STRUCT-COPY-STACK! ( str n n -- ) {: src:str pay:n pos:n :}
   src pay RECORD-COPY pos STACK-VALUE!
   FFI-ABI:RELOC-REGS pos 8 / + RELOC-MARK ;

\ An HFA arrives as its contiguous C bytes, but each element occupies
\ its own FP register. A stack-passed HFA keeps its natural byte layout.
: HFA-REGS! ( str n n -- ) {: src:str width:n reg:n :}
   src STR:LEN width / 0 ?do
      src STR:DATA i width * + width >str 0 RECORD-CELL
      reg i + FFI-F32SLOT !
   loop ;

: HFA-STACK! ( str n -- ) {: src:str pos:n :}
   src STR:DATA pos FFI-STACK-AT src STR:LEN BYTE-COPY ;

\ A record of len bytes returned in two registers lands at exactly its width;
\ one larger than 16 bytes is already in place through the hidden pointer.
: STORE-RESULT ( n n n ^u8 -- ) {: lo:n hi:n len:n dst:^ :}
   len 16 > if exit then
   lo dst len 8 min >str REG-STORE
   len 8 > if hi dst 8 + len 8 - >str REG-STORE then ;

\ An entry's identity: no call reads an argument count from its entry. The
\ stored length keeps a prefix or a name holding a 0 byte from matching.
: SAME-FN? ( str n n n -- bool )
   {: name:str lib:n spills:n idx:n :}
   idx FN-LIB@ lib <> if false exit then
   idx FN-SPILL@ spills <> if false exit then
   idx NAME-LEN name STR:LEN <> if false exit then
   name idx FN-NAME name STR:LEN >str STR:= ;

: NAME-STORE ( str n -- ) {: name:str idx:n :}
   name CSTR-ALLOT idx NAME-CELL !
   name STR:LEN idx FN-NAME-LEN-OFF FN-FIELD ! ;

\ The entry of name in library lib with spills, or -1 for none.
: FN-INDEX ( str n n -- n )
   {: name:str lib:n spills:n :}
   FN-N @ 0 ?do
      name lib spills i SAME-FN? if i unloop exit then
   loop
   -1 ;

\ The entry of name in library lib with spills: the existing one, else a new
\ unresolved entry.
: DECLARE-FN ( str n n -- n )
   {: name:str lib:n spills:n :}
   name lib spills FN-INDEX dup 0 >= if exit then drop
   FN-NEW
   FN-N @ {: idx:n :}
   name idx NAME-STORE
   FN-N @ 1+ FN-N !
   spills idx FN-SPILL-OFF FN-FIELD !
   lib idx FN-LIB-OFF FN-FIELD !
   0 idx FN-ADDR!
   idx ;

public
\ n as the C int a foreign call reads or answers: its low 32 bits, sign-extended.
: >I32 ( n -- n )
   $FFFFFFFF and $80000000 xor $80000000 - ;

\ The calling thread's errno, on Windows its last-error code, through the
\ running engine's errno-cell: a cross-build's top level reads the build
\ machine's.
: ERRNO ( -- n ) errno-cell @ ;

\ Sets errno, on Windows the last error, to 0, for a call whose failure only it
\ tells.
: ERRNO-CLEAR ( -- ) 0 errno-cell ! ;

HB-TARGET-WINDOWS? 0= [if]
s" dlerror" PROCESS 0 DECLARE-FN DLERROR-FN-CELL !
[then]

HB-TARGET-WINDOWS? [if]
\ GetLastError is the loader's reason function.
s" GetLastError" s" KERNEL32.dll" LIBRARY-PATH 0 DECLARE-FN DLERROR-FN-CELL !
[then]


\ FUNCTION: - declare a foreign function, get a checked word.
\
\     VERSIONED-LIBRARY z 1,2                 \ libz.so.1, else libz.so.2
\                                             \ (libz.1.dylib on macOS, libz-1.dll on Windows)
\     FUNCTION: CRC-CALL crc32 ( n str -- n ) ;FUNCTION
\     LIBRARY /usr/lib/libSystem.B.dylib      \ a literal, or PROCESS-SYMBOLS (RTLD_DEFAULT)
\     FUNCTION: SQRT-CALL sqrt ( r -- r ) ;FUNCTION
\     FUNCTION: LOCAL-CALL getsockname ( i32 ^u8 ^u8 -- i32 ) ;FUNCTION
\
\ The Habu word name and the C symbol are separate tokens. A symbol is often not
\ a legal Habu name (__errno_location).
\
\ The declared effect becomes the generated word's effect, with `f32` mapped
\ to Habu `r` and `i32` to `n` on either side. A `str` input is two C
\ arguments, its base then its byte length as a C size_t; a clause names an
\ input by its place in the effect. The clauses STRUCT-ARG, STRUCT-RESULT,
\ VARIADIC and READ-ONLY are ordinary words the interpreter runs between the two
\ keywords, so their numbers are literals and comments sit among them.
\ Convert a nominal at the call site: a declaration speaks the C function's own
\ types.
\
\ VERSIONED-LIBRARY, LIBRARY or PROCESS-SYMBOLS selects the library for the
\ declarations that follow. VERSIONED-LIBRARY takes a base name and a
\ comma-separated list of versions, renders the spelling this target
\ loads for each, and the first call opens them in the order written until one
\ opens.
\ LIBRARY takes one literal, an absolute path, an unversioned name or
\ $ORIGIN/<file>, a file in the running program's own directory (ORIGIN$),
\ whose <file> is a bare name, neither empty nor holding `/` or `\`
\ (E-FFI-SYNTAX), and rejects one spelled in another target's convention.
\ THE SELECTION BELONGS TO THE SCOPE THAT STATES IT: the package section or
\ global scope the declarations land in. There is no default: a declaration
\ with no selection in its own scope is E-FFI-LIBRARY, so a file cannot inherit
\ a library an earlier file selected and resolve its symbols through that
\ handle's dependency tree.
\
\ The result is the call's, at the C prototype's width: `n` (or a widening
\ token) for a cell-wide integer (`size_t`, `ssize_t`, `off_t`, an address kept
\ as a number, and `long` on Linux and macOS), `i32` for a C `int` (an enum,
\ `pid_t`, `kern_return_t`) and a Windows `long`, `u32` for an `unsigned int`
\ (`mach_port_t`) and a Windows `unsigned long`, `r` for C double, `f32` for C
\ float, `^u8` for a foreign-owned address, or nothing, which drops the return
\ cell. A 32-bit result fills only the low half of the return register and no
\ target's C ABI defines the high half, so a C `int` declared `n` can read -1
\ as $FFFFFFFF. `i32` sign-extends the low half and reads `n` to the checker,
\ which has no signed 32-bit type; `u32` masks it and keeps its own type.
\
\ `bytes STRUCT-RESULT` declares a C struct of `bytes`, any positive count,
\ returned by value. The last input is a `^u8` to caller-owned storage of at
\ least `bytes` that must not alias memory the callee reaches; it is no C
\ argument, and the output row is empty. AAPCS64 permits integer, pointer or
\ mixed members, excluding an HFA (one to four members of one float type) or
\ an HVA (one to four 8- or 16-byte vectors), which return in v0-v3.
\ SysV permits naturally aligned
\ integer and pointer members with alignment at most 8, excluding floating,
\ packed and over-aligned records. A byte count cannot establish these classes.
\ Up to 8 bytes return in x0 or rax and 9..16 in x0/x1 or rax/rdx, stored at
\ exactly `bytes`. C writes a larger record through x8 or rdi, so its storage
\ is aligned as the C record is. A `create … allot` block is cell-aligned;
\ a record holding a 16-byte aligned member needs 16. A record of 16 bytes or
\ fewer is stored a byte at a time, at any address.
\ The destination counts as an input, a str counting two; the C arguments are
\ placed as STRUCT-ARG's are.
\
\ `idx bytes STRUCT-ARG` declares input idx, a `^u8`, the address of a C
\ struct of `bytes`, any positive count, passed by value: one C argument,
\ read at exactly `bytes` when the call is staged, so the callee never sees
\ the source. The record has the same member restrictions as STRUCT-RESULT.
\ A struct call places its other inputs as any call does. The stack cells,
\ copies and alignment padding share the staging cells, rejected past them at
\ ;FUNCTION (E-FFI-ARITY). AAPCS64 also excludes, because a byte count cannot
\ reveal them, records aligned beyond 16 bytes and 16-byte aligned ones of 16
\ bytes or fewer: Apple arm64 may start such a record in an odd register like
\ any other, but on the stack it starts at a 16-byte aligned slot, so after
\ nine longs an ordinary 16-byte record is at SP+8 and a 16-byte aligned one at
\ SP+16. It combines with STRUCT-RESULT:
\     FUNCTION: DEPARSE pg_query_deparse_protobuf ( ^u8 ^u8 -- )
\        0 16 STRUCT-ARG  16 STRUCT-RESULT
\     ;FUNCTION
\
\ On AAPCS64, idx count width HFA-ARG names a homogeneous float or double
\ record from a ^u8 input, and count width HFA-RESULT writes such a result
\ into the final ^u8 input. Count is 1..4 and width 4 or 8. Its declared
\ shape determines FP register assignment independently of its byte count.
\
\ A float result reads only the low 32 bits of its FP slot and widens to Habu
\ `r`. Variadic positions use C default promotions, so declare a promoted float
\ as `r`, never `f32`.
\ A scalar input past its kind's registers takes the next 8-byte stack slot,
\ the value in its low bytes; Apple arm64 packs a fixed one at its C width and
\ alignment and puts every variadic input in a slot.
\
\ `READ-ONLY` declares that the function changes no file, process or signal and
\ nothing another process sees; it may write this process's own memory. The
\ checker takes it on trust, as it does the effect.
\
\ ;FUNCTION builds the declared word with define-word: its
\ effect from the types read where the declaration stands, its body from
\ literals and the words found here, which no word of the declaring package
\ can capture.

private

\ Each C argument but a record takes at most one 8-byte stack slot, so ARG-MAX
\ arguments fit FFI's stack buffer.
FFI-ABI:STACK-CELLS constant ARG-MAX
\ The longest type text IN-TOKEN or OUT-TOKEN records, nullable<u8>, fits.
$10 constant TYPE-CAP
6 constant X86-INT-REG-MAX                \ SysV rdi, rsi, rdx, rcx, r8, r9
8 constant WINDOWS-ARG-MAX                \ the Windows seam's ffi-call-8
4 constant WINDOWS-REGS                   \ rcx, rdx, r8, r9

\ An input's kind: a cell, a `^u8`, an `r`, an `f32` or a `nullable<u8>`.
public
0 constant K-VALUE
2 constant K-FLOAT
private
1 constant K-POINTER
3 constant K-FLOAT32
4 constant K-NULLABLE
5 constant K-HFA32
6 constant K-HFA64

public

\ An input type's C size in bytes.
: TYPE-SIZE ( str -- n )
   {: s:str :}
   s s" u8" STR:= s s" char" STR:= or if 1 exit then
   s s" u16" STR:= if 2 exit then
   s s" u32" STR:= s s" i32" STR:= or s s" f32" STR:= or if 4 exit then
   8 ;

private

0 constant R-NONE
1 constant R-VALUE
2 constant R-FLOAT
3 constant R-POINTER
4 constant R-I32
5 constant R-U32
6 constant R-FLOAT32
7 constant R-U16
8 constant R-U8
9 constant R-I64
10 constant R-ADDR

\ C-REG: every argument an integer cell CALL-k passes, in registers on POSIX;
\ the result not a float.
0 constant C-REG
1 constant C-ABI
2 constant C-ABI-R
3 constant C-STRUCT

CODEGEN:BUFFER LIB-NAME

\ One declaration's working state: a declaration word writes each cell before
\ it reads it. Outside the open state every cell rests at zero and every buffer
\ holds nothing, and the token cells and buffers rest outside every declaration
\ word. Each word that can write one keeps this on every exit, a throw included
\ (KEEP-REST); a throw while a declaration stays open keeps that declaration. A
\ buffer grows to the token it holds.
DYNAMIC-BUFFER NAME-BUF u8
DYNAMIC-BUFFER SYM-BUF u8
DYNAMIC-BUFFER TOK-BUF u8
DYNAMIC-BUFFER BASE-BUF u8
variable NAME-U
variable SYM-U
variable TOK-U
variable BASE-U

create ARG-KIND ARG-MAX cells allot
create ARG-WIDTH ARG-MAX cells allot          \ each input's C width in bytes
create ARG-REG ARG-MAX cells allot
create ARG-SBYTES ARG-MAX cells allot         \ STRUCT-ARG's record width; 0 when none
create ARG-PAY ARG-MAX cells allot            \ planned: a large record's first copy cell
\ Each effect input's type as DECLARED-EFFECT reads it, a str's at its base;
\ empty at a str's length, which the effect does not name.
create ARG-TEXT ARG-MAX TYPE-CAP * allot
create ARG-TEXT-U ARG-MAX cells allot
variable ARG-N
variable RES-KIND
variable RES-NULLABLE                      \ 1 for a nullable<u8> result
variable VAR-START
variable STRUCT-BYTES                      \ STRUCT-RESULT's record width; 0 when none
variable HFA-RESULT-WIDTH                  \ 4 or 8 for an HFA, 0 for ordinary records
variable READS                             \ 1 once READ-ONLY is declared
create RES-TEXT TYPE-CAP allot             \ the result's type as DECLARED-EFFECT reads it
variable RES-TEXT-U
variable CUR-LIB
\ skipped: the driver cannot tell what the declaration holds, so its clauses
\ are ignored and it closes without a plan. The load never skips or leaves.
\ left: the run decides how it closes, from source the driver cannot read.
ENUM decl-state closed open skipped left ;ENUM
TYPED-VARIABLE DECL decl-state
TYPED-VARIABLE OPENER str
: CLOSED! ( -- )
   construct decl-state closed DECL !  s" " OPENER ! ;
CLOSED!
SCRATCH-VARIABLE SCOPE-WID   \ the wordlist LIBRARY/PROCESS-SYMBOLS was stated in
SCRATCH-VARIABLE SCOPE-SET

: OPEN? ( -- bool )
   DECL @ MATCH decl-state
      closed OF false ENDOF
      open OF true ENDOF
      skipped OF false ENDOF
      left OF false ENDOF
   ;MATCH ;

\ The token cells a library selection shares with a declaration, at rest.
: REST-TOKENS ( -- )
   TOK-BUF-RELEASE BASE-BUF-RELEASE
   0 TOK-U ! 0 BASE-U ! ;

: REST ( -- )
   NAME-BUF-RELEASE SYM-BUF-RELEASE
   TYPE-CAP 0 ?do 0 RES-TEXT i + c! loop
   0 NAME-U ! 0 SYM-U ! 0 RES-TEXT-U !
   REST-TOKENS
   ARG-MAX TYPE-CAP * 0 ?do 0 ARG-TEXT i + c! loop
   ARG-MAX 0 ?do
      0 ARG-KIND i cells + ! 0 ARG-WIDTH i cells + !
      0 ARG-REG i cells + !
      0 ARG-SBYTES i cells + ! 0 ARG-PAY i cells + !
      0 ARG-TEXT-U i cells + !
   loop
   0 ARG-N ! 0 RES-KIND ! 0 RES-NULLABLE !
   0 VAR-START ! 0 STRUCT-BYTES ! 0 HFA-RESULT-WIDTH ! 0 READS ! ;

: KEEP-REST ( R [ R -- S ] -- S )
   [: OPEN? if REST-TOKENS else REST then ;] finally ;

\ The loader runs this on a declaration still open when its file ends.
: DISCARD ( -- )
   CLOSED!  REST ;

\ ---- a bad declaration's rejection ----------------------------------------
\ A rejection is SYNTAX-OPEN or ARITY-OPEN, its message, then HELP-STOP with the
\ fix, which places the record at the token read last. The stop abandons the
\ open declaration, so the next FUNCTION: in the file is not rejected for it.
: STOP-REJECTION ( -- )
   OPEN? if CLOSED then  CLOSED!
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: HELP-END ( str -- )
   {: h:str :}
   REJECTION:HELP  h REJECTION:EMIT-STR  STOP-REJECTION ;

public

: SYNTAX-OPEN ( -- )
   s" E-FFI-SYNTAX" REJECTION:OPEN ;

: ARITY-OPEN ( -- )
   s" E-FFI-ARITY" REJECTION:OPEN ;

: HELP-STOP ( str -- )
   DEFINER-PLACE HELP-END ;

: SYNTAX-REJECT ( str str -- )
   {: m:str h:str :}
   SYNTAX-OPEN  m REJECTION:EMIT-STR  h HELP-STOP ;

private

\ ---- the declaration token stream -----------------------------------------
\ Tokens come from the caller's source, and a span lasts while the source's
\ line is read, so every token is copied as it is read and every comparison
\ reads the copy. A declaration's effect is on its line, so its types are
\ read from their spans.

: TOK$ ( -- str )
   0 TOK-BUF TOK-U @ >str ;

: TOK! ( str -- ) {: s:str :}
   s STR:LEN 0= if
      s" the line ended before the declaration did"
      s" write FUNCTION: NAME symbol ( inputs -- output ) on one line"
      SYNTAX-REJECT
   then
   s STR:LEN TOK-BUF-RESERVE
   s STR:DATA 0 TOK-BUF s STR:LEN BYTE-COPY
   s STR:LEN TOK-U ! ;

: TOK@ ( [ -- str ] -- )
   execute TOK! ;

: TOK-SPAN ( [ -- str ] -- str )
   execute dup TOK! ;

: TOK-IS? ( str -- bool )
   TOK$ STR:= ;

: NAME! ( -- )
   TOK$ {: s:str :}
   s STR:LEN NAME-BUF-RESERVE
   s STR:DATA 0 NAME-BUF s STR:LEN BYTE-COPY
   s STR:LEN NAME-U ! ;

: SYM! ( -- )
   TOK$ {: s:str :}
   s STR:LEN SYM-BUF-RESERVE
   s STR:DATA 0 SYM-BUF s STR:LEN BYTE-COPY
   s STR:LEN SYM-U ! ;

\ The base's length before a target's suffix in it: `.dylib` or `.so` at its
\ end, else `.so.` within it; its whole length when it holds none.
: SUFFIX-CUT ( str -- n ) {: s:str :}
   s s" .dylib" STR:ENDS-WITH? if s STR:LEN 6 - exit then
   s s" .so" STR:ENDS-WITH? if s STR:LEN 3 - exit then
   s s" .so." STR:FIND-SUB MATCH option
      none OF s STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ The base the source spells t is copied out of the token buffer because
\ reading the version token overwrites it.
: BASE! ( str -- ) {: t:str :}
   TOK$ {: s:str :}
   s SUFFIX-CUT {: cut:n :}
   cut s STR:LEN < if
      s" E-FFI-LIBRARY" REJECTION:OPEN
      s" the base `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" ` is already spelled for a target" REJECTION:EMIT-STR
      t SRCLOC:TOKEN$ >str REJECTION:KEPT REJECTION:AT  s" a target's suffix" REJECTION:EMIT-STR
      REJECTION:HELP  s" give VERSIONED-LIBRARY the bare name, `" REJECTION:EMIT-STR
      s STR:DATA cut >str REJECTION:EMIT-STR  96 REJECTION:EMIT1  STOP-REJECTION
   then
   s STR:LEN BASE-BUF-RESERVE
   s STR:DATA 0 BASE-BUF s STR:LEN BYTE-COPY
   s STR:LEN BASE-U ! ;

: >VERSION ( str -- n )
   STR:PARSE-POS MATCH option
      none OF
         s" a library version is not a number"
         s" write versions as numbers split by commas: VERSIONED-LIBRARY z 1,2"
         SYNTAX-REJECT
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ The name the base and version make, held in LIB-NAME until the next is made.
: VERSION-NAME$ ( n -- str ) {: version:n :}
   0 BASE-BUF BASE-U @ >str version LIB-NAME LIBRARY-NAME$ ;

\ Rejects the version's name, at the base the source spells t, when it is
\ longer than a path can be.
: CHECK-NAME ( str n -- ) {: t:str version:n :}
   version VERSION-NAME$ {: name:str :}
   name STR:LEN PATH-CAP > if
      s" E-FFI-SYNTAX" s" the library name made from this base is longer than a path holds"
      t SRCLOC:TOKEN$ >str REJECTION:KEPT s" too long" REJECTION:OPEN-AT
      PATH-CAP s" bytes" REJECTION:LIMIT
      s" found" REJECTION:NOTE  name STR:LEN REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
      s" name" REJECTION:NOTE  name REJECTION:EMIT-STR
      s" shorten the base name, so `lib`, the base, the target's suffix and a version fit the limit"
      HELP-END
   then ;

\ The list's libraries, made from the last version to the first; the answer
\ is the first version's. Every name is checked before a library is added.
: VERSION-LIBS ( str str -- n )
   {: t:str list:str :}
   list [char] , STR:INDEX-OF MATCH option
      none OF list STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: cut:n :}
   list STR:DATA cut >str >VERSION {: version:n :}
   t version CHECK-NAME
   cut list STR:LEN = if 0 else t list STR:DATA cut + 1+ list STR:LEN cut - 1- >str RECURSE then {: next:n :}
   version VERSION-NAME$ next LIBRARY-PATH-OR ;

\ ---- the declared effect ---------------------------------------------------

: ARG-KIND@ ( n -- n ) {: i:n :} ARG-KIND i cells + @ ;
: ARG-WIDTH@ ( n -- n )
   {: i:n :}
   ARG-WIDTH i cells + @ ;
: ARG-REG@ ( n -- n ) {: i:n :} ARG-REG i cells + @ ;
: ARG-SBYTES@ ( n -- n ) {: i:n :} ARG-SBYTES i cells + @ ;
: ARG-SBYTES! ( n n -- ) {: v:n i:n :} v ARG-SBYTES i cells + ! ;
: ARG-PAY@ ( n -- n ) {: i:n :} ARG-PAY i cells + @ ;
: ARG-PAY! ( n n -- ) {: v:n i:n :} v ARG-PAY i cells + ! ;

: ARG-TEXT$ ( n -- str ) {: i:n :}
   ARG-TEXT i TYPE-CAP * +  ARG-TEXT-U i cells + @ >str ;

\ Records the type text of the input ARG+ added last.
: IN-TEXT ( str -- ) {: s:str :}
   ARG-N @ 1 - {: i:n :}
   s STR:DATA ARG-TEXT i TYPE-CAP * + s STR:LEN BYTE-COPY
   s STR:LEN ARG-TEXT-U i cells + ! ;

: RES-TEXT! ( str -- ) {: s:str :}
   s STR:DATA RES-TEXT s STR:LEN BYTE-COPY
   s STR:LEN RES-TEXT-U ! ;

: INPUTS-FULL ( -- )
   ARITY-OPEN
   s" a FUNCTION: declaration has at most " REJECTION:EMIT-STR
   ARG-MAX REJECTION:EMIT-U
   s"  inputs, C's limit (C17 5.2.4.1), a str counting two" REJECTION:EMIT-STR
   s" call it through a C function that takes the inputs in a record"
   HELP-STOP ;

: ARG+ ( n n -- )
   {: kind:n width:n :}
   ARG-N @ ARG-MAX >= if INPUTS-FULL then
   kind ARG-KIND ARG-N @ cells + !
   width ARG-WIDTH ARG-N @ cells + !
   0 ARG-N @ ARG-SBYTES!
   ARG-N @ 1 + ARG-N ! ;

\ A pointer is `^u8`, a byte span: a token that opens with `^` names one.
: PTR-TOK? ( -- bool )
   TOK$ {: t:str :}
   t STR:DATA t STR:LEN 1 min >str s" ^" STR:= ;

\ Rejects a pointer token other than `^u8`.
: PTR-TAIL ( -- )
   s" ^u8" TOK-IS? 0= if
      s" expected 'u8' after '^'"
      s" declare a pointer as ^u8, a byte span, whatever C points at"
      SYNTAX-REJECT
   then ;

\ The integer types and addr an input or an output keeps as spelled.
: SCALAR? ( -- bool )
   s" n" TOK-IS? s" i64" TOK-IS? or s" cell" TOK-IS? or
   s" addr" TOK-IS? or s" u8" TOK-IS? or s" u16" TOK-IS? or
   s" u32" TOK-IS? or s" char" TOK-IS? or ;

\ A declaration spells the C prototype's types; a role, a bool, an enum or a
\ sum is Habu's, so the caller converts it.
: TYPE-REJECT ( str str -- )
   {: w:str l:str :}
   SYNTAX-OPEN  s" '" REJECTION:EMIT-STR  TOK$ REJECTION:EMIT-STR
   s" ' is not " REJECTION:EMIT-STR  w REJECTION:EMIT-STR
   s"  type: " REJECTION:EMIT-STR  w REJECTION:EMIT-STR
   s"  is " REJECTION:EMIT-STR  l REJECTION:EMIT-STR
   s" declare the C prototype's type and convert the value where the word is called"
   HELP-STOP ;

: IN-REJECT ( -- )
   s" an input"
   s" ^u8, str, f32, r, i32, nullable<u8>, n, i64, cell, addr, u8, u16, u32 or char"
   TYPE-REJECT ;

: OUT-REJECT ( -- )
   s" an output"
   s" ^u8, f32, i32, nullable<u8>, r, n, i64, cell, addr, u8, u16, u32 or char"
   TYPE-REJECT ;

\ Each type is read where it is written, so a rejected one names its token;
\ DECLARED-EFFECT reads the recorded text again.
: IN-TOKEN ( str -- )
   {: s:str :}
   s TYPE-SIZE {: size:n :}
   PTR-TOK? if
      PTR-TAIL  s EFFECT:READ-TYPE drop
      K-POINTER size ARG+ s" ^u8" IN-TEXT exit
   then
   s" str" TOK-IS? if
      s EFFECT:READ-TYPE drop
      K-POINTER 8 ARG+ s" str" IN-TEXT
      K-VALUE 8 ARG+ s" " IN-TEXT exit
   then
   s" f32" TOK-IS? if
      K-FLOAT32 size ARG+ s" r" IN-TEXT exit
   then
   s" i32" TOK-IS? if
      K-VALUE size ARG+ s" n" IN-TEXT exit
   then
   s" nullable<u8>" TOK-IS? if
      s EFFECT:READ-TYPE drop
      K-NULLABLE size ARG+ s IN-TEXT exit
   then
   s" r" TOK-IS? SCALAR? or 0= if IN-REJECT then
   s EFFECT:READ-TYPE drop
   s" r" TOK-IS? if K-FLOAT else K-VALUE then size ARG+
   s IN-TEXT ;

: SCALAR-KIND ( -- n )
   s" u32" TOK-IS? if R-U32 exit then
   s" u16" TOK-IS? if R-U16 exit then
   s" u8" TOK-IS? s" char" TOK-IS? or if R-U8 exit then
   s" i64" TOK-IS? if R-I64 exit then
   s" addr" TOK-IS? if R-ADDR exit then
   R-VALUE ;

: OUT-TOKEN ( str -- )
   {: s:str :}
   RES-KIND @ R-NONE <> if
      s" a FUNCTION: declaration has at most one output"
      s" C returns one value: return the others through ^u8 inputs C writes"
      SYNTAX-REJECT
   then
   PTR-TOK? if
      PTR-TAIL  s EFFECT:READ-TYPE drop
      s" ^u8" RES-TEXT! R-POINTER RES-KIND ! exit
   then
   s" f32" TOK-IS? if s" r" RES-TEXT! R-FLOAT32 RES-KIND ! exit then
   s" i32" TOK-IS? if s" n" RES-TEXT! R-I32 RES-KIND ! exit then
   s" nullable<u8>" TOK-IS? s" r" TOK-IS? or SCALAR? or 0= if
      OUT-REJECT
   then
   s EFFECT:READ-TYPE drop  s RES-TEXT!
   s" nullable<u8>" TOK-IS? if R-POINTER RES-KIND ! 1 RES-NULLABLE ! exit then
   s" r" TOK-IS? if R-FLOAT RES-KIND ! exit then
   SCALAR-KIND RES-KIND ! ;

: INPUTS ( [ -- str ] -- )
   {: src :}
   begin
      src TOK-SPAN
      s" --" TOK-IS? if drop exit then
      s" )" TOK-IS? if
         s" expected '--' before ')'"
         s" write the effect as ( inputs -- output ), '--' even with no output"
         SYNTAX-REJECT
      then
      IN-TOKEN
   again ;

: OUTPUTS ( [ -- str ] -- )
   {: src :}
   begin
      src TOK-SPAN
      s" )" TOK-IS? if drop exit then
      s" --" TOK-IS? if
         s" a second '--' in the effect"
         s" write one '--', between the inputs and the output"
         SYNTAX-REJECT
      then
      OUT-TOKEN
   again ;

: EFFECT ( [ -- str ] -- )
   {: src :}
   src TOK@
   s" (" TOK-IS? 0= if
      s" expected '(' after the C symbol"
      s" write FUNCTION: NAME symbol ( inputs -- output ) ;FUNCTION"
      SYNTAX-REJECT
   then
   src INPUTS
   src OUTPUTS ;

\ ---- which call the declaration rides --------------------------------------

: STAGING-FULL ( -- )
   ARITY-OPEN
   s" a struct call stages at most " REJECTION:EMIT-STR
   FFI-ABI:STACK-CELLS REJECTION:EMIT-U
   s"  cells of stack inputs and record copies" REJECTION:EMIT-STR
   s" pass the large records by address through a C function"
   HELP-STOP ;

: FLOAT-KIND? ( n -- bool )
   {: kind:n :}
   kind K-FLOAT = kind K-FLOAT32 = or ;

: HFA-KIND? ( n -- bool ) dup K-HFA32 = swap K-HFA64 = or ;
: HFA-WIDTH ( n -- n ) K-HFA32 = if 4 else 8 then ;

: ALIGN-UP ( n n -- n )
   {: v:n a:n :}
   v a + 1- a / a * ;

\ Whether input i is variadic when the variadic inputs start at start, -1
\ for none.
: VARIADIC? ( n n -- bool )
   {: i:n start:n :}
   start 0 >= i start >= and ;

: SYSV? ( -- bool ) HB-TARGET-X86-64? HB-TARGET-WINDOWS? 0= and ;
: MS-X64? ( -- bool ) HB-TARGET-X86-64? HB-TARGET-WINDOWS? and ;
: APPLE-ARM64? ( -- bool ) HB-TARGET-ARM64? HB-TARGET-MACOS? HB-TARGET-IOS? or and ;

: INT-REGS ( -- n )
   SYSV? if X86-INT-REG-MAX exit then
   HB-TARGET-ARM64? if REG-MAX exit then
   E-FFI-LIBRARY throw ;

: RESULT-REGS ( n -- n )
   16 > SYSV? and if 1 exit then
   0 ;

: SLOT-BYTES ( n bool -- n )
   {: size:n var:bool :}
   APPLE-ARM64? var 0= and if size exit then
   8 ;

\ Places an input of bytes at the next stack offset aligned to them, at most
\ 8, and answers the offset past it and its place.
: SPILL-ARG ( n n n n -- n n n n )
   {: int:n flt:n off:n bytes:n :}
   off bytes 8 min ALIGN-UP {: at:n :}
   int flt at bytes + at 1+ negate ;

public

\ Places a scalar input of kind, C size and var past int and flt registers and
\ off stack bytes, as C places a callback's too; answers them and its place.
: PLACE-SCALAR ( n n n n n bool -- n n n n )
   {: int:n flt:n off:n kind:n size:n var:bool :}
   size var SLOT-BYTES {: bytes:n :}
   APPLE-ARM64? var and if int flt off bytes SPILL-ARG exit then
   kind FLOAT-KIND? if
      flt REG-MAX < if int flt 1+ off flt exit then
   else
      int INT-REGS < if int 1+ flt off int exit then
   then
   int flt off bytes SPILL-ARG ;

private

\ Check remaining cells before multiplying a record's width, so a sum of
\ payloads cannot wrap into a plan that fits.
: SPILL-RECORD ( n n n n -- n n n n )
   {: int:n flt:n off:n words:n :}
   off 8 ALIGN-UP {: at:n :}
   FFI-ABI:STACK-CELLS at 8 / - words < if
      int flt FFI-ABI:STACK-CELLS 1+ cells at 1+ negate exit
   then
   int flt at words cells SPILL-ARG ;

: PLACE-RECORD ( n n n n -- n n n n )
   {: int:n flt:n off:n bytes:n :}
   bytes RECORD-WORDS {: words:n :}
   bytes 16 <= int words + INT-REGS <= and if
      int words + flt off int exit
   then
   SYSV? if int else INT-REGS then
   flt off words SPILL-RECORD ;

\ AAPCS64 allocates the whole homogeneous aggregate to consecutive SIMD
\ registers, or exhausts NSRN and places it on the stack. Apple's fixed
\ stack arguments use natural alignment/width, the generic ABI rounds to 8.
: PLACE-HFA ( n n n n n -- n n n n )
   {: int:n flt:n off:n kind:n bytes:n :}
   kind HFA-WIDTH {: width:n :}
   bytes width / {: count:n :}
   flt count + REG-MAX <= if int flt count + off flt exit then
   APPLE-ARM64? if
      off width ALIGN-UP {: at:n :}
      int REG-MAX at bytes + at 1+ negate exit
   then
   off 8 ALIGN-UP {: at:n :}
   int REG-MAX at bytes 8 ALIGN-UP + at 1+ negate ;

\ The call rule: places one C argument of kind and C size, a record of sbytes
\ (0 for none), variadic or not, past int integer and flt float registers and
\ off stack bytes, and answers them past it and its place.
: PLACE-NEXT ( n n n n n n bool -- n n n n )
   {: int:n flt:n off:n kind:n size:n sbytes:n var:bool :}
   kind HFA-KIND? if int flt off kind sbytes PLACE-HFA exit then
   sbytes 0 > sbytes 16 <= SYSV? or and if
      int flt off sbytes PLACE-RECORD exit
   then
   int flt off kind size var PLACE-SCALAR ;

\ Places argc inputs in argument order, after the registers a larger result
\ reserves: input i's kind, C size and record bytes at cell i of kinds, sizes
\ and sbytes, each place into regs. Answers the integer registers, float
\ registers and stack bytes taken.
: PLAN-IN-ORDER ( ^n ^n ^n n n n ^n -- n n n )
   {: kinds:^ sizes:^ sbytes:^ argc:n start:n result:n regs:^ :}
   result RESULT-REGS 0 0 argc 0 ?do
      kinds i cells + @ sizes i cells + @ sbytes i cells + @
      i start VARIADIC? PLACE-NEXT
      regs i cells + !
   loop ;

: PLACE-COPY ( n n -- n n ) {: pos:n bytes:n :}
   bytes 16 <= if pos 0 exit then
   pos 1+ 2 / 2 * {: pay:n :}
   \ A width past the capacity left makes the plan unfit at once, so no sum of
   \ payloads can wrap.
   FFI-ABI:STACK-CELLS pay - 8 * bytes < if
      FFI-ABI:STACK-CELLS 1+ pay exit
   then
   pay bytes RECORD-WORDS + pay ;

\ Places each larger record's copy from stack cell pos into pays, and answers
\ the cells past the last.
: PLAN-COPIES ( ^n ^n n n ^n -- n )
   {: kinds:^ sbytes:^ argc:n pos:n pays:^ :}
   pos argc 0 ?do
      kinds i cells + @ HFA-KIND? if 0 else sbytes i cells + @ PLACE-COPY then
      pays i cells + !
   loop ;

\ The plan of argc C arguments, variadic from start (-1 for none), into regs
\ and pays. Answers the float registers and the stack cells taken.
: PLAN-INPUTS ( ^n ^n ^n n n n ^n ^n -- n n )
   {: kinds:^ sizes:^ sbytes:^ argc:n start:n result:n regs:^ pays:^ :}
   kinds sizes sbytes argc start result regs PLAN-IN-ORDER rot drop {: flt:n off:n :}
   off 8 ALIGN-UP 8 / {: pos:n :}
   SYSV? if flt pos exit then
   flt kinds sbytes argc pos pays PLAN-COPIES ;

: PLAN-ROOM ( n -- )
   {: stk:n :}
   stk FFI-ABI:STACK-CELLS <= if exit then
   STAGING-FULL ;

: C-ARGS ( -- n )
   ARG-N @ STRUCT-BYTES @ 0 > if 1- then ;

: RECORDS? ( -- bool )
   false ARG-N @ 0 ?do i ARG-SBYTES@ 0 > or loop ;

: CALL-KIND ( n n -- n )
   {: flt:n stk:n :}
   RES-KIND @ R-FLOAT = RES-KIND @ R-FLOAT32 = or if C-ABI-R exit then
   stk 0 > flt 0 > or if C-ABI exit then
   C-REG ;

\ ---- what a Windows call takes -----------------------------------------------
\ A Windows declaration takes no record by value, which is rejected at
\ ;FUNCTION. Up to eight integer arguments with an integer or pointer result
\ ride CALL-k, the seam placing them under the Microsoft x64 convention. Any
\ other call is staged for ffi-call-abi(-r) by position: argument k < 4 at
\ slot k of FFI-BUF or FFI-FBUF by its kind, a variadic float at both, and
\ the rest in stack slots in order.

\ The effect's place of C argument idx; a str's length is at its str's.
: ARG-PLACE ( n -- n ) {: idx:n :}
   -1 idx 1+ 0 ?do ARG-TEXT-U i cells + @ 0 <> if 1+ then loop ;

\ Opens the rejection at the token read last; the found text follows.
: WINDOWS-OPEN ( str str str -- )
   {: code:str m:str want:str :}
   code REJECTION:OPEN  m REJECTION:EMIT-STR  DEFINER-PLACE
   s" expected" REJECTION:NOTE  want REJECTION:EMIT-STR
   s" found" REJECTION:NOTE ;

: INPUT-AT ( n -- ) {: idx:n :}
   s" the input at place " REJECTION:EMIT-STR  idx ARG-PLACE REJECTION:EMIT-U ;

: WINDOWS-PROCESS ( -- )
   CUR-LIB @ PROCESS <> if exit then
   s" E-FFI-LIBRARY" s" Windows has no process-wide symbols"
   s" a DLL selected with LIBRARY" WINDOWS-OPEN
   s" PROCESS-SYMBOLS" REJECTION:EMIT-STR
   s" name the DLL with LIBRARY, e.g. LIBRARY KERNEL32.dll" HELP-END ;

: WINDOWS-RECORD ( n -- ) {: idx:n :}
   s" E-FFI-SYNTAX" s" a Windows call takes no record by value"
   s" scalar and pointer inputs" WINDOWS-OPEN
   idx INPUT-AT  s" , a record of " REJECTION:EMIT-STR
   idx ARG-SBYTES@ REJECTION:EMIT-U  s"  bytes (STRUCT-ARG)" REJECTION:EMIT-STR
   s" call a C function that takes the record's address" HELP-END ;

: WINDOWS-RESULT ( -- )
   STRUCT-BYTES @ 0 <= if exit then
   s" E-FFI-SYNTAX" s" a Windows call returns no record by value"
   s" a scalar or pointer result" WINDOWS-OPEN
   s" a record of " REJECTION:EMIT-STR  STRUCT-BYTES @ REJECTION:EMIT-U
   s"  bytes (STRUCT-RESULT)" REJECTION:EMIT-STR
   s" call a C function that writes the record through a ^u8" HELP-END ;

: FLOAT-INPUTS ( -- n )
   0 ARG-N @ 0 ?do i ARG-KIND@ FLOAT-KIND? if 1+ then loop ;

public

\ Win64's place of the argument at position i.
: WINDOWS-PLACE ( n -- n )
   {: i:n :}
   i WINDOWS-REGS < if i else i WINDOWS-REGS - cells 1+ negate then ;

private

: WINDOWS-PLAN ( -- n n )
   WINDOWS-PROCESS
   ARG-N @ 0 ?do i ARG-SBYTES@ 0 > if i WINDOWS-RECORD then loop
   WINDOWS-RESULT
   FLOAT-INPUTS  C-ARGS WINDOWS-ARG-MAX -  CALL-KIND {: kind:n :}
   kind C-REG = if 0 C-REG exit then
   C-ARGS 0 ?do i WINDOWS-PLACE ARG-REG i cells + ! loop
   C-ARGS WINDOWS-REGS - 0 max  kind ;

\ Answers the stack cells the call takes and the call it rides.
: PLAN-CALL ( -- n n )
   MS-X64? if WINDOWS-PLAN exit then
   ARG-KIND ARG-WIDTH ARG-SBYTES C-ARGS VAR-START @ STRUCT-BYTES @ ARG-REG ARG-PAY
   PLAN-INPUTS {: flt:n stk:n :}
   STRUCT-BYTES @ 0 > RECORDS? or if
      stk PLAN-ROOM
      stk C-STRUCT exit
   then
   stk  flt stk CALL-KIND ;

\ ---- the built definition -------------------------------------------------

\ The type of argument I's local, by its kind.
: LOCAL-TYPE ( n -- EFFECT:type ) {: i:n :}
   i ARG-KIND@ K-VALUE = if EFFECT:N exit then
   i ARG-KIND@ dup K-POINTER = swap HFA-KIND? or if s" u8" EFFECT:NAMED EFFECT:PTR exit then
   i ARG-KIND@ K-NULLABLE = if s" nullable<u8>" EFFECT:READ-TYPE exit then
   s" r" EFFECT:NAMED ;

\ One local per argument, in order; answers the
\ first one's index, argument I's being it + I.
: LOCALS ( -- n )
   s" {:" EFFECT:KEYWORD
   0 LOCAL-TYPE EFFECT:LOCAL
   ARG-N @ 1 ?do i LOCAL-TYPE EFFECT:LOCAL drop loop
   s" :}" EFFECT:KEYWORD ;

: STAGE-VALUE ( n -- ) {: i:n :}
   i ARG-REG@ literal postpone VALUE! ;

: STAGE-FLOAT ( n -- ) {: i:n :}
   i ARG-REG@ literal
   MS-X64? i VAR-START @ VARIADIC? and if
      postpone FLOAT-BOTH! exit
   then
   postpone FLOAT! ;

: STAGE-FLOAT32 ( n -- ) {: i:n :}
   i ARG-REG@ literal postpone FLOAT32! ;

: STAGE-POINTER ( n -- ) {: i:n :}
   i ARG-REG@ literal postpone POINTER! ;

: STACK-POS ( n -- )
   {: i:n :}
   i ARG-REG@ negate 1- literal ;

\ C promotes a variadic integer narrower than an int, so its slot is written
\ whole.
: STAGE-INT-SPILL ( n -- )
   {: i:n :}
   i VAR-START @ VARIADIC? if postpone STACK-VALUE! exit then
   i ARG-WIDTH@ {: width:n :}
   width 1 = if postpone STACK-U8! exit then
   width 2 = if postpone STACK-U16! exit then
   width 4 = if postpone STACK-U32! exit then
   postpone STACK-VALUE! ;

: STAGE-SPILL ( n -- ) {: i:n :}
   i ARG-KIND@ K-NULLABLE = if postpone NULLABLE>CELL then
   i STACK-POS
   i ARG-KIND@ K-FLOAT = if postpone STACK-FLOAT! exit then
   i ARG-KIND@ K-FLOAT32 = if postpone STACK-FLOAT32! exit then
   i ARG-KIND@ K-POINTER = if postpone STACK-POINTER! exit then
   i STAGE-INT-SPILL ;

: STAGE-REG ( n -- ) {: i:n :}
   i ARG-KIND@ K-FLOAT = if i STAGE-FLOAT exit then
   i ARG-KIND@ K-FLOAT32 = if i STAGE-FLOAT32 exit then
   i ARG-KIND@ K-VALUE = if i STAGE-VALUE exit then
   i ARG-KIND@ K-NULLABLE = if postpone NULLABLE>CELL i STAGE-VALUE exit then
   i STAGE-POINTER ;

: STAGE-ONE ( n -- ) {: i:n :}
   i ARG-REG@ 0 < if i STAGE-SPILL exit then
   i STAGE-REG ;

: STAGE ( -- )
   ARG-N @ 0 ?do ARG-N @ i 1+ - STAGE-ONE loop ;

: CALL-WORD ( n -- )
   {: kind:n :}
   RES-KIND @ R-FLOAT32 = if postpone CALL-ABI-F32 exit then
   kind C-ABI-R = if postpone CALL-ABI-R exit then
   RES-KIND @ R-POINTER = if postpone CALL-ABI-PTR exit then
   postpone CALL-ABI ;

\ The deepest ^u8 or nullable<u8> argument's index, ARG-N when none is.
: FIRST-ADDRESS ( -- n )
   ARG-N @ 0 ?do
      i ARG-KIND@ K-POINTER = i ARG-KIND@ K-NULLABLE = or if i unloop exit then
   loop
   ARG-N @ ;

\ Leaves every argument a cell: from FIRST-ADDRESS's up each is bound to a
\ local and pushed back, an address as its cell; those below get no local.
: ARG-CELLS ( -- )
   FIRST-ADDRESS {: first:n :}
   first ARG-N @ = if exit then
   s" {:" EFFECT:KEYWORD
   first LOCAL-TYPE EFFECT:LOCAL {: base:n :}
   ARG-N @ first 1+ ?do i LOCAL-TYPE EFFECT:LOCAL drop loop
   s" :}" EFFECT:KEYWORD
   ARG-N @ first ?do
      i first - base + EFFECT:LOCAL@
      i ARG-KIND@ K-POINTER = if postpone PTR>CELL then
      i ARG-KIND@ K-NULLABLE = if postpone NULLABLE>CELL then
   loop ;

\ Appends CALL-k for argc arguments: a POSIX C-REG call has at most INT-REGS,
\ a Windows call WINDOWS-ARG-MAX.
: REG-CALL-WORD ( n -- ) {: argc:n :}
   argc 0 = if postpone CALL-0 exit then
   argc 1 = if postpone CALL-1 exit then
   argc 2 = if postpone CALL-2 exit then
   argc 3 = if postpone CALL-3 exit then
   argc 4 = if postpone CALL-4 exit then
   argc 5 = if postpone CALL-5 exit then
   argc 6 = if postpone CALL-6 exit then
   argc 7 = if postpone CALL-7 exit then
   postpone CALL-8 ;

\ A C-REG call's body: its arguments as cells in order, then CALL-k of
\ entry slot; a pointer result is the cell CELL>PTR retypes.
: REG-BODY ( n -- ) {: slot:n :}
   ARG-CELLS
   slot literal
   ARG-N @ REG-CALL-WORD
   RES-KIND @ R-POINTER = if postpone CELL>PTR then ;

\ ---- the entry this declaration takes --------------------------------------

\ A library name spelled in another target's convention is rejected where it
\ is stated, not at the first call in whatever module declared it. A rendered
\ name passes by construction.
: TARGET-HELP$ ( -- str )
   HB-TARGET-LINUX? if
      s" name it with VERSIONED-LIBRARY, which spells it for linux" exit
   then
   HB-TARGET-MACOS? HB-TARGET-IOS? or if
      s" name it with VERSIONED-LIBRARY, which spells it for macos" exit
   then
   HB-TARGET-WINDOWS? if
      s" name it with VERSIONED-LIBRARY, which spells it for windows, or by the DLL's file name" exit
   then
   E-FFI-LIBRARY throw ;

\ The rejection's tail naming the system whose convention spells path.
: SPELLED$ ( str -- str )
   s" .dylib" STR:ENDS-WITH? if s" ' is spelled for macOS" exit then
   s" ' is spelled for Linux" ;

: BASENAME ( str -- str ) {: path:str :}
   0 path STR:LEN 0 ?do path STR:DATA i + c@ [char] / = if drop i 1+ then loop
   {: start:n :} path STR:DATA start + path STR:LEN start - >str ;

: FOREIGN-SPELLING? ( str -- bool )
   BASENAME {: path:str :}
   HB-TARGET-MACOS? HB-TARGET-IOS? or if
      path s" .dylib" STR:ENDS-WITH? if false exit then
      path s" .so" STR:ENDS-WITH? path s" .so." STR:CONTAINS? or exit
   then
   HB-TARGET-LINUX? if
      path s" .dylib" STR:ENDS-WITH? exit
   then
   HB-TARGET-WINDOWS? if
      path s" .so" STR:ENDS-WITH? path s" .dylib" STR:ENDS-WITH? or
      path s" .so." STR:CONTAINS? or exit
   then
   E-FFI-LIBRARY throw ;

\ A path in another target's spelling.
: SPELLING-REJECT ( str -- ) {: path:str :}
   s" E-FFI-LIBRARY" REJECTION:OPEN
   s" library '" REJECTION:EMIT-STR  path REJECTION:EMIT-STR
   path SPELLED$ REJECTION:EMIT-STR
   TARGET-HELP$ HELP-STOP ;

: CHECK-SPELLING ( str -- ) {: path:str :}
   path FOREIGN-SPELLING? if path SPELLING-REJECT then ;

\ A $ORIGIN/ path's file is a bare name: not empty, and holding no separator
\ of any target, so it names a file in the program's own directory.
: BARE-FILE? ( str -- bool ) {: file:str :}
   file STR:LEN 0 >
   file s" /" STR:CONTAINS? 0= and
   file s" \" STR:CONTAINS? 0= and ;

: CHECK-ORIGIN ( str -- ) {: path:str :}
   path ORIGIN-FILE$ BARE-FILE? if exit then
   SYNTAX-OPEN  s" library '" REJECTION:EMIT-STR  path REJECTION:EMIT-STR
   s" ': the file after $ORIGIN/ must be a bare name in the program's directory"
   REJECTION:EMIT-STR
   path SRCLOC:TOKEN$ >str REJECTION:KEPT REJECTION:AT
   s" not a bare file name" REJECTION:EMIT-STR
   s" write $ORIGIN/ then the file's name alone, with no directory, and place the file beside the program"
   HELP-END ;

\ A path stands where `LIBRARY` read it. One the source does not hold, which a
\ caller passed, stands at the token being run, and its bytes are not read.
: CHECK-PATH ( str -- ) {: path:str :}
   path STR:LEN 0= if
      s" E-FFI-SYNTAX" s" the library path is empty"
      SRCLOC:TOKEN$ >str s" expected a library path after this" REJECTION:OPEN-AT
      s" write the library's path or file name after LIBRARY, on its line"
      HELP-END
   then
   path STR:LEN PATH-CAP > if
      SYNTAX-OPEN  s" the library path is longer than a path can be" REJECTION:EMIT-STR
      path SRCLOC:TOKEN$ >str REJECTION:KEPT REJECTION:AT  s" too long" REJECTION:EMIT-STR
      PATH-CAP s" bytes" REJECTION:LIMIT
      s" found" REJECTION:NOTE  path STR:LEN REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
      s" name the library by its file name, which the loader searches for"
      HELP-END
   then
   path ORIGIN? if path CHECK-ORIGIN then
   path CHECK-SPELLING ;

: SLOT ( n -- n )
   {: stk:n :}
   0 SYM-BUF SYM-U @ >str CUR-LIB @ stk DECLARE-FN ;

\ A declared C full-register result carries every bit, not a pointer proof.
CAST: RESULT>ADDR ( n -- addr )

\ A niche value's zero cell is none, so `some` of the returned cell reads NULL as none.
\ No target's C ABI defines the register bits above a u8, u16 or u32 result.
: RESULT-TAIL ( -- )
   RES-NULLABLE @ 0<> if postpone NULLABLE:SOME exit then
   RES-KIND @ R-NONE = if postpone drop exit then
   RES-KIND @ R-I32 = if postpone >I32 exit then
   RES-KIND @ R-U32 = if postpone >U32 exit then
   RES-KIND @ R-U16 = if postpone >U16 exit then
   RES-KIND @ R-U8 = if postpone >U8 exit then
   RES-KIND @ R-I64 = if postpone >I64 exit then
   RES-KIND @ R-ADDR = if postpone RESULT>ADDR then ;

: STAGE-RECORD ( n -- ) {: i:n :}
   i ARG-SBYTES@ literal postpone >str
   i ARG-KIND@ HFA-KIND? if
      i ARG-REG@ 0 < if i STACK-POS postpone HFA-STACK! exit then
      i ARG-KIND@ HFA-WIDTH literal i ARG-REG@ literal postpone HFA-REGS! exit
   then
   i ARG-SBYTES@ 16 <= SYSV? or if
      i ARG-REG@ 0 < if i STACK-POS postpone STRUCT-STACK! exit then
      i ARG-REG@ literal postpone STRUCT-REGS! exit
   then
   i ARG-PAY@ literal
   i ARG-REG@ 0 < if i STACK-POS postpone STRUCT-COPY-STACK! exit then
   i ARG-REG@ literal postpone STRUCT-COPY-REG! ;

: STAGE-C-ARG ( n n -- ) {: base:n i:n :}
   i base + EFFECT:LOCAL@
   i ARG-SBYTES@ 0 > if i STAGE-RECORD exit then
   i ARG-REG@ 0 < if i STAGE-SPILL exit then
   i STAGE-REG ;

\ The STRUCT-RESULT width, then its destination, the last argument.
: DEST ( n -- ) {: base:n :}
   STRUCT-BYTES @ literal
   ARG-N @ 1- base + EFFECT:LOCAL@ ;

: STAGE-DEST ( n -- ) {: base:n :}
   HFA-RESULT-WIDTH @ 0<> STRUCT-BYTES @ 16 <= or if exit then
   ARG-N @ 1- base + EFFECT:LOCAL@
   SYSV? if 0 else 8 then literal postpone POINTER! ;

HB-TARGET-ARM64? [if]
\ The primitive returns the raw bits of v0-v3. Emit only the stores for
\ the declared elements, from last to first; unused registers are dropped.
: HFA-RESULT-BODY ( n -- ) {: base:n :}
   HFA-RESULT-WIDTH @ {: width:n :}
   STRUCT-BYTES @ width / {: count:n :}
   postpone CALL-HFA
   4 count ?do postpone drop loop
   count 0 ?do
      ARG-N @ 1- base + EFFECT:LOCAL@
      count i - 1- width * literal postpone +
      width literal postpone >str postpone REG-STORE
   loop ;
[then]
HB-TARGET-ARM64? 0= [if]
: HFA-RESULT-BODY ( n -- ) drop E-FFI-LIBRARY throw ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: STRUCT-BODY ( n -- ) {: slot:n :}
   LOCALS {: base:n :}
   slot literal postpone PRE-RESOLVE
   SYSV? 0= if postpone RELOC-CLEAR then
   C-ARGS 0 ?do base i STAGE-C-ARG loop
   base STAGE-DEST
   slot literal
   HFA-RESULT-WIDTH @ 0<> if base HFA-RESULT-BODY else
      STRUCT-BYTES @ 0 > if
         postpone CALL-STRUCT base DEST postpone STORE-RESULT exit
      then
      RES-KIND @ R-FLOAT = if slot FN-SPILL@ literal postpone CALL-ABI-R exit then
      RES-KIND @ R-FLOAT32 = if slot FN-SPILL@ literal postpone CALL-ABI-F32 exit then
      RES-KIND @ R-POINTER = if
         postpone CALL-STRUCT-PTR RESULT-TAIL exit
      then
      postpone CALL-STRUCT postpone drop
      RESULT-TAIL
   then ;
[then]

\ An effect node ends with the load that made it, so the effect is built here
\ from the recorded texts, never kept from the FUNCTION: line.
: DECLARED-EFFECT ( -- EFFECT:type )
   EFFECT:EMPTY
   ARG-N @ 0 ?do
      i ARG-TEXT$ dup STR:LEN 0 <> if EFFECT:READ-TYPE EFFECT:IN else drop then
   loop
   RES-KIND @ R-NONE = if exit then
   RES-TEXT RES-TEXT-U @ >str EFFECT:READ-TYPE EFFECT:OUT ;

\ Splits a str based at argument B into ^u8 n; a generated body takes no
\ >r, so the one-cell arguments above it wait in a `{:` group.
: SPLIT-ARG ( n -- ) {: b:n :}
   b ARG-TEXT$ s" str" STR:= 0= if exit then
   b 2 + {: top:n :}
   top ARG-N @ = if postpone str> exit then
   s" {:" EFFECT:KEYWORD
   top LOCAL-TYPE EFFECT:LOCAL {: base:n :}
   ARG-N @ top 1+ ?do i LOCAL-TYPE EFFECT:LOCAL drop loop
   s" :}" EFFECT:KEYWORD
   postpone str>
   ARG-N @ top - 0 ?do base i + EFFECT:LOCAL@ loop ;

\ The effect takes a str as one value and the stages after it take each
\ argument as one cell, so each str is split, the topmost first.
: SPLIT-STRS ( -- )
   ARG-N @ 0 ?do ARG-N @ i 1+ - SPLIT-ARG loop ;

\ A staged call has stk, its spilled stack cells, compiled in.
: SCALAR-BODY ( n n n -- )
   {: stk:n kind:n slot:n :}
   kind C-REG = if
      slot REG-BODY  RESULT-TAIL  postpone ; exit
   then
   STAGE
   slot literal
   stk literal
   kind CALL-WORD
   RESULT-TAIL
   postpone ; ;

HB-TARGET-WINDOWS? 0= [if]
\ A struct call reads its spill count from its entry.
: BODY ( n n n -- )
   {: stk:n kind:n slot:n :}
   SPLIT-STRS
   kind C-STRUCT = if slot STRUCT-BODY postpone ; exit then
   stk kind slot SCALAR-BODY ;
[then]

HB-TARGET-WINDOWS? [if]
\ No Windows call is a struct call: a record result is rejected.
: BODY ( n n n -- ) SPLIT-STRS SCALAR-BODY ;
[then]

\ An FFI word binds the target's OS, so a cross-build never runs it on its host.
: EMIT ( n n -- )
   {: stk:n kind:n :}
   stk SLOT {: slot:n :}
   data-base SECTION-CELL + @ {: sec:n :}
   1 data-base SECTION-CELL + !
   0 NAME-BUF NAME-U @ >str DECLARED-EFFECT define-word
   sec data-base SECTION-CELL + !
   \ NO-ACTS reaches the checker this file was compiled with, the running one only
   \ in an engine; ACTS-OFF reaches the running one, as a build needs.
   READS @ NO-ACTS !
   [: stk kind slot BODY ;] catch {: rc:n :}
   0 NO-ACTS !
   rc 0<> if rc throw then
   READS @ 0 <> if ACTS-OFF then ;

\ The selection scope is the current wordlist, not the loading file:
\ INCLUDE-PATH names the last file opened, so every consumer would share one
\ identity. A wordlist is saved and restored with the package scope and
\ separates two consumers whose requires end at one file. A selection belongs
\ to the source load that made it, and a wordlist id holds only in the process
\ that made it, so both cells are scratch: every saved program, a cross-built
\ one included, starts with none.
: RECORD-SCOPE ( -- )
   get-current SCOPE-WID !
   1 SCOPE-SET ! ;

\ The record is placed at the declaration's FUNCTION: token, which the
\ declaration was read past.
: SCOPE-REJECT ( str -- )
   {: m:str :}
   OPENER @ dup STR:DATA swap STR:LEN SRCLOC:TOKEN!
   s" E-FFI-LIBRARY" REJECTION:OPEN  m REJECTION:EMIT-STR
   s" select one before it in its own package section, or at top level for a top-level declaration, with LIBRARY, VERSIONED-LIBRARY or PROCESS-SYMBOLS"
   HELP-STOP ;

: CHECK-SCOPE ( -- )
   SCOPE-SET @ 0= if s" FUNCTION: with no library selected" SCOPE-REJECT then
   get-current SCOPE-WID @ <> if
      s" the library selected last belongs to another package section or to top level"
      SCOPE-REJECT
   then ;

: CLOSE-STATE ( -- bool )
   DECL @ MATCH decl-state
      closed OF
         s" ;FUNCTION with no declaration open"
         s" open one with FUNCTION: NAME symbol ( inputs -- output )"
         SYNTAX-REJECT
      ENDOF
      open OF true ENDOF
      skipped OF false ENDOF
      left OF false ENDOF
   ;MATCH
   CLOSED! ;

: LEFT! ( -- )
   construct decl-state left DECL !
   s" " OPENER ! ;

\ The token that opened the declaration still open or skipped, as its reader
\ gave it; empty when none is.
: OPENER$ ( -- str ) OPENER @ ;

\ The read-head transition from the FUNCTION: token at SRCLOC:TOKEN$: answers the
\ name token, which `named` gets once the declaration is read, before it opens.
: READ-FUNCTION ( [ -- str ] [ str -- ] -- str )
   {: src named :}
   SRCLOC:TOKEN$ >str {: t:str :}
   [: OPEN? if
         OPENER$ s" ;FUNCTION" t SOURCE-ROOT:UNCLOSED
         CLOSED  CLOSED!
         EXIT-STATUS:REJECTED REJECTION:STOP
      then
      CLOSED!
      0 ARG-N ! -1 VAR-START ! 0 STRUCT-BYTES ! 0 HFA-RESULT-WIDTH ! 0 READS !
      R-NONE RES-KIND ! 0 RES-NULLABLE !
      src TOK-SPAN NAME!
      src TOK@ SYM!
      src EFFECT
      dup named execute
      construct decl-state open DECL !  t OPENER ! ;] KEEP-REST ;

EXPORT PROVIDED-XT:DEF-TARGET

public

\ Read before its library is checked, so an unreadable one is a syntax record;
\ a taken name is rejected at its source token before anything opens.
: OPEN-FUNCTION ( -- )
   SRCLOC:TOKEN$ >str [: ;] NESTED-REJECT
   [: parse-name ;]
   [: DEF-TARGET drop drop ;]
   READ-FUNCTION drop
   OPENER$ s" ;FUNCTION" ['] DISCARD OPENED
   CHECK-SCOPE ;

\ The word and its entry are made only here, after the plan's rejections, so a
\ rejected declaration leaves no half-built word.
: CLOSE-FUNCTION ( -- )
   [: CLOSE-STATE if CLOSED PLAN-CALL EMIT then ;] KEEP-REST ;

private

\ The close transition without the word: the plan and its rejections run.
: PLAN-FUNCTION ( -- )
   [: CLOSE-STATE if PLAN-CALL 2drop then ;] KEEP-REST ;

\ Sent by a driver that cannot tell what the declaration holds.
: SKIP-FUNCTION ( -- )
   [: DECL @ MATCH decl-state
         closed OF ENDOF
         open OF construct decl-state skipped DECL ! ENDOF
         skipped OF ENDOF
         left OF ENDOF
      ;MATCH ;] KEEP-REST ;

\ Sent by a driver after a stretch that may close or open a declaration: how it
\ closes is left to the run.
: LEAVE-FUNCTION ( -- )
   [: LEFT! ;] KEEP-REST ;

\ Sent by a driver after rendered text: the text may close the open declaration,
\ and the load rejects text that ends with one it opened.
: LEAVE-OPEN-FUNCTION ( -- )
   [: DECL @ MATCH decl-state
         closed OF ENDOF
         open OF LEFT! ENDOF
         skipped OF LEFT! ENDOF
         left OF ENDOF
      ;MATCH ;] KEEP-REST ;

: ABANDON-FUNCTION ( -- )
   [: CLOSED! ;] KEEP-REST ;

\ The texts DECLARED-EFFECT reads, in its order, with -- before the output.
: DECLARED-TEXTS ( [ str -- ] -- )
   {: put :}
   ARG-N @ 0 ?do
      i ARG-TEXT$ dup STR:LEN 0 <> if put execute else drop then
   loop
   s" --" put execute
   RES-KIND @ R-NONE = if exit then
   RES-TEXT RES-TEXT-U @ >str put execute ;

: NOT-OPEN ( -- )
   s" a clause outside a FUNCTION: declaration"
   s" write the clause between FUNCTION: and ;FUNCTION" SYNTAX-REJECT ;

: CLAUSE? ( -- bool )
   DECL @ MATCH decl-state
      closed OF NOT-OPEN ENDOF
      open OF true ENDOF
      skipped OF false ENDOF
      left OF false ENDOF
   ;MATCH ;

: STRUCT-VARIADIC ( -- )
   s" a struct call with VARIADIC"
   s" a struct call has no variadic arguments: declare a fixed effect"
   SYNTAX-REJECT ;

: NO-INPUT ( -- )
   s" the clause names no input of the declaration"
   s" name an input by its place in the effect, the first 0" SYNTAX-REJECT ;

: NOT-SPAN ( -- )
   s" the clause names an input that is not ^u8"
   s" name a ^u8 input" SYNTAX-REJECT ;

: TAKEN ( -- )
   s" a second clause names the same input"
   s" give a ^u8 input one STRUCT-ARG, or make it STRUCT-RESULT's destination, not both"
   SYNTAX-REJECT ;

: DEST-TAKEN ( -- )
   s" the clause names STRUCT-RESULT's destination, the last input"
   s" name another input: C writes the result record to the last one"
   SYNTAX-REJECT ;

\ The effect's input at place as an index into the ARG- arrays, a str's at its
\ base; ARG-N past the last.
: PLACE>ARG ( n -- n ) {: place:n :}
   place 0 < if place exit then
   place ARG-N @ 0 ?do
      ARG-TEXT-U i cells + @ 0 <> if
         dup 0= if drop i unloop exit then
         1-
      then
   loop
   drop ARG-N @ ;

\ The effect's input count, a str one.
: EFFECT-INPUTS ( -- n )
   0 ARG-N @ 0 ?do ARG-TEXT-U i cells + @ 0 <> if 1+ then loop ;

: CLAUSE-TARGET ( n -- ) {: idx:n :}
   idx 0 < idx ARG-N @ >= or if NO-INPUT then
   idx ARG-TEXT$ s" ^u8" STR:= 0= if NOT-SPAN then
   idx ARG-SBYTES@ 0 <> if TAKEN then
   STRUCT-BYTES @ 0 <> idx ARG-N @ 1- = and if DEST-TAKEN then ;

: VARIADIC-TWICE ( -- )
   s" a second VARIADIC"
   s" declare VARIADIC once, with the count of fixed inputs" SYNTAX-REJECT ;

: FIXED-RANGE ( -- )
   s" VARIADIC's fixed count is not from 1 to the inputs declared"
   s" write n VARIADIC with n the inputs before the first variadic one"
   SYNTAX-REJECT ;

: VARIADIC-F32 ( -- )
   s" an f32 variadic argument"
   s" C promotes a variadic float to double: declare it r" SYNTAX-REJECT ;

: VARIADIC-CLAUSE ( n -- ) {: fixed:n :}
   CLAUSE? 0= if exit then
   VAR-START @ -1 <> if VARIADIC-TWICE then
   STRUCT-BYTES @ 0 <> RECORDS? or if STRUCT-VARIADIC then
   fixed 1 < fixed EFFECT-INPUTS > or if FIXED-RANGE then
   fixed PLACE>ARG {: start:n :}
   ARG-N @ start ?do
      i ARG-KIND@ K-FLOAT32 = if VARIADIC-F32 then
   loop
   start VAR-START ! ;

: RESULT-CHECK ( n -- ) {: bytes:n :}
   STRUCT-BYTES @ 0 <> if
      s" a second STRUCT-RESULT" s" declare STRUCT-RESULT once" SYNTAX-REJECT
   then
   bytes 0 <= if
      s" STRUCT-RESULT's byte count is not positive"
      s" write n STRUCT-RESULT with n the record's size in bytes" SYNTAX-REJECT
   then
   RES-KIND @ R-NONE <> if
      s" STRUCT-RESULT with a declared output"
      s" declare no output: C writes the record to the last input" SYNTAX-REJECT
   then ;

: STRUCT-RESULT-CLAUSE ( n -- ) {: bytes:n :}
   CLAUSE? 0= if exit then
   bytes RESULT-CHECK
   VAR-START @ -1 <> if STRUCT-VARIADIC then
   ARG-N @ 0= if
      s" STRUCT-RESULT with no input to write to"
      s" declare the record's address as the last input, a ^u8" SYNTAX-REJECT
   then
   ARG-N @ 1- CLAUSE-TARGET
   bytes STRUCT-BYTES ! ;

\ The struct call returns two integer registers, so a float result has no shape here.
: STRUCT-ARG-CLAUSE ( n n -- ) {: place:n bytes:n :}
   CLAUSE? 0= if exit then
   place PLACE>ARG {: idx:n :}
   idx CLAUSE-TARGET
   bytes 0 <= if
      s" STRUCT-ARG's byte count is not positive"
      s" write idx n STRUCT-ARG with n the record's size in bytes" SYNTAX-REJECT
   then
   VAR-START @ -1 <> if STRUCT-VARIADIC then
   RES-KIND @ R-FLOAT = RES-KIND @ R-FLOAT32 = or if
      s" STRUCT-ARG with a float result"
      s" the struct call returns integer registers: declare an integer result" SYNTAX-REJECT
   then
   bytes idx ARG-SBYTES! ;

: HFA-CHECK ( n n -- ) {: count:n width:n :}
   HB-TARGET-ARM64? 0= if
      s" homogeneous floating aggregates require ARM64"
      s" use an AAPCS64 target" SYNTAX-REJECT
   then
   count 1 < count 4 > or width 4 <> width 8 <> and or if
      s" invalid homogeneous floating aggregate shape"
      s" name 1 to 4 elements of width 4 or 8 bytes" SYNTAX-REJECT
   then
   VAR-START @ -1 <> if STRUCT-VARIADIC then ;

: HFA-ARG-CLAUSE ( n n n -- ) {: place:n count:n width:n :}
   CLAUSE? 0= if exit then
   count width HFA-CHECK
   place PLACE>ARG {: idx:n :}
   idx CLAUSE-TARGET
   width 4 = if K-HFA32 else K-HFA64 then ARG-KIND idx cells + !
   count width * idx ARG-SBYTES! ;

: HFA-RESULT-CLAUSE ( n n -- ) {: count:n width:n :}
   CLAUSE? 0= if exit then
   count width HFA-CHECK
   count width * STRUCT-RESULT-CLAUSE
   width HFA-RESULT-WIDTH ! ;

: READ-ONLY-CLAUSE ( -- )
   CLAUSE? 0= if exit then
   READS @ 0 <> if
      s" a second READ-ONLY" s" declare READ-ONLY once" SYNTAX-REJECT
   then
   1 READS ! ;

\ VERSIONED-LIBRARY's next operand from src, copied; with none left the record
\ stands at the token read last, which why labels.
: LIB-OPERAND ( [ -- str ] str -- str ) {: src why:str :}
   src execute {: s:str :}
   s STR:LEN 0= if
      s" VERSIONED-LIBRARY" s" a base and a version list"
      SRCLOC:TOKEN$ >str why REJECTION:MISSING-OPERAND
      s" write the base and its versions after VERSIONED-LIBRARY, as `VERSIONED-LIBRARY z 1,2`"
      REJECTION:EMIT-STR  STOP-REJECTION
   then
   s TOK!  s ;

public

: SET-VARIADIC ( n -- ) [: VARIADIC-CLAUSE ;] KEEP-REST ;
: SET-STRUCT-RESULT ( n -- ) [: STRUCT-RESULT-CLAUSE ;] KEEP-REST ;
: SET-STRUCT-ARG ( n n -- ) [: STRUCT-ARG-CLAUSE ;] KEEP-REST ;
: SET-HFA-ARG ( n n n -- ) [: HFA-ARG-CLAUSE ;] KEEP-REST ;
: SET-HFA-RESULT ( n n -- ) [: HFA-RESULT-CLAUSE ;] KEEP-REST ;
: SET-READ-ONLY ( -- ) [: READ-ONLY-CLAUSE ;] KEEP-REST ;

: SELECT-LIBRARY ( str -- ) {: path:str :}
   path [: CHECK-PATH ;] KEEP-REST
   path LIBRARY-PATH CUR-LIB !
   RECORD-SCOPE ;

: SELECT-VERSIONED-LIBRARY ( -- )
   [: parse-name ;] {: src :}
   [: src s" no base follows" LIB-OPERAND dup BASE!
      src s" no version list follows" LIB-OPERAND drop TOK$ VERSION-LIBS CUR-LIB !
      RECORD-SCOPE ;]
   KEEP-REST ;

: SELECT-PROCESS ( -- )
   PROCESS CUR-LIB !
   RECORD-SCOPE ;

global

\ The declaration keywords are global: a package word ending in a colon cannot
\ be reached through a qualifier, and a declarer reads bare from any package
\ anyway. All three parse the live input stream, which their ( -- ) rows do
\ not model, so they are top-level-interpret-only.
: LIBRARY ( -- )
   parse-name FFI:SELECT-LIBRARY ;
parses: LIBRARY 1

: VERSIONED-LIBRARY ( -- )
   FFI:SELECT-VERSIONED-LIBRARY ;
parses: VERSIONED-LIBRARY 2

: PROCESS-SYMBOLS ( -- )
   FFI:SELECT-PROCESS ;

: FUNCTION: ( -- )
   FFI:OPEN-FUNCTION ;
INTRINSIC-TOP-ONLY INTRINSIC

: VARIADIC ( n -- ) FFI:SET-VARIADIC ;

: STRUCT-RESULT ( n -- ) FFI:SET-STRUCT-RESULT ;

: STRUCT-ARG ( n n -- ) FFI:SET-STRUCT-ARG ;

: HFA-ARG ( n n n -- ) FFI:SET-HFA-ARG ;
: HFA-RESULT ( n n -- ) FFI:SET-HFA-RESULT ;

: READ-ONLY ( -- ) FFI:SET-READ-ONLY ;

: ;FUNCTION ( -- )
   FFI:CLOSE-FUNCTION ;
INTRINSIC-TOP-ONLY INTRINSIC

;package
