\ link-band.f - the shadow emissions a program's roots reach, or every one for
\ an engine. A native link lays them after the kernel in NATIVE's code buffer
\ (LAYOUT) and places them at TEXT-VA plus their offset there; an engine link
\ lays the emissions of the words its hot list names first (HOT-WORDS). Words
\ visible only inside LINKER but HOT-WORDS.

require src/core/exit-status.f
require src/lib/hashmap.f
require src/habu/fnv.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/target.f
require src/compiler/binding.f
require src/compiler/native/dict.f
require src/compiler/native/shadow.f
require src/arch/arm64/icode.f
require src/arch/arm64/link.f
require src/habu/link-kernel.f
require src/arch/wasm/link-kernel.f
require src/arch/wasm/link-site.f
require src/arch/x86-64/link.f
require src/compiler/native/emission.f
require src/habu/link-code.f

package LINKER
private

\ Emission e's byte offset in NATIVE's code buffer, -1 when it is not placed.
DYNAMIC-BUFFER OFFSETS n
: OFFSET@ ( n -- n ) OFFSETS @ ;

\ Emission e's defer trailer: the host dispatch cell it names, 0 for none (LAYOUT).
DYNAMIC-BUFFER TRAILERS n
2 cells constant TRAILER-BYTES

\ Emission e's copy word, whose steps trailer follows its code, -1 for none (LAYOUT).
DYNAMIC-BUFFER STEPPED n

\ A copy word's steps trailer, its addresses mapped (MAPPED-STEPS).
DYNAMIC-BUFFER STEPS-OUT u8

\ Emission e's units past its first, whose trailer follows its code and other
\ trailer, 0 for none (LAYOUT); the trailer's bytes (PLACE-UNITS).
DYNAMIC-BUFFER UNITS-K n
DYNAMIC-BUFFER UNITS-OUT u8

\ The band's first byte, where the kernel ends, and the byte after its last (LAYOUT).
variable BAND-AT
variable BAND-END

\ The host-entry table over HM: a shadow record's host entry to the record.
DYNAMIC-BUFFER ENTRY-KEYS n
DYNAMIC-BUFFER ENTRY-USED n
DYNAMIC-BUFFER ENTRY-RECS n
variable ENTRY-CAP
variable ENTRY-N                     \ the table holds shadow records [0, ENTRY-N)
variable PLACING                     \ the emission being placed

\ Each emission's records, chained from EM-FIRST through REC-NEXT; -1 ends it.
DYNAMIC-BUFFER EM-FIRST n
DYNAMIC-BUFFER REC-NEXT n

\ PLACED per emission and LIVE per record, 1 once marked.
DYNAMIC-BUFFER PLACED n
DYNAMIC-BUFFER LIVE n
DYNAMIC-BUFFER LIVE-WORK n           \ every record MAKE-LIVE marked, in order
variable LIVE-COUNT                  \ LIVE-WORK's length
variable LIVE-I                      \ LIVE-WORK's next record DRAIN reads
variable WALKING                     \ the live record whose range is read

\ hb's records of the words a stripped program cannot run: UNSAFE-NAME?'s and the run words'.
DYNAMIC-BUFFER UNSAFE-RECS n
variable UNSAFE-COUNT

\ The run words: a definer's call of one runs hb's word in a build and the
\ tree's in the image. Per run word, hb's entry and record, 0 and -1 when hb lacks it.
10 constant PROVIDED-N
PROVIDED-N TYPED-BUFFER PROVIDED-ENTRY n
PROVIDED-N TYPED-BUFFER PROVIDED-REC n
\ Per run word, the engine link's shadow record of the tree's word, else -1:
\ ROUTINES clears it, so a stripped link resolves none.
PROVIDED-N TYPED-BUFFER PROVIDED-TO n

\ Each note's shadow record (NOTE-TABLE); -1 in a build without its package.
6 constant NOTES
NOTES TYPED-BUFFER NOTE-REC n


: ENTRY-SLOT ( n -- n )
   {: key:n :}
   0 ENTRY-KEYS  0 ENTRY-USED  ENTRY-CAP @  key HM:PROBE ;


\ The shadow record whose host entry is a, or -1.
: REC-AT ( n -- n )
   ENTRY-SLOT {: s:n :}
   s ENTRY-USED @ 0= if -1 exit then
   s ENTRY-RECS @ ;


\ The name of the record entering emission e at its first byte, empty for none.
: ROUTINE-NAME$ ( n -- str )
   {: e:n :}
   NSHADOW:RECORDS 0 ?do
      i NSHADOW:EMISSION@ e =  i NSHADOW:ENTRY@ 0= and if
         i NSHADOW:RECORD@ XREF-REC XREF-NAME$ unloop exit
      then
   loop
   s" " ;


: ROUTINE. ( n -- )
   {: e:n :}
   e ROUTINE-NAME$ {: name:str :}
   name STR:LEN 0<> if name REJECTION:EMIT-STR exit then
   s" emission " REJECTION:EMIT-STR  e REJECTION:EMIT-N ;


\ The dictionary record entering at a, or -1.
: ENTRY-REC ( n -- n )
   {: a:n :}
   ndict@ 0 ?do
      i XREF-REC XREF-START a = if i unloop exit then
   loop
   -1 ;

\ The name of the dictionary record entering at a, else a itself, written into
\ the open record.
: TARGET-STR ( n -- )
   {: a:n :}
   a ENTRY-REC {: r:n :}
   r 0 < if s" the code at " REJECTION:EMIT-STR  a REJECTION:EMIT-N exit then
   s" `" REJECTION:EMIT-STR  r XREF-REC XREF-NAME$ REJECTION:EMIT-STR
   s" `" REJECTION:EMIT-STR ;


\ Two records share a host entry only where they enter one emission at one
\ offset; a does> companion enters its emission at its clause. The first filed
\ stands.
: FILE-ENTRY ( n -- )
   {: r:n :}
   r NSHADOW:RECORD@ XREF-REC XREF-START {: key:n :}
   key ENTRY-SLOT {: s:n :}
   s ENTRY-USED @ 0<> if exit then
   1 s ENTRY-USED !  key s ENTRY-KEYS !  r s ENTRY-RECS ! ;


\ An empty table for n records. HM:PROBE needs a power-of-two cap; at least
\ twice the records keeps the table at most half full.
: EMPTY-ENTRIES ( n -- )
   2 * 16 max  1 begin 2dup > while 2 * repeat nip {: cap:n :}
   cap ENTRY-CAP !
   cap ENTRY-KEYS-RESERVE  cap ENTRY-USED-RESERVE  cap ENTRY-RECS-RESERVE
   0 ENTRY-USED cap HM:CLEAR
   0 ENTRY-N ! ;

\ Adds the records published since the last call, re-adding every record into
\ a larger table once they would fill more than half of it.
: ENTRIES ( -- )
   NSHADOW:RECORDS {: recs:n :}
   recs ENTRY-N @ < if E-COMP-STATE throw then
   recs 2 * ENTRY-CAP @ > if recs EMPTY-ENTRIES then
   recs ENTRY-N @ ?do i FILE-ENTRY loop
   recs ENTRY-N ! ;

: ENTRY-TABLE ( -- )
   NSHADOW:RECORDS EMPTY-ENTRIES  ENTRIES ;


: CHAINS ( -- )
   NSHADOW:EMISSIONS EM-FIRST-RESERVE  NSHADOW:RECORDS REC-NEXT-RESERVE
   NSHADOW:EMISSIONS 0 ?do -1 i EM-FIRST ! loop
   NSHADOW:RECORDS 0 ?do
      i NSHADOW:EMISSION@ {: e:n :}
      e EM-FIRST @ i REC-NEXT !
      i e EM-FIRST !
   loop ;


\ Where record r's code ends: the smallest entry above its own among its
\ emission's records, else the emission's end.
: RANGE-END ( n -- n )
   {: r:n :}
   r NSHADOW:ENTRY@ {: from:n :}
   r NSHADOW:EMISSION@ {: e:n :}
   e NSHADOW:SIZE  e EM-FIRST @
   begin dup 0 >= while
      dup NSHADOW:ENTRY@ dup from > if rot min swap else drop then
      REC-NEXT @
   repeat
   drop ;


\ Emission e's record whose range [ENTRY@, RANGE-END) holds byte off, or -1.
: RANGE-REC ( n n -- n )
   {: e:n off:n :}
   e EM-FIRST @
   begin dup 0 >= while
      dup NSHADOW:ENTRY@ off <=  over RANGE-END off > and if exit then
      REC-NEXT @
   repeat ;


\ The record whose later function, a unit or a quotation, starts at host
\ address a, or -1. NSHADOW:PUBLISH files each emission under a record at
\ offset 0, so the records' ranges cover each function.
: UNIT-REC ( n -- n )
   {: a:n :}
   a NSHADOW:SOURCE-FUNCTION {: e:n f:n :}
   e 0< if -1 exit then
   e  e f NSHADOW:FUNCTION-OFFSET@  RANGE-REC ;


\ The record one of whose functions starts at host address a, or -1.
: FUNCTION-REC ( n -- n )
   {: a:n :}
   a REC-AT {: r:n :}
   r 0 >= if r exit then
   a UNIT-REC ;


\ The kernel words a stripped program cannot run: it has no dictionary to read
\ or write, no writable code and no interpreter for the evaluate words,
\ literal, compile, and ;.
: UNSAFE-NAME? ( str -- bool )
   {: s:str :}
   s s" create" STR:=CI
   s s" patch32" STR:=CI or
   s s" code-publish" STR:=CI or
   s s" xref-retarget" STR:=CI or
   s s" bare-search-wl" STR:=CI or
   s s" xref-search-wl" STR:=CI or
   s s" bare-scope-find" STR:=CI or
   s s" bare-tok-imm?" STR:=CI or
   s s" policy-admit" STR:=CI or
   s s" policy-seal" STR:=CI or
   s s" def-occ-resolve" STR:=CI or
   s s" prof-on" STR:=CI or
   s s" sample-signal" STR:=CI or
   s s" ndict!" STR:=CI or
   s s" wide-mark" STR:=CI or
   s s" record-facts!" STR:=CI or
   s s" evaluate" STR:=CI or
   s s" evaluate-range" STR:=CI or
   s s" evaluate-closed" STR:=CI or
   s s" literal" STR:=CI or
   s s" compile," STR:=CI or
   s s" ;" STR:=CI or ;


\ Run word k's provider package: PROVIDED-NAME$'s first six are INTERPRETER's, the rest CHECK's.
: PROVIDED-PKG$ ( n -- str )
   6 < if s" INTERPRETER" else s" CHECK" then ;

\ Run word k's name.
: PROVIDED-NAME$ ( n -- str )
   {: k:n :}
   k 0 = if s" DEFINE-RUN" exit then
   k 1 = if s" ITEM-RUN" exit then
   k 2 = if s" VARIABLE-RUN" exit then
   k 3 = if s" CHILD-RUN" exit then
   k 4 = if s" DEF-SEAL-NAME" exit then
   k 5 = if s" DEF-TARGET" exit then
   k 6 = if s" TYPE-OP" exit then
   k 7 = if s" STORAGE-LINE" exit then
   k 8 = if s" CELL-LINE" exit then
   s" ACTS-OFF" ;

\ The run word whose hb entry is a, or -1.
: PROVIDED-OF ( n -- n )
   {: a:n :}
   a 0= if -1 exit then
   PROVIDED-N 0 ?do
      i PROVIDED-ENTRY @ a = if i unloop exit then
   loop
   -1 ;


: UNSAFE+ ( n -- )
   {: d:n :}
   UNSAFE-COUNT @ 1+ UNSAFE-RECS-RESERVE
   d UNSAFE-COUNT @ UNSAFE-RECS !
   1 UNSAFE-COUNT +! ;

\ The UNSAFE-NAME? words' records, then hb's record of each run word: a
\ stripped program has no tree copy of one to call.
: UNSAFE-TABLE ( -- )
   0 UNSAFE-COUNT !
   ndict@ 0 ?do
      i XREF-REC XREF-NAME$ UNSAFE-NAME? if i UNSAFE+ then
   loop
   PROVIDED-N 0 ?do
      i PROVIDED-REC @ {: d:n :}
      d 0 >= if d UNSAFE+ then
   loop ;


\ Whether host address a starts dictionary record rec's code or a later unit
\ inside it.
: STARTS? ( ^n n -- bool )
   {: rec:^ a:n :}
   rec XREF-START {: start:n :}
   a start = if true exit then
   rec NDICT:UNITS-AT {: u:n :}
   u 0= if false exit then
   start rec XREF-LEN + {: end:n :}
   u NDICT:UNITS-MORE 0 ?do
      u i NDICT:UNIT-START {: s:n :}
      s a =  s start > and  s end < and if true unloop exit then
   loop
   false ;


\ The kept dictionary record one of whose functions starts at host address a,
\ or -1.
: UNSAFE@ ( n -- n )
   {: a:n :}
   UNSAFE-COUNT @ 0 ?do
      i UNSAFE-RECS @ {: d:n :}
      d XREF-REC a STARTS? if d unloop exit then
   loop
   -1 ;


\ Note k is the record entering at host entry a; 0, a build's entry of a word it
\ lacks, enters none.
: NOTE! ( n n -- )
   {: a:n k:n :}
   a 0= if -1 else a REC-AT then  k NOTE-REC ! ;


\ A note is a word whose inputs, left on the stack, are its answer in a stripped
\ program: a recorder a library calls at a read, or SRCLOC:SPELLED, which finds
\ no token in a program that reads no source. A stripped link writes no call to
\ one its walk left dead; an engine link keeps and calls them all.
: NOTE-TABLE ( -- )
   s" COMPILE-READS" {: p:str :}
   p s" FILE+" XREF-PUBLIC-ENTRY  0 NOTE!
   p s" LFILE+" XREF-PUBLIC-ENTRY  1 NOTE!
   p s" ENV+" XREF-PUBLIC-ENTRY  2 NOTE!
   p s" MISS" XREF-PUBLIC-ENTRY  3 NOTE!
   s" SRCLOC" s" SPELLED" XREF-PUBLIC-ENTRY  4 NOTE!
   p s" NAMED+" XREF-PUBLIC-ENTRY  5 NOTE! ;


\ The note record one of whose functions starts at host address a, or -1.
: NOTE-AT ( n -- n )
   FUNCTION-REC {: r:n :}
   r 0< if -1 exit then
   NOTES 0 ?do
      i NOTE-REC @ r = if r unloop exit then
   loop
   -1 ;


\ Whether host address a starts a note's function.
: NOTE? ( n -- bool ) NOTE-AT 0 >= ;


\ The tables a link reads, its marks and worklist cleared: once per link,
\ before ROOT or REACH-ALL.
: ROUTINES ( -- )
   ENTRY-TABLE  CHAINS  UNSAFE-TABLE  NOTE-TABLE
   PROVIDED-N 0 ?do -1 i PROVIDED-TO ! loop
   NSHADOW:EMISSIONS {: ems:n :}
   NSHADOW:RECORDS {: recs:n :}
   ems PLACED-RESERVE
   recs LIVE-RESERVE  recs LIVE-WORK-RESERVE
   ems 0 ?do 0 i PLACED ! loop
   recs 0 ?do 0 i LIVE ! loop
   0 LIVE-COUNT !  0 LIVE-I ! ;


\ The open shadow's machine is Wasm.
: WASM? ( -- bool )
   NSHADOW:BINDING CBIND:TARGET@ CTARGET:ARCH@  CTARGET-ARCH:WASM CTARGET-ARCH:EQ ;



\ The address site at site of kind kind, in machine a's emission bytes b, s
\ of them, loads v, or 0 where the machine's writer says it cannot use v.
: ADDRESS! ( n CTARGET:arch ^u8 n n n -- )
   {: v:n a:CTARGET:arch b:^ s:n site:n kind:n :}
   a CTARGET-ARCH:AARCH64 CTARGET-ARCH:EQ if v b s site kind ARM64:ADDRESS! exit then
   a CTARGET-ARCH:X86-64 CTARGET-ARCH:EQ if v b s site kind X64:ADDRESS! exit then
   v b s site kind WASM:ADDRESS! ;


\ Emission e's address site k's value.
: SITE-VALUE ( n n -- n )
   NSHADOW:ADDR-SITE-VALUE@ ;


\ Emission e's function at offset v, or -1: a site of a Wasm emission naming that
\ emission holds the offset, an arm64 site a host address.
: OWN-FUNCTION ( n n -- n )
   {: e:n v:n :}
   e NSHADOW:ARCH@ CTARGET-ARCH:WASM CTARGET-ARCH:EQ 0= if -1 exit then
   e NSHADOW:FUNCTIONS 0 ?do
      e i NSHADOW:FUNCTION-OFFSET@ v = if i unloop exit then
   loop
   -1 ;


: VISIT-OUTSIDE ( n n [ n -- ] -- )
   {: e:n v:n visit :}
   e v OWN-FUNCTION 0 >= if exit then
   v visit execute ;


\ The host address each call and code address site of emission e in [from, to)
\ names outside e, to visit; a data address and a call of a note name none.
: EACH-TARGET ( n n n [ n -- ] -- )
   {: e:n from:n to:n visit :}
   e NSHADOW:CALL-SITES 0 ?do
      e i NSHADOW:CALL-SITE@ {: s:n :}
      e i NSHADOW:CALL-TARGET@ {: a:n :}
      s from >=  s to < and  a NOTE? 0= and if e a visit VISIT-OUTSIDE then
   loop
   e NSHADOW:ADDR-SITES 0 ?do
      e i NSHADOW:ADDR-SITE-KIND@ NEMIT:ADDR-CODE = if
         e i NSHADOW:ADDR-SITE@ {: at:n :}
         at from >=  at to < and if
            e  e i SITE-VALUE  visit VISIT-OUTSIDE
         then
      then
   loop ;


: MAKE-LIVE ( n -- )
   {: r:n :}
   r LIVE @ 0<> if exit then
   1 r LIVE !
   r LIVE-COUNT @ LIVE-WORK !
   1 LIVE-COUNT +!
   1 r NSHADOW:EMISSION@ PLACED ! ;


\ Live record r, or -1 for the program's start, reaches UNSAFE-TABLE's record at
\ dictionary index d. No record keeps its source, so the record is unplaced.
: CANNOT-RUN ( n n -- )
   {: r:n d:n :}
   d XREF-REC XREF-NAME$ {: name:str :}
   r 0< if name else r NSHADOW:RECORD@ XREF-REC XREF-NAME$ then {: run:str :}
   s" E-CANNOT-RUN-STRIPPED" REJECTION:OPEN
   r 0< if
      s" the program starts at `" REJECTION:EMIT-STR
   else
      s" `" REJECTION:EMIT-STR  run REJECTION:EMIT-STR
      s" ` calls `" REJECTION:EMIT-STR
   then
   name REJECTION:EMIT-STR
   s" `, which a stripped program cannot run" REJECTION:EMIT-STR
   REJECTION:HELP
   s" a stripped program has no dictionary, writable code or interpreter: run `"
   REJECTION:EMIT-STR  run REJECTION:EMIT-STR
   s" ` while the program builds, never from code its entry reaches" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


\ The shadow record host address a names, or -1. A Wasm module has no hb
\ kernel: a kernel word a kernel-words.f word provides names that word's record.
\ Only an entry names a record here, as a Wasm call of the record calls its entry.
: TARGET-REC ( n -- n )
   {: a:n :}
   a REC-AT {: r:n :}
   r 0 >= if r exit then
   WASM? 0= if -1 exit then
   a WASM:PROVIDER {: p:n :}
   p 0= if -1 exit then
   p REC-AT ;


\ Keeps the kernel code entering at host address a, true when a is a kernel
\ primitive's entry. A Wasm module has no hb kernel and keeps none.
: KEEP-KERNEL ( n -- bool )
   WASM? if drop false exit then
   NATIVE:ROOT-ENTRY ;


\ A record's entry or later function makes the record live. A target with no
\ record that UNSAFE-TABLE does not hold keeps its kernel code; the write step
\ rejects one the kernel does not hold.
: LIVE-TARGET ( n -- )
   {: a:n :}
   a TARGET-REC {: r:n :}
   r 0 >= if r MAKE-LIVE exit then
   a UNIT-REC {: u:n :}
   u 0 >= if u MAKE-LIVE exit then
   a UNSAFE@ {: d:n :}
   d 0< if a KEEP-KERNEL drop exit then
   WALKING @ d CANNOT-RUN ;


: LIVE-STEP ( -- )
   LIVE-I @ LIVE-WORK @ {: r:n :}
   1 LIVE-I +!
   r WALKING !
   r NSHADOW:EMISSION@  r NSHADOW:ENTRY@  r RANGE-END  ['] LIVE-TARGET EACH-TARGET ;


: DRAIN ( -- )
   begin LIVE-I @ LIVE-COUNT @ < while LIVE-STEP repeat ;


\ Whether byte off of placed emission e is a live record's: its records' ranges
\ tile it, and a live one's targets and data are kept.
: LIVE-AT? ( n n -- bool ) RANGE-REC LIVE @ 0<> ;


\ A quotation's entry a makes the record holding it live; XT-VALUE rejects any
\ other a.
: QUOTE-ROOT ( n -- )
   UNIT-REC {: r:n :}
   r 0< if exit then
   r MAKE-LIVE DRAIN ;


\ Host address a the program starts from: a record's or quotation's entry makes
\ its code live; a kernel primitive keeps its code, except on Wasm.
: ROOT ( n -- )
   {: a:n :}
   a TARGET-REC {: r:n :}
   r 0 >= if r MAKE-LIVE DRAIN exit then
   a UNSAFE@ {: d:n :}
   d 0< if
      a KEEP-KERNEL if exit then
      a QUOTE-ROOT exit
   then
   -1 d CANNOT-RUN ;


\ An engine ships every routine.
: REACH-ALL ( -- )
   NSHADOW:RECORDS 0 ?do
      1 i LIVE !  1 i NSHADOW:EMISSION@ PLACED !
   loop ;


\ The dispatch cell of the defer whose record emission e holds, or 0. A
\ defer's emission holds its record alone, so its trailer follows the emission.
: EM-TRAILER ( n -- n )
   {: e:n :}
   e EM-FIRST @
   begin dup 0 >= while
      dup NSHADOW:RECORD@ XREF-REC {: rec:^ :}
      rec NDICT:TRAILER-CELL {: cell:n :}
      cell 0<> if drop cell exit then
      REC-NEXT @
   repeat
   drop 0 ;

\ The copy word whose record emission e holds, or -1. A copy word's emission
\ holds its record alone, so its steps follow the emission.
: EM-STEPS ( n -- n )
   {: e:n :}
   e EM-FIRST @
   begin dup 0 >= while
      dup NSHADOW:RECORD@ {: r:n :}
      r XREF-REC XREF-FLAGS DNAME-COPY and 0<> if drop r exit then
      REC-NEXT @
   repeat ;

\ The first target code slot at or past offset n: the running image's reader
\ rounds the address, and TEXT-VA is a page.
: SLOT-UP ( n -- n ) NATIVE:X64? if 15 + -16 and exit then  3 + -4 and ;

\ The hot list (HOT-WORDS): its text, and an open-addressing table of its lines
\ keyed by their FNV hash; a slot holds a line's offset and length.
DYNAMIC-BUFFER HOT-TEXT u8
DYNAMIC-BUFFER HOT-KEYS n
DYNAMIC-BUFFER HOT-USED n
DYNAMIC-BUFFER HOT-AT n
DYNAMIC-BUFFER HOT-LEN n
variable HOT-CAP
variable HOT-N                       \ the lines the table holds; 0 for no list

\ Per emission, 1 when LAYOUT lays it in the hot pass.
DYNAMIC-BUFFER HOT-EM n

: HOT-LINE$ ( n -- str )
   {: k:n :}
   k HOT-AT @ HOT-TEXT  k HOT-LEN @ >str ;

\ The slot whose line same? accepts, else the empty slot it would take: HM's
\ linear probe from key's hash, past a slot of key that holds another line.
: HOT-PROBE ( n [ n -- bool ] -- n )
   {: key:n same :}
   HOT-CAP @ 1- {: mask:n :}
   key HM:HASH64 mask and
   HOT-CAP @ 0 ?do
      dup HOT-USED @ 0= if unloop exit then
      dup HOT-KEYS @ key = if dup same execute if unloop exit then then
      1+ mask and
   loop
   drop E-HM-FULL throw ;

\ An empty table for at most n lines, at most half full.
: HOT-TABLE ( n -- )
   2 * 16 max  1 begin 2dup > while 2 * repeat nip {: cap:n :}
   cap HOT-CAP !
   cap HOT-KEYS-RESERVE  cap HOT-USED-RESERVE
   cap HOT-AT-RESERVE  cap HOT-LEN-RESERVE
   0 HOT-USED cap HM:CLEAR
   0 HOT-N ! ;

\ The line of HOT-TEXT at offset off, len bytes, into the table once.
: HOT-ADD ( n n -- )
   {: off:n len:n :}
   len 0= if exit then
   off HOT-TEXT len >str {: line:str :}
   FNV:BASIS line FNV:BYTES {: key:n :}
   key [: HOT-LINE$ line STR:= ;] HOT-PROBE {: k:n :}
   k HOT-USED @ 0<> if exit then
   1 k HOT-USED !  key k HOT-KEYS !
   off k HOT-AT !  len k HOT-LEN !
   1 HOT-N +! ;

\ Each line of the n bytes of HOT-TEXT, its offset and length, to q.
: EACH-LINE ( n [ n n -- ] -- )
   {: u:n q :}
   0  u 0 ?do
      i HOT-TEXT c@ 10 = if  dup i over - q execute  drop i 1+  then
   loop
   u over - q execute ;

\ Whether slot k's line is package name p, a colon, then name w.
: LINE-IS? ( n str str -- bool )
   {: k:n p:str w:str :}
   k HOT-LINE$ {: line:str :}
   p STR:LEN {: pu:n :}
   line STR:LEN  pu 1+ w STR:LEN +  <> if false exit then
   line STR:DATA pu >str p STR:= 0= if false exit then
   line STR:DATA pu + c@ [char] : <> if false exit then
   line STR:DATA pu 1+ + w STR:LEN >str w STR:= ;

\ Whether a line of the hot list is name w alone.
: BARE-HOT? ( str -- bool )
   {: w:str :}
   FNV:BASIS w FNV:BYTES
   [: HOT-LINE$ w STR:= ;] HOT-PROBE HOT-USED @ 0<> ;

\ Whether a line of the hot list is package record q's name, a colon and w.
: QUAL-HOT? ( ^n str -- bool )
   {: q:^ w:str :}
   q XREF-NAME$ {: p:str :}
   FNV:BASIS p FNV:BYTES  [char] : FNV:STEP  w FNV:BYTES
   [: p w LINE-IS? ;] HOT-PROBE HOT-USED @ 0<> ;

\ Whether a line of the hot list names dictionary record d.
: REC-HOT? ( n -- bool )
   {: d:n :}
   d XREF-REC XREF-NAME$ {: w:str :}
   d XREF-REC XREF-WORDLIST {: wid:n :}
   wid XREF:NS-RECORD MATCH nullable
      none OF w BARE-HOT? ENDOF
      some OF w QUAL-HOT? ENDOF
   ;MATCH ;

\ Dictionary record d's emission in the hot pass when a line names d, an alias
\ or a does> clause included, and d enters a placed shadow record's code.
: HOT-REC ( n -- )
   {: d:n :}
   d REC-HOT? 0= if exit then
   d XREF-REC XREF-START REC-AT {: r:n :}
   r 0< if exit then
   r NSHADOW:EMISSION@ {: e:n :}
   e PLACED @ 0<> if 1 e HOT-EM ! then ;

\ Each emission unplaced and out of the hot pass, then, when the link keeps a
\ dictionary and a list is set, each HOT-REC puts in it; the list is spent.
: HOT-MARKS ( bool -- )
   {: dict:bool :}
   NSHADOW:EMISSIONS 0 ?do
      0 i TRAILERS !  -1 i STEPPED !  0 i UNITS-K !  -1 i OFFSETS !
      0 i HOT-EM !
   loop
   dict 0= if exit then
   HOT-N @ 0= if exit then
   ndict@ 0 ?do i HOT-REC loop
   0 HOT-N ! ;

: IN-PASS? ( n n -- bool )
   {: e:n hot:n :}
   e PLACED @ 0<>  e HOT-EM @ hot = and ;

\ Emission i at the offset on the stack, which passes its code and, when the
\ output keeps a dictionary, their one reader, its defer, steps and units trailers.
: LAY-ONE ( n n bool -- n )
   {: i:n dict:bool :}
   dup i OFFSETS !  i NSHADOW:SIZE +
   dict if i EM-TRAILER else 0 then {: cell:n :}
   cell i TRAILERS !
   cell 0<> if TRAILER-BYTES + then
   dict if i EM-STEPS else -1 then {: r:n :}
   r i STEPPED !
   r 0 >= if r XREF-REC NDICT:COPY-TRAILER STR:LEN + then
   dict if i NSHADOW:FUNCTIONS 1 - 0 max else 0 then {: k:n :}
   k i UNITS-K !
   k 0<> if SLOT-UP  k NDICT:UNITS-SIZE + then ;

\ Each emission IN-PASS? with hot, in emission order, from the offset on the stack.
: LAY-PASS ( n n bool -- n )
   {: hot:n dict:bool :}
   NSHADOW:EMISSIONS 0 ?do
      i hot IN-PASS? if i dict LAY-ONE then
   loop ;

\ Each placed emission from NATIVE:SIZE on, those HOT-MARKS put in the hot
\ pass first, then the rest, each pass in emission order.
: LAYOUT ( bool -- )
   {: dict:bool :}
   NSHADOW:EMISSIONS OFFSETS-RESERVE  NSHADOW:EMISSIONS TRAILERS-RESERVE
   NSHADOW:EMISSIONS STEPPED-RESERVE  NSHADOW:EMISSIONS UNITS-K-RESERVE
   NSHADOW:EMISSIONS HOT-EM-RESERVE
   dict HOT-MARKS
   NATIVE:SIZE  dup BAND-AT !
   1 dict LAY-PASS  0 dict LAY-PASS
   BAND-END ! ;


\ The shadow record host address a names, or -1: REC-AT's, else for a run
\ word's hb entry the tree's word the engine link resolved.
: LINK-REC ( n -- n )
   {: a:n :}
   a REC-AT {: r:n :}
   r 0 >= if r exit then
   a PROVIDED-OF {: k:n :}
   k 0< if -1 exit then
   k PROVIDED-TO @ ;


\ A host address's link address: a placed target routine's entry, a kernel
\ primitive's, a placed later function's, a unit or a quotation, or -1. ROUTINES
\ builds the table and PLACE-ROUTINES the offsets.
: LINK-ADDRESS ( n -- n )
   {: a:n :}
   a LINK-REC {: r:n :}
   r 0 >= if
      r NSHADOW:EMISSION@ {: e:n :}
      e PLACED @ 0= if -1 exit then
      NATIVE:TEXT-VA  e OFFSET@ +  r NSHADOW:ENTRY@ + exit
   then
   a NATIVE:KERNEL-ENTRY {: off:n :}
   off 0 >= if NATIVE:TEXT-VA off + exit then
   \ A value no record or kernel entry matched starts a later function, which
   \ SOURCE-FUNCTION finds by a hashed lookup, as UNIT-REC does for
   \ LIVE-TARGET, NOTE-AT and QUOTE-ROOT.
   a NSHADOW:SOURCE-FUNCTION {: qe:n qf:n :}
   qe 0< if -1 exit then
   qe PLACED @ 0= if -1 exit then
   NATIVE:TEXT-VA  qe OFFSET@ +  qe qf NSHADOW:FUNCTION-OFFSET@ + ;


\ Whether host address a starts a function of a note whose record the walk left
\ dead; its emission may still be placed for a live record beside it.
: DROPPED-NOTE? ( n -- bool )
   NOTE-AT {: r:n :}
   r 0 >=  if r LIVE @ 0= else false then ;


\ Host address a's link address, 0 for a dropped note; any other code the
\ target holds no copy of is rejected, unplaced as CANNOT-RUN's record is.
: TARGET-ADDRESS ( n -- n )
   {: a:n :}
   a DROPPED-NOTE? if 0 exit then
   a LINK-ADDRESS {: to:n :}
   to -1 <> if to exit then
   PLACING @ ROUTINE-NAME$ {: name:str :}
   s" E-LINK-FOREIGN-WORD" REJECTION:OPEN
   name STR:LEN 0<> if
      s" `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   else
      s" emission " REJECTION:EMIT-STR  PLACING @ REJECTION:EMIT-N
   then
   s"  calls " REJECTION:EMIT-STR  a TARGET-STR
   s" , which is neither a word the build defines nor a primitive of the target's kernel"
   REJECTION:EMIT-STR
   REJECTION:HELP
   s" call only words the build's files define or the target's kernel provides"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


\ Steps trailer t in STEPS-OUT, each address step's 8 bytes its address through map, given
\ the step's code.
: MAPPED-STEPS ( str [ n n -- n ] -- str )
   {: t:str map :}
   t STR:LEN STEPS-OUT-RESERVE
   t STR:DATA  0 STEPS-OUT  t STR:LEN  BYTE-COPY
   t [: map execute  swap STEPS-OUT LE:U64! ;] NDICT:EACH-ADDR-STEP
   0 STEPS-OUT  t STR:LEN  >str ;

\ Copy word rec's steps trailer, each address step's 8 bytes its address through data, a
\ call step's its link address.
: PLACE-STEPS ( ^n [ n -- n ] -- )
   {: rec:^ data :}
   rec NDICT:COPY-TRAILER
   [: swap NDICT:STEP-CALL = if TARGET-ADDRESS else data execute then ;] MAPPED-STEPS
   NATIVE:BYTES, ;

\ Emission e's units trailer, at the first code slot past what PLACE-ONE laid:
\ the count past the first, each one's distance back to it, then e's shape.
: PLACE-UNITS ( n -- )
   {: e:n :}
   e UNITS-K @ {: k:n :}
   k 0= if exit then
   e NSHADOW:SHAPE@ {: in:n out:n :}
   NATIVE:SIZE {: at:n :}
   at SLOT-UP {: u:n :}
   u at - {: pad:n :}
   pad k NDICT:UNITS-SIZE + {: len:n :}
   len UNITS-OUT-RESERVE
   pad 0 ?do 0 >U8 i UNITS-OUT c! loop
   k  pad UNITS-OUT LE:U32!
   k 0 ?do
      u  e OFFSET@ e i 1 + NSHADOW:FUNCTION-OFFSET@ +  -
      pad i 1 + 4 * + UNITS-OUT LE:U32!
   loop
   in out NDICT:SHAPE-WORD  pad k 1 + 4 * + UNITS-OUT LE:U32!
   0 UNITS-OUT len >str NATIVE:BYTES, ;

\ Emission e's code, then a defer's trailer, DEFER-MAGIC and its dispatch cell
\ through data, or a copy word's, its host record's steps (PLACE-STEPS), then
\ its units trailer.
: PLACE-ONE ( n [ n -- n ] bool -- )
   {: e:n data relative?:bool :}
   e NSHADOW:SIZE NATIVE:SPACE {: dst:^ :}
   e PLACING !
   e dst NATIVE:TEXT-VA e OFFSET@ + data ['] TARGET-ADDRESS
   ['] LIVE-AT? relative? NATIVE:PLACE
   e TRAILERS @ {: cell:n :}
   cell 0<> if DEFER-MAGIC NATIVE:U64,  cell data execute NATIVE:U64, then
   e STEPPED @ {: r:n :}
   r 0 >= if r XREF-REC data PLACE-STEPS then
   e PLACE-UNITS ;


\ Each emission IN-PASS? with hot, in emission order, its data addresses through
\ data.
: PLACE-PASS ( n [ n -- n ] bool -- )
   {: hot:n data relative?:bool :}
   NSHADOW:EMISSIONS 0 ?do
      i hot IN-PASS? if i data relative? PLACE-ONE then
   loop ;

\ Each placed emission at the offset LAYOUT gave it, in LAYOUT's passes.
: PLACE-LAID ( [ n -- n ] bool -- )
   {: data relative?:bool :}
   1 data relative? PLACE-PASS  0 data relative? PLACE-PASS ;

\ Each placed emission, after the kernel NATIVE:ADOPT laid, its data addresses
\ through data; dict as LAYOUT takes it.
: PLACE-ROUTINES ( bool [ n -- n ] -- )
   {: dict:bool data :}
   dict LAYOUT
   data false PLACE-LAID ;

public

\ The next engine link's hot list, a name per line, blank lines ignored: PKG:NAME
\ for a record of a package's wordlist, a part's PKG whole, else the bare name.
: HOT-WORDS ( str -- )
   {: s:str :}
   s STR:LEN {: u:n :}
   u HOT-TEXT-RESERVE
   s STR:DATA 0 HOT-TEXT u BYTE-COPY
   1  u 0 ?do s STR:DATA i + c@ 10 = if 1+ then loop  HOT-TABLE
   u ['] HOT-ADD EACH-LINE ;

;package
