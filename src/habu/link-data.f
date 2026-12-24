\ link-data.f - a build's DATA: the link's copy of the open space's cells, each
\ declared cell given its value at DATA-VA, appended to A64ICODE's code buffer
\ after the routine band. A Mach-O image holds the copy as its non-zero cell
\ runs, then the DATA list, the offset from DATA-VA of every cell holding a
\ code address, which start-up adds the load offset to. An ELF image never
\ moves: its list is empty, and its table names what the writer's carrier load
\ holds, which maps at CARRIER-VA from the page boundary at or below the
\ carrier's first byte. A PE image takes the ELF form, its carrier the .data
\ section, which starts on a page and so needs no slide. The table is page
\ runs [off][bytes], each moving the next bytes of that mapping to DATA + off,
\ then one record [from][to], the carrier's cell runs as offsets from the
\ mapping's start, CARRIER-VA or .data's address. A PE table ends with one more
\ cell, the bytes from DATA-VA the static data spans, which start-up commits.
\ A stripped program's carrier holds its stored region's bytes, then the cell
\ runs of every other non-zero cell: a page run, when the region holds a byte,
\ moves the slide and the stored bytes. An engine's holds the copy's
\ ELF:PAGE-BYTES pages that hold a non-zero cell, in page runs, and no cell
\ runs. The link also writes the header cells HEADER-CELLS names, and a Mach-O
\ image lists the code ones. An engine's link adds the records: the target
\ kernel's primitives, then the build's, each build record and wordlist id
\ renumbered for the target (RECORD-IMAGE), and the record list.
\ LINKER:WRITE writes the linked program; the other words are LINKER's own.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/le.f
require src/lib/sort.f
require src/lib/fs-mutate.f
require src/lib/vector.f
require src/habu/layout.f
require src/habu/boot-cells.f
require src/habu/wl.f
require src/habu/address-cells.f
require src/arch/arm64/icode.f
require src/habu/link-kernel.f
require src/habu/fdio.f
require src/habu/sign-id.f
require src/os/macos/macho.f
require src/os/macos/sign2.f
require src/os/linux/elf.f
require src/os/linux/sign.f
require src/os/windows/pe.f
require src/habu/driver-io.f
require src/os/image-bytes.f
require src/habu/linker.f
require src/habu/link-band.f
require src/habu/link-copy.f
require src/arch/wasm/link-module.f
require src/habu/link-map.f
require src/arch/x86-64/icode.f
require src/compiler/native/shadow.f
require src/compiler/target/model.f
require src/habu/link-code.f
using DRIVER

package LINKER
private
EXPORT XREF:XREF-EXT?

\ The kernel object's labels, which ADOPT-LABELS sets. The tail's, which the
\ start-up reads: the DATA image's start and end, the DATA list's start and end.
variable LIMAGE
variable LIMAGE-END
variable LLIST
variable LLIST-END
\ An engine's: the record image's start and end, the record list's start and end.
variable LRECS
variable LRECS-END
variable LRLIST
variable LRLIST-END
\ The code's end, before the pad that aligns the DATA image.
variable CODE-END
\ An engine's name pool's end, which no label marks: the records start after it
\ at an 8-byte boundary.
variable NAMES-END
\ The kernel's uncaught-throw reporter, signal handler, primitive count and
\ dictionary table; an engine's underdepth throw.
variable LUNCAUGHT
variable LSIGH
variable LNCOUNT
variable LDICT
variable LFLOORREC
\ A PE image's frame handler, which its exception table names.
variable LFRAME-HANDLER
\ The kernel's code end, in bytes from the text's start: the target's words follow.
variable KERNEL-END
\ A stripped ELF program's carrier's first byte's offset in its file page, at
\ which its stored region starts past a page boundary; 0 in any other image.
variable SLIDE

\ The record list's offsets from the dictionary band, ascending as the records
\ are laid; the code offset of each build record's out-of-line name.
DYNAMIC-BUFFER RLISTED n
variable RLISTED-N
DYNAMIC-BUFFER NAME-AT n
\ Each kernel primitive's facts text, as its offset from the space, 0 for none.
DYNAMIC-BUFFER PRIM-FACTS-AT n


\ A bound label's byte offset in the product's code buffer.
: LABEL-OFFSET ( ^n -- n ) NATIVE:LABEL@ NATIVE:OFFSET ;


\ Device DATA has no fixed base; the final text extent determines it.
variable IOS-DATA-BASE
variable IOS-MINOS
variable IOS-SDK
TYPED-VARIABLE IOS-LIBRARIES str SCRATCH-ONLY
TYPED-VARIABLE IOS-LIVE-IMPORTS str SCRATCH-ONLY
: IOS? ( -- bool ) TARGET @ RTARGET:OS@ RTARGET-OS:IOS RTARGET-OS:EQ ;

\ A host address in the open space at its linked DATA address.
: DATA-ADDRESS ( n -- n )
   DATA-OFFSET  IOS? if IOS-DATA-BASE @ else NATIVE:DATA-VA then + ;


: PAD8 ( -- ) NATIVE:PAD8 ;



\ The link address xt cell off's value v gives the image.
: XT-VALUE ( n n -- n )
   {: off:n v:n :}
   v 0= if 0 exit then
   v LINK-ADDRESS {: to:n :}
   to -1 <> if to exit then
   v ENTRY-REC {: r:n :}
   s" E-LINK-XT-CELL" REJECTION:OPEN
   s" the xt cell at offset " REJECTION:EMIT-STR  off REJECTION:EMIT-N
   r 0< if
      s"  holds " REJECTION:EMIT-STR  v REJECTION:EMIT-N
      s" , which is no code the program holds" REJECTION:EMIT-STR
   else
      s"  holds the xt of `" REJECTION:EMIT-STR  r XREF-REC XREF-NAME$ REJECTION:EMIT-STR
      s" `, which is no word the program holds" REJECTION:EMIT-STR
   then
   REJECTION:HELP
   s" store in an xt cell only 0 or the xt of a word the program defines" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


: COPY-ENTRY ( n -- )
   {: entry:n :}
   entry IMAGE-OFF {: off:n :}
   off CELL-FITS
   entry CELL-VALUE {: v:n :}
   entry SCRATCH-ENTRY? if 0 off COPY-AT LE:U64! exit then
   entry DATA-ENTRY? if
      v 0<> if
         v IOS? if DATA-OFFSET else DATA-ADDRESS then off COPY-AT LE:U64!
      then exit
   then
   off v XT-VALUE off COPY-AT LE:U64! ;


\ Null source pointers are not listed. The device tags DATA offsets even
\ when the resulting offset is 0. LIST, orders the encoded cell positions.
: LIST-ENTRY ( n -- )
   {: entry:n :}
   entry CELL-VALUE 0= if exit then
   entry DATA-ENTRY? IOS? and entry SCRATCH-ENTRY? 0= and
   {: data?:bool :}
   entry XT-ENTRY? data? or 0= if exit then
   LISTED-N @ 1 + LISTED-RESERVE
   entry IMAGE-OFF data? if RELOC:XTCELL-DATA-TAG or then
   LISTED-N @ LISTED !  1 LISTED-N +! ;

: LIST, ( [ n -- ] -- )
   {: emit :}
   LISTED-N @ {: n:n :}
   n 0 > if 0 LISTED n [: < ;] SORT:SORT! then
   n 0 ?do i LISTED @ emit execute loop ;


\ A cell the build stored into would be written and slid twice.
: HEADER! ( n n -- )
   {: v:n off:n :}
   off SPACE-AT @ 0<> if
      s" E-LINK-HEADER-CELL" REJECTION:OPEN
      s" the build stored into the header cell at offset " REJECTION:EMIT-STR
      off REJECTION:EMIT-N  s" , which the link writes" REJECTION:EMIT-STR
      REJECTION:HELP
      s" leave the header cells to the link: store into a cell the build allots"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   v off COPY-AT LE:U64! ;


\ The bytes of main's task-variable area: the cell the space's NEXT-CELL
\ points at, 0 while it holds none.
: AREA-BYTES ( -- n )
   USER-BAND:NEXT-CELL SPACE-AT @ {: at:n :}
   at 0= if 0 exit then
   at BASE@ - SPACE-AT @ ;

\ A device's initial DATA is the retained bytes followed by its task
\ area. This is the static image extent, not a runtime growth policy.
: IOS-AREA-END ( -- n )
   DATA-LEN CELL 1- + CELL negate and AREA-BYTES + ;

\ Header cells valued as the target's boot leaves them, at the kernel object's
\ offsets, and the cells it presets. Main's task-variable area ends at the
\ DATA ceiling; the dictionary's ceiling is the area's start.
: HEADER-CELLS ( -- )
   IOS? if 0 else NATIVE:DATA-VA then {: va:n :}
   s" DATA-START" NATIVE:SYM {: start:n :}
   IOS? if IOS-AREA-END else va s" DP-CEILING-OFF" NATIVE:SYM + then {: end:n :}
   end AREA-BYTES - {: ceiling:n :}
   va DATA-LEN + ceiling > if
      s" E-DATA-SPACE" REJECTION:OPEN
      s" main's task variables take " REJECTION:EMIT-STR  AREA-BYTES REJECTION:EMIT-U
      s"  bytes, more than the target's DATA leaves above the image's data" REJECTION:EMIT-STR
      REJECTION:HELP  s" claim fewer task-variable bytes" REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   va DATA-LEN +  s" DP-CELL" NATIVE:SYM HEADER!
   va start +  s" DP-FLOOR-CELL" NATIVE:SYM HEADER!
   end s" AREA-CELL" NATIVE:SYM HEADER!
   ceiling s" DP-CEILING-CELL" NATIVE:SYM HEADER!
   start s" HEAP-START-CELL" NATIVE:SYM HEADER!
   NATIVE:PRESET-N 0 ?do i NATIVE:PRESET@ HEADER! loop
   va s" FD-CELL" NATIVE:SYM +
      s" FD-PTR-CELL" NATIVE:SYM HEADER!
   NATIVE:TEXT-VA s" RBASE-CELL" NATIVE:SYM HEADER!
   NATIVE:TEXT-VA LUNCAUGHT LABEL-OFFSET +  s" UNCGH-CELL" NATIVE:SYM HEADER!
   NATIVE:TEXT-VA LSIGH LABEL-OFFSET +  s" STUB-CELL" NATIVE:SYM HEADER!
   NATIVE:TEXT-VA KERNEL-END @ +  s" CODE-END-CELL" NATIVE:SYM HEADER!
   \ The build's MARK left its index mapping's address here, a host address no
   \ image holds.
   0 ADDRESS-CELLS:INDEX-CELL COPY-AT LE:U64! ;


\ An engine's throw recovery: its kernel branches through this cell after a
\ data-stack underdepth. A stripped program's cut drops it.
: RECOVERY-CELLS ( -- )
   NATIVE:TEXT-VA LFLOORREC LABEL-OFFSET +  s" FLOORREC-CELL" NATIVE:SYM HEADER! ;

\ The header cells HEADER-CELLS and RECOVERY-CELLS give a code address.
: LIST-HEADER ( [ n -- ] -- )
   {: emit :}
   s" RBASE-CELL" NATIVE:SYM emit execute
   s" UNCGH-CELL" NATIVE:SYM emit execute
   s" STUB-CELL" NATIVE:SYM emit execute
   s" CODE-END-CELL" NATIVE:SYM emit execute
   IOS? if
      s" DP-CELL" NATIVE:SYM RELOC:XTCELL-DATA-TAG or emit execute
      s" DP-FLOOR-CELL" NATIVE:SYM RELOC:XTCELL-DATA-TAG or emit execute
      s" DP-CEILING-CELL" NATIVE:SYM RELOC:XTCELL-DATA-TAG or emit execute
      s" AREA-CELL" NATIVE:SYM RELOC:XTCELL-DATA-TAG or emit execute
      s" FD-PTR-CELL" NATIVE:SYM RELOC:XTCELL-DATA-TAG or emit execute
   then
   ENGINE? @ if
      s" FLOORREC-CELL" NATIVE:SYM emit execute
   then ;


\ ---- an engine's records ------------------------------------------------------------
\ A record index holds only in the process that made it: the target numbers its
\ kernel's primitives [0, P) and each build record r at P + (r - FIRST-REC).

: TARGET-WIDN ( -- n ) FIRST-DYNAMIC-WID  WIDN-CELL HOST@ +  FIRST-WID - ;


\ The target kernel's primitive count and record k's cell: [0] and [8] the
\ entry's and the last word's code offsets, [24] an out-of-line name's.
: PRIMS ( -- n ) NATIVE:CODE LNCOUNT LABEL-OFFSET + LE:U64@ ;

: PRIM@ ( n n -- n )
   {: k:n slot:n :}
   NATIVE:CODE LDICT LABEL-OFFSET +  k DREC * +  slot cells +  LE:U64@ ;

: PRIM-NAME$ ( n -- str )
   {: k:n :}
   k 2 PRIM@ {: flags:n :}
   flags DNAME-EXT and 0<> if
      NATIVE:CODE k 3 PRIM@ +
   else
      NATIVE:CODE LDICT LABEL-OFFSET +  k DREC * +  24 +
   then
   flags DNAME-LEN-MASK and >str ;


\ A built-in primitive's facts text, laid in the space; 0 for a package entry, an
\ owned primitive or a primitive no text says.
: PRIM-TEXT ( n -- n )
   {: k:n :}
   k 5 PRIM@ WL:PRIMITIVES <> if 0 exit then
   k PRIM-NAME$ PRIMITIVE-FACTS {: t:str :}
   t STR:LEN 0= if 0 exit then
   t INTERN:TEXT BASE@ - ;

\ After the kernel and before DATA-IMAGE copies the space.
: PRIM-TEXTS ( -- )
   PRIMS PRIM-FACTS-AT-RESERVE
   PRIMS 0 ?do i PRIM-TEXT i PRIM-FACTS-AT ! loop ;

: RLIST+ ( n -- )
   RLISTED-N @ 1 + RLISTED-RESERVE
   RLISTED-N @ RLISTED !  1 RLISTED-N +! ;

\ A cell holding a code address at band offset off: listed, so start-up slides it.
: CODE-CELL, ( n n -- )
   {: v:n off:n :}
   v NATIVE:U64,  off RLIST+ ;


: PRIM-LEN ( n -- n )
   dup 1 PRIM@ swap 0 PRIM@ - ;

\ A primitive's record: [8] the body's length, a package entry's
\ [0] and [8] its wordlist ids; [32] the facts text PRIM-TEXTS laid.
: PRIM-REC, ( n -- )
   {: k:n :}
   k DREC * {: at:n :}
   k 0 PRIM@ {: first:n :}
   k 5 PRIM@ {: wid:n :}
   wid WL:NAMESPACE = if
      first NATIVE:U64,  k 1 PRIM@ NATIVE:U64,
   else
      NATIVE:TEXT-VA first + at CODE-CELL,
      k PRIM-LEN NATIVE:U64,
   then
   k 2 PRIM@ {: flags:n :}
   flags NATIVE:U64,
   flags DNAME-EXT and 0<> if
      NATIVE:TEXT-VA k 3 PRIM@ +  at 24 + CODE-CELL,
   else
      k 3 PRIM@ NATIVE:U64,
   then
   k PRIM-FACTS-AT @ NATIVE:U64,
   wid NATIVE:U64, ;


\ The packed emission's span, without the running image's slot padding.
\ A defer or copy word ends exactly at its trailer; a definer includes its does> clause.
: TARGET-LEN ( n -- n )
   {: s:n :}
   s NSHADOW:EMISSION@ {: e:n :}
   e NSHADOW:SIZE s NSHADOW:ENTRY@ - ;

\ A linked record names the target kernel or its packed emission.
\ A record without either keeps its own span.
: BUILD-LEN ( n -- n )
   {: r:n :}
   r XREF-REC {: rec:^ :}
   rec XREF-START {: a:n :}
   a NATIVE:KERNEL-PRIM {: k:n :}
   k 0 >= if k PRIM-LEN exit then
   a 0<> if
      a LINK-REC {: s:n :}
      s 0 >= if s TARGET-LEN exit then
   then
   rec XREF-LEN ;


\ Build record r's flags: DNAME-UNITS as its target emission has more than one unit, DNAME-COPY
\ as the band lays steps after its code (EM-STEPS), which an alias or a run word hb lays shares.
: BUILD-FLAGS ( n -- n )
   {: r:n :}
   r XREF-REC {: rec:^ :}
   rec XREF-FLAGS DNAME-UNITS invert and {: f:n :}
   rec XREF-START {: a:n :}
   a 0= if f exit then
   a NATIVE:KERNEL-PRIM 0 >= if f exit then
   a LINK-REC {: s:n :}
   s 0< if f exit then
   s NSHADOW:EMISSION@ {: e:n :}
   f DNAME-COPY invert and
   e STEPPED @ 0 >= if DNAME-COPY or then
   e NSHADOW:FUNCTIONS 1 > if DNAME-UNITS or then ;

\ Build record r's entry at the target's link address.
: ENTRY-ADDRESS ( n -- n )
   {: r:n :}
   r XREF-REC XREF-START {: a:n :}
   a 0= if 0 exit then
   a LINK-ADDRESS {: to:n :}
   to -1 <> if to exit then
   r XREF-REC XREF-NAME$ {: name:str :}
   s" E-LINK-RECORD-ENTRY" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` enters at " REJECTION:EMIT-STR  a REJECTION:EMIT-N
   s" , which is no code the engine holds" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` in a file the engine build loads" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;


\ Build record r's source when r is an alias but not of a does> clause, else -1; an owned
\ primitive's record has a facts text, an alias none. Asked in index order from SHADOW-AT 0.
: EXPORT-SOURCE ( n -- n )
   {: r:n :}
   r XREF-REC {: rec:^ :}
   rec CK-REC-FACTS-SLOT XREF-CELL@ 0<> if -1 exit then
   r SHADOW-ENTRY  rec XREF-WORDLIST  KIND  KIND-ALIAS <> if -1 exit then
   r SAME-START {: src:n :}
   src 0 < if -1 exit then
   src 1 - XREF-DOES-COMPANION? if -1 exit then
   src ;

\ Build record r at target index k: [32], the facts text's offset from the image's DATA,
\ holds in the target's, as does an export's source index. Only an engine keeps records, and it
\ places every routine, so each laid copy word's steps follow its code (BUILD-FLAGS).
: BUILD-REC, ( n n -- )
   {: r:n k:n :}
   r XREF-REC {: rec:^ :}
   k DREC * {: at:n :}
   rec XREF-WORDLIST {: wid:n :}
   wid XREF:PACKAGE-WL? if -1 else r EXPORT-SOURCE then {: src:n :}
   wid XREF:PACKAGE-WL? if
      rec XREF-PKG-PUBLIC r WID-MAP NATIVE:U64,
      rec XREF-PKG-PRIVATE r WID-MAP NATIVE:U64,
   else
      r ENTRY-ADDRESS {: entry:n :}
      entry 0<> if entry at CODE-CELL, else 0 NATIVE:U64, then
      r BUILD-LEN NATIVE:U64,
   then
   wid XREF:PACKAGE-WL? if rec XREF-FLAGS else r BUILD-FLAGS then NATIVE:U64,
   rec XREF-EXT? if
      NATIVE:TEXT-VA  r FIRST-REC @ - NAME-AT @ +  at 24 + CODE-CELL,
   else
      rec XREF-NAME-SLOT XREF-CELL@ NATIVE:U64,
   then
   src 0 >= if  -1  PRIMS src +  FIRST-REC @ -  -
   else  rec CK-REC-FACTS-SLOT XREF-CELL@  then  NATIVE:U64,
   wid r WID-MAP NATIVE:U64, ;


: NAME-POOL ( -- )
   ndict@ FIRST-REC @ - NAME-AT-RESERVE
   ndict@ FIRST-REC @ ?do
      i XREF-REC {: rec:^ :}
      rec XREF-EXT? if
         NATIVE:SIZE  i FIRST-REC @ - NAME-AT !
         rec XREF-NAME$ NATIVE:BYTES,
      then
   loop ;


: TARGET-NDICT ( -- n ) PRIMS  ndict@ +  FIRST-REC @ - ;


\ After DATA-IMAGE: the names, then at an 8-byte boundary the records, then
\ the record list.
: RECORD-IMAGE ( -- )
   NAME-POOL
   NATIVE:SIZE NAMES-END !
   PAD8
   0 RLISTED-N !
   LRECS NATIVE:LABEL@ NATIVE:BIND
   PRIMS 0 ?do i PRIM-REC, loop
   0 SHADOW-AT !
   ndict@ FIRST-REC @ ?do  i  PRIMS i + FIRST-REC @ -  BUILD-REC,  loop
   LRECS-END NATIVE:LABEL@ NATIVE:BIND
   LRLIST NATIVE:LABEL@ NATIVE:BIND
   RLISTED-N @ 0 ?do i RLISTED @ NATIVE:U64, loop
   LRLIST-END NATIVE:LABEL@ NATIVE:BIND
   RLISTED-RELEASE  NAME-AT-RELEASE  PRIM-FACTS-AT-RELEASE ;


\ An engine's header cells beside HEADER-CELLS': the record count the seal
\ covers, the wordlist counter and the types wordlist, as the target numbers them.
: ENGINE-CELLS ( -- )
   TARGET-NDICT s" SEAL-NDICT-CELL" NATIVE:SYM HEADER!
   TARGET-WIDN s" WIDN-CELL" NATIVE:SYM HEADER!
   FIRST-DYNAMIC-WID TYPES-WL FIRST-WID - +  s" TYPES-WL-CELL" NATIVE:SYM HEADER! ;


: SET? ( n -- bool ) COPY-CELLS @ 0<> ;

\ The first COPY-RUNS run NEXT-SET may still need: the cells asked of it ascend within a
\ pass, which starts it at 0.
variable COPY-RUN-AT

\ After the last store into the copy: each run's from rounded down to a cell,
\ its to rounded up.
: TOUCH-RUNS ( -- )
   COPY-RUNS RUNS@ {: v:^ :}
   v 0 VEC:RESIZE
   0 COPY-AT  COPY-N CELL *  v CELL-RUNS+
   v VEC:COUNT 0 ?do
      v i VEC:AT {: at:^ :}
      at @ CELL /  at !
   loop ;

\ The first non-zero cell at or after cell i and before end, or end, reading
\ each cell.
: SCAN ( n n -- n )
   {: end:n :}
   begin dup end < if dup SET? 0= else false then while 1+ repeat ;

\ COPY-RUN-AT's run's end, no later than end.
: TOUCHED-END ( n -- n ) COPY-RUNS RUNS@ COPY-RUN-AT @ RUN@ nip min ;

\ The first non-zero cell at or after cell i and before end, or end; i itself
\ when it is not before end.
: NEXT-SET ( n n -- n )
   {: end:n :}
   dup end >= if exit then
   COPY-RUNS RUNS@ {: v:^ :}
   begin
      dup end < if dup v COPY-RUN-AT rot RUN-PAST v RUNS-N < else false then
   while
      v COPY-RUN-AT @ RUN@ drop max  end TOUCHED-END  SCAN
      dup end TOUCHED-END < if exit then
   repeat
   drop end ;

\ The cell after the run whose first cell is i, no later than end. A run's
\ header costs two cells, so a gap of one or two zero cells stays inside it
\ and three end it.
: RUN-END ( n n -- n )
   {: end:n :}
   begin dup 1+ end NEXT-SET  2dup swap - 3 <=  over end < and while nip repeat
   drop 1+ ;

: RUN, ( n n [ n -- ] -- )
   {: first:n end:n emit :}
   first CELL * emit execute  end first - emit execute
   end first ?do i COPY-CELLS @ emit execute loop ;

\ The copy's cells [from, to) as runs [off u64][n u64][n cells], off the run's
\ byte offset from DATA, each cell given to emit; zero cells outside a run are
\ not written.
: RUNS, ( n n [ n -- ] -- )
   {: from:n to:n emit :}
   0 COPY-RUN-AT !
   from to NEXT-SET
   begin dup to < while
      dup to RUN-END  2dup emit RUN,  nip  to NEXT-SET
   repeat drop ;


: CARRIER$ ( -- str ) 0 CARRIER CARRIER-N @ >str ;

\ The copy in pages, the last one zero past the copy's end.
: PAGE-CELLS ( -- n ) PAGE-BYTES CELL / ;
: PAGES ( -- n ) COPY-N PAGE-CELLS 1- + PAGE-CELLS / ;

\ Whether page p holds a non-zero cell.
: PAGE-SET? ( n -- bool )
   PAGE-CELLS * {: first:n :}
   first PAGE-CELLS + COPY-N min {: end:n :}
   first end NEXT-SET end < ;

\ The page holding the first non-zero cell at or after cell i, or PAGES.
: NEXT-PAGE ( n -- n )
   COPY-N NEXT-SET dup COPY-N < if PAGE-CELLS / else drop PAGES then ;

\ The page after the run of carried pages whose first is p.
: PAGE-RUN-END ( n -- n )
   begin 1+ dup PAGES < if dup PAGE-SET? else false then while repeat ;

\ Page p's bytes appended to the carrier.
: CARRY-PAGE ( n -- )
   PAGE-BYTES * {: from:n :}
   CARRIER-N @ {: at:n :}
   at PAGE-BYTES + CARRIER-RESERVE
   COPY-N CELL * from - PAGE-BYTES min {: u:n :}
   from COPY-AT  at CARRIER  u BYTE-COPY
   PAGE-BYTES u ?do 0 at i + CARRIER c! loop
   PAGE-BYTES CARRIER-N +! ;

: PAGE-RUN, ( n n -- )
   {: first:n end:n :}
   first PAGE-BYTES * NATIVE:U64,
   end first - PAGE-BYTES * NATIVE:U64,
   end first ?do i CARRY-PAGE loop ;

\ An engine's copy as page runs [off u64][bytes u64], both multiples of
\ PAGE-BYTES, each a maximal run of pages holding a non-zero cell; the pages
\ go to CARRIER, and a page of zero cells is not carried.
: PAGE-RUNS, ( -- )
   0 CARRIER-N !  0 COPY-RUN-AT !
   0 NEXT-PAGE
   begin dup PAGES < while
      dup PAGE-RUN-END tuck PAGE-RUN,  PAGE-CELLS * NEXT-PAGE
   repeat drop ;

: CARRIER-U64, ( n -- )
   CARRIER-N @ {: at:n :}
   at CELL + CARRIER-RESERVE
   at CARRIER LE:U64!  CELL CARRIER-N +! ;

\ The stored region's bytes in the carrier, then zeros to a cell boundary.
: CARRY-STORED ( -- )
   STORED-START @ {: from:n :}
   STORED-END @ from - {: u:n :}
   u CELL 1- +  CELL negate and {: padded:n :}
   padded CARRIER-RESERVE
   from COPY-AT  0 CARRIER  u BYTE-COPY
   padded u ?do 0 i CARRIER c! loop
   padded CARRIER-N ! ;

\ The bytes the table's records span: a page run when the stored region holds
\ a byte, then the cell runs' record.
: TABLE-BYTES ( -- n )
   STORED-END @ STORED-START @ - 0 > if 32 else 16 then ;

\ A stripped program's table and carrier: the stored region moved, the rest stored.
: STORED-RUNS, ( -- )
   STORED-START @ {: from:n :}
   STORED-END @ from - {: u:n :}
   u 0 > if  from SLIDE @ - NATIVE:U64,  SLIDE @ u + NATIVE:U64,  then
   CARRY-STORED
   SLIDE @ CARRIER-N @ + NATIVE:U64,
   0  from CELL /  ['] CARRIER-U64, RUNS,
   STORED-END @ CELL 1- + CELL /  COPY-N  ['] CARRIER-U64, RUNS,
   SLIDE @ CARRIER-N @ + NATIVE:U64, ;

\ An ELF or PE image's table and carrier: an engine's page runs and no cell runs, a
\ stripped program's STORED-RUNS,.
: CARRIER-RUNS, ( -- )
   ENGINE? @ 0= if STORED-RUNS, exit then
   PAGE-RUNS,  0 NATIVE:U64,  0 NATIVE:U64, ;


\ The cells holding a code address, the code header cells last.
: DATA-LIST ( [ n -- ] -- )
   {: emit :}
   0 LISTED-N !  ['] LIST-ENTRY EACH-KEPT
   emit LIST,
   emit LIST-HEADER ;

\ Rejects a target whose image format, named by the text, the link writes no
\ file for.
: NO-WRITER ( str -- )
   {: format:str :}
   s" E-LINK-NO-WRITER" REJECTION:OPEN
   s" the link has no file writer for a " REJECTION:EMIT-STR
   format REJECTION:EMIT-STR  s"  target" REJECTION:EMIT-STR
   REJECTION:HELP
   s" build for a Linux or macOS target" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Prepare after LAYOUT, when every retained entry has a link offset.
: PREPARE-DATA ( -- )
   KEPT-COPY
   ['] COPY-ENTRY EACH-KEPT
   HEADER-CELLS
   ENGINE? @ if ENGINE-CELLS RECOVERY-CELLS then
   TOUCH-RUNS ;

\ A stripped Mach-O's complete tail can be serialized before placing code.
\ CARRIER holds the exact bytes, not an estimate of the final text extent.
variable MACHO-RUN-BYTES

: PREPARE-MACHO-TAIL ( -- )
   PREPARE-DATA
   0 CARRIER-N !
   0 COPY-N ['] CARRIER-U64, RUNS,
   CARRIER-N @ MACHO-RUN-BYTES !
   ['] CARRIER-U64, DATA-LIST ;

: MACHO-TAIL, ( -- )
   NATIVE:SIZE CODE-END !
   PAD8
   LIMAGE NATIVE:LABEL@ NATIVE:BIND
   0 CARRIER MACHO-RUN-BYTES @ >str NATIVE:BYTES,
   LIMAGE-END NATIVE:LABEL@ NATIVE:BIND
   LLIST NATIVE:LABEL@ NATIVE:BIND
   MACHO-RUN-BYTES @ CARRIER
   CARRIER-N @ MACHO-RUN-BYTES @ - >str NATIVE:BYTES,
   LLIST-END NATIVE:LABEL@ NATIVE:BIND ;

\ Other products retain their direct emission.
: DATA-IMAGE ( RTARGET:image -- )
   {: image:RTARGET:image :}
   NATIVE:SIZE CODE-END !
   PAD8
   LIMAGE NATIVE:LABEL@ NATIVE:BIND
   PREPARE-DATA
   image MATCH RTARGET:image
      macho OF 0 COPY-N ['] NATIVE:U64, RUNS, ENDOF
      elf OF CARRIER-RUNS, ENDOF
      pe OF CARRIER-RUNS,  DATA-LEN NATIVE:U64, ENDOF
      wasm OF s" Wasm" NO-WRITER ENDOF
   ;MATCH
   LIMAGE-END NATIVE:LABEL@ NATIVE:BIND
   LLIST NATIVE:LABEL@ NATIVE:BIND
   image MATCH RTARGET:image
      macho OF ['] NATIVE:U64, DATA-LIST ENDOF
      elf OF ENDOF
      pe OF ENDOF
      wasm OF s" Wasm" NO-WRITER ENDOF
   ;MATCH
   LLIST-END NATIVE:LABEL@ NATIVE:BIND ;


\ Region kind k spans labels a to b.
: LABEL-REGION+ ( n ^n ^n -- )
   {: k:n a:^ b:^ :}
   k  a LABEL-OFFSET  b LABEL-OFFSET  REGION+ ;

\ What DATA-IMAGE and RECORD-IMAGE appended, for the map.
: REGIONS ( -- )
   DATA-KIND LIMAGE LIMAGE-END LABEL-REGION+
   DATA-LIST-KIND LLIST LLIST-END LABEL-REGION+
   ENGINE? @ 0= if exit then
   NAMES-KIND  LLIST-END LABEL-OFFSET  NAMES-END @  REGION+
   RECORDS-KIND LRECS LRECS-END LABEL-REGION+
   RECORD-LIST-KIND LRLIST LRLIST-END LABEL-REGION+ ;

: ADOPT-LABELS ( -- )
   NATIVE:ADOPT
   s" IMAGE" NATIVE:SYM-LABEL LIMAGE NATIVE:LABEL!
   s" IMAGE-END" NATIVE:SYM-LABEL LIMAGE-END NATIVE:LABEL!
   s" LIST" NATIVE:SYM-LABEL LLIST NATIVE:LABEL!
   s" LIST-END" NATIVE:SYM-LABEL LLIST-END NATIVE:LABEL!
   s" UNCAUGHT" NATIVE:SYM-LABEL LUNCAUGHT NATIVE:LABEL!
   s" SIGH" NATIVE:SYM-LABEL LSIGH NATIVE:LABEL!
   s" NCOUNT" NATIVE:SYM-LABEL LNCOUNT NATIVE:LABEL!
   s" DICT" NATIVE:SYM-LABEL LDICT NATIVE:LABEL!
   PE? if s" FRAME-HANDLER" NATIVE:SYM-LABEL LFRAME-HANDLER NATIVE:LABEL! then
   ENGINE? @ 0= if exit then
   s" RECS" NATIVE:SYM-LABEL LRECS NATIVE:LABEL!
   s" RECS-END" NATIVE:SYM-LABEL LRECS-END NATIVE:LABEL!
   s" RLIST" NATIVE:SYM-LABEL LRLIST NATIVE:LABEL!
   s" RLIST-END" NATIVE:SYM-LABEL LRLIST-END NATIVE:LABEL!
   s" FLOORREC" NATIVE:SYM-LABEL LFLOORREC NATIVE:LABEL! ;


\ After LAYOUT, a stripped ELF program's data laid again with its stored region
\ at the offset in its file page the carrier's first byte will take.
: SLIDE-DATA ( -- )
   0 SLIDE !
   ELF? 0= if exit then
   BAND-END @ 7 + -8 and  TABLE-BYTES +
   NATIVE:ELF-IMPORTS$ ELF:CARRIER-OFF  PAGE-BYTES mod  SLIDE !
   SLIDE @ LAY-REGIONS ;

\ A stripped program's code: the start-up and the kernel code, routines and data
\ it reaches, with LUNCAUGHT, LSIGH and LFRAME-HANDLER, which only headers read.
: LINK-STRIPPED ( RTARGET:image -- )
   {: image:RTARGET:image :}
   ADOPT-LABELS
   ROUTINES
   REACH-DATA
   LUNCAUGHT NATIVE:LABEL@ NATIVE:ROOT-LABEL
   LSIGH NATIVE:LABEL@ NATIVE:ROOT-LABEL
   PE? if LFRAME-HANDLER NATIVE:LABEL@ NATIVE:ROOT-LABEL then
   NATIVE:CUT
   NATIVE:SIZE KERNEL-END !
   false LAYOUT
   SLIDE-DATA
   image RTARGET-IMAGE:MACHO RTARGET-IMAGE:EQ if
      PREPARE-MACHO-TAIL
      IOS? if
         NATIVE:MACHO-IMPORTS$ MACHO:LIVE-IMPORTS IOS-LIVE-IMPORTS !
         BAND-END @ 7 + -8 and CARRIER-N @ + {: textlen:n :}
         NATIVE:TEXT-VA textlen IOS-LIVE-IMPORTS @ MACHO:IOS-DATA-VA IOS-DATA-BASE !
         NATIVE:TEXT-VA IOS-DATA-BASE @ A64ICODE:DATA-BASE!
         NATIVE:TEXT-VA dup textlen MACHO:IOS-GOT-VA A64ICODE:IMPORT-BASE!
      then
      ['] DATA-ADDRESS IOS? PLACE-LAID
      MACHO-TAIL, exit
   then
   ['] DATA-ADDRESS false PLACE-LAID
   image DATA-IMAGE ;


\ Kind k's chain in the kernel becomes adrp+add of the entry of k's word in
\ C2-MEM's public wordlist wid. An engine build loads and seals C2-MEM's seven
\ words before its link, which places every routine.
: SCOPE-ENTRY! ( n n -- )
   {: wid:n k:n :}
   k CHECK:SCOPE-WORD$ wid CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF s" linker: C2-MEM lacks a scope word" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec XREF-START LINK-ADDRESS {: to:n :}
   k NATIVE:SCOPE-SITE NATIVE:OFFSET {: at:n :}
   to  NATIVE:TEXT-VA at +  NATIVE:CODE at +  NATIVE:CODE-ADDRESS! ;


\ After PLACE-ROUTINES, scope-kind?'s chains name C2-MEM's entries; a target
\ without C2-MEM leaves them 0.
: SCOPE-ENTRIES ( -- )
   s" C2-MEM" BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH XREF-PKG-PUBLIC {: wid:n :}
   9 2 ?do wid i SCOPE-ENTRY! loop ;


\ Run word k's code in the image: the shadow record of the tree's word of its
\ package and name, -1 for a build that defines none.
: PROVIDED-TO! ( n -- )
   {: k:n :}
   k PROVIDED-PKG$ BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: pkg:^ :}
   k PROVIDED-NAME$ pkg XREF-PKG-PRIVATE CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF ENDOF
      some OF XREF-START REC-AT k PROVIDED-TO ! ENDOF
   ;MATCH ;


\ An engine's code: the start-up, the whole kernel, every routine, DATA, then
\ the records, for the image.
: LINK-ENGINE ( RTARGET:image -- )
   {: image:RTARGET:image :}
   0 SLIDE !
   ADOPT-LABELS
   NATIVE:SIZE KERNEL-END !
   PRIM-TEXTS
   ROUTINES REACH-ALL
   PROVIDED-N 0 ?do i PROVIDED-TO! loop
   true ['] DATA-ADDRESS PLACE-ROUTINES
   SCOPE-ENTRIES
   image DATA-IMAGE
   RECORD-IMAGE ;


\ The address of an ELF carrier's first byte.
: CARRIER-AT ( -- n ) s" CARRIER-VA" NATIVE:SYM SLIDE @ + ;

\ Write the linked image in the image's format, and sign it unless it is a
\ PE image.
: EMIT-IMAGE ( str str RTARGET:image -- )
   {: sig:str path:str image:RTARGET:image :}
   image MATCH RTARGET:image
      macho OF
         IOS? if
            MACHO:ASM-CODE NATIVE:TEXT-VA IOS-LIVE-IMPORTS @ IOS-MINOS @ IOS-SDK @ IOS-AREA-END IOS-LIBRARIES @ MACHO:BUILD-IOS-IMAGE
         else
            sig MACHO:SET-SIGID
            MACHO:ASM-CODE NATIVE:TEXT-VA NATIVE:MACHO-IMPORTS$ MACHO:BUILD-IMAGE
            MACHO:CODESIG2
         then
      ENDOF
      elf OF
         sig ELF:SET-SIGID
         NATIVE:X64? if NATIVE:TEXT-VA X64CODE:FIXUPS! then
         NATIVE:CODE NATIVE:SIZE >str NATIVE:TEXT-VA NATIVE:ELF-IMPORTS$
         CARRIER-AT CARRIER$ TARGET @ RTARGET:ARCH@ ELF:BUILD
         ELF:CODESIG2
      ENDOF
      pe OF
         NATIVE:TEXT-VA X64CODE:FIXUPS!
         NATIVE:CODE NATIVE:SIZE >str NATIVE:TEXT-VA
         LFRAME-HANDLER LABEL-OFFSET
         NATIVE:PE-IMPORTS$ CARRIER$ PE:BUILD
      ENDOF
      wasm OF s" Wasm" NO-WRITER ENDOF
   ;MATCH
   path DRV-WRITE-IMAGE ;

\ The image bytes EMIT-IMAGE wrote last.
: WRITTEN$ ( -- str ) IMAGE-BYTES:MBUF IMAGE-BYTES:MLEN@ >str ;

\ Link the open space's program and write it, signed, to the path, in the
\ image's format; the caller first reads the kernel object of the
\ build's kind and stores the program's entry. Only an engine's records read
\ facts texts, so only an engine's link places those the build's body held,
\ after every file, where no file's literal can name one. The program goes to
\ a file staged beside the path and renamed over it: macOS kills a signed
\ program rewritten in place.
: WRITE-PROGRAM ( str RTARGET:image -- )
   {: path:str image:RTARGET:image :}
   IOS? if
      ENGINE? @ if s" iOS supports only ahead-of-time programs" EXIT-STATUS:USAGE die then
      IOS-MINOS @ 0= IOS-SDK @ IOS-MINOS @ < or if
         s" iOS requires explicit minimum OS and SDK versions" EXIT-STATUS:USAGE die
      then
   then
   ENGINE? @ if 0 PLACE-FACTS then
   image ENGINE? @ if LINK-ENGINE else LINK-STRIPPED then
   path [: ENGINE? @ if SIGN-ID:ENGINE$ else SIGN-ID:PROG$ then swap
      image EMIT-IMAGE ;] FS:REPLACE-CACHED
   REGIONS  path WRITTEN$ CODE-END @ WRITE-MAP ;

public

\ Packed Mach-O version values, selected by the app's SDK and deployment target.
: IOS-VERSIONS! ( n n -- ) IOS-SDK ! IOS-MINOS ! ;
: IOS-LIBRARIES! ( str -- ) IOS-LIBRARIES ! ;

\ The open build's first record.
: FIRST-RECORD ( -- n ) FIRST-REC @ ;

\ The index the target gives build record r: its kernel's primitives come
\ first, as many as the kernel object's primitives (RECORD-IMAGE).
: TARGET-INDEX ( n -- n ) NATIVE:PRIM-N +  FIRST-REC @ - ;

\ Link the open space's program and write it to the path: a Wasm target's as a
\ module, a Mach-O, ELF or PE target's as WRITE-PROGRAM does. GOING comes
\ first: outside a build no target is open for the match to read.
: WRITE ( str -- )
   {: path:str :}
   false GOING
   TARGET @ RTARGET:IMAGE@ {: image:RTARGET:image :}
   image MATCH RTARGET:image
      macho OF path image WRITE-PROGRAM ENDOF
      elf OF path image WRITE-PROGRAM ENDOF
      pe OF path image WRITE-PROGRAM ENDOF
      wasm OF path WASM:WRITE-MODULE ENDOF
   ;MATCH ;

;package
;using
