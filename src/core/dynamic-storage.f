\ dynamic-storage.f - checked transient allocation behind DYNAMIC-BUFFER
\ and HEAP. A buffer's storage is a BLOCK-HEAP block below 64 KiB of capacity
\ and its own mapping from 64 KiB; a HEAP record is a block. A buffer record
\ is a head cell holding the storage (`^nullable<a>`, none until the first
\ take and after a release) and the control cell right behind it, the
\ capacity (`^n`); a DYNAMIC-BUFFER's element width in bytes follows them.
\ RESERVE and RELEASE are private: a buffer's element width comes from its
\ declaration. No word stores through a view of a pointer cell; COPY alone
\ reads one as a number, to skip a zero. A release empties the record, so no
\ process address survives capture; the head and the control cell are
\ scratch, so a save or a file's object holds every record released even
\ while this process keeps them. It loads below the core-prefix mark: rewound
\ generated declarations call it.
package DYNAMIC-STORAGE
private

1 constant CONTROL-CELLS

EXPORT BOOT:MAIN-REGION

$7FFFFFFFFFFFFFFF constant MAX-BYTES

$10000 constant OWN-MAP

\ Whether a capacity is a BLOCK-HEAP block's. CELL-CEIL wraps a need within a
\ cell of MAX-BYTES below zero, a size only the mapping can reject.
: SMALL? ( n -- bool ) {: cap:n :} cap 0 >= cap OWN-MAP < and ;

\ Keep the existing cell-rounded capacity contract: 100 byte elements reserve
\ 104 addressable bytes; COPY below preserves every capacity byte.
: CELL-CEIL ( n -- n ) {: bytes:n :}
   bytes CELL mod {: part:n :}
   part 0= if bytes exit then
   bytes CELL part - + ;

: CAPACITY ( n n -- n ) {: need:n old:n :}
   old MAX-BYTES 2 / > if need CELL-CEIL exit then
   need old 2 * 64 max max CELL-CEIL ;

\ A capacity is whole cells, so copying cells keeps a fractional element's tail.
\ Fresh storage reads zero: a zero cell is skipped and its page stays untouched.
: COPY ( ^a ^a n -- ) {: src:^ dst:^ bytes:n :}
   bytes CELL / 0 ?do
      src i cells + BYTE-VIEW CELL-VIEW @ 0 <> if
         src i cells + BYTE-VIEW CELL-VIEW @
         dst i cells + BYTE-VIEW CELL-VIEW !
      then
   loop ;

\ A block holds whatever the record's element type is.
CAST: >STORAGE ( ^u8 -- ^a )

\ Zeroed storage of a capacity, and its return, by the capacity's kind.
: TAKE ( n -- ^a ) {: cap:n :}
   cap SMALL? if cap BLOCK-HEAP:TAKE >STORAGE exit then
   cap map-anon 0< if
      drop cap s" a dynamic buffer" REJECTION:MAP-PASS
   then >STORAGE ;

: GIVE ( ^a n -- ) {: p:^ cap:n :}
   cap SMALL? if p byte-view BLOCK-HEAP:FREE exit then
   p cap munmap 0< if
      s" dynamic storage: unmapping this process's own mapping failed"
      EXIT-STATUS:SYSTEM die
   then ;

\ The spin lock a remap runs under, one for the process.
: REMAP-LOCK ( -- ^n ) MAIN-REGION REMAP-LOCK-CELL + cell-view ;

: LOCK ( ^n -- ) begin dup 0 1 rot atomic-cas 0= until drop ;
: UNLOCK ( ^n -- ) 0 swap atomic! ;

public

\ Runs the quotation with the remap lock held, so a fork lands before or
\ after a remap, never inside. Parent and child each unlock their own copy.
: ACROSS-FORK ( [ -- n ] -- n )
   REMAP-LOCK {: m:^ :}
   m LOCK [: m UNLOCK ;] finally ;

private

\ The capacity decides: a fork child may hold a head stored before its
\ capacity, or a capacity zeroed before its head.
: HELD ( ^nullable<a> n -- nullable<a> )
   0= if drop NULLABLE:NONE exit then @ ;

\ Pointer before capacity: a fork child holds no capacity its storage lacks;
\ fresh before the old's return and a remap in the remap lock: no freed storage.
: ENLARGE ( ^a n n ^nullable<a> ^n -- )
   {: was:^ old:n cap:n cb:^ ctl:^ :}
   \ cap exceeds old, so a small cap makes both blocks.
   cap SMALL? if
      was byte-view old cap BLOCK-HEAP:REFIT if cap ctl ! exit then
   then
   old SMALL? 0= if
      [: was old cap mremap dup 0< if nip else
         drop NULLABLE:SOME cb ! cap ctl ! 0 then ;]
      ACROSS-FORK 0< if cap s" a dynamic buffer" REJECTION:MAP-PASS then
      exit
   then
   cap TAKE {: fresh:^ :}
   was fresh old COPY
   fresh NULLABLE:SOME cb !
   cap ctl !
   was old GIVE ;

: GROW ( n ^nullable<a> ^n n -- )
   {: need:n cb:^ ctl:^ old:n :}
   need old CAPACITY {: cap:n :}
   cb old HELD MATCH nullable
      none OF cap TAKE NULLABLE:SOME cb !  cap ctl ! ENDOF
      some OF old cap cb ctl ENLARGE ENDOF
   ;MATCH ;

\ Whether count elements of width bytes fit the capacity the cell holds.
: FITS? ( n n ^n -- bool ) @ -rot * >= ;

: MAKE-ROOM ( n ^nullable<a> ^n n -- ) {: count:n cb:^ ctl:^ width:n :}
   width 0 > if count MAX-BYTES width / > if
      count width s" a dynamic buffer" REJECTION:MAP-PASS-ELEMENTS
   then then
   count width ctl FITS? if exit then
   count width * cb ctl ctl @ GROW ;

\ Two operands below 2^31 multiply within MAX-BYTES, so only a larger or
\ negative one needs MAKE-ROOM's division to catch a product that wraps.
\ FITS? takes no locals, so its steps copy and a reserve that fits makes no
\ frame and calls nothing.
: RESERVE ( n ^nullable<a> ^n n -- ) {: count:n cb:^ ctl:^ width:n :}
   count width or 31 rshift 0= if count width ctl FITS? if exit then then
   count cb ctl width MAKE-ROOM ;

: RELEASE ( ^nullable<a> ^n -- ) {: cb:^ ctl:^ :}
   ctl @ {: cap:n :}
   cb cap HELD MATCH nullable
      none OF ENDOF
      some OF 0 ctl !  NULLABLE:NONE cb !  cap GIVE ENDOF
   ;MATCH ;

\ Each routine takes a DYNAMIC-BUFFER's record by its head, or by the cell
\ holding the head, last.
1 cells constant CTL-OFF
CONTROL-CELLS 1+ cells constant WIDTH-OFF

: HEAD-CTL ( ^nullable<a> -- ^n ) byte-view CTL-OFF + cell-view ;
: HEAD-WIDTH ( ^nullable<a> -- n ) byte-view WIDTH-OFF + cell-view @ ;

\ Reserves count elements in the record the cell holds.
: ENSURE ( n ^^nullable<a> -- )
   {: count:n b:^ :}
   b @ {: cb:^ :}
   count cb  cb HEAD-CTL  cb HEAD-WIDTH  RESERVE ;

\ Releases the record the cell holds.
: EMPTY ( ^^nullable<a> -- ) @ dup HEAD-CTL RELEASE ;

\ A HEAP child's routines, each taking the cell holding its record's width in
\ bytes last: a zero-filled record, a block, and its return.
: TAKE-RECORD ( ^n -- ^a ) @ BLOCK-HEAP:TAKE >STORAGE ;

: FREE-RECORD ( ^a ^n -- ) drop byte-view BLOCK-HEAP:FREE ;

\ The routine children are made over their routines' entries.
CAST: AS-ENTRY ( [ R -- S ] -- n )

EXPORT PROVIDED-XT:CHILD-RUN
EXPORT PROVIDED-XT:DEF-SEAL-NAME

EXPORT CHECK:CHECKER-DYNAMIC-INFO
EXPORT CHECK:CHECKER-LBUF-NAME-OK?
EXPORT CHECK:CHECKER-STORAGE-NAME-REJECT
EXPORT CHECK:CHECKER-STORAGE-REJECT
EXPORT CHECK:CHECKER-STORAGE-TYPE-REJECT
EXPORT CHECK:CHECKER-UNSEEN-PAIR
EXPORT CHECK:CHECKER-DERIVED-TYPE-REJECT
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-DECLARATION
EXPORT CHECK:STG-NO-NAME
: DECLARE ( -- )
   SRCLOC:TOKEN$ >str {: run:str :}
   LBUF:STORAGE-LINE-TOKEN {: ns:str :}
   ns STR:LEN 0= if
      s" DYNAMIC-BUFFER" run STG-NO-NAME CHECKER-STORAGE-REJECT exit
   then
   run ns REJECTION:NOT-A-NAME
   LBUF:STORAGE-PARSE-TYPE {: ts:str :}
   ns ns LBUF:LBUF-NAME-OK? 0= if exit then
   ns s" -RESERVE" LBUF:LBUF-SUFFIX-OK? 0= if exit then
   ns s" -RELEASE" LBUF:LBUF-SUFFIX-OK? 0= if exit then
   ts CHECKER-DYNAMIC-INFO 0= if
      drop
      ns s" -RESERVE" s" -RELEASE" CHECKER-UNSEEN-PAIR
      ns ts CHECKER-STORAGE-TYPE-REJECT exit
   then
   {: bytes:n :}
   ns CHILD-ABI:DYNAMIC bytes ts CHILD-RUN drop
   here {: v:^ :}
   WIDTH-OFF SCRATCH-ALLOT  bytes ,
   ns s" -RESERVE" LBUF:LBUF-SUFFIXED CHILD-ABI:RESERVE
   ['] ENSURE AS-ENTRY s" " CHILD-RUN drop  v LBUF:LDEFER-CELL
   ns s" -RELEASE" LBUF:LBUF-SUFFIXED CHILD-ABI:RELEASE
   ['] EMPTY AS-ENTRY s" " CHILD-RUN drop  v LBUF:LDEFER-CELL ;

\ NAME-NEW ( -- ^t ) takes a zeroed record and NAME-RELEASE ( ^t -- ) frees it;
\ a second release corrupts the heap. Each child holds the declared type's width.
: DECLARE-HEAP ( -- )
   SRCLOC:TOKEN$ >str {: run:str :}
   LBUF:STORAGE-LINE-TOKEN {: ns:str :}
   ns STR:LEN 0= if
      s" HEAP" run STG-NO-NAME CHECKER-STORAGE-REJECT exit
   then
   run ns REJECTION:NOT-A-NAME
   LBUF:STORAGE-PARSE-TYPE {: ts:str :}
   ns CHECKER-LBUF-NAME-OK? 0= if exit then
   ns DEF-SEAL-NAME
   ns s" -NEW" LBUF:LBUF-SUFFIX-OK? 0= if exit then
   ns s" -RELEASE" LBUF:LBUF-SUFFIX-OK? 0= if exit then
   ts CHECKER-DYNAMIC-INFO 0= if
      drop
      ns s" -NEW" s" -RELEASE" ts CHECKER-DERIVED-TYPE-REJECT exit
   then
   {: bytes:n :}
   ns s" -NEW" LBUF:LBUF-SUFFIXED CHILD-ABI:HEAP-NEW
   ['] TAKE-RECORD AS-ENTRY ts CHILD-RUN drop  bytes ,
   ns s" -RELEASE" LBUF:LBUF-SUFFIXED CHILD-ABI:HEAP-RELEASE
   ['] FREE-RECORD AS-ENTRY ts CHILD-RUN drop  bytes , ;

global

: DYNAMIC-BUFFER ( -- ) DECLARE ;
INTRINSIC-DECLARATION INTRINSIC
: HEAP ( -- ) DECLARE-HEAP ;
INTRINSIC-DECLARATION INTRINSIC

seal-package

;package
