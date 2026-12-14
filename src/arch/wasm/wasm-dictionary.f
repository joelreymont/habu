\ Data owner for the portable kernel's dictionary rows and definition
\ occurrences. Like the native kernel, rewinding active rows never rewinds
\ the issuance sequence. This owns storage, not the checker publication
\ policy or the callable table. Those callers decide when a row is allowed
\ to become visible.
require src/habu/layout.f
require src/lib/error.f
require src/lib/string.f
require src/habu/xref.f

package WASM-DICTIONARY
private

DYNAMIC-BUFFER ROWS u8
DYNAMIC-BUFFER OCCURRENCES n
variable LIVE
variable LAST-ISSUED
variable READY

CAST: ROW>RECORD ( ^u8 -- ^n )

: CHECK-READY ( -- )
   READY @ 0= if E-COMP-STATE throw then ;


\ Seed the existing ABI's dictionary from the relocated rows of the
\ engine image. Occurrences belong to this live instance, not to the image.
\ Validate the image size before opening anything.
: OPEN-FROM ( str -- ) {: rows:str :}
   rows STR:LEN {: bytes:n :}
   bytes DREC mod 0<>  bytes DICT-CAP DREC * > or  READY @ 0<> or
   if E-COMP-STATE throw then
   DICT-CAP DREC * ROWS-RESERVE
   DICT-CAP OCCURRENCES-RESERVE
   bytes 0 > if rows STR:DATA  0 ROWS bytes BYTE-COPY then
   bytes DREC / {: n:n :}
   n 0 ?do i 1 + i OCCURRENCES ! loop
   n LIVE !  n LAST-ISSUED !  1 READY ! ;

: OPEN ( -- ) s" " OPEN-FROM ;

: BASE ( -- ^u8 ) CHECK-READY 0 ROWS ;

: COUNT ( -- n )
   CHECK-READY LIVE @ ;

\ Access an active row. The pending row is not exposed by this reader.
: RECORD ( n -- ^u8 ) {: k:n :}
   k 0 <  k COUNT >= or if E-COMP-STATE throw then
   k DREC * ROWS ;

\ Match the native fallback scan: newest live name in this wordlist,
\ case-insensitive, using the exact inline/extended record layout.
: LOOKUP ( str n -- nullable<n> ) {: name:str wid:n :}
   COUNT begin dup 0 > while
      1 - dup RECORD ROW>RECORD {: row:^ :}
      row XREF-WORDLIST-SLOT XREF-CELL@ wid = if
         row XREF-NAME$ name STR:=CI if
            drop row NULLABLE:SOME exit
         then
      then
   repeat drop NULLABLE:NONE ;

: OCCURRENCE ( n -- n ) {: k:n :}
   k 0 <  k COUNT >= or if 0 exit then
   k OCCURRENCES @ ;

\ The compiler uses the row at COUNT while a definition is pending.
: PENDING ( -- ^u8 )
   COUNT dup DICT-CAP >= if E-COMP-STATE throw then
   DREC * ROWS ;

\ The caller already wrote and checked the pending record.
: COMMIT ( -- n )
   COUNT {: k:n :}
   k DICT-CAP >= if E-COMP-STATE throw then
   LAST-ISSUED @ 1 + {: next:n :}
   next 0= if E-COMP-STATE throw then
   next k OCCURRENCES !
   next LAST-ISSUED !
   k 1 + LIVE !
   k ;

\ Seed fixtures and other checked inputs can copy a complete row and
\ commit it through exactly the same occurrence path.
: APPEND ( str -- n ) {: row:str :}
   row STR:LEN DREC <> if E-COMP-STATE throw then
   row STR:DATA PENDING DREC BYTE-COPY
   COMMIT ;

\ Retain row bytes for readers that still hold a data address, as native
\ compilation failure retains its code and data. They are not live records.
: CUT ( n -- ) {: mark:n :}
   COUNT {: old:n :}
   mark 0 <  mark old > or if E-COMP-STATE throw then
   old mark ?do 0 i OCCURRENCES ! loop
   mark LIVE ! ;

;package
