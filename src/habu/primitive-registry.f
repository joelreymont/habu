\ primitive-registry.f - build-side primitive metadata shared by every backend's
\ engine builder: checks each registered body's name against the specification
\ table, answers the seed dictionary's name and wid cells, and rejects a kept entry
\ no body answered. Code positions arrive only as `label` values and no code is
\ emitted, so it loads without an instruction set. Names are offsets, so growing
\ either buffer cannot invalidate an earlier entry.
require src/core/exit-status.f
require src/core/layout-buffer.f
require src/core/bytes.f
require src/core/roles.f
require src/habu/layout.f               \ OWNER-API-PRI-WID, DNAME-INT
require src/habu/prims.f                \ PRIM-SPEC, the specification table
require src/habu/wl.f                   \ WL:PRIMITIVES, a built-in entry's wid

package ENGINE-PRIMS

6 constant ENTRY-CELLS
DYNAMIC-BUFFER ENTRIES n
DYNAMIC-BUFFER NAMES n
variable USED
variable NAME-BYTES

: ENTRY-FIELD ( n n -- ^n ) {: entry:n field:n :}
   entry 0 < entry USED @ >= or if E-LAYOUT-BOUNDS throw then
   entry ENTRY-CELLS * field + ENTRIES ;

: RESERVE ( n -- ) {: size:n :}
   USED @ 1+ ENTRY-CELLS * ENTRIES-RESERVE
   NAME-BYTES @ size + CELL 1- + CELL / NAMES-RESERVE ;

: OPEN-RECORD ( str -- ) {: name:str :}
   s" E-PRIM-TABLE" REJECTION:OPEN
   s" primitive `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" `" REJECTION:EMIT-STR ;

: STOP-RECORD ( str -- )
   REJECTION:HELP  REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: SPEC-MISSING ( str -- )
   OPEN-RECORD
   s"  has a backend body but no entry in src/habu/prims.f" REJECTION:EMIT-STR
   s" add its entry to src/habu/prims.f, or remove the body" STOP-RECORD ;

public

: COUNT ( -- n ) USED @ ;
: RESET ( -- ) 0 USED ! 0 NAME-BYTES ! ;

: ADD ( str label label -- n ) {: name:str first:label last:label :}
   name STR:LEN {: size:n :}
   size RESERVE
   USED @ {: entry:n :}
   entry ENTRY-CELLS * ENTRIES {: dst:^ :}
   first LABEL>N dst ! last LABEL>N dst cell+ !
   size dst 2 cells + ! NAME-BYTES @ dst 3 cells + !
   -1 dst 4 cells + ! WL:PRIMITIVES dst 5 cells + !
   name STR:DATA 0 NAMES BYTE-VIEW NAME-BYTES @ + size BYTE-COPY
   NAME-BYTES @ size + NAME-BYTES !
   entry 1+ USED !
   entry ;

: FIRST-LABEL ( n -- label ) 0 ENTRY-FIELD @ >LABEL ;
: LAST-LABEL ( n -- label ) 1 ENTRY-FIELD @ >LABEL ;
: NAME-LEN ( n -- n ) 2 ENTRY-FIELD @ ;
: NAME$ ( n -- str ) {: entry:n :}
   0 NAMES BYTE-VIEW entry 3 ENTRY-FIELD @ + entry NAME-LEN >str ;
: NAME-LABEL ( n -- label ) 4 ENTRY-FIELD @ >LABEL ;
: NAME-LABEL! ( label n -- ) swap LABEL>N swap 4 ENTRY-FIELD ! ;
private
\ Gives the table's memory back.
: PRIMS-RELEASE ( -- ) ENTRIES-RELEASE NAMES-RELEASE RESET ;

: WID ( n -- n ) 5 ENTRY-FIELD @ ;
: WID! ( n n -- ) 5 ENTRY-FIELD ! ;
public

\ The table is which primitives exist: every body registers under a name
\ src/habu/prims.f specifies; the entry states the effect, the body the machine
\ code. SPEC-CHECK rejects a body with no entry, COMPLETE an entry no body answered.
: SPEC-CHECK ( str -- ) {: name:str :}
   name PRIM-SPEC:FIND 0 < if name SPEC-MISSING then ;

\ An engine helper is an engine-resident routine primitives reach by a direct
\ branch (a shared rejection, a bounds loop). HELPER-REGISTER records it as a
\ sealed system-private record over [start-addr, end-addr) stamped
\ OWNER-API-PRI-WID, hidden from raw searches (BSWL). DNAME folds the marker into
\ the baked name/flags cell.
: HELPER-REGISTER ( str n n -- )
   >LABEL swap >LABEL swap ADD OWNER-API-PRI-WID swap WID! ;

private

\ Whether a package entry (src/habu/prims.f EPPRIM: ... ECLOSE-PRIVATE) states the
\ primitive's effect.
: OWNED? ( str -- bool ) {: name:str :}
   PRIM-SPEC:COUNT 0 ?do
      i PRIM-SPEC:KIND@ PRIM-SPEC:K-PKG-PRIVATE = if
         i PRIM-SPEC:NAME$ name STR:= if unloop 0 0= exit then
      then
   loop
   0 0= 0= ;

\ DNAME-IMM for an immediate entry.
: IMM-BIT ( str -- n )
   PRIM-SPEC:FIND {: entry:n :}
   entry 0 < if 0 exit then
   entry PRIM-SPEC:IMMEDIATE? if DNAME-IMM else 0 then ;

public

\ An owned primitive's seed record is in OWNER-API-PRI-WID, which no source lookup
\ searches, whatever wordlist its body passed.
: HELPER-WID ( n -- n ) {: idx:n :}
   idx NAME$ OWNED? if OWNER-API-PRI-WID exit then
   idx WID ;

: DNAME ( n -- n ) {: idx:n :}
   idx NAME-LEN  idx NAME$ IMM-BIT or
   idx HELPER-WID OWNER-API-PRI-WID = if DNAME-INT or then ;

\ COMPLETE, run after the last body, rejects an entry this backend never answered:
\ an effect checked callers believe, with no code for the name.
private

\ The registered body of the name, or -1.
: BODY-ENTRY ( str -- n ) {: name:str :}
   USED @ 0 ?do
      i NAME$ name STR:= if i unloop exit then
   loop
   -1 ;

: NO-BODY ( str -- )
   OPEN-RECORD
   s"  has an entry in src/habu/prims.f but no body in this backend" REJECTION:EMIT-STR
   s" give it a body in the backend, or remove the entry" STOP-RECORD ;

: CHECK-ENTRY ( n -- )
   PRIM-SPEC:NAME$
   dup BODY-ENTRY 0 < if NO-BODY else drop then ;

: TWO-BODIES ( str -- )
   OPEN-RECORD
   s"  has two backend bodies; names fold case" REJECTION:EMIT-STR
   s" remove one body" STOP-RECORD ;

\ Names fold case: entries that differ only in case register one name.
: CHECK-UNIQUE ( n -- ) {: entry:n :}
   USED @ entry 1+ ?do
      i NAME$ entry NAME$ STR:=CI if entry NAME$ TWO-BODIES then
   loop ;

public

: COMPLETE ( -- )
   PRIM-SPEC:COUNT 0 ?do i CHECK-ENTRY loop ;

\ Every registered name is distinct, because the link maps entries by name.
: DISTINCT ( -- )
   USED @ 0 ?do i CHECK-UNIQUE loop ;

;package
