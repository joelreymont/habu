\ intern-table.f - the string tables, package INTERN's first part: a build
\ space's and hb's own. Loaded before checker.f by each core prefix so the
\ checker can reach it; src/habu/intern.f reopens INTERN.

package INTERN
private
EXPORT BOOT:data-base
EXPORT BOOT:scratch-cell-mark

\ error.f owns E-INTERN-REWIND but loads later: the same (code, name)
\ is registered here.
-8638 constant E-INTERN-REWIND

\ ---- a table ------------------------------------------------------------------
\ A table is three counts, the slot count, the filled count and the highest
\ text's end, and its slots, each a body or none.
1024 constant FIRST-SLOTS
EXPORT POINTER-STORAGE:TABLE-BASE
CAST: >SLOTS ( ^u8 -- ^nullable<u8> )

: SIZE-CELL ( ^n -- ^n ) ;                    \ a power of two, 0 while unmapped
: FILLED-CELL ( ^n -- ^n ) cell+ ;
: HIGHEST-CELL ( ^n -- ^n ) cell+ cell+ ;

\ These cells name memory this process mapped, so a save writes them zero and
\ the saved program's TABLE maps a fresh table.
variable SPACE-IMAGE     \ the image base the space's table serves, 0 for none
SPACE-IMAGE scratch-cell-mark
create SPACE-TABLE 3 cells SCRATCH-ALLOT
create OWN-TABLE 3 cells SCRATCH-ALLOT
TABLE-BASE SPACE-SLOTS
TABLE-BASE OWN-SLOTS

: IMAGE-BASE ( -- n ) data-base BOOT:IMAGE-BASE-CELL + @ ;
: SPACE? ( -- bool ) IMAGE-BASE 0 <> ;

: SLOTS-CELL ( ^n -- ^^u8 )
   SPACE-TABLE = if SPACE-SLOTS else OWN-SLOTS then ;


: SLOT-CELL ( ^n n -- ^nullable<u8> )
   {: t:^ k:n :}
   t SLOTS-CELL @ k cells + >SLOTS ;


\ A body's length is the cell before it.
: BODY$ ( ^u8 -- str )
   {: body:^ :}
   body  body CELL - CELL-VIEW @ >str ;


\ The address one past a body's text.
: BODY-END ( ^u8 -- n ) dup BODY$ STR:LEN swap PTR>N + ;


: SLOT-ENDS? ( n ^n str -- bool )
   {: k:n t:^ s:str :}
   t k SLOT-CELL @ MATCH nullable
      none OF 0 0= ENDOF
      some OF BODY$ s STR:= ENDOF
   ;MATCH ;


\ The slot holding the body equal to s, else the empty slot it goes in: one
\ exists, since a table is never more than half full (LAY).
: SLOT-FOR ( ^n str -- n )
   {: t:^ s:str :}
   t SIZE-CELL @ 1- {: mask:n :}
   FNV:BASIS32 s FNV:BYTES32 mask and
   begin dup t s SLOT-ENDS? 0= while 1+ mask and repeat ;


\ The address of the body in slot k, 0 when it is empty.
: SLOT-N ( ^n n -- n )
   SLOT-CELL @ MATCH nullable
      none OF 0 ENDOF
      some OF PTR>N ENDOF
   ;MATCH ;


: SLOT-PUT ( ^n ^u8 -- )
   {: t:^ body:^ :}
   body NULLABLE:SOME  t  t body BODY$ SLOT-FOR  SLOT-CELL !
   1 t FILLED-CELL +!
   body BODY-END  t HIGHEST-CELL @  max  t HIGHEST-CELL ! ;


\ The slots grow, so they are mapped outside DATA; a mapping starts zero, every
\ slot none.
: TABLE-MAP ( n -- ^u8 )
   cells {: bytes:n :}
   bytes map-anon 0 <> if drop bytes s" the intern table" REJECTION:MAP-PASS then ;


: TABLE-RELEASE ( ^u8 n -- )
   {: slots:^ n:n :}
   slots n cells munmap 0 <> if
      s" intern: table munmap failed" EXIT-STATUS:SYSTEM die
   then ;


: TABLE-OPEN ( ^n -- )
   {: t:^ :}
   FIRST-SLOTS TABLE-MAP t SLOTS-CELL !
   FIRST-SLOTS t SIZE-CELL !
   0 t FILLED-CELL !
   0 t HIGHEST-CELL ! ;


: SLOT-MOVE ( ^n ^nullable<u8> -- )
   {: t:^ slot:^ :}
   slot @ MATCH nullable
      none OF ENDOF
      some OF t swap SLOT-PUT ENDOF
   ;MATCH ;


: WIDEN ( ^n -- )
   {: t:^ :}
   t SLOTS-CELL @ {: old:^ :}
   t SIZE-CELL @ {: slots:n :}
   slots 2 * TABLE-MAP t SLOTS-CELL !
   slots 2 * t SIZE-CELL !
   0 t FILLED-CELL !
   0 t HIGHEST-CELL !
   slots 0 ?do  t  old i cells + >SLOTS  SLOT-MOVE  loop
   old slots TABLE-RELEASE ;


\ One `allot` bounds and zeroes the length cell, the text and the byte past it;
\ no `,`, so the cell never joins a created body's grid. It ends aligned.
: LAY ( ^n str -- ^u8 )
   {: t:^ s:str :}
   t FILLED-CELL @ 1+ 2 *  t SIZE-CELL @ > if t WIDEN then
   POINTER-STORAGE:ALIGN-APART here BYTE-VIEW {: head:^ :}
   CELL s STR:LEN 1 + + allot
   s STR:LEN head CELL-VIEW !
   head CELL + {: body:^ :}
   s STR:LEN 0 ?do s STR:DATA i + c@ body i + c! loop
   align
   t body SLOT-PUT
   body ;

public

\ Frees the table of the build whose space is closing.
: CLEANUP ( -- )
   SPACE-IMAGE @ 0= if exit then
   SPACE-TABLE SLOTS-CELL @  SPACE-TABLE SIZE-CELL @  TABLE-RELEASE
   0 SPACE-TABLE SIZE-CELL !  0 SPACE-IMAGE ! ;


\ Hands visit each body's address the build's table holds.
\ Bodies go stale only once DP moves back, and the build then writes nothing.
: EACH-STRING ( [ n -- ] -- )
   {: visit :}
   SPACE-IMAGE @ 0=  SPACE-IMAGE @ IMAGE-BASE <>  or if exit then
   SPACE-TABLE SIZE-CELL @ 0 ?do
      SPACE-TABLE i SLOT-N {: body:n :}
      body 0 <> if body visit execute then
   loop ;

private

: SPACE-OPEN ( -- )
   CLEANUP
   SPACE-TABLE TABLE-OPEN
   IMAGE-BASE SPACE-IMAGE ! ;


: TABLE ( -- ^n )
   SPACE? if
      SPACE-IMAGE @ IMAGE-BASE <> if SPACE-OPEN then
      SPACE-TABLE exit
   then
   OWN-TABLE SIZE-CELL @ 0= if OWN-TABLE TABLE-OPEN then
   OWN-TABLE ;


\ In a space the rejection comes before any lookup: a found address may sit above
\ a lowered DP.
: REWIND-REJECT ( -- )
   SPACE? if
      data-base DPHW-CELL + @ 0 <> if E-INTERN-REWIND throw then
   then ;


\ The first empty slot; one exists, since a table is never more than half full.
: EMPTY-SLOT ( ^n -- n )
   {: t:^ :}
   0 begin t over SLOT-CELL @ NULLABLE:SOME? while 1+ repeat ;


: SLOT-KEEP ( ^n n n -- )
   {: t:^ k:n limit:n :}
   t k SLOT-CELL @ MATCH nullable
      none OF ENDOF
      some OF
         NULLABLE:NONE t k SLOT-CELL !
         dup BODY-END limit <= if t swap SLOT-PUT else drop then
      ENDOF
   ;MATCH ;


\ The other cells mean nothing while the slot count is 0.
\ The rehash starts after an empty slot: a cleared slot would cut a later
\ body's probe chain unless every body after it in its cluster is put back.
: TABLE-CUT ( ^n n -- )
   {: t:^ limit:n :}
   t SIZE-CELL @ 0= if exit then
   t HIGHEST-CELL @ limit <= if exit then
   t EMPTY-SLOT {: e:n :}
   t SIZE-CELL @ {: slots:n :}
   0 t FILLED-CELL !
   0 t HIGHEST-CELL !
   slots 0 ?do
      t  e 1+ i +  slots 1- and  limit SLOT-KEEP
   loop ;

public

\ The address of the body equal to s in the current table, in DP-CELL's units;
\ 0 when none.
: FIND ( str -- n )
   {: s:str :}
   REWIND-REJECT
   TABLE {: t:^ :}
   t  t s SLOT-FOR  SLOT-N ;


: TEXT ( str -- n )
   {: s:str :}
   s FIND {: body:n :}
   body 0 <> if body exit then
   TABLE s LAY PTR>N ;


\ Forgets every text that ends above n (DP-CELL's units).
: KEEP-BELOW ( n -- )
   {: limit:n :}
   SPACE? if
      SPACE-IMAGE @ IMAGE-BASE <> if exit then
      SPACE-TABLE limit TABLE-CUT exit
   then
   OWN-TABLE limit TABLE-CUT ;

private

\ src/habu/intern.f STRING's entry while SPACE? holds.
: SPACE-STRING ( str -- n ) TEXT ;


\ src/habu/intern.f ADOPT's entry while SPACE? holds: puts a body the space's data
\ already holds into its table and answers 0; when the table holds its text, puts
\ nothing and answers that body's address.
: SPACE-ADOPT ( ^u8 -- n )
   {: body:^ :}
   TABLE {: t:^ :}
   t  t body BODY$ SLOT-FOR  SLOT-N {: held:n :}
   held 0 <> if held exit then
   t FILLED-CELL @ 1+ 2 *  t SIZE-CELL @ > if t WIDEN then
   t body SLOT-PUT
   0 ;

;package
