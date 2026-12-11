\ region.f - a region: storage for records that end together, taken from
\ blocks of a backing allocator, which go once the region ends on a spare
\ list later regions take blocks from first. A block is a record holding the
\ address of its payload, which follows the record but in a block of one
\ request of CHUNK-BYTES or more: that payload is one request of the backing
\ allocator and the record another, so an arena maps the payload in exactly
\ the granules it asks. Such a payload of MEM-64K or more is freed to the
\ backing allocator instead, then its record: an arena maps it alone and
\ unmaps it.
\ Regions nest on a stack. NEW-REGION makes the first, whose stack record
\ and own record sit at the start of its first block; SUB-REGION makes one
\ on a region's stack that records where the stack stood. The regions of a
\ stack share its allocator, so bytes end with the newest region open when
\ taken: while a nested region that ends is open, no vector or texts made in
\ an outer one takes bytes or grows. A nested region never ended lasts as
\ long as the one it is in. LENT-REGION makes a first region in the rest
\ of the block a region's stack fills, a rest that stack leaves alone until
\ it goes back to that block, once the lent region ends or is adopted.
\ ADOPT-REGION hands a stack's first region to another region, whose stack
\ then holds its blocks as if taken there and goes on filling where the
\ adopted stack stopped; the adopted region's allocator passes every
\ request to the adopter's.
\ The allocator bumps in the block being filled. A region's first block
\ has a payload of FIRST-PAYLOAD, so a region holding a few hundred bytes,
\ as each of a nest of regions open together does, takes no CHUNK-BYTES
\ block. A request of CHUNK-BYTES or more takes a block of its own; a
\ smaller one that lacks room makes a new block of at least CHUNK-BYTES the
\ block being filled, whatever the last one's size: a region holding a few
\ KiB takes two blocks, and the blocks it spares fit the statement's
\ lasting texts.
\ A block's class is the least power of two holding its payload and, where
\ it comes first, its record.
\ A block is the least spare whose payload holds the size asked for, taken
\ whole where that payload is at most twice the size, so a later region
\ finds its CHUNK-BYTES block whole, or where a region takes it to fill
\ after its first block: the region fills that payload before it takes
\ another, so a larger spare is not bytes lost. Else it is one the backing
\ allocator makes with that payload or, above CHUNK-BYTES and once a spare
\ of its class is too small, its class's whole bytes. Which spare a
\ request should take turns on later requests: taking only one of its class,
\ or carving a larger one, lowered some statements' peaks and raised
\ others'. A resize stays in place when it shrinks, or when the record is
\ the newest in the block being filled and the new size, below CHUNK-BYTES,
\ fits there; else it allocates and copies, and a record of CHUNK-BYTES or
\ more gives its block back as END-REGION does. Free does nothing.
\ END-REGION gives back the blocks the stack added since the region began,
\ zeroed where they go on the spare list, zeroes what the region took of
\ the block then being filled and leaves the stack where it stood: nothing
\ the region held is read again.
\ REUSING-ALLOCATOR is a stack without regions, its record from the
\ backing allocator, for records that last as long as that allocator. It
\ takes blocks only from the spare list, carving what it takes from the end
\ of a spare of more than twice that size, and has none being filled until
\ it takes one; a request neither the block being filled nor a spare holds
\ goes to the backing allocator. No block it takes goes back to the spare
\ list: the backing allocator's release gives them back.
\ STORAGE CLASS. CALLER-OWNED: blocks are the backing allocator's; the
\ spare list is the caller's cell. An adopted stack's backing allocator is
\ the adopting region's, and its spare cell is taken there. A lent
\ stack's first block is the rest of its lender's fill block.

require src/lib/allocator.f
require src/lib/memory.f
require src/lib/sparql/statement.f

package SPARQL
private

STRUCTURE block DERIVE addr
   FIELD next nullable<block>
   FIELD size n  \ payload bytes
   FIELD payload ^u8
;STRUCTURE

\ A stack of nested regions, at the start of the first one's first block,
\ or REUSING-ALLOCATOR's, from the backing allocator.
STRUCTURE stack DERIVE addr
   FIELD spare ^nullable<block>  \ the spare list's cell
   FIELD blocks nullable<block>  \ newest first
   FIELD fill nullable<block>  \ the block being filled
   FIELD top n  \ the bytes of fill's payload in use
   FIELD reuses bool  \ a REUSING-ALLOCATOR's or an adopted one's
   FIELD backing ^ALLOC:allocator
   FIELD allocator ALLOC:allocator
   FIELD lender nullable<block>  \ the block its first block was cut from
;STRUCTURE

\ A region's stack, and where the stack stood before it.
STRUCTURE region DERIVE addr
   FIELD stack ^stack
   FIELD blocks nullable<block>
   FIELD fill nullable<block>  \ none for the stack's first region
   FIELD top n
;STRUCTURE

CAST: >BLOCK ( ^u8 -- ^block )
CAST: >STACK ( ^u8 -- ^stack )

\ The payload of a region's first block: its stack and region records and
\ what a call's region holds, a transient texts' first chunk among it.
512 constant FIRST-PAYLOAD

\ n rounded up to whole cells.
: CELL-EXTENT ( n -- n ) 1 cells 1- + 1 cells negate and ;

: PAYLOAD ( ^block -- ^u8 ) BLOCK-PAYLOAD @ ;

: AFTER-RECORD ( ^block -- ^u8 ) BYTE-VIEW [type] block width>n + ;

: ZERO-BYTES ( ^u8 n -- ) {: p:^ len:n :} 0 p len SPAN:MAKE SPAN:FILL ;

\ The least power of two of at least n.
: POWER-OF-TWO ( n -- n ) {: n:n :} 1 begin dup n < while 1 lshift repeat ;

\ Whether c is b's class; 0 is no block's.
: OF-CLASS? ( ^block n -- bool )
   {: b:^ c:n :}
   b BLOCK-SIZE @ b PAYLOAD b AFTER-RECORD = if [type] block width>n + then
   {: whole:n :}
   whole c <= whole c 1 rshift > and ;

\ What TAKE-FIT does with a spare of more than twice the request.
ENUM large
   carve  \ a lasting record's
   pass  \ a record's own block, or a region's first
   whole  \ a block a region fills after its first
;ENUM

\ Takes b off the list, where at links it.
: TAKE-SPARE ( ^nullable<block> ^block -- nullable<block> )
   {: at:^ b:^ :} b BLOCK-NEXT @ at ! b NULLABLE:SOME ;

\ A block of n payload bytes cut from the end of b.
: CARVE-SPARE ( ^block n -- nullable<block> )
   {: b:^ n:n :}
   b BLOCK-SIZE @ n - [type] block width>n - {: rest:n :}
   rest b BLOCK-SIZE !
   b PAYLOAD rest + >BLOCK {: nb:^ :}
   n nb BLOCK-SIZE ! nb AFTER-RECORD nb BLOCK-PAYLOAD ! nb NULLABLE:SOME ;

\ TAKE-FIT's answer where b, which at links, is the least spare holding n.
: TAKE-LARGER ( ^nullable<block> ^block n large -- nullable<block> )
   {: at:^ b:^ n:n use:large :}
   b BLOCK-SIZE @ n 2 * <= if at b TAKE-SPARE exit then
   use MATCH large
      carve OF b n CARVE-SPARE ENDOF
      pass OF NULLABLE:NONE ENDOF
      whole OF at b TAKE-SPARE ENDOF
   ;MATCH ;

\ Whether best is none or holds more than size bytes.
: ABOVE? ( nullable<block> n -- bool )
   {: best size:n :}
   best MATCH nullable
      none OF true ENDOF
      some OF BLOCK-SIZE @ size > ENDOF
   ;MATCH ;

\ A zeroed block of at least n payload bytes, else none: the least spare
\ holding n, whole where it holds at most 2n, else as use says.
: TAKE-FIT ( ^nullable<block> n large -- nullable<block> )
   {: list:^ n:n use:large :}
   \ The cell linking the least spare so far, that spare, the next cell.
   list NULLABLE:NONE list begin
      dup @ MATCH nullable
         none OF
            drop MATCH nullable
               none OF drop NULLABLE:NONE ENDOF
               some OF n use TAKE-LARGER ENDOF
            ;MATCH exit
         ENDOF
         some OF ENDOF
      ;MATCH {: b:^ :}
      b BLOCK-SIZE @ {: size:n :}
      size n >= if
         size n = if nip nip b TAKE-SPARE exit then
         over size ABOVE? if nip nip b NULLABLE:SOME over then
      then
      drop b BLOCK-NEXT
   again ;

\ Whether a spare from b on is of class c.
: CLASS-SPARE? ( nullable<block> n -- bool )
   {: b c:n :}
   b MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: sb:^ :}
   sb c OF-CLASS? if true exit then
   sb BLOCK-NEXT @ c RECURSE ;

\ A record's own block of n payload bytes, CHUNK-BYTES or more, its payload
\ and its record each a request of the backing allocator.
: TAKE-APART ( ^ALLOC:allocator ^nullable<block> n -- ^block )
   {: al:^ cell:^ n:n :}
   n POWER-OF-TWO {: c:n :}
   n CHUNK-BYTES > if cell @ c CLASS-SPARE? else false then
   if c else n then {: whole:n :}
   al whole ALLOC:BYTES drop {: p:^ :}
   al [type] block width>n ALLOC:BYTES drop >BLOCK {: nb:^ :}
   p nb BLOCK-PAYLOAD ! whole nb BLOCK-SIZE ! nb ;

\ A block of at least n payload bytes, zeroed. Every block but a record's
\ own is asked for CHUNK-BYTES at most.
: TAKE-BLOCK ( ^ALLOC:allocator ^nullable<block> n large -- ^block )
   {: al:^ cell:^ n:n use:large :}
   cell n use TAKE-FIT MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   use MATCH large
      pass OF n CHUNK-BYTES >= ENDOF
      carve OF false ENDOF
      whole OF false ENDOF
   ;MATCH if al cell n TAKE-APART exit then
   al n [type] block width>n + ALLOC:BYTES drop >BLOCK {: nb:^ :}
   nb AFTER-RECORD nb BLOCK-PAYLOAD ! n nb BLOCK-SIZE ! nb ;

\ A block of at least n payload bytes, the stack's newest.
: NEW-BLOCK ( ^stack n large -- ^block )
   {: sk:^ n:n use:large :}
   sk STACK-BACKING @ sk STACK-SPARE @ n use TAKE-BLOCK {: b:^ :}
   sk STACK-BLOCKS @ b BLOCK-NEXT ! b NULLABLE:SOME sk STACK-BLOCKS ! b ;

\ Makes b the block being filled.
: FILL-BLOCK ( ^stack ^block -- )
   {: sk:^ b:^ :} b NULLABLE:SOME sk STACK-FILL ! 0 sk STACK-TOP ! ;

\ The byte after the last in use in b, the block being filled.
: TOP-END ( ^stack ^block -- ^u8 )
   {: sk:^ b:^ :} b PAYLOAD sk STACK-TOP @ + ;

\ n bytes, a cell multiple, at the top of b, the block being filled.
: BUMP-FILL ( ^stack ^block n -- ^u8 )
   {: sk:^ b:^ bytes:n :}
   sk b TOP-END bytes sk STACK-TOP +! ;

\ Whether n more payload bytes fit in b, the block being filled.
: FITS? ( ^stack ^block n -- bool )
   {: sk:^ b:^ bytes:n :} b BLOCK-SIZE @ sk STACK-TOP @ - bytes >= ;

\ n bytes, of which bytes is the cell extent, from the block being filled,
\ a spare or the backing allocator.
: REUSE-ALLOC ( ^stack n n -- ^u8 )
   {: sk:^ n:n bytes:n :}
   n CHUNK-BYTES < if
      sk STACK-FILL @ MATCH nullable
         none OF ENDOF
         some OF
            sk over bytes FITS? if sk swap bytes BUMP-FILL exit then drop
         ENDOF
      ;MATCH
   then
   sk STACK-SPARE @ @ MATCH nullable
      none OF sk STACK-BACKING @ n ALLOC:BYTES drop exit ENDOF
      some OF drop ENDOF
   ;MATCH
   n CHUNK-BYTES >= if
      sk STACK-SPARE @ bytes LARGE-CARVE TAKE-FIT MATCH nullable
         none OF sk STACK-BACKING @ n ALLOC:BYTES drop ENDOF
         some OF PAYLOAD ENDOF
      ;MATCH exit
   then
   sk STACK-SPARE @ CHUNK-BYTES LARGE-CARVE TAKE-FIT MATCH nullable
      none OF sk STACK-BACKING @ n ALLOC:BYTES drop ENDOF
      some OF sk over FILL-BLOCK sk swap bytes BUMP-FILL ENDOF
   ;MATCH ;

: STACK-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ n:n :}
   st >STACK {: sk:^ :} n CELL-EXTENT {: bytes:n :}
   sk STACK-REUSES @ if sk n bytes REUSE-ALLOC exit then
   n CHUNK-BYTES >= if sk bytes LARGE-PASS NEW-BLOCK PAYLOAD exit then
   sk STACK-FILL @ MATCH nullable
      none OF ENDOF
      some OF
         sk over bytes FITS? if sk swap bytes BUMP-FILL exit then drop
      ENDOF
   ;MATCH
   sk CHUNK-BYTES LARGE-WHOLE NEW-BLOCK {: b:^ :}
   sk b FILL-BLOCK sk b bytes BUMP-FILL ;

\ Whether the record at p, old bytes, is the newest in b, the block being
\ filled, with room for new bytes, cell multiples, new below CHUNK-BYTES.
: GROWS-IN-PLACE? ( ^stack ^block ^u8 n n -- bool )
   {: sk:^ b:^ p:^ old:n new:n :}
   p old + sk b TOP-END =
   p b PAYLOAD - new + b BLOCK-SIZE @ <= and new CHUNK-BYTES < and ;

\ Takes the block whose payload is at p off the list from cell on.
: UNLINK ( ^nullable<block> ^u8 -- nullable<block> )
   {: cell:^ p:^ :}
   cell @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :}
         b PAYLOAD p = if cell b TAKE-SPARE else b BLOCK-NEXT p RECURSE then
      ENDOF
   ;MATCH ;

\ Only a block whose payload is apart holds MEM-64K: one whose record comes
\ first holds CHUNK-BYTES at most.
: MAPPED-ALONE? ( ^block -- bool ) BLOCK-SIZE @ MEM-64K >= ;

: GIVE-BACK ( ^ALLOC:allocator ^nullable<block> ^block n -- )
   {: al:^ cell:^ b:^ used:n :}
   b MAPPED-ALONE? if
      al b PAYLOAD ALLOC:FREE al b BYTE-VIEW ALLOC:FREE exit
   then
   b PAYLOAD used ZERO-BYTES
   cell @ b BLOCK-NEXT ! b NULLABLE:SOME cell ! ;

\ Gives back the stack's block of the one record at p.
: DROP-BLOCK ( ^stack ^u8 -- )
   {: sk:^ p:^ :}
   sk STACK-BLOCKS p UNLINK MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         sk STACK-BACKING @ sk STACK-SPARE @ b b BLOCK-SIZE @ GIVE-BACK
      ENDOF
   ;MATCH ;

: STACK-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :}
   st >STACK {: sk:^ :}
   old CELL-EXTENT {: oe:n :} new CELL-EXTENT {: ne:n :}
   new old < if p new + old new - ZERO-BYTES then
   sk STACK-FILL @ MATCH nullable
      none OF ENDOF
      some OF
         sk over p oe ne GROWS-IN-PLACE?
         if p swap PAYLOAD - ne + sk STACK-TOP ! p exit then drop
      ENDOF
   ;MATCH
   new old < if p exit then
   st new STACK-ALLOC {: q:^ :} p q old BYTE-COPY
   old CHUNK-BYTES >= sk STACK-REUSES @ 0= and if sk p DROP-BLOCK then q ;

: STACK-FREE ( ^u8 ^u8 -- ) drop drop ;

\ Gives back each block from b on before last, of which fill is used up to
\ top and any other whole.
: SPARE-BLOCKS ( ^ALLOC:allocator ^nullable<block> nullable<block>
                 nullable<block> nullable<block> n -- )
   {: al:^ cell:^ b last fill top:n :}
   b last = if exit then
   b MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: sb:^ :}
   sb BLOCK-NEXT @ {: next :}
   b fill = if top else sb BLOCK-SIZE @ then {: used:n :}
   al cell sb used GIVE-BACK
   al cell next last fill top RECURSE ;

\ Fills the zeroed stack sk, which has no block.
: INIT-STACK ( ^stack ^ALLOC:allocator ^nullable<block> -- )
   {: sk:^ al:^ cell:^ :}
   cell sk STACK-SPARE ! al sk STACK-BACKING !
   sk BYTE-VIEW [: STACK-ALLOC ;] [: STACK-RESIZE ;] [: STACK-FREE ;]
   sk STACK-ALLOCATOR ALLOC:INIT ;

: REUSING-ALLOCATOR ( ^ALLOC:allocator ^nullable<block> -- ^ALLOC:allocator )
   {: al:^ cell:^ :}
   al [type] stack ALLOC:NEW {: sk:^ :}
   sk al cell INIT-STACK true sk STACK-REUSES ! sk STACK-ALLOCATOR ;

: REGION-ALLOCATOR ( ^region -- ^ALLOC:allocator )
   REGION-STACK @ STACK-ALLOCATOR ;

: FIRST-REGION ( ^ALLOC:allocator ^nullable<block> ^block nullable<block>
                 -- ^region )
   {: al:^ cell:^ b:^ lender :}
   b PAYLOAD >STACK {: sk:^ :}
   sk al cell INIT-STACK NULLABLE:NONE b BLOCK-NEXT !
   b NULLABLE:SOME sk STACK-BLOCKS ! b NULLABLE:SOME sk STACK-FILL !
   [type] stack width>n CELL-EXTENT sk STACK-TOP !
   lender sk STACK-LENDER !
   sk STACK-ALLOCATOR [type] region ALLOC:NEW {: rg:^ :}
   sk rg REGION-STACK ! rg ;

: NEW-REGION ( ^ALLOC:allocator ^nullable<block> -- ^region )
   {: al:^ cell:^ :}
   al cell al cell FIRST-PAYLOAD LARGE-PASS TAKE-BLOCK NULLABLE:NONE
   FIRST-REGION ;

\ f takes back c, cut from its end.
: JOIN-BLOCK ( ^block ^block -- )
   {: f:^ c:^ :} c BLOCK-SIZE @ [type] block width>n + f BLOCK-SIZE +! ;

\ The region it makes ends, or is adopted into one on the given region's
\ stack, before any region open on that stack now ends.
: LENT-REGION ( ^region -- ^region )
   REGION-STACK @ {: sk:^ :}
   sk STACK-BACKING @ {: al:^ :} sk STACK-SPARE @ {: cell:^ :}
   [type] block width>n {: record:n :}
   sk STACK-FILL @ MATCH nullable
      none OF al cell NEW-REGION exit ENDOF
      some OF ENDOF
   ;MATCH {: f:^ :}
   sk STACK-TOP @ {: t0:n :} f BLOCK-SIZE @ t0 - {: rest:n :}
   rest FIRST-PAYLOAD record + < if al cell NEW-REGION exit then
   f PAYLOAD t0 + >BLOCK {: c:^ :}
   rest record - c BLOCK-SIZE ! c AFTER-RECORD c BLOCK-PAYLOAD !
   t0 f BLOCK-SIZE !
   al cell c f NULLABLE:SOME FIRST-REGION {: rg:^ :}
   c NULLABLE:SOME rg REGION-BLOCKS ! rg ;

: SUB-REGION ( ^region -- ^region )
   REGION-STACK @ {: sk:^ :}
   sk STACK-BLOCKS @ {: blocks :}
   sk STACK-FILL @ {: fill :} sk STACK-TOP @ {: top:n :}
   sk STACK-ALLOCATOR [type] region ALLOC:NEW {: rg:^ :}
   sk rg REGION-STACK ! blocks rg REGION-BLOCKS !
   fill rg REGION-FILL ! top rg REGION-TOP ! rg ;

\ Every field is read before the block holding it is zeroed.
: END-REGION ( ^region -- )
   {: rg:^ :}
   rg REGION-STACK @ {: sk:^ :} rg REGION-BLOCKS @ {: blocks :}
   rg REGION-FILL @ {: fill :} rg REGION-TOP @ {: top:n :}
   sk STACK-FILL @ {: last :} sk STACK-TOP @ {: end:n :}
   sk STACK-LENDER @ {: lender :}
   sk STACK-BACKING @ sk STACK-SPARE @ sk STACK-BLOCKS @ blocks last end
   SPARE-BLOCKS
   fill MATCH nullable
      none OF
         lender MATCH nullable
            none OF ENDOF
            some OF {: f:^ :}
               sk BYTE-VIEW [type] block width>n - >BLOCK {: c:^ :}
               last c NULLABLE:SOME = if end else c BLOCK-SIZE @ then
               {: used:n :}
               f c JOIN-BLOCK
               c BYTE-VIEW [type] block width>n used + ZERO-BYTES
            ENDOF
         ;MATCH exit
      ENDOF
      some OF ENDOF
   ;MATCH {: fb:^ :}
   last fill = if end else fb BLOCK-SIZE @ then {: upto:n :}
   fb PAYLOAD top + upto top - ZERO-BYTES
   blocks sk STACK-BLOCKS ! fill sk STACK-FILL ! top sk STACK-TOP ! ;

: LAST-BLOCK ( ^block -- ^block )
   {: b:^ :}
   b BLOCK-NEXT @ MATCH nullable none OF b ENDOF some OF RECURSE ENDOF ;MATCH ;

\ into's stack takes the blocks of u, its stack's first region, to end with
\ the region open there now.
: ADOPT-REGION ( ^region ^region -- )
   {: u:^ into:^ :}
   u REGION-STACK @ {: us:^ :} into REGION-STACK @ {: is:^ :}
   us STACK-FILL @ is STACK-FILL ! us STACK-TOP @ is STACK-TOP !
   us STACK-LENDER @ MATCH nullable
      none OF ENDOF
      some OF {: f:^ :}
         us BYTE-VIEW [type] block width>n - >BLOCK {: c:^ :}
         us STACK-BLOCKS c PAYLOAD UNLINK drop
         is STACK-FILL @ c NULLABLE:SOME = if
            f BLOCK-SIZE @ [type] block width>n + is STACK-TOP +!
            f NULLABLE:SOME is STACK-FILL !
         then
         f c JOIN-BLOCK
      ENDOF
   ;MATCH
   us STACK-BLOCKS @ MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         is STACK-BLOCKS @ b LAST-BLOCK BLOCK-NEXT !
         b NULLABLE:SOME is STACK-BLOCKS !
      ENDOF
   ;MATCH
   NULLABLE:NONE us STACK-BLOCKS ! NULLABLE:NONE us STACK-FILL !
   true us STACK-REUSES !
   into REGION-ALLOCATOR {: al:^ :} al us STACK-BACKING !
   al [type] nullable<block> ALLOC:NEW us STACK-SPARE ! ;

;package
