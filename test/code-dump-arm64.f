\ code-dump-arm64.f - every live kernel record decodes through the arm64 code
\ dump. Needs a native arm64 engine.

require src/lib/test/assert.f
require test/gate-common.f
require src/habu/boot-cells.f
require src/habu/code-bytes.f
require src/lib/fmt.f
require tools/code-dump-arm.f
require tools/code-dump-core.f
require src/lib/test/runner.f

package CODE-DUMP-ARM64-TEST
public
4 TYPED-BUFFER DUMP-TB n
DYNAMIC-BUFFER DUMP-DB n
: DUMP-TB@ ( n -- n ) DUMP-TB @ ;
: DUMP-DB@ ( n -- n ) DUMP-DB @ ;
: F3 ( r r r -- r ) {: a:r b:r c:r :} a b f* c f+ ;
: F3-CALL ( r r r -- r ) F3 ;
: FETCH-ADD ( r ^r -- r ) @ f+ ;
: FETCH-ADD-CALL ( r ^r -- r ) FETCH-ADD ;
: GET ( ^t -- t ) @ ;
: GET-USE ( r ^r -- r ) GET f+ ;
: GET2 ( ^u -- u ) GET ;
: GET2-USE ( r ^r -- r ) GET2 f+ ;
: G3 ( t t t -- t t t )
   {: a b c :} c b a ;
: G3-USE ( r r r -- r ) G3 f+ f+ ;
: G3B ( u u u -- u u u ) G3 ;
: G3B-USE ( r r r -- r ) G3B f+ f+ ;
: W ( r t -- t r )
   {: a b :} b a ;
: W-N ( r n -- n r ) W ;
: W-R ( r r -- r r ) W ;
: ADVANCE ( ^n n -- n )
   {: a:^ bytes:n :}
   a @ {: at:n :} at bytes + a ! at ;
: ADVANCE-CALL ( ^n n -- n ) ADVANCE ;
: LZ ( n -- n ) leading-zeros ;
: TZ ( n -- n ) trailing-zeros ;
: ATOMICS ( ^n ^u8 -- n )
   dup atomic-u32@ over atomic-u32!  fence
   drop dup atomic@ over atomic!
   1 over atomic-add drop
   0 1 rot atomic-cas ;
private

\ The code of the word named s, which the test defines.
: START-OF ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" code-dump-arm64: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

\ A buffer element access lowers in its caller: the stride's shift, no call.
: CHECK-ELEMENTS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:DUMP-TB@" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" typed element access" GE-EXPECT-OK
   s" lsl" s" typed element stride" GE-EXPECT-OUT-HAS
   s" bl" s" typed element without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:DUMP-DB@" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" movable element access" GE-EXPECT-OK
   s" lsl" s" movable element stride" GE-EXPECT-OUT-HAS
   s" bl" s" movable element without a call" GE-EXPECT-OUT-LACKS ;

\ The zero counts lower in their caller: clz, and rbit then clz, no call.
: CHECK-ZERO-COUNTS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:LZ" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" leading zeros" GE-EXPECT-OK
   s" clz" s" leading zeros in clz" GE-EXPECT-OUT-HAS
   s" bl" s" leading zeros without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:TZ" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" trailing zeros" GE-EXPECT-OK
   s" rbit" s" trailing zeros reverse the bits" GE-EXPECT-OUT-HAS
   s" clz" s" trailing zeros in clz" GE-EXPECT-OUT-HAS
   s" bl" s" trailing zeros without a call" GE-EXPECT-OUT-LACKS ;

\ The atomics lower in their caller, as the kernel's bodies: no call.
: CHECK-ATOMICS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:ATOMICS" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" atomics" GE-EXPECT-OK
   s" ldar x" s" atomic@ in ldar" GE-EXPECT-OUT-HAS
   s" stlr x" s" atomic! in stlr" GE-EXPECT-OUT-HAS
   s" ldar w" s" atomic-u32@ in ldar w" GE-EXPECT-OUT-HAS
   s" stlr w" s" atomic-u32! in stlr w" GE-EXPECT-OUT-HAS
   s" ldaddal" s" atomic-add in ldaddal" GE-EXPECT-OUT-HAS
   s" casal" s" atomic-cas in casal" GE-EXPECT-OUT-HAS
   s" dmb ish" s" fence in dmb ish" GE-EXPECT-OUT-HAS
   s" bl" s" atomics without a call" GE-EXPECT-OUT-LACKS ;

\ The code of the word named s moves no cell between register classes.
: NO-MOVE ( str str -- ) {: s:str what:str :}
   [: s START-OF CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" fmov" what GE-EXPECT-OUT-LACKS ;

\ Float locals filled from memory bind in float registers, replayed and generic
\ ones at `r` too; a generic local at `n` binds in an integer register.
: CHECK-FLOAT-BIND ( -- )
   s" CODE-DUMP-ARM64-TEST:F3" s" float locals" NO-MOVE
   s" CODE-DUMP-ARM64-TEST:F3-CALL" s" replayed float locals" NO-MOVE
   s" CODE-DUMP-ARM64-TEST:G3-USE" s" generic float locals" NO-MOVE
   s" CODE-DUMP-ARM64-TEST:G3B-USE" s" twice generic float locals" NO-MOVE
   s" CODE-DUMP-ARM64-TEST:W-N" s" generic local at n" NO-MOVE
   s" ldur x" s" generic local at n in x" GE-EXPECT-OUT-HAS
   s" CODE-DUMP-ARM64-TEST:W-R" s" generic local at r" NO-MOVE
   s" ldur x" s" generic local at r in d" GE-EXPECT-OUT-LACKS ;

\ The code of the word named s keeps no frame and copies no register.
: IN-PLACE ( str str -- ) {: s:str what:str :}
   [: s START-OF CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" sp," what GE-EXPECT-OUT-LACKS
   s" mov x" what GE-EXPECT-OUT-LACKS ;

\ A local read again after `local other +` keeps its register: the sum goes
\ over the other operand, replayed too.
: CHECK-READ-AGAIN ( -- )
   s" CODE-DUMP-ARM64-TEST:ADVANCE" s" local read again" IN-PLACE
   s" CODE-DUMP-ARM64-TEST:ADVANCE-CALL" s" replayed local read again"
   IN-PLACE
   s" add x" s" replayed local read again, copied in" GE-EXPECT-OUT-HAS ;

\ The code of the word named s loads a d register and moves none.
: FLOAT-LOAD ( str str -- ) {: s:str what:str :}
   [: s START-OF CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" ldr d" what GE-EXPECT-OUT-HAS
   s" fmov" what GE-EXPECT-OUT-LACKS ;

\ A replayed `@` through `^r` loads into a float register, and so does a
\ generic word's `@` at `r`, through a second generic word too.
: CHECK-FLOAT-FETCH ( -- )
   s" CODE-DUMP-ARM64-TEST:FETCH-ADD-CALL" s" replayed float fetch" FLOAT-LOAD
   s" CODE-DUMP-ARM64-TEST:GET-USE" s" generic float fetch" FLOAT-LOAD
   s" CODE-DUMP-ARM64-TEST:GET2-USE" s" twice generic float fetch" FLOAT-LOAD ;

\ A kernel record lies in the engine's text, below dbase@.
: KERNEL-REC? ( ^n -- bool ) {: rec:^ :}
   rec XREF-RETIRED? if false exit then
   rec XREF-WORDLIST BOOT:NAMESPACE-WL = if false exit then
   rec XREF-CODE-BYTES 0 > rec XREF-START dbase@ < and ;

: REC-BYTES ( ^n -- str ) {: rec:^ :}
   rec XREF-START rec XREF-CODE-BYTES CODE-BYTES:AT ;

\ One line per word: the dump's text for each word of rec, in order.
: WALK-REC ( ^n -- ) {: rec:^ :}
   rec REC-BYTES {: s:str :}
   0 begin dup s STR:LEN < while
      {: off:n :}
      s STR:DATA off + s STR:LEN off - >str rec XREF-START off + DUMP-DECODE:STEP cr
      off +
   repeat drop ;

: WALK-ALL ( -- )
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if rec WALK-REC then
   loop ;

\ The offset in the captured walk of the next word's line.
variable LINE-AT

: NEXT-LINE ( -- str )
   GT-OUT$ {: out:str :}
   out LINE-AT @ T-LINE-END {: end:n :}
   out STR:DATA LINE-AT @ + end LINE-AT @ - >str
   end 1+ LINE-AT ! ;

\ The offset of rec's first word whose text has '?', else -1. Every arm64
\ word is 4 bytes, the walk's step for each.
: UNKNOWN-AT ( ^n -- n ) {: rec:^ :}
   rec REC-BYTES STR:LEN {: len:n :}
   0 begin dup len < while
      NEXT-LINE s" ?" STR:CONTAINS? if exit then
      4 +
   repeat drop -1 ;

\ The record's name, the word's offset and its 4 bytes.
: UNKNOWN$ ( ^n n -- str ) {: rec:^ off:n :}
   rec REC-BYTES {: s:str :}
   SB-RESET rec XREF-NAME$ SB-APPEND s"  +" SB-APPEND
   off FMT:INT$ SB-APPEND s" : " SB-APPEND
   4 0 ?do s STR:DATA off + i + c@ 2 FMT:HEX-WIDTH$ SB-APPEND loop
   SB$ ;

\ The first kernel record word the dump prints as '?', empty when none does.
: FIRST-UNKNOWN ( -- str )
   0 LINE-AT !
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if
         rec UNKNOWN-AT {: off:n :}
         off 0< 0= if rec off UNKNOWN$ unloop exit then
      then
   loop
   s" " ;

: CHECK-RECORDS ( -- )
   [: WALK-ALL ;] GE-CAPTURE-ACTION
   s" kernel record walk" GE-EXPECT-OK
   FIRST-UNKNOWN s" " T$= ;

public
: RUN ( -- )
   T-RESET
   s" code-dump-arm64" GT-START
   CHECK-ELEMENTS
   CHECK-ZERO-COUNTS
   CHECK-ATOMICS
   CHECK-FLOAT-BIND
   CHECK-READ-AGAIN
   CHECK-FLOAT-FETCH
   CHECK-RECORDS
   GT-CLEANUP
   T-REPORT ;
;package

CODE-DUMP-ARM64-TEST:RUN
