\ debug.f - breakpoints on compiled words: a trap at a word's body (BRK #0 on
\ arm64, int3 on x86-64), served by the engine's SIGTRAP handler. A hit prints
\ habu-bp:, the trap's pc and the stack top, habu-bp-lr: and the address the
\ body returns to, then the live data stack and the watched cells; it then
\ removes the trap (one-shot) or resumes past it (persistent) at its slot's
\ trampoline, which does what the trapped instruction does and goes on where it
\ does. A persistent trap on an instruction with no such copy becomes one-shot.
\ A word's body is unit 1 when unit 0 is an entry unit, else its xt; a body that
\ takes cells in registers branches to its slot's code, which moves them onto
\ the data stack for the trap and back, so the handler prints them as the
\ stack's top. Its trap, and so the pc a hit prints, lies in that code; BP.
\ pairs it with the word's xt. Such a body whose first instruction has no copy
\ is rejected.
\ A call through the xt of a word that gives cells back in registers reaches its
\ body from its entry unit, so habu-bp-lr: then lies in the word itself.
\ Reusing a slot rewrites its code while another thread may still run in it:
\ nothing waits for threads to leave a slot (no quiescence), so setting or
\ removing a breakpoint while another thread runs the word is unsafe.
\ With debug-watch.f and stepper.f it makes package DEBUG; the rest is private,
\ so a program keeps its own FIND, FREE or STEP.
\ Every engine carries its target's full disassembler.

HB-TARGET-ARM64? HB-TARGET-X86-64? or ?TARGET
require src/core/exit-status.f
require src/lib/le.f
require src/lib/string.f
require src/lib/fmt.f
HB-TARGET-ARM64? [if] require src/arch/arm64/asm.f [then]
HB-TARGET-ARM64? [if] require src/arch/arm64/disasm.f [then]
HB-TARGET-X86-64? [if] require src/arch/x86-64/disasm.f [then]
require src/habu/code-bytes.f
require src/compiler/native/dict.f
require src/habu/debug-watch.f
require src/habu/stepper.f

package DEBUG

public

\ Debugger-owned rejection range, outside the library and build-tool ranges.
-9300 constant E-BP-FIRST
-9309 constant E-BP-LAST
-9300 s" a breakpoint address is not an aligned instruction of the live compiled code, or a persistent breakpoint has no trampoline"
   ERROR:CODE E-BP-TARGET

private

: SLOT-OFF ( n -- n )
   32 * BPTAB-OFF + ;

\ The four fixed DATA fields of a breakpoint slot. The address field holds
\ the patched code address, none while the slot is empty; the other three
\ hold numbers.
CAST: >SLOT-ADDR ( ^u8 -- ^nullable<u8> )

: BP-SLOT-ADDR ( n -- ^nullable<u8> )
   SLOT-OFF data-base + byte-view >SLOT-ADDR ;

: BP-SLOT-INSTR ( n -- ^n )
   SLOT-OFF 8 + data-base + ;

: BP-SLOT-HITS ( n -- ^n )
   SLOT-OFF 16 + data-base + ;

: BP-SLOT-CTRL ( n -- ^n )
   SLOT-OFF 24 + data-base + ;

: BP-PATCH32 ( n ^u8 -- ) patch32 ;

\ A code address reaches checked code as a number; CODE-BYTES:AT is the one
\ bounded view of the bytes there.
CAST: XT>N ( [ R -- S ] -- n )

: CODE! ( n n -- ) {: w at :}
   w  at 4 CODE-BYTES:AT STR:DATA  BP-PATCH32 ;

\ The block is reserved at boot: a failed REPL line's CP rollback would free one
\ reserved here. A branch from it reaches the whole region.
: TRAMP@ ( -- n ) data-base BPTRAMP-CELL + @ ;

\ One word of trap instructions: brk #0, or four int3.
: TRAPS ( -- n ) HB-TARGET-X86-64? if $CCCCCCCC exit then $D4200000 ;

\ The trampoline being written: its address, its bytes and how many are written.
variable TRAMP-AT
create TRAMP-BUF BREAKPOINT:TRAMP allot
variable TRAMP-U

: TRAMP-OPEN ( n -- )
   TRAMP-AT !  0 TRAMP-U !
   BREAKPOINT:TRAMP 0 ?do TRAPS TRAMP-BUF i + LE:U32! 4 +loop ;

: DWORD+ ( n -- ) TRAMP-BUF TRAMP-U @ + LE:U32!  4 TRAMP-U +! ;

: TRAMP-STORE ( -- )
   BREAKPOINT:TRAMP 0 ?do
      TRAMP-BUF i + LE:U32@ TRAMP-AT @ i + CODE!
   4 +loop ;

HB-TARGET-ARM64? [if]

\ The word that plants the trap at an entry, and the one that restores the
\ entry from the word a slot saved.
: TRAP-WORD ( ^u8 -- n ) drop TRAPS ;
: RESTORED ( n ^u8 -- n ) drop ;
: ALIGNED? ( n -- bool ) 3 and 0= ;

\ The cells a call of a word's body passes in registers, at most.
: PASS ( -- n ) ENGINE-GPR:A64-PASS ;

: B+ ( n -- ) TRAMP-AT @ TRAMP-U @ + - A64ASM:ENC-B DWORD+ ;

: OP? ( n n n -- bool ) {: w:n mask:n op:n :}
   w mask and op = ;

\ The byte distance w's signed field of so many bits from bit lo holds in words.
: DELTA ( n n n -- n ) {: w:n lo:n bits:n :}
   1 bits 1 - lshift {: sign:n :}
   w lo rshift  sign 2 * 1 - and  sign xor sign - 4 * ;

\ adr's distance in bytes, adrp's in pages.
: ADR-DELTA ( n -- n ) {: w:n :}
   w 5 19 DELTA  w 29 rshift 3 and + ;

\ w's register becomes v: `ldr xd,[pc,#8]`, the branch, then v's quad.
: VALUE+ ( n n n -- ) {: next:n w:n v:n :}
   w 31 and $58000040 or DWORD+  next B+
   v DWORD+  v 32 rshift DWORD+ ;

\ Whether w does the same anywhere: a br or ret, an exception or system word,
\ or no branch at all.
: COPIES? ( n -- bool ) {: w:n :}
   w $FFBFFC1F $D61F0000 OP?
   w $FE000000 $D4000000 OP? or
   w $1C000000 $14000000 OP? 0= or ;

\ A conditional branch w to target whose field of so many bits from bit 5 says
\ +8, so it skips the `b next` after it to the `b target` after that.
: SKIP+ ( n n n n -- ) {: next:n target:n w:n bits:n :}
   1 bits lshift 1 - 5 lshift {: field:n :}
   w field invert and  2 5 lshift or DWORD+
   next B+  target B+ ;

\ Append the words that do at the trampoline what w does at `at`; false: w has
\ none. A literal load's exceed a slot; a T0 unit stores x30 before any bl.
: RELOCATED? ( n n -- bool ) {: at:n w:n :}
   at 4 + {: next:n :}
   w $3B000000 $18000000 OP? if false exit then           \ a literal load
   w $FC000000 $14000000 OP? if at w 0 26 DELTA + B+ true exit then
   w $FF000010 $54000000 OP? if                           \ b.cond
      next  at w 5 19 DELTA +  w 19 SKIP+ true exit
   then
   w $7E000000 $34000000 OP? if                           \ cbz, cbnz
      next  at w 5 19 DELTA +  w 19 SKIP+ true exit
   then
   w $7E000000 $36000000 OP? if                           \ tbz, tbnz
      next  at w 5 14 DELTA +  w 14 SKIP+ true exit
   then
   w $9F000000 $10000000 OP? if                           \ adr
      next w  at w ADR-DELTA +  VALUE+ true exit
   then
   w $9F000000 $90000000 OP? if                           \ adrp
      next w  at $FFF invert and w ADR-DELTA 12 lshift +  VALUE+ true exit
   then
   w COPIES? dup if w DWORD+ next B+ then ;

: ENTRY+ ( n -- bool ) {: at:n :}
   at  at 4 CODE-BYTES:AT STR:DATA LE:U32@  RELOCATED? ;

[then]

HB-TARGET-X86-64? [if]

$CC constant INT3
$FFFFFF00 constant ABOVE-BYTE0

\ int3 takes the entry's first byte and leaves the three after it, which may
\ begin another breakpoint's word.
: TRAP-WORD ( ^u8 -- n ) LE:U32@ ABOVE-BYTE0 and INT3 or ;
: RESTORED ( n ^u8 -- n ) LE:U32@ ABOVE-BYTE0 and swap $FF and or ;
: ALIGNED? ( n -- bool ) drop true ;

\ The cells a call of a word's body passes in registers, at most.
: PASS ( -- n ) 0 ;

\ Whether X64DIS decodes the instruction at code; a throw from outside the
\ decoder's block throws on.
: DECODES? ( str -- bool ) {: code:str :}
   [: code X64DIS:SPAN drop drop ;] catch {: rc:n :}
   rc 0= if true exit then
   rc X64DIS:E-LAST < rc X64DIS:E-FIRST > or if rc throw then
   false ;

: BYTE+ ( u8 -- ) TRAMP-BUF TRAMP-U @ + c!  1 TRAMP-U +! ;

: BYTES+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ BYTE+ loop ;

\ A rel32 counts from the byte after it.
: REL32+ ( n -- )
   TRAMP-AT @ TRAMP-U @ + 4 + - DWORD+ ;

: JMP+ ( n -- ) $E9 BYTE+ REL32+ ;

\ The code region lies below 2 GB, so `push imm32` holds a return address.
: PUSH+ ( n -- ) $68 BYTE+ DWORD+ ;

\ The instruction with the disp32 at offset disp, which counts from the
\ instruction's end, moved from `at` to the trampoline.
: MOVED+ ( n str n -- ) {: at:n code:str disp:n :}
   code STR:DATA {: a:^ :}
   a disp >str BYTES+
   a disp + LE:U32@ at TRAMP-AT @ - + DWORD+
   disp 4 + {: done:n :}
   a done +  code STR:LEN done -  >str BYTES+ ;

\ Append the bytes that do at the trampoline what the instruction code
\ does at `at`. Tier 0 begins no unit with the jcc or call r/m of `other`.
: RELOCATED? ( n str X64DIS:pc-use -- bool )
   {: at:n code:str use:X64DIS:pc-use :}
   at code STR:LEN + {: next:n :}
   use MATCH X64DIS:pc-use
      none OF code BYTES+ next JMP+ true ENDOF
      operand OF {: disp:n :}
         at code disp MOVED+ next JMP+ true ENDOF
      call OF {: delta:n :}
         next PUSH+ next delta + JMP+ true ENDOF
      jump OF next + JMP+ true ENDOF
      other OF false ENDOF
   ;MATCH ;

: ENTRY+ ( n -- bool ) {: at:n :}
   at  cp@ at - 15 min  CODE-BYTES:AT {: code:str :}
   code DECODES? 0= if false exit then
   code X64DIS:SPAN {: len:n use:X64DIS:pc-use :}
   at  code STR:DATA len >str  use RELOCATED? ;

[then]

\ Slot idx's trampoline: its code address.
: TRAMP-OF ( n -- n ) BREAKPOINT:TRAMP * TRAMP@ + ;

\ Slot idx's trampoline for the instruction at `at`; false when it has no
\ out-of-line form.
: TRAMP! ( n n -- bool ) {: at:n idx:n :}
   idx TRAMP-OF TRAMP-OPEN
   at ENTRY+ dup if TRAMP-STORE then ;

: FILLED? ( n -- bool )  BP-SLOT-ADDR @ NULLABLE:SOME? ;

\ Each slot's site, the code address of the body it breaks on, 0 for none, the
\ instruction the site held and the xt of the word it breaks on.
BREAKPOINT:SLOTS TYPED-BUFFER SITE n
BREAKPOINT:SLOTS TYPED-BUFFER SITE-WORD n
BREAKPOINT:SLOTS TYPED-BUFFER SITE-XT n

\ A slot's life, read from its site and its address field, which the handler
\ empties when a one-shot fires:
\   free   no site; BPADD plants its trap and makes it armed.
\   armed  the handler serves its trap; a persistent hit keeps it armed, a
\          one-shot hit makes it fired, and BP- puts the trap's word back, then
\          the site's, and makes it free.
\   fired  the handler put the trap's word back, but a site that branches to
\          the slot's code still does, so calls take the detour; SETTLE, before
\          every set and removal, puts the site's word back and makes it free.
ENUM slot-state free armed fired ;ENUM

: LIFE ( n -- slot-state ) {: idx:n :}
   idx SITE @ 0= if construct slot-state free exit then
   idx FILLED? if construct slot-state armed exit then
   construct slot-state fired ;

\ Puts slot idx's site back from its saved word.
: UNPLANT ( n -- ) {: idx:n :}
   idx SITE @ {: at:n :}
   idx SITE-WORD @  at 4 CODE-BYTES:AT STR:DATA RESTORED  at CODE! ;

: EMPTY ( n -- ) {: idx:n :}
   NULLABLE:NONE idx BP-SLOT-ADDR !  0 idx SITE ! ;

\ Frees each fired slot.
: SETTLE ( -- )
   BREAKPOINT:SLOTS 0 ?do
      i LIFE MATCH slot-state
         free OF ENDOF
         armed OF ENDOF
         fired OF i UNPLANT  i EMPTY ENDOF
      ;MATCH
   loop ;

\ Armed slot idx made free: its trap's word goes back first, so a thread past
\ the site goes on through the slot's code, then the site's.
: DISARM ( n -- ) {: idx:n :}
   idx BP-SLOT-ADDR @ MATCH nullable
      none OF ENDOF
      some OF {: trap:^ :}  idx BP-SLOT-INSTR @ trap RESTORED trap BP-PATCH32 ENDOF
   ;MATCH
   idx UNPLANT  idx EMPTY ;

\ The slot whose site is at, else -1; -1 for 0, which no site is.
: FIND ( n -- n )
   {: at :}
   at 0= if -1 exit then
   0 BEGIN dup BREAKPOINT:SLOTS < WHILE
      dup SITE @ at = IF exit THEN
      1 + REPEAT  drop -1 ;

: FREE? ( n -- bool )
   LIFE MATCH slot-state
      free OF true ENDOF
      armed OF false ENDOF
      fired OF false ENDOF
   ;MATCH ;

\ A free slot, else -1.
: FREE ( -- n )
   0 BEGIN dup BREAKPOINT:SLOTS < WHILE  dup FREE? IF exit THEN  1 + REPEAT  drop -1 ;

\ Where a breakpoint on the word whose xt is xt traps, and the pass value of the
\ cells its body takes in registers: unit 1 when unit 0 is an entry unit, else
\ xt and none.
: BODY ( n -- n n ) {: xt:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-START xt = if
         rec NDICT:UNITS-AT {: u:n :}
         u NDICT:UNIT-SHAPE {: in:n out:n :}
         in out or 0= if xt 0 unloop exit then
         u 0 NDICT:UNIT-START  in PASS NDICT:PASS-TOP  unloop exit
      then
   loop  xt 0 ;

: BP-SET-SLOT ( ^u8 n n -- ) {: xt:^ ctrl idx :}
   xt NULLABLE:SOME idx BP-SLOT-ADDR !
   xt LE:U32@ idx BP-SLOT-INSTR !
   0 idx BP-SLOT-HITS !
   ctrl idx BP-SLOT-CTRL ! ;

\ Plants slot idx's trap at `at` itself, on the instruction there; ctrl as
\ BPADD's, a persistent trap with no trampoline becoming one-shot.
: DIRECT ( n n n -- ) {: at ctrl idx :}
   at 4 CODE-BYTES:AT STR:DATA {: xt:^ :}
   ctrl  ctrl 1 and 0<> if  at idx TRAMP! 0= if drop 0 then  then {: kept :}
   xt kept idx BP-SET-SLOT
   xt TRAP-WORD xt BP-PATCH32 ;

HB-TARGET-ARM64? [if]

\ The load of passed cell i from the data stack's cell i into its pass
\ register, a d register when mask marks it a float.
: CELL-LOAD ( n n -- n ) {: mask:n i:n :}
   ENGINE-GPR:A64-DSTACK {: ds:n :}
   mask i rshift 1 and 0<> if
      ENGINE-FPR:A64-FPASS0 i +  ds  i 8 *  A64ASM:ENC-LDRD exit
   then
   ENGINE-GPR:A64-PASS0 i +  ds  i 8 *  A64ASM:ENC-LDR ;

\ The store of passed cell i from its pass register to the data stack's cell i.
: CELL-STORE ( n n -- n ) {: mask:n i:n :}
   ENGINE-GPR:A64-DSTACK {: ds:n :}
   mask i rshift 1 and 0<> if
      ENGINE-FPR:A64-FPASS0 i +  ds  i 8 *  A64ASM:ENC-STRD exit
   then
   ENGINE-GPR:A64-PASS0 i +  ds  i 8 *  A64ASM:ENC-STR ;

\ Slot idx's code for a body at `at` that takes the cells of pass value v in
\ registers; answers the address of the word the trap takes.
: DETOUR ( n n n -- n ) {: at:n v:n idx:n :}
   v NDICT:PASS-SPLIT {: n:n mask:n :}
   ENGINE-GPR:A64-DSTACK {: ds:n :}
   idx TRAMP-OF {: back:n :}
   back TRAMP-OPEN
   ds ds n 8 * A64ASM:ENC-SUBI DWORD+
   n 0 ?do  mask i CELL-LOAD DWORD+  loop
   at ENTRY+ 0= if E-BP-TARGET throw then
   TRAMP-AT @ TRAMP-U @ + {: stores:n :}
   n 0 ?do  mask i CELL-STORE DWORD+  loop
   ds ds n 8 * A64ASM:ENC-ADDI DWORD+
   TRAMP-AT @ TRAMP-U @ + {: trap:n :}
   back B+
   TRAMP-STORE
   stores at - A64ASM:ENC-B  at CODE!
   trap ;

\ Plants slot idx's trap for a body at `at` that takes the cells of pass value v
\ in registers.
: TRAP! ( n n n n -- ) {: at:n v:n ctrl:n idx:n :}
   v 0= if at ctrl idx DIRECT exit then
   at v idx DETOUR 4 CODE-BYTES:AT STR:DATA {: trap:^ :}
   trap ctrl idx BP-SET-SLOT
   trap TRAP-WORD trap BP-PATCH32 ;

[then]

HB-TARGET-X86-64? [if]

\ No body takes cells in registers here.
: TRAP! ( n n n n -- ) rot drop DIRECT ;

[then]

\ ctrl = (skip << 1) | persistent; an entry with no trampoline gets 0, one-shot
\ with no skip.
: BPADD ( n n -- ) {: xt ctrl :}
   xt BODY {: at v :}
   \ patch32 stores through the region's alias, so a target lies in the live
   \ compiled region, which CODE-BYTES:AT never rejects.
   at dbase@ DICT-SIZE + <  at cp@ 4 - > or  at ALIGNED? 0= or if
      E-BP-TARGET throw
   then
   SETTLE
   at FIND 0 < 0= IF exit THEN                \ already set
   ctrl 1 and 0<>  v 0<> or  TRAMP@ 0=  and if E-BP-TARGET throw then
   FREE dup 0 < IF
      drop S\" bp: table full\n" ERROR-TEXT:TYPE EXIT-STATUS:FULL throw
   THEN   \ recoverable in the REPL
   {: idx :}
   at 4 CODE-BYTES:AT STR:DATA LE:U32@ {: word :}
   at v ctrl idx TRAP!
   word idx SITE-WORD !  xt idx SITE-XT !  at idx SITE ! ;

\ A copy word's mention compiles its steps into the caller, so a trap at its
\ entry fires only for a call through its xt; says so after a breakpoint on
\ the word whose xt is xt is set.
: COPY-NOTE ( n -- ) {: xt:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec NDICT:COPY?  rec XREF-START xt =  and if
         s" bp: a mention of " ERROR-TEXT:TYPE  rec XREF-NAME$ ERROR-TEXT:TYPE
         S\"  compiles its steps into the caller; this fires only for a call through its xt\n" ERROR-TEXT:TYPE
         unloop exit
      then
   loop ;

HB-TARGET-LINUX? [if]
HB-TARGET-ARM64? [if]
4 constant CALL-BYTES
: CALL-TARGET ( n -- n ) {: at:n :}
   at CALL-BYTES CODE-BYTES:AT STR:DATA LE:U32@ {: ins:n :}
   ins $FC000000 and $94000000 <> if E-BP-TARGET throw then
   at ins 0 26 DELTA + ;
[then]
HB-TARGET-X86-64? [if]
5 constant CALL-BYTES
: CALL-TARGET ( n -- n ) {: at:n :}
   at CALL-BYTES CODE-BYTES:AT STR:DATA {: bytes:^ :}
   bytes c@ $E8 <> if E-BP-TARGET throw then
   at CALL-BYTES + bytes 1+ LE:S32@ + ;
[then]

HB-TARGET-X86-64? [if]
\ An E8 byte inside an immediate is not a call. Walk the caller's decoded
\ instruction boundaries to the requested site; unknown bytes fail closed.
: CALL-BOUNDARY? ( n n n -- bool ) {: start:n stop:n end:n :}
   start begin dup stop < while
      {: here:n :}
      here end here - CODE-BYTES:AT X64DIS:SPAN drop here +
   repeat stop = ;
[then]
HB-TARGET-ARM64? [if]
: CALL-BOUNDARY? ( n n n -- bool ) 2drop drop true ;
[then]

\ A caller-relative direct call and its continuation, inside the same live
\ compiled word. A continuation is not proof of a dynamic return.
: CONT-SITE ( n n n -- n ) {: off:n caller:n callee:n :}
   off 0< off ALIGNED? 0= or if E-BP-TARGET throw then
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-START caller = if
         rec XREF-CODE-BYTES CALL-BYTES 4 + - off < if E-BP-TARGET throw then
         caller off + {: at:n :}
         at CALL-BYTES + {: next:n :}
         at dbase@ DICT-SIZE + < next cp@ 4 - > or if E-BP-TARGET throw then
         caller at caller rec XREF-CODE-BYTES + CALL-BOUNDARY? 0= if E-BP-TARGET throw then
         at CALL-TARGET {: target:n :}
         target callee <> target callee BODY drop <> and if E-BP-TARGET throw then
         next unloop exit
      then
   loop E-BP-TARGET throw ;

: CONT-ARM ( n -- n ) {: at:n :}
   SETTLE
   at FIND 0 >= if E-BP-TARGET throw then
   FREE dup 0 < if drop E-BP-TARGET throw then {: idx:n :}
   at 4 CODE-BYTES:AT STR:DATA LE:U32@ {: word:n :}
   at 2 idx DIRECT
   word idx SITE-WORD ! at idx SITE-XT ! at idx SITE !
   at ;
[then]

public

HB-TARGET-LINUX? [if]
\ Arms one hit on the specified direct call's next instruction. Returns
\ the exact stop PC for matching against habu-bp:. Single-thread debugging
\ only (as for BP+). A recursive call at the same site stops at the first
\ return, not necessarily the outer call. An alternate branch to that PC
\ can also consume the hit: it is not a dynamic return witness.
: BP-CONT+ ( n [ R -- S ] [ T -- U ] -- n )
   XT>N swap XT>N swap CONT-SITE CONT-ARM ;

\ Cancel an unhit continuation observation using the PC returned by BP-CONT+.
: BP-CONT- ( n -- )
   SETTLE FIND dup 0< if drop exit then
   dup BP-SLOT-CTRL @ 2 = if DISARM else drop then ;
[then]

: BP+ ( [ R -- S ] -- )    XT>N dup 0 BPADD COPY-NOTE ;     \ one-shot
: BP* ( [ R -- S ] -- )    XT>N dup 1 BPADD COPY-NOTE ;     \ persistent (re-fires every call)
: BPN ( n [ R -- S ] -- )                     \ persistent, silent for the first n hits
   XT>N dup rot 1 lshift 1 or BPADD COPY-NOTE ;

\ Only a slot with a site is patched back, so an xt with no breakpoint
\ touches no byte but the sites one-shots left when they fired.
: BP- ( [ R -- S ] -- )                       \ remove a breakpoint
   SETTLE
   XT>N BODY drop FIND dup 0 < IF drop exit THEN
   DISARM ;

\ n as a hit prints it: 16 lowercase hex digits.
: HEX. ( n -- )
   16 FMT:HEX-WIDTH$ {: s:str :}
   s STR:LEN 0 ?do  s STR:DATA i + c@ STR:ASCII-LOWER emit  loop ;

\ A line per armed breakpoint: its word's xt, then the address its hits print.
: BP. ( -- )
   BREAKPOINT:SLOTS 0 ?do
      i BP-SLOT-ADDR @ MATCH nullable
         none OF ENDOF
         some OF PTR>N  i SITE-XT @ HEX.  s"  " type  HEX. cr ENDOF
      ;MATCH
   loop ;

\ The last of package DEBUG's three files: no later source reopens it.
seal-package
;package
