\ t0-emit.f - the emitter seam of the tier 0 compiler, package COMP.
\
\ src/habu/t0.f drives the EMIT- operations below; an emitter part per target
\ implements them (ARM64 in src/habu/t0-arm64.f, X86-64 in src/habu/t0-x64.f,
\ WASM in src/habu/t0-wasm.f).
\ The front end names values by vreg (0 .. EMIT-VREGS - 1), never by machine
\ register, so the types, constants and rules here hold on every target.
\
\ THE CLASSES. A vreg's number fixes its class: 0 .. EMIT-IREGS - 1 are
\ integer registers, EMIT-IREGS .. EMIT-VREGS - 1 float registers (FLOAT?). A
\ class says where a cell's 64 bits are, not what they mean: a value in either
\ class is the same value, and EMIT-MOV between classes copies every bit. The
\ words that move a whole cell take a vreg of either class and the emitter
\ picks the instruction: EMIT-LIT, EMIT-PUSH, EMIT-POP, EMIT-SPILL, EMIT-FILL,
\ EMIT-MOV, EMIT-EXCHANGE, EMIT-SLOT-STORE, EMIT-SLOT-LOAD, EMIT-REC-STORE, and
\ EMIT-LOAD, EMIT-STORE and EMIT-STORE-LAST at CELL-W for the loaded or stored
\ value. EMIT-FOP's and EMIT-FMA's vregs, EMIT-FFLAG's operands, EMIT-S>F's and
\ EMIT-WIDEN's results and EMIT-F>S's and EMIT-NARROW's operands are float vregs
\ on a target that has them; every other vreg operand is an integer vreg.
\
\ `loop` steps while index < limit, signed; `+loop` steps until the index crosses
\ the boundary between limit - 1 and limit in the step's direction; `?do` enters
\ while start < limit, and EMIT-LOOP-STEP makes the entry of its level skip equal
\ bounds only. EMIT-LOOP-OPEN opens a
\ level; EMIT-LOOP-NEXT, EMIT-LOOP-STEP and EMIT-LEAVE, branch to the innermost
\ level's head or past its end; EMIT-LOOP-CLOSE lands its exits on the pop of
\ its frame. The loop words write no vreg but those passed in, so values in the
\ others live across every head, back edge and exit.

require src/lib/error.f
require src/lib/type/deftype.f
require src/habu/layout.f
require src/os/fixed-layout.f
require src/compiler/target.f
require src/compiler/native/emission.f
require src/compiler/native/callback-stub.f

package COMP

EXPORT BOOT:data-base

-9590 constant E-FIRST
-9599 constant E-LAST
-9590 s" the architecture EMIT-SELECT was given has no emitter" ERROR:CODE E-T0-TARGET
-9591 s" EMIT-QUOT-OPEN opened a unit other than the next, EMIT-REC-CELLS or EMIT-ENV-OPEN ran after the unit's first instruction, or EMIT-ENV-LOAD ran in a unit EMIT-ENV-OPEN did not open"
   ERROR:CODE E-T0-UNIT
-9592 s" the selected emitter does not provide the operation" ERROR:FAULT E-T0-UNFILLED
-9593 s" code was emitted after the does> patch slot" ERROR:CODE E-T0-SLOT
-9594 s" a vreg, operation, shift or condition is outside its type" ERROR:CODE E-T0-OPERAND

DEFTYPE VREG
DEFTYPE ALU
DEFTYPE SHIFTER
DEFTYPE CC
DEFTYPE WIDTH

: OP-ADD ( -- alu ) 0 >ALU ;
: OP-SUB ( -- alu ) 1 >ALU ;
: OP-AND ( -- alu ) 2 >ALU ;
: OP-OR  ( -- alu ) 3 >ALU ;
: OP-XOR ( -- alu ) 4 >ALU ;

: SH-LEFT  ( -- shifter ) 0 >SHIFTER ;
: SH-RIGHT ( -- shifter ) 1 >SHIFTER ;

\ The comparisons, signed; each emitter maps them to its own conditions.
: CC-EQ  ( -- cc ) 0 >CC ;
: CC-NE  ( -- cc ) 1 >CC ;
: CC-LT  ( -- cc ) 2 >CC ;
: CC-GE  ( -- cc ) 3 >CC ;
: CC-LE  ( -- cc ) 4 >CC ;
: CC-GT  ( -- cc ) 5 >CC ;

\ The float operations and comparisons, on cells holding a double's bits.
ENUM fop add sub mul div sqrt neg abs ;ENUM
ENUM fcc lt gt eq le ge ;ENUM

: CELL-W ( -- width ) 8 >WIDTH ;
: BYTE-W ( -- width ) 1 >WIDTH ;

\ The comparison that answers the same with its operands exchanged.
: CC-SWAP ( cc -- cc ) {: c:cc :}
   c CC>N {: k:n :}
   k 2 = if CC-GT exit then
   k 5 = if CC-LT exit then
   k 3 = if CC-LE exit then
   k 4 = if CC-GE exit then
   c ;

\ The comparison that holds exactly when c fails: the numbering pairs each
\ comparison with its negation, EQ NE, LT GE, LE GT.
: CC-NOT ( cc -- cc ) CC>N 1 xor >CC ;

NEMIT:ADDR-KIND-MAX 1+ constant ADDR-QUOT-KIND

\ ---- the architectures -------------------------------------------------------
7 constant ARCHES

ARCHES TYPED-BUFFER INSTALLED bool

: ARCH>INDEX ( CTARGET:arch -- n )
   MATCH CTARGET:arch
      aarch64 OF 0 ENDOF
      ptx     OF 1 ENDOF
      a32     OF 2 ENDOF
      thumb2  OF 3 ENDOF
      c66x    OF 4 ENDOF
      x86-64  OF 5 ENDOF
      wasm    OF 6 ENDOF
   ;MATCH ;

\ The selected architecture's slot; -1, no slot, until EMIT-SELECT.
variable CUR
-1 CUR !
TYPED-VARIABLE CUR-ARCH CTARGET:arch
TYPED-VARIABLE CUR-ABI CTARGET:abi

: EMIT-SELECTED ( -- n ) CUR @ ;

\ The ABI of the binding EMIT-SELECT selected the emission for.
: EMIT-ABI ( -- CTARGET:abi ) CUR-ABI @ ;

\ ---- the sites ---------------------------------------------------------------
\ THE SITES. EMIT-CALL-SITE+ files a call or tail site ( at kind target loc ),
\ kind NEMIT:CALL or NEMIT:TAIL, loc the calling token's byte offset in the body
\ text. EMIT-ADDR-SITE+ files an address site ( at kind target ), kind
\ NEMIT:ADDR-DATA or NEMIT:ADDR-CODE. at is the instruction's first byte from
\ the emission's byte 0. ADDR-QUOT-KIND is PLACE's kind for a quotation's
\ address, which PLACE hands to the target's ADR-PUT and never files here; an
\ emitter whose quotation address is relative to its own site (arm64's `adr`,
\ x86-64's RIP-relative `lea`) files no site for it.
variable N-UNITS
DYNAMIC-BUFFER UNIT-AT n
variable N-CALLS
DYNAMIC-BUFFER CALL-AT n
DYNAMIC-BUFFER CALL-KIND-AT n
DYNAMIC-BUFFER CALL-TO n
DYNAMIC-BUFFER CALL-LOC n
variable N-ADDRS
DYNAMIC-BUFFER ADDR-AT n
DYNAMIC-BUFFER ADDR-KIND-AT n
DYNAMIC-BUFFER ADDR-TO n
variable SLOT-AT                      \ the patch slot's offset, or -1
variable STUB-AT                      \ the callback stub's offset once stamped, or -1
variable SHAPE-N                      \ the register shape NEMIT seals (EMIT-SHAPE!)
variable SHAPE-M

\ The emission's phase: shut from EMIT-SEAL to EMIT-OPEN, open from EMIT-OPEN,
\ placed from EMIT-PLACE; only these three words write it.
ENUM emission shut open placed ;ENUM
TYPED-VARIABLE PHASE emission
variable PLACED-AT

: SITES-CLEAR ( -- )
   0 N-UNITS !  0 N-CALLS !  0 N-ADDRS !  -1 SLOT-AT !  -1 STUB-AT !
   0 SHAPE-N !  0 SHAPE-M ! ;
: SLOT? ( -- bool ) SLOT-AT @ 0 >= ;

: EMIT-UNIT+ ( n -- ) {: at:n :}
   N-UNITS @ {: k:n :}
   k 1+ UNIT-AT-RESERVE
   at k UNIT-AT !
   k 1+ N-UNITS ! ;

: EMIT-CALL-SITE+ ( n n n n -- ) {: at:n kind:n to:n loc:n :}
   N-CALLS @ {: k:n :}
   k 1+ CALL-AT-RESERVE  k 1+ CALL-KIND-AT-RESERVE
   k 1+ CALL-TO-RESERVE  k 1+ CALL-LOC-RESERVE
   at k CALL-AT !  kind k CALL-KIND-AT !  to k CALL-TO !  loc k CALL-LOC !
   k 1+ N-CALLS ! ;

: EMIT-ADDR-SITE+ ( n n n -- ) {: at:n kind:n to:n :}
   N-ADDRS @ {: k:n :}
   k 1+ ADDR-AT-RESERVE  k 1+ ADDR-KIND-AT-RESERVE  k 1+ ADDR-TO-RESERVE
   at k ADDR-AT !  kind k ADDR-KIND-AT !  to k ADDR-TO !
   k 1+ N-ADDRS ! ;

: EMIT-PATCH-SLOT! ( n -- ) SLOT-AT ! ;

\ Unit 0 is an entry unit, and its record's units trailer records the shape:
\ the in and out pass values (NDICT:PASS-VALUE).
: EMIT-SHAPE! ( n n -- ) SHAPE-M !  SHAPE-N ! ;

: EMIT-UNIT ( n -- n ) UNIT-AT @ ;
: EMIT-CALL-SITES ( -- n ) N-CALLS @ ;
: EMIT-CALL-SITE ( n -- n n n ) {: k:n :}
   k CALL-AT @  k CALL-KIND-AT @  k CALL-TO @ ;
: EMIT-ADDR-SITES ( -- n ) N-ADDRS @ ;
: EMIT-ADDR-SITE ( n -- n n n ) {: k:n :}
   k ADDR-AT @  k ADDR-KIND-AT @  k ADDR-TO @ ;

ARCHES TYPED-BUFFER EMIT-VREGS-N n
ARCHES TYPED-BUFFER EMIT-IREGS-N n
: EMIT-VREGS ( -- n ) CUR @ EMIT-VREGS-N @ ;
: EMIT-IREGS ( -- n ) CUR @ EMIT-IREGS-N @ ;

\ Whether the vreg is a float register (THE CLASSES).
: FLOAT? ( vreg -- bool ) VREG>N EMIT-IREGS >= ;

\ ---- the cells vregs hold ------------------------------------------------------
\ A vreg is unknown or holds a cell, allocated or free: frame slot k, whose key is
\ k, home h's (HOME-KEY0), or cell n of the record the unit was called with, whose
\ key is n invert; or it holds data address v, whose key is v ADDR-KEY; or an
\ integer vreg holds the innermost open counted level's limit, whose key is LIMIT-KEY.
\ EMIT-SLOT-STORE, EMIT-SLOT-LOAD and EMIT-ENV-LOAD: the vreg holds the cell,
\ EMIT-ADDR-DATA the address and EMIT-LOOP-LIMIT the limit, and the vreg that
\ held it is unknown; EMIT-LOOP-PUSH files the limit on its limit's vreg where
\ that holds nothing and the target reads the limit from a vreg. Any other
\ EMIT- word that writes a vreg makes it unknown (WRITES); so does a local's
\ last read, in its unit's text or a replay's steps, for the vreg the read
\ pushes unless an open loop's head keeps the cell or the replay's local
\ borrows a HELD cell (src/habu/t0.f LOWER-LOCAL), and the push of an address
\ built for one mention. A call, a tail, a return, a counted loop's exit and a unit's
\ start: every vreg is unknown; EMIT-LOOP-PUSH and EMIT-LOOP-POP: the vreg that
\ held the limit is; a branch's fallthrough changes none.
\
\ A slot's or a home's cell is HELD where the path is NOT-MADE (THE FRAME) and
\ a vreg, its holder, holds it: that fact is the only place the cell lives, and
\ HELD masks the holders. On each path such a cell is unbound, HELD, PLACED or
\ dead:
\   unbound -> HELD    EMIT-SLOT-STORE, or EMIT-HOME-PUT for a home's (THE
\                      HOMES), on a NOT-MADE path whose vreg holds no other
\                      cell HELD, writing nothing
\   unbound -> PLACED  the same where the vreg holds another cell HELD, which
\                      makes the frame first, or on a MADE path: the vreg is
\                      stored to the slot, keeping a copy, or moved into the
\                      home, keeping one if it then holds nothing
\   HELD -> PLACED     the frame made, after the prologue: a slot's is stored;
\                      a home's is moved into its home, which HOMES then
\                      counts so the prologue saves it, and its fact is
\                      dropped, so its reads take the home. WRITES makes it
\                      before a holder is written, a call or `execute` before
\                      they run
\   HELD -> dead       its last read, not a borrowing replay local's, whose
\                      owner reads it after: the read drops the fact here and
\                      in the facts a join of a structure opened NOT-MADE
\                      keeps; a return or tail branch, before which HELD-DROP
\                      drops every one; its scope's end
\   PLACED -> dead     its last read, which drops its fact, or its scope's end;
\                      a join that ends the frame drops every fact it does not
\                      put back
\   PLACED -> HELD     a join that ends the frame where its entry keeps the
\                      cell's fact: it is put back in that holder before the
\                      epilogue and filed again after
\ So a HELD cell never changes holder, no layout recorded where a cell is HELD
\ names its holder, and every arrival at a join holds the frame as its opener's
\ path did and each cell the join keeps HELD in the holder it keeps. Ending the
\ frame drops every fact of a slot's or a home's cell.
\
\ These are the facts. Any other label's facts are those all its live arrivals
\ share: a branch's are the facts where it leaves, which an entry keeps, and
\ no emitter writes a vreg at a label. A loop's head keeps the facts its entry
\ leaves, which the front end cuts to those each back edge makes hold again.
\ EMIT-ELSE, EMIT-THEN, EMIT-BEGIN, EMIT-REPEAT, EMIT-ENDOF, EMIT-ENDCASE,
\ and EMIT-LOOP-OPEN leave the facts to their caller.
variable CACHED                       \ bit v set: vreg v holds what v CACHE-KEY keys
DYNAMIC-BUFFER CACHE-KEY n            \ reserved to EMIT-VREGS by EMIT-OPEN
DYNAMIC-BUFFER CACHE-MASK n           \ entry k's CACHED, or NO-ARRIVAL
DYNAMIC-BUFFER CACHE-KEYS n           \ entry k's CACHE-KEY from k*EMIT-VREGS
-1 constant NO-ARRIVAL                \ an entry no arrival has reached

\ A data address's key lies past every slot's and home's, and past the limit's.
1 62 lshift constant ADDR-KEY0
1 60 lshift constant LIMIT-KEY

: ADDR-KEY ( n -- n ) ADDR-KEY0 + ;

\ The data address of key k, or -1 for a cell's or the limit's.
: KEY-ADDR ( n -- n ) {: k:n :}
   k ADDR-KEY0 < if -1 exit then
   k ADDR-KEY0 - ;

\ A cell in home vreg h has key HOME-KEY0 + h, past every slot's.
1 40 lshift constant HOME-KEY0

\ The home vreg of key k, or -1 for a slot's or a record cell's.
: HOME-AT ( n -- n ) {: k:n :}
   k HOME-KEY0 < if -1 exit then
   k HOME-KEY0 - ;

: CACHE-CLEAR ( -- ) 0 CACHED ! ;

: CACHE-DROP ( vreg -- )
   1 swap VREG>N lshift invert CACHED @ and CACHED ! ;

\ The vreg that holds the cell, address or limit of key k, or -1; no two hold
\ the same one.
: KEY-VREG ( n -- n ) {: k:n :}
   0 CACHED @ begin dup 0<> while
      dup 1 and 0<> if over CACHE-KEY @ k = if drop exit then then
      1 rshift swap 1+ swap
   repeat 2drop -1 ;

: CACHE-FILE ( vreg n -- ) {: v:vreg k:n :}
   k KEY-VREG dup 0< if drop else >VREG CACHE-DROP then
   k v VREG>N CACHE-KEY !
   1 v VREG>N lshift CACHED @ or CACHED ! ;

: CACHE-ROOM ( n -- ) {: k:n :}
   k 1+ CACHE-MASK-RESERVE  k 1+ EMIT-VREGS * CACHE-KEYS-RESERVE ;

: CACHE-VOID ( n -- ) {: k:n :} NO-ARRIVAL k CACHE-MASK ! ;

: KEPT-KEY ( n n -- ^n ) {: k:n v:n :} k EMIT-VREGS * v + CACHE-KEYS ;

: CACHE-KEEP ( n -- ) {: k:n :}
   CACHED @ k CACHE-MASK !
   EMIT-VREGS 0 ?do i CACHE-KEY @ k i KEPT-KEY ! loop ;

\ The facts are entry k's, none without an arrival.
: CACHE-TAKE ( n -- ) {: k:n :}
   k CACHE-MASK @ 0 max CACHED !
   EMIT-VREGS 0 ?do k i KEPT-KEY @ i CACHE-KEY ! loop ;

\ The facts are those entry k shares; one without an arrival adds no limit.
: CACHE-MEET ( n -- ) {: k:n :}
   k CACHE-MASK @ {: m:n :}
   m NO-ARRIVAL = if exit then
   m CACHED @ and CACHED !
   EMIT-VREGS 0 ?do
      i CACHE-KEY @ k i KEPT-KEY @ <> if i >VREG CACHE-DROP then
   loop ;

: CACHE-COPY ( n n -- ) {: from:n to:n :}
   from CACHE-MASK @ to CACHE-MASK !
   EMIT-VREGS 0 ?do from i KEPT-KEY @ to i KEPT-KEY ! loop ;

\ ---- the frame ---------------------------------------------------------------
\ THE FRAME. A unit's machine frame holds its slots, record cells, saved homes
\ and, on a target that keeps one, the frame record. A target that fills
\ EMIT-FRAME-XT makes the frame only on the paths that use it: each emitted
\ path is MADE or NOT-MADE (FRAME-MADE), NOT-MADE at a unit's start. A call,
\ `execute`, a slot's load and an env or record cell's store or load run
\ `true EMIT-FRAME` first, as a write of a HELD cell does and a slot's store or
\ a home's bind does unless it leaves the cell HELD (the cells vregs hold); a
\ tail branch is no use.
\ Its return and tail branch end the frame only where it is MADE. The front
\ end makes it before some structures and brings every arrival at a join to
\ the state of the path its opener left (src/habu/t0.f THE FRAME). On any
\ other target FRAME-MADE stays true, nothing is emitted, and the frame is made
\ at the unit's start.

\ An xt as the number its cell holds: 0 while unset.
CAST: CALLABLE>N ( [ R -- S ] -- n )

TYPED-VARIABLE FRAME-MADE bool
ARCHES TYPED-BUFFER EMIT-FRAME-XT [ bool -- ]
ARCHES TYPED-BUFFER EMIT-SLOT-STORE-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-MOV-XT [ vreg vreg -- ]

: EMIT-FRAME? ( -- bool ) CUR @ EMIT-FRAME-XT @ CALLABLE>N 0<> ;

\ A unit begins with no frame where the target makes it on its paths.
: FRAME-RESET ( -- ) EMIT-FRAME? 0= FRAME-MADE ! ;

\ Whether key k is a frame slot's: a record cell's is negative, a home's, the
\ limit's and an address's lie past it.
: SLOT-KEY? ( n -- bool ) {: k:n :} k 0 >=  k HOME-KEY0 < and ;

: HOME-KEY? ( n -- bool ) {: k:n :} k HOME-KEY0 >=  k LIMIT-KEY < and ;

\ Whether key k is a cell a vreg may hold HELD: a slot's or a home's.
: HELD-KEY? ( n -- bool ) {: k:n :} k SLOT-KEY?  k HOME-KEY? or ;

\ The vregs whose cells are HELD, as a mask; HELD? asks one.
: HELD ( -- n )
   FRAME-MADE @ if 0 exit then
   CACHED @ {: m:n :}
   0  EMIT-VREGS 0 ?do
      1 i lshift m and 0<> if  i CACHE-KEY @ HELD-KEY? if 1 i lshift or then  then
   loop ;

: HELD? ( vreg -- bool ) VREG>N {: v:n :}
   FRAME-MADE @ if false exit then
   1 v lshift CACHED @ and 0= if false exit then
   v CACHE-KEY @ HELD-KEY? ;

: HELD-DROP ( -- ) HELD invert CACHED @ and CACHED ! ;

\ ---- the homes ---------------------------------------------------------------
\ THE HOMES. The last EMIT-HOMES integer vregs are homes, registers every call
\ preserves: a unit that binds one saves it when it makes its frame and
\ restores it, dropping its cell facts, wherever it ends the frame, a join's end
\ included, a catch gives it back to the word that caught, and foreign code
\ preserves it. The front end binds a local's cell into a home (HOME-BIND
\ before the one write of it) and only reads it after, so the cell lives across
\ calls; the bind drops any copy an earlier local in that home left (the cells
\ vregs hold). A home's copy counts as a cell for allocation, because treating
\ it as free measured slower on the Zen load. Where the path has no frame,
\ EMIT-HOME-PUT leaves the cell HELD and PLACE-HELD moves it in when the frame
\ is made (the cells vregs hold). Any other write of a home throws
\ E-T0-OPERAND as it is emitted (WRITES). HOMES is one past the highest home
\ the open unit binds, which the emitter's frame saves.
ARCHES TYPED-BUFFER EMIT-HOMES-N n
: EMIT-HOMES ( -- n ) CUR @ EMIT-HOMES-N @ ;

\ The top stack cells a call passes in registers, and the results it gives
\ back in them, at most.
ARCHES TYPED-BUFFER EMIT-PASS-N n
: EMIT-PASS ( -- n ) CUR @ EMIT-PASS-N @ ;

: HOME? ( vreg -- bool ) VREG>N {: v:n :}
   v EMIT-IREGS <  v EMIT-IREGS EMIT-HOMES - >= and ;

variable HOMES
variable BOUND                        \ the home HOME-BIND allows the next write of, or -1

: HOMES-RESET ( -- ) 0 HOMES !  -1 BOUND ! ;

\ Home vreg v among those the frame saves.
: HOME-COUNT ( n -- ) {: v:n :}
   v EMIT-IREGS EMIT-HOMES - - 1+  HOMES @ max  HOMES ! ;

\ The HELD cell of key k in vreg v PLACED, the frame made.
: PLACE-HELD ( n n -- ) {: v:n k:n :}
   k HOME-KEY? 0= if  v >VREG k CUR @ EMIT-SLOT-STORE-XT @ execute  exit then
   k HOME-AT {: h:n :}
   h HOME-COUNT
   h >VREG v >VREG CUR @ EMIT-MOV-XT @ execute
   v >VREG CACHE-DROP ;

\ Make or end the frame so FRAME-MADE is the flag.
: EMIT-FRAME ( bool -- ) {: made:bool :}
   made bool>n FRAME-MADE @ bool>n = if exit then
   HELD {: held:n :}
   made CUR @ EMIT-FRAME-XT @ execute
   made FRAME-MADE !
   made if
      EMIT-VREGS 0 ?do
         1 i lshift held and 0<> if  i  i CACHE-KEY @  PLACE-HELD  then
      loop
      exit
   then
   HOMES @ 0 ?do  EMIT-IREGS EMIT-HOMES - i + >VREG CACHE-DROP  loop
   EMIT-VREGS 0 ?do  i CACHE-KEY @ HELD-KEY? if i >VREG CACHE-DROP then  loop ;

: HOME-BIND ( vreg -- ) VREG>N {: v:n :}
   true EMIT-FRAME
   v HOME-KEY0 + KEY-VREG dup 0< if drop else >VREG CACHE-DROP then
   v BOUND !
   v HOME-COUNT ;

\ The vreg is written: it holds no cell after.
: WRITES ( vreg -- ) {: v:vreg :}
   v HELD? if true EMIT-FRAME then
   v HOME? if
      v VREG>N BOUND @ <> if E-T0-OPERAND throw then
      -1 BOUND !
   then
   v CACHE-DROP ;

\ ---- the body ----------------------------------------------------------------
\ THE SINK. EMIT-OPEN empties the emitter's sink and the seam's sites;
\ EMIT-CLOSE ends a unit; EMIT-SEAL hands the emission to NEMIT. The caller runs
\ NEMIT:CLEAR before the next EMIT-OPEN, on the accepting and the rejecting path
\ alike. NEMIT reads the bytes in place, so they stay the emitter's until the
\ next EMIT-OPEN.
\
\ THE UNITS. A definition and its quotations are one emission: unit 0 is the
\ definition at byte 0, and each quotation is a later unit that EMIT-QUOT-OPEN
\ begins where the previous EMIT-CLOSE left off. A definition with an entry
\ unit (EMIT-SHAPE!) has its body in unit 1, which EMIT-UNIT-OPEN begins, and
\ its quotations after it. A `does>` clause is a later unit too, begun by
\ EMIT-QUOT-OPEN when the parent pushed its address, else by EMIT-UNIT-OPEN.
\ Sealing files one NEMIT function per unit.
\
\ THE PATCH SLOT. EMIT-SLOT-CLOSE closes a unit whose return is the does> patch
\ slot (EMIT-PATCH-SLOT!). The kernel finds the slot from the record's length,
\ so the slot ends the emission: a unit begun after it, or a callback stub with
\ it, throws E-T0-SLOT.
ARCHES TYPED-BUFFER EMIT-OPEN-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-QUOT-OPEN-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-UNIT-OPEN-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-RETURN-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-CLOSE-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-BYTES-XT [ -- str ]
ARCHES TYPED-BUFFER EMIT-PATCH-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-SLOT-CLOSE-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-CB-STUB-XT [ -- n ]

: FILLED ( [ R -- S ] -- [ R -- S ] )
   dup CALLABLE>N 0= if E-T0-UNFILLED throw then ;

\ The finished emission, once the last unit is closed.
: EMIT-BYTES ( -- str ) CUR @ EMIT-BYTES-XT @ execute ;

\ Write every call site's displacement and each address site the emitter leaves for placement, for the emission placed at address n.
: EMIT-PATCH ( n -- ) CUR @ EMIT-PATCH-XT @ execute ;

: EMIT-OPEN ( -- )
   SITES-CLEAR  0 PLACED-AT !  construct emission open PHASE !
   EMIT-VREGS CACHE-KEY-RESERVE  CACHE-CLEAR  HOMES-RESET  FRAME-RESET
   CUR @ EMIT-OPEN-XT @ execute ;

\ Begin quotation unit n, which EMIT-ADDR-QUOT named, and bind the address
\ EMIT-ADDR-QUOT emitted to it. Units begin in order, so n is the count begun so
\ far.
: EMIT-QUOT-OPEN ( n -- )
   SLOT? if E-T0-SLOT throw then
   CACHE-CLEAR  HOMES-RESET  FRAME-RESET
   CUR @ EMIT-QUOT-OPEN-XT @ execute ;

\ Begin the next unit with no address bound to it: a body after its entry unit,
\ or a does> definer's empty clause, whose parent pushes no clause address.
: EMIT-UNIT-OPEN ( -- )
   SLOT? if E-T0-SLOT throw then
   CACHE-CLEAR  HOMES-RESET  FRAME-RESET
   CUR @ EMIT-UNIT-OPEN-XT @ FILLED execute ;

\ Leave the word, from the middle of its body or at its end.
: EMIT-RETURN ( -- ) CACHE-CLEAR  CUR @ EMIT-RETURN-XT @ execute ;

: EMIT-CLOSE ( -- ) CUR @ EMIT-CLOSE-XT @ execute ;

\ Leave the word by a return that is the does> patch slot, and close the unit
\ (THE PATCH SLOT).
: EMIT-SLOT-CLOSE ( -- ) CUR @ EMIT-SLOT-CLOSE-XT @ FILLED execute ;

\ ---- values ------------------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-LIT-XT [ n vreg -- ]
ARCHES TYPED-BUFFER EMIT-ADDR-DATA-XT [ n vreg -- ]
ARCHES TYPED-BUFFER EMIT-ADDR-CODE-XT [ n vreg -- ]
ARCHES TYPED-BUFFER EMIT-ADDR-QUOT-XT [ n vreg -- ]
ARCHES TYPED-BUFFER EMIT-BASE-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-DBASE-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-PUSH-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-PUSH-LIT-XT [ n n -- ]
ARCHES TYPED-BUFFER EMIT-POP-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-SPILL-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-SPILL-LIT-XT [ n n -- ]
ARCHES TYPED-BUFFER EMIT-FILL-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-DSP+-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-EXCHANGE-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-SLOTS-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-SLOT-LOAD-XT [ vreg n -- ]

: EMIT-LIT ( n vreg -- ) dup WRITES  CUR @ EMIT-LIT-XT @ execute ;
: EMIT-ADDR-DATA ( n vreg -- ) {: v:n d:vreg :}
   d WRITES  v d CUR @ EMIT-ADDR-DATA-XT @ execute
   d v ADDR-KEY CACHE-FILE ;

\ Whether the front end keeps a data address in its vreg for a later mention:
\ only where building one again costs more than one instruction.
ARCHES TYPED-BUFFER KEEPS-ADDR bool
: EMIT-KEEPS-ADDR? ( -- bool ) CUR @ KEEPS-ADDR @ ;
: EMIT-ADDR-CODE ( n vreg -- )
   dup WRITES  CUR @ EMIT-ADDR-CODE-XT @ execute ;

\ A target holds a build's data no further above its data-base than this process
\ does, so on a Linux target an address this admits lies below 4 GiB.
: EMIT-LOW-DATA? ( n -- bool )
   data-base PTR>N - {: off:n :}
   off 0 >=  off FIXED-LAYOUT:DATA-LOW <  and ;

\ The address of quotation unit n, which EMIT-QUOT-OPEN begins later.
: EMIT-ADDR-QUOT ( n vreg -- )
   dup WRITES  CUR @ EMIT-ADDR-QUOT-XT @ execute ;

\ The running task's data base, `data-base`'s value.
: EMIT-BASE ( vreg -- ) dup WRITES  CUR @ EMIT-BASE-XT @ execute ;

\ The first record's address, `dbase@`'s value. EMIT-DBASE?: the emitter has one;
\ Wasm has no records.
: EMIT-DBASE ( vreg -- ) dup WRITES  CUR @ EMIT-DBASE-XT @ FILLED execute ;
: EMIT-DBASE? ( -- bool ) CUR @ EMIT-DBASE-XT @ CALLABLE>N 0<> ;

\ Up is the data stack's growth, whichever way a target lays it out. EMIT-SPILL, EMIT-SPILL-LIT and EMIT-FILL address the
\ cell k cells above the stack pointer without moving it; EMIT-DSP+ moves it by
\ k cells. EMIT-PUSH and EMIT-PUSH-LIT store at the pointer then move it up k
\ cells, and EMIT-POP moves it down k cells then loads: with k 1 a push and a
\ pop, otherwise the last transfer of a k-cell spill or fill, so the move costs
\ no instruction of its own where the target writes back.
: EMIT-PUSH ( vreg n -- ) CUR @ EMIT-PUSH-XT @ execute ;
: EMIT-PUSH-LIT ( n n -- ) CUR @ EMIT-PUSH-LIT-XT @ execute ;
: EMIT-POP ( vreg n -- ) over WRITES  CUR @ EMIT-POP-XT @ execute ;
: EMIT-SPILL ( vreg n -- ) CUR @ EMIT-SPILL-XT @ execute ;
: EMIT-SPILL-LIT ( n n -- ) CUR @ EMIT-SPILL-LIT-XT @ execute ;
: EMIT-FILL ( vreg n -- )
   over WRITES  CUR @ EMIT-FILL-XT @ execute ;
: EMIT-DSP+ ( n -- ) CUR @ EMIT-DSP+-XT @ execute ;
: EMIT-MOV ( vreg vreg -- )
   over WRITES  CUR @ EMIT-MOV-XT @ execute ;
\ The two vregs' values swapped, a join's register cycle.
: EMIT-EXCHANGE ( vreg vreg -- )
   2dup WRITES WRITES  CUR @ EMIT-EXCHANGE-XT @ execute ;

\ The frame: EMIT-SLOTS makes it hold at least n cells, EMIT-SLOT-STORE and
\ EMIT-SLOT-LOAD move a cell between a vreg and slot k.
: EMIT-SLOTS ( n -- ) CUR @ EMIT-SLOTS-XT @ execute ;
: EMIT-SLOT-STORE ( vreg n -- ) {: v:vreg k:n :}
   FRAME-MADE @ 0= if
      v HELD? if  v VREG>N CACHE-KEY @ k <>  else false  then
      0= if  v k CACHE-FILE  exit  then
   then
   true EMIT-FRAME  v k CACHE-FILE  v k CUR @ EMIT-SLOT-STORE-XT @ execute ;
: EMIT-SLOT-LOAD ( vreg n -- )
   true EMIT-FRAME  over WRITES  2dup CACHE-FILE
   CUR @ EMIT-SLOT-LOAD-XT @ execute ;

\ Vreg v's cell bound into home h, its one write (THE HOMES); on a NOT-MADE
\ path v holds it HELD as EMIT-SLOT-STORE holds a slot's.
: EMIT-HOME-PUT ( vreg vreg -- ) {: v:vreg h:vreg :}
   h VREG>N HOME-KEY0 + {: k:n :}
   FRAME-MADE @ 0= if
      v HELD? if  v VREG>N CACHE-KEY @ k <>  else false  then
      0= if  v k CACHE-FILE  exit  then
   then
   h HOME-BIND  h v EMIT-MOV
   1 v VREG>N lshift CACHED @ and 0= if v k CACHE-FILE then ;

\ A reading quotation's record lies in the frame of the unit it is written in, on Wasm in
\ return-stack cells that unit takes: cell 0 its unit's code, then the locals. Its value
\ is the address with bit 63 set.
ARCHES TYPED-BUFFER EMIT-REC-CELLS-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-ENV-OPEN-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-REC-STORE-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-REC-QUOT-XT [ n vreg -- ]
ARCHES TYPED-BUFFER EMIT-ENV-LOAD-XT [ vreg n -- ]

\ The open unit's frame holds n record cells; before its first instruction.
: EMIT-REC-CELLS ( n -- ) CUR @ EMIT-REC-CELLS-XT @ FILLED execute ;

\ The open unit is a reading quotation and keeps the record's address it was
\ called with; its first instruction, after EMIT-REC-CELLS when both are called.
: EMIT-ENV-OPEN ( -- ) true EMIT-FRAME  CUR @ EMIT-ENV-OPEN-XT @ FILLED execute ;

\ Store the vreg into record cell n of the open unit.
: EMIT-REC-STORE ( vreg n -- )
   true EMIT-FRAME  CUR @ EMIT-REC-STORE-XT @ FILLED execute ;

\ The vreg becomes the quotation value of the record starting at record cell n.
: EMIT-REC-QUOT ( n vreg -- )
   true EMIT-FRAME  dup WRITES  CUR @ EMIT-REC-QUOT-XT @ FILLED execute ;

\ The vreg, of either class, becomes cell n of the record the open unit was
\ called with; cell 0 is its code address.
: EMIT-ENV-LOAD ( vreg n -- )
   true EMIT-FRAME  over WRITES  2dup invert CACHE-FILE
   CUR @ EMIT-ENV-LOAD-XT @ FILLED execute ;

\ ---- arithmetic --------------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-OP-XT [ vreg vreg alu -- ]
ARCHES TYPED-BUFFER EMIT-OP-LAST-XT [ vreg vreg alu -- ]
ARCHES TYPED-BUFFER EMIT-OP-LIT-XT [ vreg n alu -- ]
ARCHES TYPED-BUFFER EMIT-ADD-XT [ vreg vreg n -- ]
ARCHES TYPED-BUFFER EMIT-SHIFT-XT [ vreg vreg shifter -- ]
ARCHES TYPED-BUFFER EMIT-SHIFT-LIT-XT [ vreg n shifter -- ]
ARCHES TYPED-BUFFER EMIT-MULX-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-MUL-LIT-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-DIV-LIT-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-MOD-LIT-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-NEG-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-NOT-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-CLZ-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-CTZ-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-MINMAX-XT [ vreg vreg cc -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-FETCH-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-FETCH32-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-STORE-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-STORE32-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-ADD-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-ATOMIC-CAS-XT [ vreg vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-FENCE-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-CMP-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-CMP-LIT-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-FLAG-XT [ vreg vreg vreg cc -- ]
ARCHES TYPED-BUFFER EMIT-FLAG-LIT-XT [ vreg vreg n cc -- ]
ARCHES TYPED-BUFFER EMIT-IMM?-XT [ n -- bool ]
ARCHES TYPED-BUFFER EMIT-FOP-XT [ vreg vreg fop -- ]
ARCHES TYPED-BUFFER EMIT-FFLAG-XT [ vreg vreg vreg fcc -- ]
ARCHES TYPED-BUFFER EMIT-FMA-XT [ vreg vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-S>F-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-F>S-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-WIDEN-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-NARROW-XT [ vreg vreg -- ]

\ Whether EMIT-OP-LIT, EMIT-ADD, EMIT-MUL-LIT, EMIT-CMP-LIT, EMIT-FLAG-LIT and
\ EMIT-OF-LIT take n as their immediate; each of them requires n to answer true.
: EMIT-IMM? ( n -- bool ) CUR @ EMIT-IMM?-XT @ execute ;

: EMIT-OP ( vreg vreg alu -- ) {: d:vreg s:vreg o:alu :}
   d WRITES  d s o CUR @ EMIT-OP-XT @ execute ;
: EMIT-OP-LIT ( vreg n alu -- ) {: d:vreg v:n o:alu :}
   d WRITES  d v o CUR @ EMIT-OP-LIT-XT @ execute ;

\ EMIT-OP where no later word reads s, which may then hold any value.
: EMIT-OP-LAST ( vreg vreg alu -- ) {: d:vreg s:vreg o:alu :}
   d WRITES  d s o CUR @ EMIT-OP-LAST-XT @ execute ;

\ d becomes a plus n; d may be a.
: EMIT-ADD ( vreg vreg n -- ) {: d:vreg a:vreg v:n :}
   d WRITES  d a v CUR @ EMIT-ADD-XT @ execute ;

\ A shift count is masked to six bits, as Habu's `lshift` and `rshift` are (a
\ count of 64 shifts by nothing); SH-RIGHT is logical.
: EMIT-SHIFT ( vreg vreg shifter -- ) {: d:vreg s:vreg o:shifter :}
   d WRITES  d s o CUR @ EMIT-SHIFT-XT @ execute ;
: EMIT-SHIFT-LIT ( vreg n shifter -- ) {: d:vreg v:n o:shifter :}
   d WRITES  d v o CUR @ EMIT-SHIFT-LIT-XT @ execute ;

: EMIT-MULX ( vreg vreg -- )
   over WRITES  CUR @ EMIT-MULX-XT @ execute ;
: EMIT-MUL-LIT ( vreg n -- )
   over WRITES  CUR @ EMIT-MUL-LIT-XT @ execute ;

\ DIVISION. `/` and `mod` by a literal divisor other than 0 and -1 are
\ EMIT-DIV-LIT and EMIT-MOD-LIT. A zero divisor stays a kernel call,
\ so no fold divides by it on the host; -1 stays a call because x86-64 idiv
\ faults on MIN-N -1 (arm64 sdiv answers MIN-N), and one rule holds for every
\ target. A register divisor and `/mod` stay calls too.
\
\ EMIT-DIV-LIT and EMIT-MOD-LIT replace the dividend in d with its quotient by
\ n, truncated toward zero, or the remainder that carries the dividend's sign,
\ as the kernel's `/` and `mod` compute them; n is neither 0 nor -1. Every
\ other vreg keeps its value.
: EMIT-DIV-LIT ( vreg n -- )
   over WRITES  CUR @ EMIT-DIV-LIT-XT @ execute ;
: EMIT-MOD-LIT ( vreg n -- )
   over WRITES  CUR @ EMIT-MOD-LIT-XT @ execute ;

\ k when n is 2^k and k is 0 to 62, else -1.
: POW2-EXP ( n -- n )
   {: n:n :}
   63 0 ?do 1 i lshift n = if i unloop exit then loop
   -1 ;

: EMIT-NEG ( vreg -- ) dup WRITES  CUR @ EMIT-NEG-XT @ execute ;
: EMIT-NOT ( vreg -- ) dup WRITES  CUR @ EMIT-NOT-XT @ execute ;
: EMIT-CLZ ( vreg -- ) dup WRITES  CUR @ EMIT-CLZ-XT @ execute ;
: EMIT-CTZ ( vreg -- ) dup WRITES  CUR @ EMIT-CTZ-XT @ execute ;

\ d keeps its value where d c s holds, signed, else takes s's: CC-GE makes
\ `max`, CC-LE `min`. d may be s; every other vreg keeps its value, and the
\ condition codes may be overwritten.
: EMIT-MINMAX ( vreg vreg cc -- ) {: d:vreg s:vreg c:cc :}
   d WRITES  d s c CUR @ EMIT-MINMAX-XT @ execute ;

\ Each atomic orders memory as the kernel's primitive body does. EMIT-ATOMIC-ADD
\ and EMIT-ATOMIC-CAS write the value the cell held over n or e, which shares no
\ vreg with a or w; EMIT-ATOMIC-FETCH32 zero-extends.
: EMIT-ATOMIC-FETCH ( vreg vreg -- )
   over WRITES  CUR @ EMIT-ATOMIC-FETCH-XT @ execute ;
: EMIT-ATOMIC-FETCH32 ( vreg vreg -- )
   over WRITES  CUR @ EMIT-ATOMIC-FETCH32-XT @ execute ;
: EMIT-ATOMIC-STORE ( vreg vreg -- ) CUR @ EMIT-ATOMIC-STORE-XT @ execute ;
: EMIT-ATOMIC-STORE32 ( vreg vreg -- ) CUR @ EMIT-ATOMIC-STORE32-XT @ execute ;
: EMIT-ATOMIC-ADD ( vreg vreg -- )
   over WRITES  CUR @ EMIT-ATOMIC-ADD-XT @ execute ;
: EMIT-ATOMIC-CAS ( vreg vreg vreg -- ) {: e:vreg w:vreg a:vreg :}
   e WRITES  e w a CUR @ EMIT-ATOMIC-CAS-XT @ execute ;
: EMIT-FENCE ( -- ) CUR @ EMIT-FENCE-XT @ execute ;

\ EMIT-CMP and EMIT-CMP-LIT compare a with b (or with n) and set the condition
\ codes, writing no vreg; EMIT-IF-CC,, EMIT-WHILE-CC, and EMIT-UNTIL-CC, branch
\ on the codes. Between a compare and the word that reads its codes the front
\ end emits only EMIT-ADD and moves: EMIT-PUSH, EMIT-PUSH-LIT, EMIT-SPILL,
\ EMIT-SPILL-LIT, EMIT-FILL, EMIT-POP, EMIT-LIT, EMIT-ADDR-DATA, EMIT-ADDR-CODE,
\ EMIT-ADDR-QUOT, EMIT-DSP+, EMIT-MOV, EMIT-EXCHANGE, EMIT-SLOT-LOAD and
\ EMIT-ENV-LOAD. Every emitter keeps those condition-preserving.
\
\ EMIT-FLAG and EMIT-FLAG-LIT make d -1 when a c b (or a c n) holds, else 0: a
\ Habu flag. d may be a or b; every other vreg keeps its value. Both may
\ overwrite the condition codes, and neither reads them.
: EMIT-CMP ( vreg vreg -- ) CUR @ EMIT-CMP-XT @ execute ;
: EMIT-CMP-LIT ( vreg n -- ) CUR @ EMIT-CMP-LIT-XT @ execute ;
: EMIT-FLAG ( vreg vreg vreg cc -- ) {: d:vreg a:vreg b:vreg c:cc :}
   d WRITES  d a b c CUR @ EMIT-FLAG-XT @ execute ;
: EMIT-FLAG-LIT ( vreg vreg n cc -- ) {: d:vreg a:vreg v:n c:cc :}
   d WRITES  d a v c CUR @ EMIT-FLAG-LIT-XT @ execute ;

\ EMIT-FOP replaces the double in d with d o s, or with o d when o is unary (s
\ is then d), by the target's bare instruction: a NaN it makes or passes has
\ the target's sign and payload (docs/xcomp.md "The NaN an operation makes").
\ EMIT-FFLAG makes the integer vreg d the flag of a c b, false when either is a
\ NaN. d may be a or b where they share a class; every other vreg keeps its
\ value, and both may overwrite the condition codes.
: EMIT-FOP ( vreg vreg fop -- ) {: d:vreg s:vreg o:fop :}
   d WRITES  d s o CUR @ EMIT-FOP-XT @ execute ;
: EMIT-FFLAG ( vreg vreg vreg fcc -- ) {: d:vreg a:vreg b:vreg c:fcc :}
   d WRITES  d a b c CUR @ EMIT-FFLAG-XT @ execute ;

\ d becomes d*a + z rounded once, by the target's bare instruction, and no other
\ vreg changes; a and z may be d or each other. EMIT-FMA?: the emitter has one.
: EMIT-FMA ( vreg vreg vreg -- ) {: d:vreg a:vreg z:vreg :}
   d WRITES  d a z CUR @ EMIT-FMA-XT @ FILLED execute ;
: EMIT-FMA? ( -- bool ) CUR @ EMIT-FMA-XT @ CALLABLE>N 0<> ;

\ d, of the other class (THE CLASSES), becomes s rounded to nearest even (S>F)
\ or as docs/xcomp.md "Numeric admission" says (F>S); no other vreg changes.
: EMIT-S>F ( vreg vreg -- ) {: d:vreg s:vreg :}
   d WRITES  d s CUR @ EMIT-S>F-XT @ execute ;
: EMIT-F>S ( vreg vreg -- ) {: d:vreg s:vreg :}
   d WRITES  d s CUR @ EMIT-F>S-XT @ execute ;

\ F32's widen and narrow: d, of the other class, becomes the double of the f32
\ in s's low 32 bits (WIDEN), or s rounded to nearest even to an f32's bits with
\ the upper 32 zero (NARROW), by the target's bare instruction; no other vreg
\ changes.
: EMIT-WIDEN ( vreg vreg -- ) {: d:vreg s:vreg :}
   d WRITES  d s CUR @ EMIT-WIDEN-XT @ execute ;
: EMIT-NARROW ( vreg vreg -- ) {: d:vreg s:vreg :}
   d WRITES  d s CUR @ EMIT-NARROW-XT @ execute ;

\ ---- memory ------------------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-DISP?-XT [ n width -- bool ]
ARCHES TYPED-BUFFER EMIT-LOAD-XT [ vreg vreg n width -- ]
ARCHES TYPED-BUFFER EMIT-STORE-XT [ vreg vreg n width -- ]
ARCHES TYPED-BUFFER EMIT-STORE-LAST-XT [ vreg vreg n width -- ]

\ Whether EMIT-LOAD and EMIT-STORE of w bytes encode the offset n, which each of
\ them requires; every target encodes 0.
: EMIT-DISP? ( n width -- bool ) CUR @ EMIT-DISP?-XT @ execute ;

\ The part of an offset EMIT-DISP? rejects that a w-byte access encodes once its
\ base takes the rest in one EMIT-ADD instruction, else 0; unset where a target splits none.
ARCHES TYPED-BUFFER EMIT-DISP-SPLIT-XT [ n width -- n ]

\ The displacement a w-byte access at offset n encodes.
: EMIT-DISP-PART ( n width -- n ) {: off:n w:width :}
   off w EMIT-DISP? if off exit then
   CUR @ EMIT-DISP-SPLIT-XT @ CALLABLE>N 0= if 0 exit then
   off w CUR @ EMIT-DISP-SPLIT-XT @ execute ;

\ EMIT-LOAD sets d to the w bytes at a plus n, zero-extended. EMIT-STORE puts s's
\ low w bytes there and sets no vreg. Neither checks the address, nor do kernel
\ primitives.
: EMIT-LOAD ( vreg vreg n width -- ) {: d:vreg a:vreg off:n w:width :}
   d WRITES  d a off w CUR @ EMIT-LOAD-XT @ execute ;
: EMIT-STORE ( vreg vreg n width -- ) CUR @ EMIT-STORE-XT @ execute ;

\ EMIT-STORE where no later word reads a, which may then hold any value.
: EMIT-STORE-LAST ( vreg vreg n width -- ) CUR @ EMIT-STORE-LAST-XT @ execute ;

\ EMIT-STORE, or EMIT-STORE-LAST when last, of the literal 0 from the target's
\ zero register. EMIT-STORE-ZERO?: the target has one.
ARCHES TYPED-BUFFER EMIT-STORE-ZERO-XT [ vreg n width bool -- ]
: EMIT-STORE-ZERO ( vreg n width bool -- )
   CUR @ EMIT-STORE-ZERO-XT @ FILLED execute ;
: EMIT-STORE-ZERO? ( -- bool ) CUR @ EMIT-STORE-ZERO-XT @ CALLABLE>N 0<> ;

\ ---- calls -------------------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-CALL-XT [ n n -- ]
ARCHES TYPED-BUFFER EMIT-TAIL-XT [ n n -- ]
ARCHES TYPED-BUFFER EMIT-CALL-UNIT-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-TAIL-UNIT-XT [ n -- ]
ARCHES TYPED-BUFFER EMIT-EXECUTE-XT [ vreg -- ]

\ A call or tail branch to address to, for the token at body offset loc.
: EMIT-CALL ( n n -- ) true EMIT-FRAME  CACHE-CLEAR  CUR @ EMIT-CALL-XT @ execute ;
: EMIT-TAIL ( n n -- ) CACHE-CLEAR  CUR @ EMIT-TAIL-XT @ execute ;

\ `execute` of the xt in x, run in this body's frame as the kernel's primitive
\ runs it; x is written, and every other vreg is as after a call.
: EMIT-EXECUTE ( vreg -- )
   true EMIT-FRAME  dup WRITES  CACHE-CLEAR
   CUR @ EMIT-EXECUTE-XT @ FILLED execute ;

\ A call or tail branch to unit n of this emission, which may begin later.
: EMIT-CALL-UNIT ( n -- )
   true EMIT-FRAME  CACHE-CLEAR  CUR @ EMIT-CALL-UNIT-XT @ execute ;
: EMIT-TAIL-UNIT ( n -- ) CACHE-CLEAR  CUR @ EMIT-TAIL-UNIT-XT @ execute ;

\ ---- control -----------------------------------------------------------------
\ CONTROL. The front end rejects a structure out of order before calling one,
\ so these words trust the nesting. Branches, targets and open loop levels stay
\ behind the seam: an emitter that branches by label installs
\ src/habu/t0-label.f. The words a source keyword names end in a comma, since
\ a keyword cannot be a definition name.
ARCHES TYPED-BUFFER EMIT-IF,-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-ELSE,-XT [ bool -- ]
ARCHES TYPED-BUFFER EMIT-THEN,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-BEGIN,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-WHILE,-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-REPEAT,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-UNTIL,-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-IF-CC,-XT [ cc -- ]
ARCHES TYPED-BUFFER EMIT-WHILE-CC,-XT [ cc -- ]
ARCHES TYPED-BUFFER EMIT-UNTIL-CC,-XT [ cc -- ]
ARCHES TYPED-BUFFER EMIT-AGAIN,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-CASE,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-OF,-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-OF-LIT-XT [ vreg n -- ]
ARCHES TYPED-BUFFER EMIT-ENDOF,-XT [ bool -- ]
ARCHES TYPED-BUFFER EMIT-ENDCASE,-XT [ -- ]

\ `if`: past the arm when the vreg is zero.
: EMIT-IF, ( vreg -- ) CUR @ EMIT-IF,-XT @ execute ;

\ `if` on condition c of the last compare: past the arm when c fails.
: EMIT-IF-CC, ( cc -- ) CUR @ EMIT-IF-CC,-XT @ execute ;

\ `else`: past the second arm, then the open `if` lands here; the jump only
\ when the flag says the first arm's end is live.
: EMIT-ELSE, ( bool -- ) CUR @ EMIT-ELSE,-XT @ execute ;

\ `then`: the innermost open forward branch lands here.
: EMIT-THEN, ( -- ) CUR @ EMIT-THEN,-XT @ execute ;

: EMIT-BEGIN, ( -- ) CUR @ EMIT-BEGIN,-XT @ execute ;

\ `while`: out of the loop when the vreg is zero; the exit stays open beneath
\ the head, as Forth orders orig and dest, so `begin ... while ... while ...
\ repeat then` resolves.
: EMIT-WHILE, ( vreg -- ) CUR @ EMIT-WHILE,-XT @ execute ;

\ `while` on condition c of the last compare: out of the loop when c fails.
: EMIT-WHILE-CC, ( cc -- ) CUR @ EMIT-WHILE-CC,-XT @ execute ;

\ `repeat`: back to the head, then the innermost `while` exit lands here.
: EMIT-REPEAT, ( -- ) CUR @ EMIT-REPEAT,-XT @ execute ;

\ `until`: back to the head when the vreg is zero.
: EMIT-UNTIL, ( vreg -- ) CUR @ EMIT-UNTIL,-XT @ execute ;

\ `until` on condition c of the last compare: back to the head when c fails.
: EMIT-UNTIL-CC, ( cc -- ) CUR @ EMIT-UNTIL-CC,-XT @ execute ;

: EMIT-AGAIN, ( -- ) CUR @ EMIT-AGAIN,-XT @ execute ;

: EMIT-CASE, ( -- ) CUR @ EMIT-CASE,-XT @ execute ;
\ Past the arm when the selector differs from the vreg, or from n, which must
\ answer EMIT-IMM? true.
: EMIT-OF, ( vreg vreg -- ) CUR @ EMIT-OF,-XT @ execute ;
: EMIT-OF-LIT ( vreg n -- ) CUR @ EMIT-OF-LIT-XT @ execute ;
\ To the end when the flag says the arm's end is live; the open `of` lands here.
: EMIT-ENDOF, ( bool -- ) CUR @ EMIT-ENDOF,-XT @ execute ;
\ Every `endof` exit lands here.
: EMIT-ENDCASE, ( -- ) CUR @ EMIT-ENDCASE,-XT @ execute ;

\ ---- the return stack --------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-TOR-XT [ ^vreg n -- ]
ARCHES TYPED-BUFFER EMIT-RFROM-XT [ ^vreg n -- ]
ARCHES TYPED-BUFFER EMIT-RFETCH-XT [ ^vreg n n -- ]

: VREG-AT ( ^vreg n -- vreg ) cells + @ ;

: WRITES-N ( ^vreg n -- ) {: p:^ n:n :}
   n 0 ?do p i VREG-AT WRITES loop ;

\ The n vregs at p, at most EMIT-VREGS, are n adjacent slots, the first the deepest;
\ EMIT-RFETCH copies the n whose nearest the top is k slots under it.
: EMIT-TOR ( ^vreg n -- ) CUR @ EMIT-TOR-XT @ execute ;
: EMIT-RFROM ( ^vreg n -- )
   2dup WRITES-N  CUR @ EMIT-RFROM-XT @ execute ;
: EMIT-RFETCH ( ^vreg n n -- ) {: p:^ n:n k:n :}
   p n WRITES-N  p n k CUR @ EMIT-RFETCH-XT @ execute ;

\ ---- loops -------------------------------------------------------------------
ARCHES TYPED-BUFFER EMIT-LOOP-PUSH-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-POP-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-I-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-J-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-OPEN-XT [ vreg vreg bool -- ]
ARCHES TYPED-BUFFER EMIT-LEAVE,-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-NEXT-XT [ vreg -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-STEP-XT [ vreg vreg -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-CLOSE-XT [ -- ]
ARCHES TYPED-BUFFER EMIT-LOOP-LIMIT-XT [ vreg -- ]

\ The DO/LOOP frames live on the DATA loop stack, where `j`, catch and tier 0 find
\ them through LOOPSP-CELL; each target's T0 states a frame's layout.

\ Whether the target fills EMIT-LOOP-LIMIT: only where its closers read the
\ limit from its vreg and that saves more than one instruction a turn.
: EMIT-LOOP-LIMIT? ( -- bool ) CUR @ EMIT-LOOP-LIMIT-XT @ CALLABLE>N 0<> ;

\ The innermost frame's limit into the vreg.
: EMIT-LOOP-LIMIT ( vreg -- ) {: v:vreg :}
   v WRITES  v CUR @ EMIT-LOOP-LIMIT-XT @ FILLED execute
   v LIMIT-KEY CACHE-FILE ;

\ Push a loop's frame, starting at s with limit l; pop the innermost frame.
: EMIT-LOOP-PUSH ( vreg vreg -- ) {: s:vreg l:vreg :}
   LIMIT-KEY KEY-VREG dup 0< if drop else >VREG CACHE-DROP then
   s l CUR @ EMIT-LOOP-PUSH-XT @ execute
   EMIT-LOOP-LIMIT? 0= if exit then
   1 l VREG>N lshift CACHED @ and 0= if l LIMIT-KEY CACHE-FILE then ;
: EMIT-LOOP-POP ( -- )
   LIMIT-KEY KEY-VREG dup 0< if drop else >VREG CACHE-DROP then
   CUR @ EMIT-LOOP-POP-XT @ execute ;

\ The index of the innermost frame and of the one outside it into the vreg.
: EMIT-LOOP-I ( vreg -- )
   dup WRITES  CUR @ EMIT-LOOP-I-XT @ execute ;
: EMIT-LOOP-J ( vreg -- )
   dup WRITES  CUR @ EMIT-LOOP-J-XT @ execute ;

\ Open a level whose head is here. With entry true it is `?do`'s: past the
\ level unless start s < limit l.
: EMIT-LOOP-OPEN ( vreg vreg bool -- ) CUR @ EMIT-LOOP-OPEN-XT @ execute ;

\ `leave`: past the innermost level.
: EMIT-LEAVE, ( -- ) CUR @ EMIT-LEAVE,-XT @ execute ;

\ `loop`: step the index by one and branch back to the head while it is below
\ the limit. t is a free vreg it may clobber.
: EMIT-LOOP-NEXT ( vreg -- )
   dup WRITES  CUR @ EMIT-LOOP-NEXT-XT @ execute ;

\ `+loop`: step the index by s and branch back to the head unless it crossed
\ the boundary. s and t are clobbered; t is a free vreg.
: EMIT-LOOP-STEP ( vreg vreg -- )
   2dup WRITES WRITES  CUR @ EMIT-LOOP-STEP-XT @ execute ;

\ Land the innermost level's `leave` exits and entry here, close it and pop
\ its frame.
: EMIT-LOOP-CLOSE ( -- )
   CACHE-CLEAR  CUR @ EMIT-LOOP-CLOSE-XT @ execute ;

\ ---- the registry ------------------------------------------------------------
\ THE SEAM. Every cell has one slot per architecture: EMIT-PROVIDE fills one, EMIT-SELECT picks it
\ (E-T0-TARGET for none). An unset optional operation throws E-T0-UNFILLED (FILLED); every target fills the others.
: EMIT-PROVIDE ( CTARGET:arch [ n -- ] -- )
   swap ARCH>INDEX {: k:n :}
   k swap execute
   true k INSTALLED ! ;

: EMIT-PROVIDED? ( CTARGET:arch -- bool ) ARCH>INDEX INSTALLED @ ;

: EMIT-SELECT ( CTARGET:contract -- )
   {: c:CTARGET:contract :}
   c CTARGET:ARCH@ {: a:CTARGET:arch :}
   a ARCH>INDEX {: k:n :}
   k INSTALLED @ 0= if E-T0-TARGET throw then
   k CUR !
   a CUR-ARCH !
   c CTARGET:ABI@ CUR-ABI ! ;

\ ---- sealing -----------------------------------------------------------------
\ A placed seal patches addresses as EMIT-PLACE's address plus the unit's
\ offset, since publishing only copies bytes; an unplaced one keeps the bytes.
\
\ THE CALLBACK STUB. While NCBSTUB is armed, the emission's first seal has the
\ emitter append the stub after the last unit and files it as the last
\ function, and later seals reuse it, so an unplaced seal's copy holds it.

: EMIT-PLACE ( n -- )
   {: at:n :}
   PHASE @ MATCH emission
      shut OF E-COMP-STATE throw ENDOF
      open OF ENDOF
      placed OF ENDOF
   ;MATCH
   at PLACED-AT !  construct emission placed PHASE ! ;

\ The callback stub's offset, or -1 while NCBSTUB is not armed (THE CALLBACK STUB).
: EMIT-CB-STUB ( -- n )
   NCBSTUB:ARMED? 0= if -1 exit then
   STUB-AT @ 0 >= if STUB-AT @ exit then
   SLOT? if E-T0-SLOT throw then
   CUR @ EMIT-CB-STUB-XT @ FILLED execute {: stub:n :}
   stub STUB-AT !
   stub ;

: NEMIT-OPEN ( -- ) EMIT-BYTES CUR-ARCH @ NEMIT:OPEN ;

: NEMIT-SITES ( n -- ) {: stub:n :}
   N-UNITS @ 0 ?do i UNIT-AT @ NEMIT:FUNCTION+ loop
   stub 0 >= if stub NEMIT:FUNCTION+ then
   SLOT? if SLOT-AT @ NEMIT:PATCH-SLOT! then
   N-CALLS @ 0 ?do
      i CALL-AT @  i CALL-KIND-AT @  i CALL-TO @  0  i CALL-LOC @  NEMIT:CALL-SITE+
   loop
   N-ADDRS @ 0 ?do i EMIT-ADDR-SITE NEMIT:ADDR-SITE+ loop
   SHAPE-N @ SHAPE-M @ NEMIT:SHAPE!
   NEMIT:SEAL ;

\ The stub goes in before EMIT-BYTES answers the emission it ends.
: SEAL-PLACED ( n -- )
   {: at:n :}
   EMIT-CB-STUB {: stub:n :}
   NEMIT-OPEN
   at EMIT-PATCH
   at NEMIT:PLACE
   stub 0 >= if at stub + NCBSTUB:ENTRY! then
   stub NEMIT-SITES ;

: SEAL-OPEN ( -- )
   EMIT-CB-STUB {: stub:n :}
   NEMIT-OPEN
   stub NEMIT-SITES ;

\ Shuts and clears PLACED-AT before anything can throw, so no image carries
\ this process's code address.
: EMIT-SEAL ( -- )
   PHASE @ {: phase:emission :}
   PLACED-AT @ {: at:n :}
   construct emission shut PHASE !  0 PLACED-AT !
   phase MATCH emission
      shut OF E-COMP-STATE throw ENDOF
      open OF SEAL-OPEN ENDOF
      placed OF at SEAL-PLACED ENDOF
   ;MATCH ;

: EMIT-SEAL-UNPLACED ( -- )
   PHASE @ MATCH emission
      shut OF E-COMP-STATE throw ENDOF
      open OF SEAL-OPEN ENDOF
      placed OF E-COMP-STATE throw ENDOF
   ;MATCH ;

;package
