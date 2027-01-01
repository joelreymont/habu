\ kernel-object.f - the tree's arm64 start-up and kernel, laid as the kernel
\ object a build's link adopts (src/habu/kernel-format.f).
\ kernel-engine.f and kernel-program.f lay an engine's and a program's.

require src/core/exit-status.f
require src/habu/kernel-format.f
require src/lib/le.f
require src/lib/string.f
require src/core/bytes.f
require src/core/sha256.f
require src/habu/layout.f
require src/habu/boot-cells.f
require src/habu/wl.f
require src/habu/prims.f
require src/habu/primitive-registry.f
require src/arch/arm64/icode.f
require src/arch/arm64/boot.f
require src/os/macos/macho.f
require src/os/linux/elf.f
require src/os/fixed-layout.f
require src/habu/crash.f
require src/habu/habu1.f
require src/habu/habu2.f
using CRASH
using ENGINE-EMIT

package KERNEL-OBJECT
private

EXPORT BOOT:DATA-BOUNDS
EXPORT ENGINE-PRIMS:PRIMS-RELEASE

8 TYPED-BUFFER TAIL n                \ the labels START, and ENGINE-START, take, in their order
variable K0                          \ the kernel's first word position

: TAIL@ ( n -- label ) TAIL A64ICODE:LABEL@ ;

: TEXT-VA ( -- n ) IMAGE-VA CODE-OFF + ;


\ The call of the entry the build stored, which the start-up branches to:
\ (ENTRY), a record of its own at the kernel's start, as x86-64's, holds the
\ return address of the entry's word.
: ENTRY, ( label bool -- )
   {: entry:label engine:bool :}
   A64ICODE:LBL {: end:label :}
   s" (ENTRY)" entry LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   entry A64ICODE:LBL,
   engine if ENGINE-MAIN:XT-CELL else APP-ENTRY:XT-CELL then A64BOOT:CALL-EXIT,
   end A64ICODE:LBL, ;

\ The start-up at code offset 0, then the kernel. The tail's labels stay unbound
\ for the link to bind.
: EMIT ( bool -- )
   {: engine:bool :}
   ENGINE-EMIT:OPEN
   engine if ENGINE-EMIT:LINK-SCOPE-ENTRIES then
   engine if 8 else 4 then 0 ?do A64ICODE:LBL i TAIL A64ICODE:LABEL! loop
   A64ICODE:LBL {: entry:label :}
   engine if
      TEXT-VA  0 TAIL@ 1 TAIL@ 2 TAIL@ 3 TAIL@ 4 TAIL@ 5 TAIL@ 6 TAIL@ 7 TAIL@  entry
      A64BOOT:ENGINE-START,
   else
      TEXT-VA  0 TAIL@ 1 TAIL@ 2 TAIL@ 3 TAIL@  entry A64BOOT:START,
   then
   A64ICODE:ASM-CP @ K0 !
   entry engine ENTRY,
   ENGINE-EMIT:KERNEL
   A64ICODE:?DATA-LAID ;


: CODE+ ( -- ) A64ICODE:ASM-LEN dup U64+  A64ICODE:CODE swap >str SPAN+ ;

: LABELS+ ( -- )
   A64ICODE:NLBL @ dup U64+
   0 ?do i A64ICODE:LBLP @ U64+ loop ;

: REFS+ ( -- )
   A64ICODE:REFS dup U64+
   0 ?do
      i A64ICODE:REF-SITE U64+  i A64ICODE:REF-LABEL LABEL>N U64+  i A64ICODE:REF-KIND U64+
   loop ;

: DATA-SPANS+ ( -- )
   A64ICODE:DATA-SPANS dup U64+
   0 ?do i A64ICODE:DATA-SPAN-FIRST U64+  i A64ICODE:DATA-SPAN-END U64+ loop ;

: FIXUPS+ ( -- )
   SECTION
   A64ICODE:NLBL @ 0 ?do
      i A64ICODE:FXH @
      begin dup 0 >= while
         dup cells A64ICODE:FXS + @ U64+  i U64+  dup cells A64ICODE:FXK + @ U64+  ENTRY
         cells A64ICODE:FXN + @
      repeat drop
   loop
   ;SECTION ;

\ Rejects a pending chain on a label no emitter placed, which links as a branch
\ or address to its own site.
: ?PLACED ( bool -- )
   if 8 else 4 then {: tails:n :}
   A64ICODE:NLBL @ 0 ?do
      i A64ICODE:FXH @ 0 >= if
         false  tails 0 ?do  j i TAIL@ LABEL>N = or  loop
         0= if
            SB-RESET
            s" kernel-object: a reference to a label nothing places label=" SB-APPEND
            i A64ICODE:IDEC$ SB-APPEND
            s"  site=" SB-APPEND
            i A64ICODE:FXH @ cells A64ICODE:FXS + @ A64ICODE:IDEC$ SB-APPEND
            SB$ EXIT-STATUS:ENCODE die
         then
      then
   loop ;

: PRIMS+ ( -- )
   ENGINE-PRIMS:COUNT dup U64+
   0 ?do
      i ENGINE-PRIMS:FIRST-LABEL LABEL>N U64+
      i ENGINE-PRIMS:LAST-LABEL LABEL>N U64+
      i ENGINE-PRIMS:HELPER-WID U64+
      i ENGINE-PRIMS:NAME$ NAME+
   loop ;

\ A stripped program's kernel reads no chain.
: SCOPES+ ( bool -- )
   if
      7 U64+  9 2 ?do i ENGINE-EMIT:SCOPE-ENTRY-SITE LABEL>N U64+ loop
   else
      0 U64+
   then ;


: LSYM+ ( str label -- ) LABEL>N SYM+ ;

: COMMON-SYMBOLS ( -- )
   s" K0" K0 @ SYM+
   s" IMAGE" 0 TAIL@ LSYM+
   s" IMAGE-END" 1 TAIL@ LSYM+
   s" LIST" 2 TAIL@ LSYM+
   s" LIST-END" 3 TAIL@ LSYM+
   s" UNCAUGHT" LUNCAUGHT A64ICODE:LABEL@ LSYM+
   s" SIGH" LSIGH A64ICODE:LABEL@ LSYM+
   \ The bands test/kernel-homes.f lets write x21 to x24.
   s" CRASHH" LCRASHH A64ICODE:LABEL@ LSYM+
   s" HANDLERS-END" LHANDLERS-END A64ICODE:LABEL@ LSYM+
   s" SWITCH" LSWITCH A64ICODE:LABEL@ LSYM+
   s" SWITCHED" LSWITCHED A64ICODE:LABEL@ LSYM+
   s" NCOUNT" LNCOUNT A64ICODE:LABEL@ LSYM+
   s" DICT" LDICT A64ICODE:LABEL@ LSYM+
   s" TEXT-VA" TEXT-VA SYM+
   s" DATA-VA" DATA-VA SYM+
   HB-TARGET-LINUX? if s" CARRIER-VA" FIXED-LAYOUT:CARRIER-VA SYM+ then
   DATA-BOUNDS {: start:n ceiling:n :}
   s" DATA-START" start SYM+
   s" DATA-SIZE" DATA-SIZE SYM+
   s" DP-CEILING-OFF" ceiling SYM+
   s" DP-CELL" DP-CELL SYM+
   s" DP-FLOOR-CELL" BOOT:DP-FLOOR-CELL SYM+
   s" DP-CEILING-CELL" BOOT:DP-CEILING-CELL SYM+
   s" AREA-CELL" USER-BAND:AREA-CELL SYM+
   s" HEAP-START-CELL" BOOT:HEAP-START-CELL SYM+
   s" FD-PTR-CELL" SIGNAL-ABI:FD-PTR-CELL SYM+
   s" FD-CELL" SIGNAL-ABI:FD-CELL SYM+
   s" RBASE-CELL" RBASE-CELL SYM+
   s" UNCGH-CELL" UNCGH-CELL SYM+
   s" STUB-CELL" SIGNAL-ABI:STUB-CELL SYM+
   s" CODE-END-CELL" CODE-END-CELL SYM+ ;

: ENGINE-SYMBOLS ( -- )
   s" RECS" 4 TAIL@ LSYM+
   s" RECS-END" 5 TAIL@ LSYM+
   s" RLIST" 6 TAIL@ LSYM+
   s" RLIST-END" 7 TAIL@ LSYM+
   s" FLOORREC" LFLOORREC A64ICODE:LABEL@ LSYM+
   s" FLOORREC-CELL" FLOORREC-CELL SYM+
   s" SEAL-NDICT-CELL" SEAL-NDICT-CELL SYM+
   s" WIDN-CELL" WIDN-CELL SYM+
   s" TYPES-WL-CELL" BOOT:TYPES-WL-CELL SYM+ ;

: SYMBOLS+ ( bool -- )
   {: engine:bool :}
   SECTION
   s" ENGINE" engine if 1 else 0 then SYM+
   COMMON-SYMBOLS
   engine if ENGINE-SYMBOLS then
   s" ENTRY-CELL" engine if ENGINE-MAIN:XT-CELL else APP-ENTRY:XT-CELL then SYM+
   ;SECTION ;


: PRESET+ ( n n -- )
   {: v:n off:n :}
   off U64+  v U64+  ENTRY ;

\ A bound label's byte offset in the code; labels hold word positions.
: CODE-OFFSET ( label -- n ) LABEL>N A64ICODE:LBLP @ 4 * ;

: PRESETS+ ( bool -- )
   {: engine:bool :}
   SECTION
   0 BOOT:GLOBAL-WL-CELL PRESET+
   0 BOOT:IMAGE-BASE-CELL PRESET+
   WL:NAMESPACE BOOT:NAMESPACE-WL-CELL PRESET+
   engine if
      0 CUR-CELL PRESET+
      0 HIDXP-CELL PRESET+
      0 HIDX:CLAIMS PRESET+
      0 LASTC-CELL PRESET+
      0 PKG-REC-CELL PRESET+
      0 ENCLOSING:REC PRESET+
      0 POLICY-NDICT-CELL PRESET+
      LDICT A64ICODE:LABEL@ CODE-OFFSET PRIM-TABLE-CELL PRESET+
   then
   ;SECTION ;


: SECTIONS+ ( bool -- )
   {: engine:bool :}
   engine EMIT  engine ?PLACED
   CODE+ LABELS+ REFS+ DATA-SPANS+ FIXUPS+ PRIMS+
   engine SCOPES+  engine SYMBOLS+  engine PRESETS+
   MACHO:IMPORTS ['] MACHO:IMPORT$ IMPORTS+  ELF:IMPORTS ['] ELF:IMPORT$ IMPORTS+
   0 U64+ ;                      \ no PE imports

: LAY-SECTIONS ( bool -- ) 0 OUT-U !  SECTIONS+  LAY-OUT ;

: WRITE-OUT ( bool [ str -- ] -- )
   {: engine:bool sink :}
   0 OUT-U !
   s" HBKERNEL" SPAN+  4 0 ?do 0 U64+ loop
   engine SECTIONS+
   CHECK-ENTRIES+
   SUM
   0 OUT OUT-U @ >str sink execute ;

: RELEASE ( -- ) OUT-RELEASE PRIMS-RELEASE A64ICODE:ASM-RELEASE ;

\ Assembles the kernel, an engine's when true, and lays its object in the
\ file being loaded.
: LAY ( bool -- ) ['] LAY-SECTIONS ['] RELEASE finally ;

public

\ The object's bytes go once to the sink, valid only during the call.
: WRITE ( bool [ str -- ] -- ) ['] WRITE-OUT ['] RELEASE finally ;

;package
;using
;using
