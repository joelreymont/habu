\ kernel-object.f - the tree's x86-64 start-up and kernel, laid as the kernel
\ object a build's link adopts (src/habu/kernel-format.f). Positions are bytes;
\ relocation kinds are X64CODE's rel8, rel32 and abs64 fields.
\ kernel-engine.f and kernel-program.f lay an engine's and a program's.
require src/habu/kernel-format.f
require src/habu/primitive-registry.f
require src/habu/kernel-x64.f
require src/arch/x86-64/kernel.f
require src/arch/x86-64/boot.f
require src/os/linux/elf.f
require src/lib/vector.f
require src/arch/x86-64/icode.f
require src/habu/boot-x64.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/rows.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/rows.f
   require src/os/windows-x86-64/boot.f
   require src/os/windows/pe.f
[then]

package KERNEL-OBJECT
private

EXPORT BOOT:DATA-BOUNDS
EXPORT ENGINE-PRIMS:PRIMS-RELEASE

8 TYPED-BUFFER TAIL n
variable K0
variable GO-L
variable STUB-L
variable COUNT-L
variable DICT-L
DYNAMIC-BUFFER NAME-OFF n

: LABEL@ ( ^n -- label ) @ >LABEL ;
: LABEL! ( label ^n -- ) swap LABEL>N swap ! ;
: TAIL@ ( n -- label ) TAIL LABEL@ ;
: TEXT-VA ( -- n ) FIXED-LAYOUT:IMAGE-VA FIXED-LAYOUT:CODE-OFF + ;
: PAD8 ( -- )
   begin X64CODE:ASM-LEN 7 and 0<> while s\" \z" X64CODE:BYTES, repeat ;

\ Labelled, so that no kernel code's node runs on into the names.
: NAMES, ( -- )
   X64CODE:LBL X64CODE:LBL,
   ENGINE-PRIMS:DISTINCT
   ENGINE-PRIMS:COUNT NAME-OFF-RESERVE
   ENGINE-PRIMS:COUNT 0 ?do
      X64CODE:ASM-LEN i NAME-OFF !
      i ENGINE-PRIMS:NAME$ X64CODE:BYTES,
   loop
   PAD8 ;

\ The common linker reads offsets, flags, name offset, facts and wordlist.
: PRIMITIVE, ( n -- )
   {: k:n :}
   k ENGINE-PRIMS:FIRST-LABEL X64CODE:LABEL-AT X64CODE:U64,
   k ENGINE-PRIMS:LAST-LABEL X64CODE:LABEL-AT X64CODE:U64,
   k ENGINE-PRIMS:DNAME DNAME-EXT or X64CODE:U64,
   k NAME-OFF @ X64CODE:U64,
   0 X64CODE:U64,
   k ENGINE-PRIMS:HELPER-WID X64CODE:U64, ;

: DICTIONARY, ( -- )
   NAMES,
   COUNT-L LABEL@ X64CODE:LBL,
   ENGINE-PRIMS:COUNT X64CODE:U64,
   DICT-L LABEL@ X64CODE:LBL,
   ENGINE-PRIMS:COUNT 0 ?do i PRIMITIVE, loop ;

: EMIT ( bool -- )
   {: engine:bool :}
   X64CODE:SINK-OPEN ENGINE-PRIMS:RESET
   8 0 ?do X64CODE:LBL i TAIL LABEL! loop
   X64CODE:LBL COUNT-L LABEL! X64CODE:LBL DICT-L LABEL!
   engine 0 TAIL@ 1 TAIL@ 4 TAIL@ 5 TAIL@
   X64BOOT:LINK-START, STUB-L LABEL! GO-L LABEL!
   {: crash:label rest:label trap:label :}
   X64CODE:LBL K0 LABEL!  K0 LABEL@ X64CODE:LBL,
   X64KERNEL:KERNEL,
   X64KERNEL:SCOPE-OBJECT,
   engine if X64KERNEL:PRIMS-COMPLETE then
   \ The start path the boot jumps to: an engine's runtime start (GO), then
   \ ENTRY,'s record, which a program keeps as long as the engine's. Neither
   \ opens a frame record; ENTRY, starts the chain at 0.
   X64CODE:LBL X64CODE:LBL {: entry:label started:label :}
   engine if
      s" (GO)" GO-L LABEL@ LABEL>N entry LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   then
   s" (ENTRY)" entry LABEL>N started LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   GO-L LABEL@ X64CODE:LBL,
   engine if X64KERNEL:START-RUNTIME, X64KERNEL:HIDX-BUILD, then
   entry X64CODE:LBL,
   started X64BOOT:ENTRY,
   crash rest STUB-L LABEL@ trap engine X64BOOT:HANDLERS,
   X64CODE:?DATA-LAID
   X64CODE:PLACE-BRANCHES
   DICTIONARY, ;

: CODE+ ( -- )
   X64CODE:ASM-LEN U64+ X64CODE:ASM-SINK VEC:BYTES SPAN+ ;

: LABELS+ ( -- )
   X64CODE:LABEL-COUNT dup U64+
   0 ?do i X64CODE:LABEL-POS U64+ loop ;

: REFS+ ( -- )
   X64CODE:SITES dup U64+
   0 ?do
      i X64CODE:REF-SITE U64+
      i X64CODE:REF-LABEL U64+
      i X64CODE:REF-KIND U64+
   loop ;

: ENDS+ ( -- )
   X64CODE:ENDS dup U64+
   0 ?do i X64CODE:END-FROM U64+  i X64CODE:END-AT U64+ loop ;

: PRIMS+ ( -- )
   ENGINE-PRIMS:COUNT dup U64+
   0 ?do
      i ENGINE-PRIMS:FIRST-LABEL X64CODE:LABEL-INDEX U64+
      i ENGINE-PRIMS:LAST-LABEL X64CODE:LABEL-INDEX U64+
      i ENGINE-PRIMS:HELPER-WID U64+
      i ENGINE-PRIMS:NAME$ NAME+
   loop ;

: SCOPES+ ( -- )
   7 U64+
   9 2 ?do i X64KERNEL:SCOPE-SITE X64CODE:LABEL-INDEX U64+ loop ;

: LSYM+ ( str label -- ) X64CODE:LABEL-INDEX SYM+ ;

HB-TARGET-WINDOWS? [if]
   : PE-SYMBOLS ( -- ) s" FRAME-HANDLER" X64BOOT:FRAME-HANDLER LABEL@ LSYM+ ;
[then]
HB-TARGET-WINDOWS? 0= [if]
   : PE-SYMBOLS ( -- ) ;
[then]

: COMMON-SYMBOLS ( -- )
   s" K0" K0 LABEL@ X64CODE:LABEL-AT SYM+
   s" IMAGE" 0 TAIL@ LSYM+
   s" IMAGE-END" 1 TAIL@ LSYM+
   s" LIST" 2 TAIL@ LSYM+
   s" LIST-END" 3 TAIL@ LSYM+
   s" UNCAUGHT" X64KERNEL:UNCAUGHT-LBL LSYM+
   s" SIGH" STUB-L LABEL@ LSYM+
   s" NCOUNT" COUNT-L LABEL@ LSYM+
   s" DICT" DICT-L LABEL@ LSYM+
   s" TEXT-VA" TEXT-VA SYM+
   s" DATA-VA" FIXED-LAYOUT:DATA-VA SYM+
   s" CARRIER-VA" FIXED-LAYOUT:CARRIER-VA SYM+
   DATA-BOUNDS {: start:n ceiling:n :}
   s" DATA-START" start SYM+
   s" DATA-SIZE" FIXED-LAYOUT:DATA-SIZE SYM+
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
   s" CODE-END-CELL" CODE-END-CELL SYM+
   PE-SYMBOLS ;

: ENGINE-SYMBOLS ( -- )
   s" RECS" 4 TAIL@ LSYM+
   s" RECS-END" 5 TAIL@ LSYM+
   s" RLIST" 6 TAIL@ LSYM+
   s" RLIST-END" 7 TAIL@ LSYM+
   s" FLOORREC" X64KERNEL:FLOORREC-LBL LSYM+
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

: PRESET+ ( n n -- ) U64+ U64+ ENTRY ;

: PRESETS+ ( bool -- )
   {: engine:bool :}
   SECTION
   0 BOOT:GLOBAL-WL-CELL PRESET+
   0 BOOT:IMAGE-BASE-CELL PRESET+
   WL:NAMESPACE BOOT:NAMESPACE-WL-CELL PRESET+
   engine if
      0 CUR-CELL PRESET+ 0 HIDXP-CELL PRESET+
      0 HIDX:CLAIMS PRESET+ 0 LASTC-CELL PRESET+
      0 PKG-REC-CELL PRESET+ 0 ENCLOSING:REC PRESET+
      0 POLICY-NDICT-CELL PRESET+
      DICT-L LABEL@ X64CODE:LABEL-AT PRIM-TABLE-CELL PRESET+
   then
   ;SECTION ;

HB-TARGET-WINDOWS? [if]
   : PE-IMPORTS+ ( -- ) PE:IMPORTS ['] PE:IMPORT$ IMPORTS+ ;
[then]
HB-TARGET-WINDOWS? 0= [if]
   : PE-IMPORTS+ ( -- ) 0 U64+ ;
[then]

: SECTIONS+ ( bool -- )
   {: engine:bool :}
   engine EMIT
   CODE+ LABELS+ REFS+
   ENDS+
   0 U64+                        \ no pending ARM fixups
   PRIMS+ SCOPES+ engine SYMBOLS+ engine PRESETS+
   0 U64+                      \ no Mach-O imports
   ELF:IMPORTS ['] ELF:IMPORT$ IMPORTS+
   PE-IMPORTS+ ;

: LAY-SECTIONS ( bool -- ) 0 OUT-U !  SECTIONS+  LAY-OUT ;

: WRITE-OUT ( bool [ str -- ] -- )
   {: engine:bool sink :}
   0 OUT-U ! s" HBKERNX6" SPAN+ 4 0 ?do 0 U64+ loop
   engine SECTIONS+
   CHECK-ENTRIES+
   SUM 0 OUT OUT-U @ >str sink execute ;

: RELEASE ( -- ) OUT-RELEASE NAME-OFF-RELEASE PRIMS-RELEASE X64CODE:SINK-CLOSE ;

\ Assembles the kernel, an engine's when true, and lays its object in the
\ file being loaded.
: LAY ( bool -- ) ['] LAY-SECTIONS ['] RELEASE finally ;

public

: WRITE ( bool [ str -- ] -- ) ['] WRITE-OUT ['] RELEASE finally ;

;package
