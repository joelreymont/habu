\ A real x86-64 boot with both captured entry cells must enter Habu MAIN.
\ MAIN invokes the saved application and then reads one byte of stdin; entering
\ APP directly prints only its first line. Both emitted ELFs remain in TMPDIR
\ as hb-x64-main-entry and hb-x64-app-entry for direct replay. The image has no
\ kernel, so a bare return stands in for the exit actions ENTRY, calls.
require src/os/linux-x86-64/sys.f
require src/habu/boot-x64.f
require src/arch/x86-64/boot.f
require src/arch/x86-64/rt.f
require test/x86-64-peer-harness.f
require src/lib/vector.f
require test/gate-common.f
require src/lib/test/assert.f
require src/os/linux-x86-64/sys.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/lib/process.f

package X64-MAIN-ENTRY-TEST
using X64ASM
using X64CODE
using X64RT

: RB ( -- r64 ) ENGINE-GPR:X64-RBASE >R64 ;
: IMM, ( r64 n -- ) >IMM64 ASM-SINK ENC-MOV-RI64 ;

: BUILD ( bool str -- ) {: main?:bool path:str :}
   X64HARNESS:INIT
   ASM-RESET
   LBL LBL LBL LBL
   {: image:label end:label records:label records-end:label :}
   \ A program's boot, from an empty DATA run list.
   false image end records records-end X64BOOT:LINK-START,
   {: crash:label rest:label trap:label go:label stub:label :}
   image LBL,  0 U64,  0 U64,  end LBL,
   records LBL,  records-end LBL,
   \ No kernel binds the fault entry to a throw: exit as an uncaught memory fault.
   X64BOOT:LFAULTREC @ >LABEL LBL,
   RDI EXIT-STATUS:MEMORY-FAULT IMM,  NR-EXIT-GROUP SYS,
   crash rest stub trap false X64BOOT:HANDLERS,
   go LBL,
   LBL LBL LBL {: app:label main:label msg:label :}
   RAX app MOVABS,
   RAX RB APP-ENTRY:XT-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   main? if
      RAX main MOVABS,
      RAX RB ENGINE-MAIN:XT-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   then
   LBL X64BOOT:LEXITHOOK !
   X64BOOT:ENTRY,
   app LBL,
   RDI 1 IMM,  RSI msg MOVABS,  RDX 4 IMM,  NR-WRITE SYS,
   ASM-SINK ENC-RET
   main LBL,
   RAX RB APP-ENTRY:XT-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-CALL-REG
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RDI 0 IMM,  RSI RSP ASM-SINK ENC-MOV-RR  RDX 1 IMM,  NR-READ SYS,
   RDI 1 IMM,  RSI RSP ASM-SINK ENC-MOV-RR  RDX 1 IMM,  NR-WRITE SYS,
   RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8
   ASM-SINK ENC-RET
   X64BOOT:LEXITHOOK @ >LABEL LBL,  ASM-SINK ENC-RET
   msg LBL,  S\" APP\n" ASM-SINK VEC:APPEND
   path X64HARNESS:WRITE
   X64HARNESS:DISPOSE ;

: RUN ( -- )
   T-RESET
   s" hb-x64-main-entry" TMP-PATH {: path:str :}
   true path BUILD
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if
      GE-HB-RESET
      path S\" M" PROCESS:WAIT-FOREVER GE-RUN-STDIN
      s" captured MAIN and APP" GE-EXPECT-OK
      S\" APP\nM" s" captured MAIN and APP" GE-EXPECT-OUT
      s" " s" captured MAIN and APP" GE-EXPECT-ERR
   then
   s" hb-x64-app-entry" TMP-PATH {: app-path:str :}
   false app-path BUILD
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if
      GE-HB-RESET
      app-path S\" M" PROCESS:WAIT-FOREVER GE-RUN-STDIN

      s" APP without MAIN" GE-EXPECT-OK
      S\" APP\n" s" APP without MAIN" GE-EXPECT-OUT
      s" " s" APP without MAIN" GE-EXPECT-ERR
   then
   T-REPORT ;

RUN

;using
;using
;using
;package
