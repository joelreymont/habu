\ x86-64-peer-harness.f - the checks, exit and ELF writer of the images an
\ x86-64 peer runs: an image stages after ASM-RESET and ends with WRITE. An
\ x86-64 Linux host is its own peer: WRITE runs the image there and checks that
\ it ends, and writes, as the test states. A code address, `0x` and 16 hex
\ digits, moves with the kernel's layout: a statement writes it `0xADDR`.
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/subject-report.f
require src/lib/process.f
require src/lib/process-command.f
require src/habu/fdio.f
require src/lib/heap.f
require src/habu/sign-id.f
require src/arch/x86-64/icode.f
require src/compiler/target.f
require src/habu/layout.f
require src/os/linux-flags.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/string.f

\ The production image writer loads at top level, as every production path loads it.
require src/os/fixed-layout.f
require src/os/linux/elf.f
require src/os/linux/sign.f
require src/arch/x86-64/asm.f
require src/os/image-bytes.f
require src/lib/time.f

package X64HARNESS
using X64ASM
using X64CODE
using IMAGE-BYTES
public

$8000000000000000 constant MIN-CELL
$7FFFFFFFFFFFFFFF constant MAX-CELL
\ Each check exits with its own status, FIRST-CASE upward in staging order; a
\ negative image fails its first check, so it exits FIRST-CASE.
21 constant FIRST-CASE

private

31 constant CASE-END                 \ one past the last check's status
variable EXIT-CELL                   \ the label every check exits through
variable CASE-NEXT                   \ the status the next case check exits with
variable WRONG-AT                    \ the check a negative image fails, or 0
variable ENDING                      \ the image's exit status, or its signal negated
\ Set by INIT: the header ELF:BUILD writes holds nothing an image's code
\ changes, so only a run's first image checks it.
TYPED-VARIABLE HEADER-DUE bool

\ The types wordlist, above every test wid: its names compare exactly.
1000 constant TYPES-WID

: EXIT-LBL ( -- label ) EXIT-CELL @ >LABEL ;

\ The image driver and the OS seam over package X64CODE's byte stream. They
\ load into this package because the x86-64 sys.f spells the host seam's
\ syscall-number words, which must not become globals here. The driver's
\ packaged dependencies, fdio.f and sign-id.f, and the seam's,
\ src/os/linux-flags.f, load at top level above, because a file required
\ inside a package cannot open one.
s" src/habu/driver-io.f" required
using DRIVER
s" src/os/linux-x86-64/sys.f" required
using FIXED-LAYOUT   \ the guard

: IMM ( r64 n -- ) >IMM64 ASM-SINK ENC-MOV-RI64 ;

\ MOV preserves the flags being tested. A mismatch branches to the one exit
\ syscall with the assertion's nonzero status in edi.
: FAIL-IF ( condition n -- ) {: cond:condition failure:n :}
   RDI failure IMM
   cond EXIT-LBL JCC, ;

: ASSERT-EQ ( n -- ) C-NE swap FAIL-IF ;

: STATUS ( -- n )
   CASE-NEXT @ {: s:n :}
   s CASE-END >= if E-BUF-BOUNDS throw then
   s 1+ CASE-NEXT !
   s ;

\ Compare rax with what the next case check expects, which rcx holds: one less
\ in the check a negative image gets wrong.
: EXPECT-RCX, ( -- )
   STATUS {: s:n :}
   s WRONG-AT @ = if RCX 1 >IMM32 ASM-SINK ENC-SUB-RI32 then
   RAX RCX ASM-SINK ENC-CMP-RR s ASSERT-EQ ;

: EXPECT, ( n -- ) {: want:n :}  RCX want IMM EXPECT-RCX, ;

\ exit_group ends every thread: a booted image's task thread that outlives a
\ thread-local exit(2) would end the process with its own status instead.
: EXIT, ( -- )
   EXIT-LBL LBL,
   0 >R32 NR-EXIT-GROUP >IMM32 ASM-SINK ENC-MOV32-RI32
   ASM-SINK ENC-SYSCALL ;

: TEXT-VA ( -- n ) FIXED-LAYOUT:IMAGE-VA FIXED-LAYOUT:CODE-OFF + ;

\ The engine's import names, each ending in a NUL: the kernel reaches its C
\ functions through their GOT slots, so every image binds all of them.
TYPED-VARIABLE IMPORT-BUF ^VEC:vector<u8>

: IMPORTS$ ( -- str ) IMPORT-BUF @ VEC:BYTES ;

: IMPORTS! ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IMPORT-BUF !
   ELF:IMPORTS 0 ?do
      i ELF:IMPORT$ IMPORT-BUF @ VEC:APPEND
      0 IMPORT-BUF @ VEC:PUSH c!
   loop ;

: ENDED= ( str str str PROCESS:ending -- )
   ENDING @ dup 0< if
      negate T-ENDING-SIGNALED=
   else
      T-ENDING-EXITED=
   then ;

\ The harness's copy of the text the images write to fd 1 and fd 2; none: the
\ stream is not compared.
TYPED-VARIABLE OUT-WANT nullable<VEC:vector<u8>>
TYPED-VARIABLE ERR-WANT nullable<VEC:vector<u8>>

: WANT-NONE ( -- nullable<VEC:vector<u8>> ) NULLABLE:NONE ;
: WANT-SOME ( ^VEC:vector<u8> -- nullable<VEC:vector<u8>> ) NULLABLE:SOME ;

: WANT-CLEAR ( ^nullable<VEC:vector<u8>> -- ) {: w:^ :}
   w @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   WANT-NONE w ! ;

: WANT! ( str ^nullable<VEC:vector<u8>> -- ) {: s:str w:^ :}
   w WANT-CLEAR
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}  v s STR:LEN VEC:RESERVE-N
   s v VEC:APPEND
   v WANT-SOME w ! ;

: UNSTATE-TEXT ( -- ) OUT-WANT WANT-CLEAR  ERR-WANT WANT-CLEAR ;

: TEXT= ( str str str str str -- )
   {: got:str want:str path:str out:str err:str :}
   got want T$=
   got want T-STR= 0= if path out err SUBJECT:SHOW then ;

\ What the image wrote to one stream, compared when a statement gave it.
: WROTE= ( str str str str nullable<VEC:vector<u8>> -- )
   {: got:str path:str out:str err:str want :}
   want MATCH nullable
      none OF ENDOF
      some OF VEC:BYTES {: w:str :}  got w path out err TEXT= ENDOF
   ;MATCH ;

\ The offset of the first byte at or after that one that is not a hex digit.
: HEX-END ( str n -- n ) {: s:str at:n :}
   at begin
      dup s STR:LEN < if s STR:DATA over + c@ STR:HEX-DIGIT? else false then
   while 1+ repeat ;

\ An address, 18 bytes: `0x` and exactly 16 hex digits, starts at that offset.
: ADDR-AT? ( str n -- bool ) {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str s" 0x" STR:STARTS-WITH? 0= if false exit then
   s at 2 + HEX-END at - 18 = ;

\ The stream's text with each address written `0xADDR`.
: ADDR-SHAPE ( str -- ^VEC:vector<u8> ) {: s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}  v s STR:LEN VEC:RESERVE-N
   0 begin dup s STR:LEN < while
      s over ADDR-AT? if
         s" 0xADDR" v VEC:APPEND  18 +
      else
         s STR:DATA over + c@ v VEC:PUSH c!  1+
      then
   repeat drop  v ;

\ The image runs where it was written: the file rows need a writable directory.
: RUN-IMAGE ( CMD:command str [ CMD:command -- CMD:command ] -- CMD:command )
   {: path:str args :}
   CMD:RESET  args execute
   path SOURCE-ROOT:DIRNAME CMD:CWD!
   path TIME:FOREVER CMD:RUN-OUTCOME {: ended :}
   CMD:OUT$ {: out:str :}  CMD:ERR$ {: err:str :}
   s" the image ends as its test states" T-LABEL
   path out err ended ENDED=
   out ADDR-SHAPE {: out-v :}  err ADDR-SHAPE {: err-v :}
   s" the image writes its stated fd 1 text" T-LABEL
   out-v VEC:BYTES path out err OUT-WANT @ WROTE=
   s" the image writes its stated fd 2 text" T-LABEL
   err-v VEC:BYTES path out err ERR-WANT @ WROTE=
   out-v VEC:DELETE  err-v VEC:DELETE ;

public

\ The image written next exits with this status or dies by this signal, as do
\ those after it until the next statement or BOOT-OPEN,.
: EXPECT-EXIT ( n -- ) ENDING ! ;
: EXPECT-SIGNAL ( n -- ) negate ENDING ! ;

\ The image written next writes exactly this text to fd 1 (fd 2), as do those
\ after it until the next statement or BOOT-OPEN,, which leaves it unchecked.
: EXPECT-OUT ( str -- ) OUT-WANT WANT! ;
: EXPECT-ERR ( str -- ) ERR-WANT WANT! ;

\ DATA from an empty run list starts zero: stores the three cells a booted image
\ reads, the floor record's entry, DP at the heap's start and the types wordlist.
: BOOT-CELLS, ( label -- ) {: floor:label :}
   ENGINE-GPR:X64-RBASE >R64 {: root:r64 :}
   RAX floor MOVABS,  RAX root FLOORREC-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX root DATA-START MEM-OFF ASM-SINK ENC-LEA
   RAX root DP-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX TYPES-WID IMM  RAX root BOOT:TYPES-WL-CELL MEM-OFF ASM-SINK ENC-MOV-MR ;

\ The address the next routine appended lands at, so the one it is emitted at.
\ The stream is placed first, so no byte before the read moves again.
: POSITION ( -- n ) PLACE-BRANCHES TEXT-VA ASM-LEN + ;

\ Write the staged stream as it stands: byte 0 is the ELF entry. The quotation
\ adds the arguments the image runs with.
: WRITE-WITH ( str [ CMD:command -- CMD:command ] -- ) {: path:str args :}
   TEXT-VA ASM-LINK
   CODE ASM-LEN >str TEXT-VA IMPORTS$ FIXED-LAYOUT:CARRIER-VA s" "
   CTARGET-ARCH:X86-64 ELF:BUILD   \ no DATA, so an empty carrier
   s" x64-peer" ELF:SET-SIGID ELF:CODESIG2
   path DRV-WRITE-IMAGE
   HEADER-DUE @ if
      s" ELF names x86-64 and enters this fixture's code" T-LABEL
      $12 M-OFF M-LE32@ $FFFF and 62 T=
      $18 M-OFF M-LE32@ TEXT-VA T=
      $1C M-OFF M-LE32@ 0 T=
      false HEADER-DUE !
   then
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if
      [: path args RUN-IMAGE ;] CMD:WITH-COMMAND
   then ;

: WRITE ( str -- ) [: ;] WRITE-WITH ;

\ The sink every image is staged in and the import names, held across the
\ images of one run.
: INIT ( -- )
   SINK-OPEN  ASM-SINK CODE-CAP-BYTES VEC:RESERVE  IMPORTS!  true HEADER-DUE ! ;
: DISPOSE ( -- )
   SINK-CLOSE  IMPORT-BUF @ VEC:DELETE  NULL-PTR IMPORT-BUF !
   UNSTATE-TEXT ;
;using   \ FIXED-LAYOUT
;package
