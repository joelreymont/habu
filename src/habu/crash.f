\ crash.f - the in-binary signal handlers the native engine bakes: the crash
\ handler, the raw sa_tramp, EMIT-SIGNAL-HANDLER, the async-signal-safe stub a
\ program installs for an ordinary signal, and EMIT-SAMPLE-ENTRY, the
\ profiler's SIGALRM entry, which BSAMPLE-SIGNAL installs. Encoders are package
\ A64ASM (src/arch/arm64/asm.f).
\
\ The crash handler gives a SIGSEGV or SIGBUS the first of these cases that
\ holds. A SIGILL whose pc is a zero word of the code area, [CODE:START,
\ CODE:END), which arm64 decodes as udf, takes them as a fetch from its pc:
\ 0. a fault in the crash handler itself: death by the signal, no dump;
\ 1. not a fetch (pc = fault address), and the fault within MACHINE-REACH of
\    sp: the machine stack's overflow. Where case 2's test finds Habu code,
\    FAULT-MARK-CELL is clear and HND-CELL holds a catch frame, the throw of
\    STACK-BOUNDS as case 6 delivers it; otherwise the machine stack's record,
\    `in` the word at the pc where Habu code faulted and `at` the pc where
\    other code did, and exit 102;
\ 2. not Habu code -- a saved x20 of 0, code interrupted on this thread's
\    signal stack, or a code pc in the engine's signal handlers (the crash,
\    signal-stub, trap and profiler handlers) or outside the image's text and
\    the code area, or a fetch from a BLR to foreign code, whose return
\    point lr holds FOREIGN-MARK: the dump, read through no x20. The code pc
\    is the pc, or for a fetch the BLR at lr - 4, which jumped;
\ 3. FAULT-MARK-CELL set, a fault while one is delivered: the dump;
\ 4. the data stack's low guard page and FLOORREC-CELL set: the underdepth throw;
\ 5. a data, return or loop stack guard page: with a catch frame in HND-CELL,
\    the throw of STACK-BOUNDS as case 6 delivers it, with that stack's
\    record and its message as the kind's text; with none, that stack's
\    record, `in` the word at the pc, and exit 102;
\ 6. anything else, a fetch included: the memory fault's record, a jump's for
\    a fetch, `in` the word at the code pc, or for a fetch whose lr holds
\    EXEC-MARK, a primitive's call of a passed execution token (execute,
\    catch, c2-invoke ...), at its caller's BL, and the throw of MEMORY-FAULT,
\    whose REASON:TEXT$ at the catch answers its kind, address and word.
\ A throw of case 1, 5 or 6 whose catch frame READER-CATCH-CELL holds writes no
\ record: src/lib/reason.f READER-RUN, which made that frame, writes it at the
\ running token, where no signal handler can read the source. Under
\ `--check --json` no throw made while a text is read writes one.
\ The dump, which every other signal takes too, a real illegal instruction
\ included, writes sig, x0..x28 and fp/lr/sp/pc as hex lines to stderr, and
\ the process dies by the signal itself (C-CRASH-RERAISE).
require src/core/exit-status.f
require src/habu/stack-abi.f
require src/arch/arm64/icode.f
require src/habu/fault-record.f
require src/habu/prof-abi.f
require src/habu/primitive-registry.f
require src/arch/arm64/asm.f
require src/arch/arm64/mnem.f
require src/habu/code.f
HB-TARGET-LINUX? [if]
   require src/os/linux-aarch64/sys.f
[then]
HB-TARGET-MACOS? [if]
   require src/os/macos-aarch64/sys.f
[then]
using SYSCALL
package CRASH
public
variable LCRASHH   variable LHEX   variable LDIE-LINE   variable LHDR   variable LSIGH
variable LFAULTREC  variable LHANDLERS-END  variable LSAMPLEH
\ A throw's switch to its catcher, [LSWITCH, LSWITCHED), finds the catcher's
\ pc, x29 and x30 in these registers; a sample there reads them.
variable LSWITCH  variable LSWITCHED
12 constant SWITCH-PC  10 constant SWITCH-FP  15 constant SWITCH-LINK
variable LFAULT-PUT  variable LFAULT-OWNER  variable LFAULT-DEC
private
create CRH 80 allot  variable CRHL
variable CR-L1  variable CR-L2
variable CR-OFF  variable CR-HANDLER  variable CR-FLAGS  variable CR-RERAISE
;package
using A64ASM
using A64ICODE
using FAULT-RECORD

package CRASH
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL
: CRH-BYTE+ ( ^u8 n -- ^u8 ) + ;

: CRH-INIT ( -- )
   s" habu-crash regs [sig x0..x28 fp lr sp pc], hex one-per-line:" {: s:str :}
   s STR:LEN {: u:n :}
   0 BEGIN dup u < WHILE
      dup s STR:DATA swap CRH-BYTE+ c@  over CRH swap CRH-BYTE+ c!
      1 +
   REPEAT drop
   $A CRH u CRH-BYTE+ c!  u 1 + CRHL ! ;
CRH-INIT
\ The sa_flags bits the installs set. SA_ONSTACK runs the crash handler on the
\ thread's alternate signal stack (C-SIGNAL-STACK below); the trap handler
\ (src/arch/arm64/boot.f TRAP,) keeps the interrupted stack. SA_NODEFER leaves
\ the crash handler's signal unblocked, so a fault inside it enters it again
\ instead of re-executing the faulting load forever.
$40 constant MACOS-SA-SIGINFO
$1 constant MACOS-SA-ONSTACK
$10 constant MACOS-SA-NODEFER
$4 constant LINUX-SA-SIGINFO
$08000000 constant LINUX-SA-ONSTACK
$40000000 constant LINUX-SA-NODEFER
public
: SIGACT-SIGINFO ( -- n )  HB-TARGET-LINUX? IF LINUX-SA-SIGINFO ELSE MACOS-SA-SIGINFO THEN ;
private
: SIGACT-ONSTACK ( -- n )  HB-TARGET-LINUX? IF LINUX-SA-ONSTACK ELSE MACOS-SA-ONSTACK THEN ;
: SIGACT-NODEFER ( -- n )  HB-TARGET-LINUX? IF LINUX-SA-NODEFER ELSE MACOS-SA-NODEFER THEN ;
\ stack_t, the struct sigaltstack reads and writes: ss_sp first on both, then
\ Linux puts the int ss_flags before ss_size and Darwin after it.
32 constant SIGSTK-FRAME                \ the 24-byte struct, rounded to sp's alignment
: SIGSTK-FLAGS ( -- n )  HB-TARGET-LINUX? IF 8 ELSE 16 THEN ;
: SIGSTK-SIZE ( -- n )  HB-TARGET-LINUX? IF 16 ELSE 8 THEN ;
: SIGSTK-DISABLE ( -- n )  HB-TARGET-LINUX? IF 2 ELSE 4 THEN ;      \ SS_DISABLE
public
\ `sub/add xd, xn, #n` for n in whole 4 KiB units: the shifted-immediate form,
\ which also takes sp. A remainder is rejected (asm.f SCALE/).
: SUBI-4K, ( n n n -- )  $1000 SCALE/ ENC-SUBI-LSL12 EMITW ;
: ADDI-4K, ( n n n -- )  $1000 SCALE/ ENC-ADDI-LSL12 EMITW ;
private
$8 constant CRASH-LINUX-SIGSET-SIZE
public
$30 constant MCTX-OFF           \ macOS ucontext -> mcontext pointer offset
$10 constant SS-OFF             \ macOS mcontext -> __ss.__x[0] offset
$B0 constant LINUX-UC-MCTX-OFF
$8 constant LINUX-MCTX-X0-OFF
$A0 constant LINUX-MCTX-X19-OFF
private
$F0 constant LINUX-MCTX-FP-OFF
public
$F8 constant LINUX-MCTX-LR-OFF
$100 constant LINUX-MCTX-SP-OFF
$108 constant LINUX-MCTX-PC-OFF
\ The sigcontext's __reserved records, LINUX-MCTX-RESERVED-SIZE bytes from
\ LINUX-MCTX-RESERVED-OFF, each start with a u32 magic and a u32 size, a
\ multiple of 16, the last both 0; fpsimd_context's magic is FPSIMD-MAGIC, and
\ its vregs[32], 16 bytes each with a register's low 64 bits first, start at
\ its byte FPSIMD-VREGS-OFF (asm/sigcontext.h).
$120 constant LINUX-MCTX-RESERVED-OFF
$1000 constant LINUX-MCTX-RESERVED-SIZE
$46508001 constant FPSIMD-MAGIC
$10 constant FPSIMD-VREGS-OFF
private
$10 constant LINUX-SI-ADDR-OFF  \ siginfo_t._sifields._sigfault.si_addr
$18 constant MACOS-SI-ADDR-OFF  \ __siginfo.si_addr, after six ints
public
$A8 constant MACOS-MCTX-X19-OFF
private
$F8 constant MACOS-MCTX-FP-OFF
public
$100 constant MACOS-MCTX-LR-OFF
$108 constant MACOS-MCTX-SP-OFF
$110 constant MACOS-MCTX-PC-OFF

private
\ x9's 16 hex digits, most significant first, at [x14, x14 + 16). Clobbers
\ x9, x11..x13 and x15.
: C-HEX-DIGITS ( -- )
   LBL LBL LBL {: next:label done:label digit:label :}
   11 $F MOVZ,
   next LBL,
      12 9 $F ANDI,
      13 12 $30 ADDI,
      12 $A CMPI,  C-LT digit BCOND,  13 13 $27 ADDI,
      digit LBL,
      15 14 11 ADD,  13 15 0 STRB,
      9 9 4 LSRI,
      11 done CBZ,
      11 11 1 SUBI,  next B,
   done LBL, ;

public
\ rd = the text content size of the image whose code offset 0 is at rd: its
\ header's text-size field less IMAGE-TEXT-CONTENT-ADJ. Clobbers tmp.
: TEXT-SIZE, ( n n -- )
   {: rd:n tmp:n :}
   tmp CODE-OFF LIT64,  rd rd tmp SUB,
   rd rd IMAGE-TEXT-SIZE-OFF LDR,  tmp IMAGE-TEXT-CONTENT-ADJ LIT64,  rd rd tmp SUB, ;

\ LHEX ( x9=val ): write 16 hex digits + newline to fd 2. Leaf; clobbers
\ x9..x15 and x0-x2/x16 (write syscall).
: EMIT-HEX ( -- )
   LBL {: end:label :}
   s" (CRASH-HEX)" LHEX LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LHEX LABEL@ LBL,
   SP SP $20 SUBI,
   14 SP 0 ADDI,
   C-HEX-DIGITS
   12 $A MOVZ,  12 14 $10 STRB,
   0 2 MOVZ,  1 14 0 ADDI,  2 $11 MOVZ,  NR-WRITE SYS,
   SP SP $20 ADDI,  RET,
   end LBL, ;

private
256 constant DIE-LINE-FRAME
\ The text's room in the frame: the rest holds " 0x", 16 hex digits, " lr 0x",
\ 16 hex digits and the newline.
DIE-LINE-FRAME 42 - constant DIE-LINE-ROOM

\ [x14] = the byte n, x14 one past it. Clobbers x13.
: DIE-LINE-BYTE, ( n -- )
   13 swap MOVZ,  13 14 0 STRB,  14 14 1 ADDI, ;

\ [x14, x14 + 18) = `0x` and the register's 16 hex digits, x14 past them.
: DIE-LINE-HEX, ( n -- )
   $30 DIE-LINE-BYTE,  $78 DIE-LINE-BYTE,
   9 swap 0 ADDI,  C-HEX-DIGITS  14 14 16 ADDI, ;

public
\ Entered by B, so x30 is the lr it prints. Writes `<text>[ <x3>] lr <x30>`,
\ each `0x` and 16 hex digits, and a newline to fd 2 in one write, then exits x0.
\ x1/x2 = the text, 1 to DIE-LINE-ROOM bytes; x3 prints when x4 is nonzero.
: EMIT-DIE-LINE ( -- )
   LBL LBL LBL {: copy:label bare:label end:label :}
   s" (DIE-LINE)" LDIE-LINE LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LDIE-LINE LABEL@ LBL,
   5 0 0 ADDI,
   SP SP DIE-LINE-FRAME SUBI,
   14 SP 0 ADDI,
   copy LBL,
      13 1 0 LDRB,  13 14 0 STRB,
      1 1 1 ADDI,  14 14 1 ADDI,  2 2 1 SUBI,  2 copy CBNZ,
   4 bare CBZ,
   $20 DIE-LINE-BYTE,  3 DIE-LINE-HEX,
   bare LBL,
   $20 DIE-LINE-BYTE,  $6C DIE-LINE-BYTE,  $72 DIE-LINE-BYTE,  $20 DIE-LINE-BYTE,
   30 DIE-LINE-HEX,
   $A DIE-LINE-BYTE,
   0 2 MOVZ,  1 SP 0 ADDI,  2 14 1 SUB,  NR-WRITE SYS,
   0 5 0 ADDI,  OS-EXIT,
   end LBL, ;

private
: BAD-DIE-TEXT ( str -- )
   {: t:str :}
   s" E-FAULT-SITE" REJECTION:OPEN
   s" the die line's text is empty, or is longer than the room "
   REJECTION:EMIT-STR  s" its frame holds" REJECTION:EMIT-STR
   s" text" REJECTION:NOTE  t REJECTION:EMIT-STR
   s" length" REJECTION:NOTE  t STR:LEN REJECTION:EMIT-U
   s" room" REJECTION:NOTE  DIE-LINE-ROOM REJECTION:EMIT-U
   REJECTION:HELP  s" give the line a text of 1 to " REJECTION:EMIT-STR
   DIE-LINE-ROOM REJECTION:EMIT-U  s"  bytes" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: DIE-LINE-SITE, ( str n n -- )
   A64ICODE:LBL {: t:str status:n flag:n msg:label :}
   t STR:LEN {: u:n :}
   u 0= u DIE-LINE-ROOM > or IF t BAD-DIE-TEXT THEN
   0 status A64ICODE:MOVZ,  1 msg A64ICODE:ADR,  2 u A64ICODE:MOVZ,  4 flag A64ICODE:MOVZ,
   LDIE-LINE A64ICODE:LABEL@ A64ICODE:B,
   msg t A64ICODE:DATA-AFTER ;

public
\ A branch to LDIE-LINE with the text and the exit status. The caller places its
\ own label before it.
: DIE-LINE, ( str n -- )  0 DIE-LINE-SITE, ;

\ DIE-LINE, that also prints the register's value; the register is copied
\ first, so it may be any of x0..x4.
: DIE-LINE-VALUE, ( str n n -- )
   {: t:str status:n reg:n :}
   reg 3 <> IF 3 reg 0 A64ICODE:ADDI, THEN
   t status 1 DIE-LINE-SITE, ;

\ ---- fault records ----
\ A site emits FAULT-OPEN,, any notes, then FAULT-STOP, or FAULT-KEEP,. Of each
\ part's texts (package FAULT-RECORD), the run writes the one x17, the record's
\ sink, picks: its low bit is set for JSON and the rest is the descriptor the
\ record goes to, 0 for none. The record grows in a FAULT-FRAME on sp at x14,
\ written when it fills and at the record's end. It uses no region and no VM
\ stack, and writes x0..x2, x6..x17 and x30, no other register.
private

\ [x14] = the register's low byte, x14 one past it.
: PUT-BYTE, ( n -- ) {: r:n :}
   r 14 0 STRB,  14 14 1 ADDI, ;
\ [x14] = the byte n, through x12.
: PUT-CHAR, ( n -- )  12 swap MOVZ,  12 PUT-BYTE, ;

\ Writes [sp, x14) to the sink's descriptor and empties the frame. Clobbers
\ x0..x2.
: FLUSH, ( -- )
   LBL {: none:label :}
   0 17 1 LSRI,  0 none CBZ,
   1 SP 0 ADDI,  2 14 1 SUB,  NR-WRITE SYS,
   none LBL,
   14 SP 0 ADDI, ;

\ x17 = the sink where REJECTION's records go: a check's JSON descriptor, else
\ fd 2 in the form the program set. Clobbers x12.
: SINK, ( -- )
   LBL LBL {: own:label done:label :}
   12 DATA-VA REJECTION-OUT-CELL + LIT64,  17 12 0 LDR,  17 own CBZ,
   17 17 1 LSLI,  17 17 1 SUBI,  done B,          \ the cell holds the descriptor + 1
   own LBL,
   12 DATA-VA REJECTION-JSON-CELL + LIT64,  17 12 0 LDR,
   17 17 1 ANDI,  17 17 2 1 lshift ADDI,
   done LBL, ;

\ With x24 = DATA and the catch frame of its thread the text reader's, the
\ record goes nowhere and READER-CATCH-CELL is zeroed, which has the reader
\ write it. In a check that writes JSON it goes nowhere whichever frame it is,
\ as the reader writes what reaches it. Clobbers x12 and x13.
: READER-SINK, ( -- )
   LBL LBL {: none:label kept:label :}
   12 24 READER-CATCH-CELL LDR,  12 kept CBZ,
   13 DATA-VA REJECTION-OUT-CELL + LIT64,  13 13 0 LDR,  13 none CBNZ,
   13 24 HND-CELL LDR,  12 13 CMP,  C-NE kept BCOND,
   12 0 MOVZ,  12 24 READER-CATCH-CELL STR,
   none LBL,  17 17 1 ANDI,
   kept LBL, ;

\ FLUSH, when fewer than n bytes of the frame are free. Clobbers x12, x13.
: FLUSH-BELOW, ( n -- ) {: room:n :}
   LBL {: fits:label :}
   13 SP 0 ADDI,  12 14 13 SUB,
   12 FAULT-FRAME room - CMPI,  C-LS fits BCOND,
   FLUSH,
   fits LBL, ;

\ Writes the prose or the JSON text as x17 says, then empties both.
: PIECE, ( -- )
   A64ICODE:LBL A64ICODE:LBL A64ICODE:LBL {: prose:label json:label put:label :}
   FAULT-RECORD:FAULT-PROSE$ {: p:str :}
   FAULT-RECORD:FAULT-JSON$ {: j:str :}
   prose p A64ICODE:DATA-AFTER  json j A64ICODE:DATA-AFTER
   10 prose A64ICODE:ADR,  11 p STR:LEN A64ICODE:MOVZ,
   12 17 1 ANDI,  12 put A64ICODE:CBZ,
   10 json A64ICODE:ADR,  11 j STR:LEN A64ICODE:MOVZ,
   put A64ICODE:LBL,  9 0 A64ICODE:MOVZ,  LFAULT-PUT A64ICODE:LABEL@ A64ICODE:BL,
   FAULT-RECORD:FAULT-EMPTY ;

\ The register's 16 hex digits at the cursor; a FLUSH-BELOW, keeps it, so it
\ is none of x0..x2, x8, x12, x13 and x16.
: HEX, ( n -- ) {: r:n :}
   16 FLUSH-BELOW,  9 r 0 ADDI,  C-HEX-DIGITS  14 14 16 ADDI, ;

\ LFAULT-PUT ( x10 = text, x11 = its length, x9 = nonzero to escape it as a
\ JSON string's content ): the text at the cursor. Leaf; clobbers x0..x2,
\ x10..x13 and x15.
: EMIT-FAULT-PUT ( -- )
   LBL LBL LBL LBL LBL {: next:label plain:label pair:label low:label done:label :}
   LFAULT-PUT LABEL@ LBL,
   next LBL,
      11 done CBZ,
      6 FLUSH-BELOW,
      13 10 0 LDRB,  10 10 1 ADDI,  11 11 1 SUBI,
      9 plain CBZ,
      15 13 0 ADDI,                             \ x15 = the byte after the backslash
      13 $22 CMPI,  C-EQ pair BCOND,
      13 $5C CMPI,  C-EQ pair BCOND,
      15 $6E MOVZ,  13 $0A CMPI,  C-EQ pair BCOND,
      15 $72 MOVZ,  13 $0D CMPI,  C-EQ pair BCOND,
      15 $74 MOVZ,  13 $09 CMPI,  C-EQ pair BCOND,
      13 $20 CMPI,  C-CS plain BCOND,
      $5C PUT-CHAR,  $75 PUT-CHAR,  $30 PUT-CHAR,  $30 PUT-CHAR,
      12 13 4 LSRI,  12 12 $30 ADDI,  12 PUT-BYTE,
      12 13 $F ANDI,  15 12 $30 ADDI,
      12 $A CMPI,  C-CC low BCOND,  15 12 $37 ADDI,
      low LBL,  15 PUT-BYTE,  next B,
   pair LBL,  $5C PUT-CHAR,  15 PUT-BYTE,  next B,
   plain LBL,  13 PUT-BYTE,  next B,
   done LBL,  RET, ;

\ LFAULT-OWNER ( x3 = an address, x4 = the dictionary's base or 0 -- x7 = the
\ name of the word whose code holds the address, 0 for none, x6 = its length,
\ x10 = its record while x7 is nonzero ): layout.f DREC's scan of the records,
\ which a live one answers before a retired one whose code it reuses.
\ Package records hold wordlist ids where a word's span is. Leaf; clobbers x10..x12.
: EMIT-FAULT-OWNER ( -- )
   LBL LBL LBL LBL LBL LBL
   {: scan:label written:label code:label next:label hit:label done:label :}
   LFAULT-OWNER LABEL@ LBL,
   7 0 MOVZ,
   4 done CBZ,
   6 DATA-VA NDICT-HW-CELL + LIT64,  6 6 0 LDR,
   10 DREC MOVZ,  6 6 10 MUL,  6 4 6 ADD,       \ x6 = the slot at the high-water
   10 4 0 ADDI,
   scan LBL,
      11 10 16 LDR,  11 written CBNZ,
      10 6 CMP,  C-CC next BCOND,  done B,
   written LBL,
      11 10 DICT-WORDLIST-SLOT 8 * LDR,
      11 0 CMPI,  C-GE code BCOND,
      12 WL:RETIRED LIT64,  11 12 CMP,  C-NE next BCOND,
   code LBL,
      11 10 0 LDR,  3 11 CMP,  C-CC next BCOND,
      12 10 8 LDR,                              \ the code's byte count
      11 11 12 ADD,  3 11 CMP,  C-CC hit BCOND,
   next LBL,
      10 10 DREC ADDI,  scan B,
   hit LBL,
      12 10 16 LDR,  6 12 DNAME-LEN-MASK ANDI,
      7 10 24 ADDI,
      12 12 DNAME-EXT ANDI,  12 done CBZ,
      7 10 24 LDR,
   done LBL,  RET, ;

\ LFAULT-DEC ( x7 = a signed number ): its decimal digits at the cursor, a
\ minus first when it is negative. Leaf; clobbers x0..x2, x7, x10..x13 and x15.
: EMIT-FAULT-DEC ( -- )
   LBL LBL LBL {: pos:label count:label digit:label :}
   LFAULT-DEC LABEL@ LBL,
   21 FLUSH-BELOW,
   7 0 CMPI,  C-GE pos BCOND,
   $2D PUT-CHAR,  7 31 7 SUB,                     \ -x7 through xzr, unsigned from here
   pos LBL,
   13 10 MOVZ,  10 7 0 ADDI,  11 0 MOVZ,
   count LBL,  11 11 1 ADDI,  10 10 13 UDIV,  10 count CBNZ,
   14 14 11 ADD,  12 14 0 ADDI,
   digit LBL,
      10 7 13 UDIV,  15 10 13 MUL,  15 7 15 SUB,  15 15 $30 ADDI,
      12 12 1 SUBI,  15 12 0 STRB,
      7 10 0 ADDI,  7 digit CBNZ,
   RET, ;

\ Note `in`: the word LFAULT-OWNER answered, its name x7 and length x6. With
\ x7 = 0, no such word, note `at` and the address in x3.
: FAULT-FOUND, ( FAULT-RECORD:record -- FAULT-RECORD:record )
   LBL LBL {: at:label done:label :}
   FAULT-IN {: was:n :}
   7 at CBZ,
   PIECE,
   10 7 0 ADDI,  11 6 0 ADDI,  9 17 1 ANDI,  LFAULT-PUT LABEL@ BL,
   done B,
   at LBL,
   was FAULT-AT  PIECE,  3 HEX,
   done LBL, ;

\ Opens a record with its code and message in the sink x17: sp drops
\ FAULT-FRAME, x14 = its start.
: FAULT-BEGIN, ( str str -- FAULT-RECORD:record )
   FAULT-OPEN
   SP SP FAULT-FRAME SUBI,  14 SP 0 ADDI,
   PIECE, ;

public
\ FAULT-BEGIN, in the sink SINK, finds.
: FAULT-OPEN, ( str str -- FAULT-RECORD:record )  SINK,  FAULT-BEGIN, ;

\ Note `in`: the word whose code holds the address in x3, read from the
\ records at x4; x4 = 0 when the site cannot trust the dictionary. With no
\ such word, note `at` and the address.
: FAULT-IN, ( FAULT-RECORD:record -- FAULT-RECORD:record )
   LFAULT-OWNER LABEL@ BL,  FAULT-FOUND, ;

\ A note with the register's value in decimal; the register is copied first.
: FAULT-NUMBER, ( FAULT-RECORD:record str n -- FAULT-RECORD:record )
   {: k:str r:n :}
   7 r 0 A64ICODE:ADDI,
   k FAULT-RECORD:NOTE+  PIECE,
   LFAULT-DEC A64ICODE:LABEL@ A64ICODE:BL, ;

\ A note with the address in the register, `0x` and 16 hex digits; the
\ register is copied first.
: FAULT-ADDRESS, ( FAULT-RECORD:record str n -- FAULT-RECORD:record )
   {: k:str r:n :}
   7 r 0 A64ICODE:ADDI,
   k FAULT-RECORD:FAULT-ADDRESS  PIECE,  7 HEX, ;

\ Ends the record with its help and exits with the status.
: FAULT-STOP, ( FAULT-RECORD:record str n -- )
   {: h:str status:n :}
   h FAULT-RECORD:FAULT-STOP
   PIECE,  FLUSH,
   0 status MOVZ,  OS-EXIT, ;

\ Ends the record with its help, none for an empty text, and returns, sp as
\ FAULT-OPEN, found it.
: FAULT-KEEP, ( FAULT-RECORD:record str -- )
   FAULT-KEEP
   PIECE,  FLUSH,
   SP SP FAULT-FRAME ADDI, ;

\ The fault records' routines, beside LDIE-LINE, each a record of its own.
: EMIT-FAULT-RECORD ( -- )
   LBL {: end:label :}
   s" (FAULT-PUT)" LFAULT-PUT LABEL@ LABEL>N LFAULT-OWNER LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FAULT-OWNER)" LFAULT-OWNER LABEL@ LABEL>N LFAULT-DEC LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FAULT-DEC)" LFAULT-DEC LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EMIT-FAULT-PUT  EMIT-FAULT-OWNER  EMIT-FAULT-DEC
   end LBL, ;

\ x30 = the caller's lr, from the frame record FPRIM opens, for a site whose
\ own BL or BLR replaced x30; LDIE-LINE prints it.
: CALLER-LR, ( -- )
   30 SP STACK-ABI:RECORD-LR LDR, ;

\ x30 = the interrupted code's lr, read from the signal mcontext the register
\ points at; LDIE-LINE prints it.
: C-CRASH-LR>R30 ( n -- ) {: mctx:n :}
   HB-TARGET-LINUX? IF 30 mctx LINUX-MCTX-LR-OFF LDR, exit THEN
   30 mctx MACOS-MCTX-LR-OFF LDR, ;

private
\ x20 = signal number, x19 = ucontext, x23 = siginfo, whose si_addr tells a
\ SIGSEGV inside a VM stack's guard page from any other. Linux enters the
\ handler with (sig, info, uctx) in x0/x1/x2; the macOS trampoline passes
\ (catcher, style, sig, info, uctx) in x0..x4.
: C-CRASH-ENTRY ( -- )
   HB-TARGET-LINUX? IF
      20 0 0 ADDI,
      23 1 0 ADDI,
      19 2 0 ADDI,
      exit
   THEN
   20 2 0 ADDI,
   23 3 0 ADDI,
   19 4 0 ADDI, ;

\ si_addr's byte offset inside siginfo_t: Linux aarch64 pads si_signo/errno/code
\ to 16 bytes, macOS puts six ints ahead of it.
: C-CRASH-FAULT-ADDR>R25 ( -- )
   HB-TARGET-LINUX? IF 25 23 LINUX-SI-ADDR-OFF LDR, exit THEN
   25 23 MACOS-SI-ADDR-OFF LDR, ;

\ The interrupted x20 from the mcontext, as the handler's own x20 is the signal
\ number by now: this thread's DATA wherever kernel code can fault, 0 from a
\ task's or a callback's first store until DATA loads (habu1.f BTASK-ENTRY
\ clears it before), the frame sp across an FFI call's BLR.
: C-CRASH-DATA>R24 ( -- )
   HB-TARGET-LINUX? IF 24 21 LINUX-MCTX-X0-OFF XREG-RBASE 8 * + LDR, exit THEN
   24 21 SS-OFF XREG-RBASE 8 * + LDR, ;

: C-CRASH-MCTX>R21 ( -- )
   HB-TARGET-LINUX? IF 21 19 LINUX-UC-MCTX-OFF ADDI, exit THEN
   21 19 MCTX-OFF LDR, ;

: C-CRASH-XREG>R9 ( -- )
   22 20 3 LSLI,
   HB-TARGET-LINUX? IF
      22 22 LINUX-MCTX-X0-OFF ADDI,
   ELSE
      22 22 SS-OFF ADDI,
   THEN
   22 21 22 ADD,  9 22 0 LDR, ;

: C-CRASH-PC>R9 ( -- )
   HB-TARGET-LINUX? IF 9 21 LINUX-MCTX-PC-OFF LDR, exit THEN
   9 21 MACOS-MCTX-PC-OFF LDR, ;

: C-CRASH-LR>R9 ( -- )
   HB-TARGET-LINUX? IF 9 21 LINUX-MCTX-LR-OFF LDR, exit THEN
   9 21 MACOS-MCTX-LR-OFF LDR, ;

\ x9 = the code pc of the file header's case 2: the pc, or for a fetch, whose
\ pc is x25, the fault address, the BLR at lr - 4.
: C-CRASH-CODE>R9 ( -- )
   LBL {: run:label :}
   C-CRASH-PC>R9  9 25 CMP,  C-NE run BCOND,
   C-CRASH-LR>R9  9 9 4 SUBI,
   run LBL, ;

: C-CRASH-SP>R9 ( -- )
   HB-TARGET-LINUX? IF 9 21 LINUX-MCTX-SP-OFF LDR, exit THEN
   9 21 MACOS-MCTX-SP-OFF LDR, ;

: C-CRASH-PRINT-REGS ( -- )
   HB-TARGET-LINUX? IF
      9 21 LINUX-MCTX-FP-OFF LDR,  LHEX LABEL@ BL,
      9 21 LINUX-MCTX-LR-OFF LDR,  LHEX LABEL@ BL,
   ELSE
      9 21 MACOS-MCTX-FP-OFF LDR,  LHEX LABEL@ BL,
      9 21 MACOS-MCTX-LR-OFF LDR,  LHEX LABEL@ BL,
   THEN
   C-CRASH-SP>R9  LHEX LABEL@ BL,
   C-CRASH-PC>R9  LHEX LABEL@ BL, ;

\ x10 = the dictionary's base, 0 when there is none, read at the absolute
\ address DATA-VA + DBASE-CELL and never from the saved x26: in foreign code
\ x26 is anything.
: C-CRASH-DICT>R10 ( -- )
   10 DATA-VA DBASE-CELL + LIT64,  10 10 0 LDR, ;

\ x10 = the code area's start, read as the dictionary's base is. Where no
\ area is mapped it equals the area's end, or both are 0, and no pc passes.
: C-CRASH-START>R10 ( -- )
   10 DATA-VA START-CELL + LIT64,  10 10 0 LDR, ;

: C-CRASH-PC-WORD ( n -- )
   CR-OFF !
   LBL CR-L1 !  LBL CR-L2 !
   C-CRASH-PC>R9
   CR-OFF @ 0< IF 9 9 CR-OFF @ negate SUBI, ELSE 9 9 CR-OFF @ ADDI, THEN
   \ x9 holds the PC being classified; x10 = the code area's
   \ start, then its end - 4, the end read at DATA-VA + END-CELL.
   C-CRASH-START>R10
   9 10 CMP,  C-LT CR-L1 LABEL@ BCOND,
   10 DATA-VA END-CELL + LIT64,  10 10 0 LDR,  10 10 4 SUBI,
   9 10 CMP,  C-GT CR-L1 LABEL@ BCOND,
   9 9 0 LDRW,  LHEX LABEL@ BL,  CR-L2 LABEL@ B,
   CR-L1 LABEL@ LBL,  9 0 MOVZ,  LHEX LABEL@ BL,
   CR-L2 LABEL@ LBL, ;

: C-CRASH-PC-8 ( -- )
   -8 C-CRASH-PC-WORD ;

: C-CRASH-PC-4 ( -- )
   -4 C-CRASH-PC-WORD ;

: C-CRASH-PC0 ( -- )
   0 C-CRASH-PC-WORD ;

: C-CRASH-PC+4 ( -- )
   4 C-CRASH-PC-WORD ;

\ Every VM stack lies between two inaccessible pages and compiled code carries no
\ bounds check, so a stack overflow is a fault in a guard page, named here.
variable CRS-BASE   variable CRS-CAP   variable CRS-CAPCELL
variable CRS-HIT    variable CRS-HIT-LOW
variable CRS-NEXT   variable CRS-SKIP  variable CRS-FAULT
variable CRS-DATA-H variable CRS-RET-H variable CRS-LOOP-H
variable CRS-DATA-LOW-H
variable CRS-DATA-R
variable CRS-MACHINE-H
variable CRS-CODE
variable CRS-MARK
variable CRS-THROW
variable CRS-BOUNDS

4 constant CRASH-SIGILL
11 constant CRASH-SIGSEGV
: CRASH-SIGBUS ( -- n )  HB-TARGET-LINUX? IF 7 ELSE 10 THEN ;

\ x24 = DATA, x25 = fault address, x11 = PAGE-BYTES, x12 = PAGE-BYTES-1.
\ CRS-CAPCELL is a header offset to read the capacity from, or 0 to use CRS-CAP.
\ A low-guard hit branches to CRS-HIT-LOW, a high-guard hit to CRS-HIT.
: C-CRASH-GUARD-CASE ( -- )
   9 24 CRS-BASE @ LDR,
   9 CRS-NEXT LABEL@ CBZ,
   10 9 7 ANDI,  10 CRS-NEXT LABEL@ CBNZ,
   CRS-CAPCELL @ 0= IF 13 CRS-CAP @ LIT64, ELSE 13 24 CRS-CAPCELL @ LDR, THEN
   13 9 13 ADD,                                  \ high guard starts at base + capacity,
   10 13 12 AND,  10 CRS-NEXT LABEL@ CBNZ,       \ a page boundary
   10 25 13 SUB,
   10 11 CMP,  C-CC CRS-HIT LABEL@ BCOND,
   13 9 12 AND,  13 9 13 SUB,  13 13 11 SUB,     \ low guard: the page under the rounded base
   10 25 13 SUB,
   10 11 CMP,  C-CC CRS-HIT-LOW LABEL@ BCOND,
   CRS-NEXT LABEL@ LBL, ;

\ The routine at CRS-MARK: x9 = the word at the saved lr when that is
\ 4-aligned and lies in the image's text or the code area, whose aligned
\ words are all mapped; 0 otherwise. Clobbers x10..x12.
: C-CRASH-MARK ( -- )
   LBL LBL LBL {: region:label in:label none:label :}
   CRS-MARK LABEL@ LBL,
   C-CRASH-LR>R9
   10 9 3 ANDI,  10 none CBNZ,
   10 LCRASHH LABEL@ ADR,  11 LCRASHH LABEL@ LOFF,  10 10 11 SUB,   \ code offset 0
   9 10 CMP,  C-CC region BCOND,
   11 10 0 ADDI,  11 12 TEXT-SIZE,  10 10 11 ADD,
   9 10 CMP,  C-CC in BCOND,
   region LBL,
   C-CRASH-START>R10
   9 10 CMP,  C-CC none BCOND,
   10 DATA-VA END-CELL + LIT64,  10 10 0 LDR,  9 10 CMP,  C-CS none BCOND,
   in LBL,  9 9 0 LDRW,  RET,
   none LBL,  9 0 MOVZ,  RET, ;

\ x9 = the word at the saved lr, by the routine at CRS-MARK. Clobbers x10..x12
\ and x30.
: C-CRASH-MARK>R9 ( -- )  CRS-MARK LABEL@ BL, ;

\ For a fetch, x3 = the BL that called the primitive when the BLR that
\ jumped is its call of a passed execution token: x29 is the frame record the
\ primitive opened.
: C-CRASH-EXEC>R3 ( -- )
   LBL {: own:label :}
   C-CRASH-MARK>R9  10 EXEC-MARK LIT64,  9 10 CMP,  C-NE own BCOND,
   HB-TARGET-LINUX? IF 10 21 LINUX-MCTX-FP-OFF LDR, ELSE 10 21 MACOS-MCTX-FP-OFF LDR, THEN
   10 10 STACK-ABI:RECORD-LR LDR,  3 10 4 SUBI,
   own LBL, ;

\ x3 = the interrupted pc, x4 = the dictionary's base: FAULT-IN,'s registers,
\ once Habu code faulted.
: C-CRASH-OWNER>R3 ( -- )
   C-CRASH-PC>R9  3 9 0 ADDI,
   C-CRASH-DICT>R10  4 10 0 ADDI, ;

\ The record of a stack's overflow, x3 and x4 as FAULT-IN, reads them.
\ Never returns.
: C-CRASH-GUARD-RECORD ( str -- ) {: msg:str :}
   s" E-STACK-BOUNDS" msg FAULT-OPEN,  FAULT-IN,
   FAULT-RECORD:CRS-HELP$ EXIT-STATUS:STACK-BOUNDS FAULT-STOP, ;

\ x24 = DATA: with a catch frame in HND-CELL, the stack's message stored in
\ the REASON text cells as the kind's and the throw at CRS-BOUNDS; with none,
\ on to the label.
: C-CRASH-BOUNDS ( str label -- ) {: msg:str none:label :}
   A64ICODE:LBL {: text:label :}
   14 24 HND-CELL LDR,  14 none CBZ,
   10 text ADR,  11 msg STR:LEN MOVZ,
   10 24 REASON-ABI:TEXT-A-OFF STR,  11 24 REASON-ABI:TEXT-U-OFF STR,
   CRS-BOUNDS LABEL@ B,
   text msg DATA-AFTER ;

\ Case 5 for the guard page hit at the label, which Habu code hit with
\ FAULT-MARK-CELL clear: the throw, or the record at the report label.
: C-CRASH-GUARD-REPORT ( str label label -- )
   {: msg:str hit:label report:label :}
   hit A64ICODE:LBL,  msg report C-CRASH-BOUNDS
   report A64ICODE:LBL,  C-CRASH-OWNER>R3  msg C-CRASH-GUARD-RECORD ;

\ x14 = the pc the interrupted thread resumes at; sigreturn resumes it there
\ with every other register as the saved context holds it. On macOS x1 and x5
\ still hold the trampoline's infostyle and token. Returns only if sigreturn
\ fails.
: C-CRASH-RESUME ( -- )
   HB-TARGET-LINUX? IF
      14 21 LINUX-MCTX-PC-OFF STR,
      NR-SIGRETURN SYS,                          \ rt_sigreturn reads the frame at the entry sp
      exit
   THEN
   14 21 MACOS-MCTX-PC-OFF STR,
   0 19 0 ADDI,  2 5 0 ADDI,
   NR-SIGRETURN SYS, ;                           \ sigreturn(uctx, infostyle, token)

\ x9 = nonzero if the interrupted sp lies in the signal stack this thread
\ registered, as sigaltstack(NULL, old) answers it; zero when none is. An sp of
\ ss_sp is off it: C-SIGNAL-STACK leaves the thread's own sp there. Not the
\ ucontext's flags: Linux records there the flags the thread registered, never
\ SS_ONSTACK. Writes x0, x9, x10 and the system call's registers; x1, the
\ trampoline's infostyle on macOS, is kept in the frame across the call.
: C-CRASH-ONSTACK>R9 ( -- )
   LBL {: off:label :}
   SP SP SIGSTK-FRAME SUBI,
   1 SP 24 STR,
   0 0 MOVZ,  1 SP 0 ADDI,  NR-SIGALTSTACK SYS,
   1 SP 24 LDR,
   9 0 MOVZ,
   10 SP SIGSTK-FLAGS LDRW,  10 10 SIGSTK-DISABLE ANDI,  10 off CBNZ,
   C-CRASH-SP>R9
   10 SP 0 LDR,  9 9 10 SUB,  9 9 1 SUBI,        \ sp - 1 - ss_sp, unsigned
   10 SP SIGSTK-SIZE LDR,  9 10 CMP,  9 C-CC CSET,
   off LBL,
   SP SP SIGSTK-FRAME ADDI, ;

\ Case 2, from the ucontext, the saved registers, START-CELL and END-CELL,
\ reading through none of the registers but lr, whose bounds C-CRASH-MARK>R9
\ checks: falls through when Habu code faulted and branches to the label when
\ other code did. The signal handlers are the band [LCRASHH, LHANDLERS-END): the
\ trap handler runs off the signal stack with x20 = DATA. Leaves x24 = the
\ saved x20, DATA.
: C-CRASH-HABU-PC ( label -- )
   LBL LBL LBL LBL {: other:label text:label region:label habu:label run:label :}
   C-CRASH-ONSTACK>R9  9 other CBNZ,
   C-CRASH-DATA>R24  24 other CBZ,
   C-CRASH-CODE>R9
   10 LCRASHH LABEL@ ADR,  9 10 CMP,  C-CC text BCOND,
   11 LHANDLERS-END LABEL@ ADR,  9 11 CMP,  C-CC other BCOND,
   text LBL,
   11 LCRASHH LABEL@ LOFF,  10 10 11 SUB,       \ code offset 0
   9 10 CMP,  C-CC region BCOND,
   11 10 0 ADDI,  11 12 TEXT-SIZE,  10 10 11 ADD,
   9 10 CMP,  C-CC habu BCOND,
   region LBL,
   C-CRASH-START>R10
   9 10 CMP,  C-CC other BCOND,
   10 DATA-VA END-CELL + LIT64,  10 10 0 LDR,  9 10 CMP,  C-CS other BCOND,
   habu LBL,
   C-CRASH-PC>R9  9 25 CMP,  C-NE run BCOND,
   C-CRASH-MARK>R9  10 FOREIGN-MARK LIT64,  9 10 CMP,  C-EQ other BCOND,
   run LBL, ;

\ Branch to the label when gettimeofday cannot write the 16 bytes below the
\ interrupted sp. Writes x0, x2, x9 and SYS,'s registers; keeps macOS's x1.
: C-CRASH-NO-ROOM ( label -- ) {: none:label :}
   SP SP 16 SUBI,  1 SP 0 STR,
   C-CRASH-SP>R9  0 9 16 SUBI,  1 0 MOVZ,  2 0 MOVZ,
   NR-GETTIMEOFDAY SYS,
   1 SP 0 LDR,  SP SP 16 ADDI,                   \ ADD, not ADDS: the flags are the call's
   C-CS none BCOND, ;

\ Leaves the saved sp a record of the saved fp and lr, fp it and lr pc + 4, as
\ a call would; a fetch or no room gets none. Clobbers x9..x11 and NO-ROOM's.
: C-CRASH-CALLED ( -- )
   LBL {: fetch:label :}
   C-CRASH-PC>R9  9 25 CMP,  C-EQ fetch BCOND,
   fetch C-CRASH-NO-ROOM
   C-CRASH-PC>R9  9 9 4 ADDI,
   HB-TARGET-LINUX? IF
      10 21 LINUX-MCTX-FP-OFF LDR,  11 21 LINUX-MCTX-LR-OFF LDR,
      9 21 LINUX-MCTX-LR-OFF STR,  9 21 LINUX-MCTX-SP-OFF LDR,
   ELSE
      10 21 MACOS-MCTX-FP-OFF LDR,  11 21 MACOS-MCTX-LR-OFF LDR,
      9 21 MACOS-MCTX-LR-OFF STR,  9 21 MACOS-MCTX-SP-OFF LDR,
   THEN
   9 9 16 SUBI,  10 9 0 STR,  11 9 8 STR,
   HB-TARGET-LINUX? IF
      9 21 LINUX-MCTX-SP-OFF STR,  9 21 LINUX-MCTX-FP-OFF STR,
   ELSE
      9 21 MACOS-MCTX-SP-OFF STR,  9 21 MACOS-MCTX-FP-OFF STR,
   THEN
   fetch LBL, ;

\ Case 1 past the reach test: the throw where Habu code overflowed with
\ FAULT-MARK-CELL clear and a catch frame in HND-CELL, else the record, which
\ names the word only where Habu code faulted, since a pc in C has no word.
: C-CRASH-MACHINE-REPORT ( -- )
   LBL LBL LBL {: at:label in:label report:label :}
   CRS-MACHINE-H LABEL@ LBL,
   at C-CRASH-HABU-PC
   14 24 FAULT-MARK-CELL LDR,  14 in CBNZ,
   CRS-MACHINE$ in C-CRASH-BOUNDS
   at LBL,  C-CRASH-PC>R9  3 9 0 ADDI,  4 0 MOVZ,  report B,
   in LBL,  C-CRASH-OWNER>R3
   report LBL,  CRS-MACHINE$ C-CRASH-GUARD-RECORD ;

\ Case 4: a word reached below the data stack's base -- `dup` on an empty
\ stack, `1 ' W execute` handing a two-cell word one cell, a closed text's xt
\ reaching under its floor. The thread resumes at FLOORREC-CELL's entry, the
\ underdepth throw, as C-CRASH-CALLED leaves it. A zero entry takes case 5 for
\ the data stack, and a sigreturn that comes back its named exit.
: C-CRASH-DATA-RECOVER ( -- )
   CRS-DATA-LOW-H LABEL@ LBL,
   14 24 FLOORREC-CELL LDR,  14 CRS-DATA-H LABEL@ CBZ,
   C-CRASH-CALLED  C-CRASH-RESUME
   CRS-DATA-R LABEL@ B, ;

\ The throw of a fault, x24 = DATA and x25 = the fault address: for a memory
\ fault, case 6's, of MEMORY-FAULT with its kind by the pc, a read or write or
\ a jump, and the address noted in its record; for a stack's overflow, case
\ 1's and case 5's, of STACK-BOUNDS with the kind C-CRASH-BOUNDS stored, the
\ stack's message, and the help. It sets the mark, states the kind's text
\ under k, the number of the throw the fault entry begins, keeps k, the
\ address, the record's code address and its word's record in the FAULT-
\ cells, writes the record from that one scan, which READER-SINK, leaves to the
\ reader of the text that faulted, stores the code in the saved x9 and resumes
\ at the fault entry as C-CRASH-CALLED leaves it. x26 keeps macOS's infostyle
\ across the write, and the record keeps x5, its token.
: C-CRASH-THROW ( bool -- ) {: fault:bool :}
   LBL LBL LBL LBL LBL {: rw:label jump:label put:label own:label none:label :}
   s" a read or write faulted" {: rw-text:str :}
   s" a jump to an address holding no code" {: jump-text:str :}
   fault IF EXIT-STATUS:MEMORY-FAULT ELSE EXIT-STATUS:STACK-BOUNDS THEN {: code:n :}
   fault IF s" E-MEMORY-FAULT" ELSE s" E-STACK-BOUNDS" THEN {: err:str :}
   fault IF s" " ELSE FAULT-RECORD:CRS-HELP$ THEN {: help:str :}
   fault IF rw rw-text DATA-AFTER  jump jump-text DATA-AFTER THEN
   HB-TARGET-LINUX? 0= IF 26 1 0 ADDI, THEN
   14 1 MOVZ,  14 24 FAULT-MARK-CELL STR,
   12 24 THROWS-CELL LDR,  12 12 1 ADDI,
   12 24 FAULT-THROW-CELL STR,  12 24 TEXT-STAMP-CELL STR,  12 24 TEXT-ORIGIN-CELL STR,
   12 code MOVZ,  12 24 REASON-ABI:CODE-OFF STR,
   25 24 FAULT-ADDRESS-CELL STR,
   SINK,  READER-SINK,  err s" " FAULT-BEGIN,
   fault IF
      10 rw ADR,  11 rw-text STR:LEN MOVZ,
      C-CRASH-PC>R9  9 25 CMP,  C-NE put BCOND,
      10 jump ADR,  11 jump-text STR:LEN MOVZ,
      put LBL,
      10 24 REASON-ABI:TEXT-A-OFF STR,  11 24 REASON-ABI:TEXT-U-OFF STR,
   ELSE
      10 24 REASON-ABI:TEXT-A-OFF LDR,  11 24 REASON-ABI:TEXT-U-OFF LDR,
   THEN
   9 17 1 ANDI,  LFAULT-PUT LABEL@ BL,
   fault IF s" address" 25 FAULT-ADDRESS, THEN
   C-CRASH-OWNER>R3
   3 25 CMP,  C-NE own BCOND,
   C-CRASH-LR>R9  3 9 4 SUBI,  C-CRASH-EXEC>R3
   own LBL,
   3 24 FAULT-AT-CELL STR,
   LFAULT-OWNER LABEL@ BL,
   12 0 MOVZ,  7 none CBZ,  12 10 0 ADDI,
   none LBL,  12 24 FAULT-OWNER-CELL STR,
   FAULT-FOUND,
   help FAULT-KEEP,
   10 code MOVZ,
   HB-TARGET-LINUX? IF
      10 21 LINUX-MCTX-X0-OFF 9 8 * + STR,
   ELSE
      10 21 SS-OFF 9 8 * + STR,
   THEN
   C-CRASH-CALLED
   14 LFAULTREC LABEL@ ADR,
   HB-TARGET-LINUX? 0= IF 1 26 0 ADDI, THEN
   C-CRASH-RESUME ;

\ A SIGILL whose pc is a zero word in [CODE:START, CODE:END - 4], every word of
\ which is mapped, as C-CRASH-PC-WORD reads them: x25 = the pc, a fetch's
\ fault address, and on to the fetch's cases; any other SIGILL takes CRS-SKIP
\ and dumps.
: C-CRASH-ZERO-FETCH ( -- )
   C-CRASH-PC>R9
   C-CRASH-START>R10  10 CRS-SKIP LABEL@ CBZ,
   9 10 CMP,  C-CC CRS-SKIP LABEL@ BCOND,
   10 DATA-VA END-CELL + LIT64,  10 10 0 LDR,  10 10 4 SUBI,
   9 10 CMP,  C-HI CRS-SKIP LABEL@ BCOND,
   10 9 0 LDRW,  10 CRS-SKIP LABEL@ CBNZ,
   25 9 0 ADDI,  CRS-CODE LABEL@ B, ;

\ Cases 1 to 6 of the file header's list.
: C-CRASH-STACK-GUARDS ( -- )
   LBL CRS-SKIP !  LBL CRS-FAULT !  LBL CRS-THROW !  LBL CRS-BOUNDS !
   LBL CRS-DATA-H !  LBL CRS-RET-H !  LBL CRS-LOOP-H !  LBL CRS-DATA-LOW-H !
   LBL CRS-DATA-R !  LBL CRS-MACHINE-H !  LBL CRS-CODE !  LBL CRS-MARK !
   \ si_addr only describes a memory fault; a trap or an FPE carries no address.
   20 CRASH-SIGSEGV CMPI,  C-EQ CRS-FAULT LABEL@ BCOND,
   20 CRASH-SIGBUS CMPI,   C-EQ CRS-FAULT LABEL@ BCOND,
   20 CRASH-SIGILL CMPI,   C-NE CRS-SKIP LABEL@ BCOND,
   C-CRASH-ZERO-FETCH
   CRS-FAULT LABEL@ LBL,
   C-CRASH-FAULT-ADDR>R25
   \ The machine stack first, by the interrupted sp alone (stack-abi.f
   \ MACHINE-REACH): it needs no DATA, so it holds in foreign code and on a
   \ thread whose x20 is not a region. A fetch is no stack's. x1 and x5 stay
   \ the trampoline's.
   C-CRASH-PC>R9  9 25 CMP,  C-EQ CRS-CODE LABEL@ BCOND,
   C-CRASH-SP>R9
   11 STACK-ABI:MACHINE-REACH LIT64,
   10 25 9 SUB,  10 10 11 ADD,                   \ fault - sp + reach
   11 11 1 LSLI,
   10 11 CMP,  C-CC CRS-MACHINE-H LABEL@ BCOND,
   CRS-CODE LABEL@ LBL,
   CRS-SKIP LABEL@ C-CRASH-HABU-PC
   14 24 FAULT-MARK-CELL LDR,  14 CRS-SKIP LABEL@ CBNZ,
   C-CRASH-PC>R9  9 25 CMP,  C-EQ CRS-THROW LABEL@ BCOND,   \ a fetch is no stack's
   11 STACK-ABI:PAGE-BYTES LIT64,
   12 STACK-ABI:PAGE-BYTES 1 - LIT64,
   STACK-ABI:BASE-CELL CRS-BASE !  STACK-ABI:CAP-CELL CRS-CAPCELL !
   CRS-DATA-H @ CRS-HIT !  CRS-DATA-LOW-H @ CRS-HIT-LOW !
   LBL CRS-NEXT !  C-CRASH-GUARD-CASE
   STACK-ABI:RETURN-BASE-CELL CRS-BASE !  0 CRS-CAPCELL !
   STACK-ABI:RETURN-BYTES CRS-CAP !
   CRS-RET-H @ CRS-HIT !  CRS-RET-H @ CRS-HIT-LOW !
   LBL CRS-NEXT !  C-CRASH-GUARD-CASE
   STACK-ABI:LOOP-BASE-CELL CRS-BASE !  0 CRS-CAPCELL !
   STACK-ABI:LOOP-BYTES CRS-CAP !
   CRS-LOOP-H @ CRS-HIT !  CRS-LOOP-H @ CRS-HIT-LOW !
   LBL CRS-NEXT !  C-CRASH-GUARD-CASE
   CRS-THROW LABEL@ B,
   C-CRASH-MARK
   C-CRASH-DATA-RECOVER
   CRS-DATA$ CRS-DATA-H LABEL@ CRS-DATA-R LABEL@ C-CRASH-GUARD-REPORT
   CRS-RET$ CRS-RET-H LABEL@ LBL C-CRASH-GUARD-REPORT
   CRS-LOOP$ CRS-LOOP-H LABEL@ LBL C-CRASH-GUARD-REPORT
   C-CRASH-MACHINE-REPORT
   \ A sigreturn that comes back dumps.
   CRS-THROW LABEL@ LBL,  true C-CRASH-THROW  CRS-SKIP LABEL@ B,
   CRS-BOUNDS LABEL@ LBL,  false C-CRASH-THROW
   CRS-SKIP LABEL@ LBL, ;

\ sigaction(x0, the frame at sp, NULL).
: C-SIGACTION-CALL ( -- )
   1 SP 0 ADDI,  2 0 MOVZ,
   HB-TARGET-LINUX? IF 3 CRASH-LINUX-SIGSET-SIZE MOVZ, THEN
   NR-SIGACTION SYS, ;

public
: INSTALL-SIGACT ( n -- )
   0 swap MOVZ,  C-SIGACTION-CALL ;

\ The sigaction frame for the handler in a register and the sa_flags given.
\ Darwin's __sigaction is the handler, sa_tramp, then the u32 sa_mask and the
\ u32 sa_flags: the flags are the high half of the cell at +16.
: C-SIGACTION-FRAME ( n n -- )
   CR-FLAGS !  CR-HANDLER !
   SP SP $40 SUBI,
   CR-HANDLER @ SP 0 STR,
   HB-TARGET-LINUX? IF
      10 CR-FLAGS @ LIT64,  10 SP $8 STR,
      10 0 MOVZ,  10 SP $10 STR,  10 SP $18 STR,
      exit
   THEN
   CR-HANDLER @ SP $8 STR,
   10 CR-FLAGS @ $20 lshift LIT64,  10 SP $10 STR, ;

: C-SIGACTION-FRAME-DONE ( -- )
   SP SP $40 ADDI, ;

\ The frame's sa_mask holds the profiler's SIGALRM, so a crash or trap handler
\ runs with the tick held and the tick lands where the thread resumes: Linux's
\ sigset follows the restorer, Darwin's u32 is the low half of the cell at +16.
: C-SIGACTION-TICK-HELD ( -- )
   10 1 PROF-ABI:SIGALRM 1- lshift LIT64,
   HB-TARGET-LINUX? IF 10 SP $18 STR, exit THEN
   10 SP $10 STRW, ;

private
17 constant DODUMP           \ MADV_DODUMP, include/uapi/asm-generic/mman-common.h

\ Linux: a core takes in the code compiled so far, which the boot marks to be
\ left out with the rest of its region (src/habu/habu1.f REGION-PAIR). It ends
\ at the interrupted code pointer, which lies outside the region where C code
\ was running. It comes before the re-raise a nested fault goes to, so a fault
\ here cannot come back to it. madvise is syscall 233.
: C-CRASH-KEEP-CODE ( -- )
   LBL {: none:label :}
   1 21 LINUX-MCTX-X0-OFF CP 8 * + LDR,
   0 DATA-VA START-CELL + LIT64,  0 0 0 LDR,  1 0 CMP,  C-CC none BCOND,
   10 DATA-VA END-CELL + LIT64,  10 10 0 LDR,  1 10 CMP,  C-CS none BCOND,
   1 1 0 SUB,  2 DODUMP MOVZ,  233 SYS,
   none LBL, ;

\ The end of a reported crash: the process dies by the signal itself, so the
\ parent sees it and a core (when RLIMIT_CORE allows) shows the faulting
\ context. x27 = the signal; on macOS x24 = the trampoline's infostyle and x5
\ its token. SIG_DFL goes in, the signal, which SA_NODEFER left unblocked, is
\ blocked and sent to this thread, where it stays pending, and sigreturn
\ restores the interrupted context and its mask: the signal is delivered at the
\ faulting pc and takes its default action there. Linux rt_sigreturn reads the
\ frame at the entry sp, which every call in the dump and here gives back.
: C-CRASH-RERAISE ( -- )
   CR-RERAISE LABEL@ LBL,
   11 0 MOVZ,  11 0 C-SIGACTION-FRAME            \ handler SIG_DFL, no flags
   0 27 0 ADDI,  C-SIGACTION-CALL
   C-SIGACTION-FRAME-DONE
   27 OS-BLOCK-SELF
   27 OS-RAISE-SELF
   HB-TARGET-LINUX? 0= IF 0 19 0 ADDI,  1 24 0 ADDI,  2 5 0 ADDI, THEN
   NR-SIGRETURN SYS,                             \ macOS: sigreturn(uctx, infostyle, token)
   \ Reached only if sigreturn fails.
   21 C-CRASH-LR>R30
   s" E-SIGRETURN habu: sigreturn failed in the crash handler" EXIT-STATUS:SYSTEM DIE-LINE, ;

\ Case 0: a saved pc in [LCRASHH, LSIGH), the crash handler's own code, goes
\ straight to the re-raise. On macOS x1 is still the trampoline's infostyle.
: C-CRASH-NESTED ( -- )
   LBL {: outside:label :}
   C-CRASH-PC>R9
   10 LCRASHH LABEL@ ADR,  9 10 CMP,  C-CC outside BCOND,
   10 LSIGH LABEL@ ADR,  9 10 CMP,  C-CS outside BCOND,
   HB-TARGET-LINUX? 0= IF 24 1 0 ADDI, THEN
   CR-RERAISE LABEL@ B,
   outside LBL, ;

public
: EMIT-CRASH-HANDLER ( -- )
   LBL {: end:label :}
   s" (CRASH-HANDLER)" LCRASHH LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LCRASHH LABEL@ LBL,
   LBL CR-L1 !  LBL CR-L2 !  LBL CR-RERAISE !
      C-CRASH-ENTRY
      27 20 0 ADDI,                                 \ x27 = the signal; the dump reuses x20
      C-CRASH-MCTX>R21
      C-CRASH-NESTED
      C-CRASH-STACK-GUARDS                          \ cases 2 and 3 fall through
      HB-TARGET-LINUX? 0= IF                        \ x24 = the trampoline's infostyle:
         24 1 0 ADDI,                               \ the dump's writes clobber x1
      THEN
      1 LHDR LABEL@ ADR,  0 2 MOVZ,  2 CRHL @ MOVZ,  NR-WRITE SYS,
      9 20 0 ADDI,  LHEX LABEL@ BL,
      20 0 MOVZ,
      CR-L1 LABEL@ LBL,  20 $1D CMPI,  C-GE CR-L2 LABEL@ BCOND,
         C-CRASH-XREG>R9  LHEX LABEL@ BL,
         20 20 1 ADDI,  CR-L1 LABEL@ B,
      CR-L2 LABEL@ LBL,
      C-CRASH-PRINT-REGS
      C-CRASH-PC-8
      C-CRASH-PC-4
      C-CRASH-PC0
      C-CRASH-PC+4
      HB-TARGET-LINUX? IF C-CRASH-KEEP-CODE THEN
      C-CRASH-RERAISE
   end LBL,
   LHDR A64ICODE:LABEL@  CRH CRHL @ >str A64ICODE:DATA-AFTER
   A64ICODE:DATA-AFTER, ;

\ The caller loads x11 with the handler's address: src/arch/arm64/boot.f
\ STACKS, reaches it from the text base through TEXT-AT,.
: G-INSTALL-CRASH-X11 ( -- )                     \ x11 = the crash handler's address
   11 SIGACT-SIGINFO SIGACT-ONSTACK or SIGACT-NODEFER or C-SIGACTION-FRAME
   C-SIGACTION-TICK-HELD
   HB-TARGET-LINUX? IF
      4 INSTALL-SIGACT  5 INSTALL-SIGACT  7 INSTALL-SIGACT  8 INSTALL-SIGACT  11 INSTALL-SIGACT
   ELSE
      4 INSTALL-SIGACT  5 INSTALL-SIGACT  8 INSTALL-SIGACT  10 INSTALL-SIGACT  11 INSTALL-SIGACT
   THEN
   C-SIGACTION-FRAME-DONE ;

private
\ A machine-stack overflow faults with sp in the kernel's guard, where no signal
\ frame fits: without an alternate stack the handler never runs and the kernel
\ kills the process unnamed. So the handler is installed SA_ONSTACK, and every
\ thread that runs Habu code registers its own alternate stack before it can
\ overflow, carved off its machine stack (stack-abi.f SIGNAL-BYTES): the
\ engine's and a linked product's start-up (src/arch/arm64/boot.f
\ ENTRY,), a task's thread (habu1.f BTASK-ENTRY) and a
\ thread C started, at the callback that brings it into Habu code (habu1.f
\ BCALLBACK-THUNK). The profiler's SA_ONSTACK handler runs on the same one.
\
\ Each of the three writes x0, x1, x12 and the system call's own registers, and
\ nothing else on the paths that return, and holds no BL and no ADR into x9.

public
\ sp drops SIGNAL-BYTES and the band above it is registered. A rejected
\ registration is named and fatal: the handler would run on the interrupted
\ stack, and a machine-stack overflow would die unnamed again.
: C-SIGNAL-STACK ( -- )
   LBL {: ok:label :}
   SP SP STACK-ABI:SIGNAL-BYTES SUBI-4K,
   SP SP SIGSTK-FRAME SUBI,
   12 0 MOVZ,  12 SP SIGSTK-FLAGS STR,
   12 STACK-ABI:SIGNAL-BYTES LIT64,  12 SP SIGSTK-SIZE STR,
   12 SP SIGSTK-FRAME ADDI,  12 SP 0 STR,             \ ss_sp: the band, right above this frame
   0 SP 0 ADDI,  1 0 MOVZ,  NR-SIGALTSTACK SYS,
   SP SP SIGSTK-FRAME ADDI,                           \ ADD, not ADDS: the flags are the call's
   C-CC ok BCOND,
      s" hb: registering the signal stack failed (sigaltstack)"
      EXIT-STATUS:SYSTEM DIE-LINE,
   ok LBL, ;

\ The way out of the code that registered: SS_DISABLE, then the caller gives
\ the band back. Its result goes unchecked because it cannot fail off the
\ alternate stack: the one failure of a well-formed disable is a thread running
\ on its alternate stack, and sp is below the band.
: C-SIGNAL-STACK-OFF ( -- )
   SP SP SIGSTK-FRAME SUBI,
   12 SIGSTK-DISABLE MOVZ,  12 SP SIGSTK-FLAGS STR,
   0 SP 0 ADDI,  1 0 MOVZ,  NR-SIGALTSTACK SYS,
   SP SP SIGSTK-FRAME ADDI, ;

\ x12 = nonzero when this thread has no alternate stack registered: the query
\ sigaltstack(NULL, old) answers SS_DISABLE in old's flags. A query cannot be
\ rejected: its one error is an unwritable buffer, and the buffer is this frame.
: C-SIGNAL-STACK-ABSENT>R12 ( -- )
   SP SP SIGSTK-FRAME SUBI,
   0 0 MOVZ,  1 SP 0 ADDI,  NR-SIGALTSTACK SYS,
   12 SP SIGSTK-FLAGS LDRW,                           \ ss_flags is an int
   12 12 SIGSTK-DISABLE ANDI,
   SP SP SIGSTK-FRAME ADDI, ;

\ x(reg) = the absolute address of the main DATA's word at offset off.
: ABI-WORD, ( n n -- ) {: reg:n off:n :}
   reg DATA-VA off + A64ICODE:LIT64, ;

\ LSIGH: the async-signal-safe stub a program installs through sigaction to get
\ a signal on a file descriptor. No Forth word is async-signal-safe, so this is
\ machine code. It counts itself in the in-flight word for as long as it runs,
\ so a release waits it out, and writes the four-byte signal number to the fd
\ word's descriptor with one write syscall only while the stubbed word has bit
\ sig-1 set and the fd word is nonzero. Otherwise it sends the signal to the
\ process again, which takes the disposition then in force: a clear bit, or a
\ zero fd word, says that is no longer this stub.
\
\ IT IS AN ORDINARY `void (int)` sa_handler, installed through libc sigaction,
\ whose trampoline passes the number in x0 on Linux and macOS alike. The crash
\ handler is the raw sa_tramp and reads it from x2 on macOS (C-CRASH-ENTRY).
\
\ IT READS THE WORDS BY THEIR ABSOLUTE ADDRESS, never as `XREG-RBASE <off>`: it
\ runs on whichever thread the kernel picks, whose x20 is its own task region,
\ so the offset form would read a different word per task and zero on a new one.
\ DATA-VA is fixed (src/habu/layout.f package SIGNAL-ABI).
\
\ IT COSTS THE INTERRUPTED CONTEXT x0 to x3, the registers SYS, uses, the flags
\ and sixteen bytes below its sp, and touches no Forth state but the three
\ words (no task cell, dictionary or VM stack), so a program can carry it
\ through any point of its execution. The count's add is LDADDAL into x1, never xzr: with xzr it is
\ STADDL, which has no acquire, and the loads after it could pass it.
\
\ THE WRITE IS FOUR BYTES AND ITS RESULT IS IGNORED. Four bytes is under
\ PIPE_BUF, so a pipe takes it whole or not at all: a reader that falls behind
\ loses whole signals, never framing. The CALLER makes the write end
\ non-blocking: a blocking write into a full pipe would stall the thread the
\ signal landed on.
: EMIT-SIGNAL-HANDLER ( -- )
   A64ICODE:LBL {: end:label :}
   s" (SIGNAL-STUB)" LSIGH A64ICODE:LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LSIGH A64ICODE:LABEL@ A64ICODE:LBL,
   A64ICODE:LBL A64ICODE:LBL {: resend:label done:label :}
   A64ICODE:SP A64ICODE:SP $10 A64ICODE:SUBI,
   0 A64ICODE:SP 0 A64ICODE:STR,                                   \ the four low bytes ARE the number the fd receives
   2 SIGNAL-ABI:FLIGHT-CELL ABI-WORD,
   1 1 A64ICODE:MOVZ,  1 1 2 A64ICODE:LDADDAL,
   3 SIGNAL-ABI:STUBBED-CELL ABI-WORD,
   1 3 0 A64ICODE:LDR,  2 0 1 A64ICODE:SUBI,  1 1 2 A64ICODE:LSRV,  1 1 1 A64ICODE:ANDI,
   1 resend A64ICODE:CBZ,
   3 SIGNAL-ABI:FD-CELL ABI-WORD,
   0 3 0 A64ICODE:LDR,
   0 resend A64ICODE:CBZ,
   1 A64ICODE:SP 0 A64ICODE:ADDI,  2 4 A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
   done A64ICODE:B,
   resend A64ICODE:LBL,
   SYSCALL:NR-GETPID SYSCALL:SYS,
   1 A64ICODE:SP 0 A64ICODE:LDR,  2 1 A64ICODE:MOVZ,  SYSCALL:NR-KILL SYSCALL:SYS,     \ x2: macOS's kill takes posix, as libc's 1
   done A64ICODE:LBL,
   2 SIGNAL-ABI:FLIGHT-CELL ABI-WORD,
   1 0 A64ICODE:MOVN,  1 1 2 A64ICODE:LDADDAL,
   A64ICODE:SP A64ICODE:SP $10 A64ICODE:ADDI,  A64ICODE:RET,
   end A64ICODE:LBL, ;

private
\ The sample entry's frame: the mcontext, then on macOS the trampoline's
\ ucontext, infostyle and token for sigreturn, then the data stack the sampler
\ and the limit word run on: 64 cells, the kernel's signal frame right above.
32 constant SAMPLE-SAVE
512 constant SAMPLE-DS
SAMPLE-SAVE SAMPLE-DS + constant SAMPLE-FRAME

\ x21 = the mcontext, saved at [sp]. Linux enters with the ucontext in x2; the
\ macOS trampoline passes (catcher, style, sig, info, uctx, token) in x0..x5.
: C-SAMPLE-SAVE ( -- )
   HB-TARGET-LINUX? IF 21 2 LINUX-UC-MCTX-OFF ADDI,  21 SP 0 STR,  exit THEN
   21 4 MCTX-OFF LDR,  21 SP 0 STR,
   4 SP 8 STR,  1 SP 16 STR,  5 SP 24 STR, ;

\ rd = the interrupted context's x<n>, read from the mcontext x21 points at.
: C-SAMPLE-CTX-X>R ( n n -- ) {: x:n rd:n :}
   HB-TARGET-LINUX? IF rd 21 LINUX-MCTX-X0-OFF x 8 * + LDR,  exit THEN
   rd 21 SS-OFF x 8 * + LDR, ;

\ Linux rt_sigreturn reads the frame at the entry sp; macOS takes sigreturn(uctx,
\ infostyle, token).
: C-SAMPLE-RETURN ( -- )
   HB-TARGET-LINUX? 0= IF 0 SP 8 LDR,  1 SP 16 LDR,  2 SP 24 LDR, THEN
   SP SP SAMPLE-FRAME ADDI,
   NR-SIGRETURN SYS,  BRK, ;

public
\ LSAMPLEH, the profiler's SIGALRM entry. x20 is zero under the sampler, so a
\ region read faults; its true must mean the saved x20 is DATA, for the limit
\ word. A sample in a throw's switch passes the staged pc, x30 and x29.
: EMIT-SAMPLE-ENTRY ( -- )
   LBL LBL LBL LBL {: leave:label limit:label end:label kept:label :}
   s" (SAMPLE-ENTRY)" LSAMPLEH LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LSAMPLEH LABEL@ LBL,
   SP SP SAMPLE-FRAME SUBI,
   C-SAMPLE-SAVE
   XDS SP SAMPLE-SAVE ADDI,
   C-CRASH-PC>R9  9 XDS 8 STRPOST,
   31 9 C-SAMPLE-CTX-X>R  9 XDS 8 STRPOST,
   30 9 C-SAMPLE-CTX-X>R  9 XDS 8 STRPOST,
   29 9 C-SAMPLE-CTX-X>R  9 XDS 8 STRPOST,
   XREG-RBASE 9 C-SAMPLE-CTX-X>R  9 XDS 8 STRPOST,
   DBASE 9 C-SAMPLE-CTX-X>R  9 XDS 8 STRPOST,
   9 SP SAMPLE-SAVE LDR,
   10 LSWITCH LABEL@ ADR,  9 10 CMP,  C-CC kept BCOND,
   10 LSWITCHED LABEL@ ADR,  9 10 CMP,  C-CS kept BCOND,
   SWITCH-PC 9 C-SAMPLE-CTX-X>R  9 SP SAMPLE-SAVE STR,
   SWITCH-LINK 9 C-SAMPLE-CTX-X>R  9 SP SAMPLE-SAVE 16 + STR,
   SWITCH-FP 9 C-SAMPLE-CTX-X>R  9 SP SAMPLE-SAVE 24 + STR,
   kept LBL,
   XREG-RBASE 0 MOVZ,
   9 PROVIDED-XT:SAMPLE-CELL ABI-WORD,  9 9 0 LDR,
   9 leave CBZ,
   9 BLR,
   9 XDS -8 LDRPRE,
   9 limit CBNZ,
   leave LBL,  C-SAMPLE-RETURN
   limit LBL,
   21 SP 0 LDR,  XREG-RBASE XREG-RBASE C-SAMPLE-CTX-X>R
   9 PROVIDED-XT:LIMIT-CELL ABI-WORD,  9 9 0 LDR,
   9 BLR,  BRK,
   end LBL, ;

: BSAMPLE-SIGNAL ( -- )
   9 LSAMPLEH LABEL@ ADR,
   9 HB-TARGET-LINUX? IF PROF-ABI:LINUX-SA-PROF-FLAGS
   ELSE PROF-ABI:MACOS-SA-PROF-FLAGS THEN C-SIGACTION-FRAME
   PROF-ABI:SIGALRM INSTALL-SIGACT
   C-SIGACTION-FRAME-DONE ;
;package

;using
;using
;using
;using
