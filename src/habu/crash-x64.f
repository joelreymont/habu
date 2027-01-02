\ crash-x64.f - the x86-64 fault records and die lines, package X64CRASH: the
\ twin of src/habu/crash.f's emitters over package FAULT-RECORD's texts. A site emits
\ FAULT-OPEN,, any notes, then FAULT-STOP, or FAULT-KEEP,. Of each part's texts,
\ the run writes the one r10, the record's sink, picks: its low bit is set for
\ JSON and the rest is the descriptor the record goes to, 0 for none. The record
\ grows in a FAULT-FRAME on rsp from r9, its start, at the cursor r8, and is
\ written when it fills and at the record's end. It uses no region and
\ no VM stack and writes rax, rcx, rdx, rsi, rdi and r8..r11, no other register:
\ rbx, rbp and r12..r15 survive. Its pushes go below the frame, so a register a
\ part takes is pushed first and may be any register that holds the value when
\ the part is emitted.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/fault-record.f
require src/habu/primitive-registry.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
[then]
require src/os/fixed-layout.f

package X64CRASH
using X64ASM
using X64CODE
using FAULT-RECORD
using FIXED-LAYOUT   \ the guard

2 constant STDERR

\ The routines' labels.
variable PUT-CELL
variable OWNER-CELL
variable DEC-CELL
: PUT-LBL ( -- label ) PUT-CELL @ >LABEL ;
: OWNER-LBL ( -- label ) OWNER-CELL @ >LABEL ;
: DEC-LBL ( -- label ) DEC-CELL @ >LABEL ;

: CUR-REG ( -- r64 ) R8 ;
: FRAME-REG ( -- r64 ) R9 ;
: SINK-REG ( -- r64 ) R10 ;

: MOV, ( r64 r64 -- ) ASM-SINK ENC-MOV-RR ;
: LOAD, ( r64 mem -- ) ASM-SINK ENC-MOV-RM ;
: TEST, ( r64 -- ) dup ASM-SINK ENC-TEST-RR ;
: CMP8, ( r64 n -- ) >IMM8 ASM-SINK ENC-CMP-RI8 ;
: ADD8, ( r64 n -- ) >IMM8 ASM-SINK ENC-ADD-RI8 ;
: PUSH, ( r64 -- ) ASM-SINK ENC-PUSH ;
: POP, ( r64 -- ) ASM-SINK ENC-POP ;

\ [r8] = the register's low byte, r8 one past it.
: PUT-BYTE, ( r64 -- ) {: r:r64 :}
   r R64>N >R8 CUR-REG MEM-AT ASM-SINK ENC-MOV8-MR
   CUR-REG ASM-SINK ENC-INC ;
\ [r8] = the byte n, through r11.
: PUT-CHAR, ( n -- )  R11 swap IMM32,  R11 PUT-BYTE, ;

\ Writes [r9, r8) to the sink's descriptor and empties the frame. rax, rcx, rdx,
\ rsi and rdi are saved across the write; clobbers r11.
: FLUSH, ( -- )
   LBL {: none:label :}
   RAX PUSH,  RCX PUSH,  RDX PUSH,  RSI PUSH,  RDI PUSH,
   RDI SINK-REG MOV,  RDI 1 >IMM8 ASM-SINK ENC-SHR-RI8  RDI TEST,  C-E none JCC,
   RSI FRAME-REG MOV,
   RDX CUR-REG MOV,  RDX FRAME-REG ASM-SINK ENC-SUB-RR
   OS-WRITE,
   none LBL,
   CUR-REG FRAME-REG MOV,
   RDI POP,  RSI POP,  RDX POP,  RCX POP,  RAX POP, ;

\ FLUSH, when fewer than n bytes of the frame are free. Clobbers r11.
: FLUSH-BELOW, ( n -- ) {: room:n :}
   LBL {: fits:label :}
   R11 CUR-REG MOV,  R11 FRAME-REG ASM-SINK ENC-SUB-RR
   R11 FAULT-FRAME room - >IMM32 ASM-SINK ENC-CMP-RI32  C-BE fits JCC,
   FLUSH,
   fits LBL, ;

\ r10 = the sink where REJECTION's records go: a check's JSON descriptor, else
\ fd 2 in the form the program set. Clobbers r11.
: SINK, ( -- )
   LBL LBL {: own:label done:label :}
   R11 FIXED-LAYOUT:DATA-VA IMM64,
   SINK-REG R11 REJECTION-OUT-CELL MEM-OFF LOAD,  SINK-REG TEST,  C-E own JCC,
   SINK-REG SINK-REG ASM-SINK ENC-ADD-RR  SINK-REG ASM-SINK ENC-DEC   \ the cell holds the descriptor + 1
   done JMP,
   own LBL,
   SINK-REG R11 REJECTION-JSON-CELL MEM-OFF LOAD,
   SINK-REG 1 >IMM8 ASM-SINK ENC-AND-RI8  SINK-REG STDERR 1 lshift ADD8,
   done LBL, ;

\ With r = a thread's DATA and its catch frame the text reader's, the record
\ goes nowhere and READER-CATCH-CELL is zeroed, which has the reader write it.
\ In a check that writes JSON it goes nowhere whichever frame it is, as the
\ reader writes what reaches it. Clobbers r11.
: READER-SINK, ( r64 -- ) {: r:r64 :}
   LBL LBL {: none:label kept:label :}
   R11 r READER-CATCH-CELL MEM-OFF LOAD,  R11 TEST,  C-E kept JCC,
   R11 FIXED-LAYOUT:DATA-VA IMM64,
   R11 R11 REJECTION-OUT-CELL MEM-OFF LOAD,  R11 TEST,  C-NE none JCC,
   R11 r READER-CATCH-CELL MEM-OFF LOAD,
   R11 r HND-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-NE kept JCC,
   R11 ZERO-REG,  R11 r READER-CATCH-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   none LBL,  SINK-REG 1 >IMM8 ASM-SINK ENC-AND-RI8
   kept LBL, ;

\ rdi = nonzero when the record is JSON, for PUT.
: ESCAPED, ( -- )
   RDI SINK-REG MOV,  RDI 1 >IMM8 ASM-SINK ENC-AND-RI8 ;

\ Writes the prose or the JSON text as r10 says, then empties both.
: PIECE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: prose:label json:label put:label :}
   FAULT-RECORD:FAULT-PROSE$ {: p:str :}
   FAULT-RECORD:FAULT-JSON$ {: j:str :}
   prose p X64CODE:DATA-AFTER  json j X64CODE:DATA-AFTER
   X64ASM:RSI prose X64CODE:MOVABS,  X64ASM:RDX p STR:LEN IMM32,
   SINK-REG 1 X64ASM:>IMM32 X64CODE:ASM-SINK X64ASM:ENC-TEST-RI32  X64ASM:C-E put X64CODE:JCC,
   X64ASM:RSI json X64CODE:MOVABS,  X64ASM:RDX j STR:LEN IMM32,
   put X64CODE:LBL,  X64ASM:RDI ZERO-REG,  PUT-LBL X64CODE:CALL,
   FAULT-RECORD:FAULT-EMPTY ;

\ rax's 16 hex digits at the cursor, most significant first. Clobbers rax,
\ rcx, rdx and r11.
: HEX, ( -- )
   LBL LBL {: next:label digit:label :}
   16 FLUSH-BELOW,
   RCX CUR-REG 16 MEM-OFF ASM-SINK ENC-LEA
   next LBL,
      RDX RAX MOV,  RDX $F >IMM8 ASM-SINK ENC-AND-RI8  RDX $30 ADD8,
      RDX $39 CMP8,  C-BE digit JCC,  RDX $27 ADD8,
      digit LBL,
      RCX ASM-SINK ENC-DEC
      RDX R64>N >R8 RCX MEM-AT ASM-SINK ENC-MOV8-MR
      RAX 4 >IMM8 ASM-SINK ENC-SHR-RI8
      RCX CUR-REG ASM-SINK ENC-CMP-RR  C-NE next JCC,
   CUR-REG 16 ADD8, ;

\ PUT ( rsi = text, rdx = its length, rdi = nonzero to escape it as a JSON
\ string's content ): the text at the cursor, inside a frame record, since a
\ flush pushes. Clobbers rax, rcx, rsi, rdx and r11; rdi survives.
: EMIT-FAULT-PUT ( -- )
   LBL LBL LBL LBL LBL {: next:label plain:label pair:label low:label done:label :}
   PUT-LBL LBL,  X64RT:RECORD-OPEN,
   next LBL,
      RDX TEST,  C-E done JCC,
      6 FLUSH-BELOW,
      RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
      RSI ASM-SINK ENC-INC  RDX ASM-SINK ENC-DEC
      RDI TEST,  C-E plain JCC,
      RCX RAX MOV,                              \ rcx = the byte after the backslash
      RAX $22 CMP8,  C-E pair JCC,
      RAX $5C CMP8,  C-E pair JCC,
      RCX $6E IMM32,  RAX $0A CMP8,  C-E pair JCC,
      RCX $72 IMM32,  RAX $0D CMP8,  C-E pair JCC,
      RCX $74 IMM32,  RAX $09 CMP8,  C-E pair JCC,
      RAX $20 CMP8,  C-AE plain JCC,
      $5C PUT-CHAR,  $75 PUT-CHAR,  $30 PUT-CHAR,  $30 PUT-CHAR,
      RCX RAX MOV,  RCX 4 >IMM8 ASM-SINK ENC-SHR-RI8  RCX $30 ADD8,  RCX PUT-BYTE,
      RCX RAX MOV,  RCX $F >IMM8 ASM-SINK ENC-AND-RI8  RCX $30 ADD8,
      RCX $39 CMP8,  C-BE low JCC,  RCX 7 ADD8,
      low LBL,  RCX PUT-BYTE,  next JMP,
   pair LBL,  $5C PUT-CHAR,  RCX PUT-BYTE,  next JMP,
   plain LBL,  RAX PUT-BYTE,  next JMP,
   done LBL,  X64RT:RECORD-CLOSE,  RET, ;

\ OWNER ( rdi = an address, rsi = the dictionary's base or 0 -- rsi = the name of
\ the word whose code holds the address, 0 for none, rdx = its length, rcx = its
\ record while rsi is nonzero ): layout.f DREC's scan of the records, which a live
\ one answers before a retired one whose code it reuses. On Windows the slot
\ that ends it may lie on an uncommitted page: the read raises a fault of its
\ own, also inside the crash handler, and boot.f's vectored handler, which takes
\ a fault in DATA before any row reads the thread, commits the page and resumes
\ the scan. Package rows hold wordlist ids where a word's span is. Clobbers rax,
\ r11 and, with no word, rcx and rdx; rdi survives.
: EMIT-FAULT-OWNER ( -- )
   LBL LBL LBL LBL LBL {: scan:label code:label next:label hit:label none:label :}
   LBL LBL {: inline:label written:label :}
   OWNER-LBL LBL,
   RSI TEST,  C-E none JCC,
   RDX FIXED-LAYOUT:DATA-VA NDICT-HW-CELL + IMM64,  RDX RDX MEM-AT LOAD,
   RDX RDX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RDX RSI ASM-SINK ENC-ADD-RR                  \ rdx = the slot at the high-water
   RCX RSI MOV,
   scan LBL,
      RAX RCX 16 MEM-OFF LOAD,  RAX TEST,  C-NE written JCC,
      RCX RDX ASM-SINK ENC-CMP-RR  C-B next JCC,  none JMP,
   written LBL,
      RAX RCX DICT-WORDLIST-SLOT CELL * MEM-OFF LOAD,
      RAX TEST,  C-NS code JCC,
      RAX WL:RETIRED CMP8,  C-NE next JCC,
   code LBL,
      RAX RCX MEM-AT LOAD,  RDI RAX ASM-SINK ENC-CMP-RR  C-B next JCC,
      R11 RCX CELL MEM-OFF LOAD,                \ the code's byte count
      RAX R11 ASM-SINK ENC-ADD-RR  RDI RAX ASM-SINK ENC-CMP-RR  C-B hit JCC,
   next LBL,
      RCX DREC ADD8,  scan JMP,
   hit LBL,
      RAX RCX 16 MEM-OFF LOAD,
      RSI RCX 24 MEM-OFF ASM-SINK ENC-LEA
      R11 DNAME-EXT IMM64,  RAX R11 ASM-SINK ENC-TEST-RR  C-E inline JCC,
      RSI RCX 24 MEM-OFF LOAD,
      inline LBL,
      R11 DNAME-LEN-MASK IMM64,  RAX R11 ASM-SINK ENC-AND-RR  RDX RAX MOV,
      RET,
   none LBL,  RSI ZERO-REG,  RET, ;

\ DEC ( rax = a signed number ): its decimal digits at the cursor, a minus
\ first when it is negative, inside a frame record, since a flush pushes.
\ Clobbers rax, rcx, rdx, rsi, rdi and r11.
: EMIT-FAULT-DEC ( -- )
   LBL LBL LBL {: pos:label count:label digit:label :}
   DEC-LBL LBL,  X64RT:RECORD-OPEN,
   21 FLUSH-BELOW,
   RAX TEST,  C-NS pos JCC,
   $2D PUT-CHAR,  RAX ASM-SINK ENC-NEG           \ unsigned from here
   pos LBL,
   RSI RAX MOV,  RCX 10 IMM32,  RDI ZERO-REG,
   count LBL,
      RDI ASM-SINK ENC-INC  RDX ZERO-REG,  RCX ASM-SINK ENC-DIV
      RAX TEST,  C-NE count JCC,
   CUR-REG RDI ASM-SINK ENC-ADD-RR  RDI CUR-REG MOV,  RAX RSI MOV,
   digit LBL,
      RDX ZERO-REG,  RCX ASM-SINK ENC-DIV  RDX $30 ADD8,
      RDI ASM-SINK ENC-DEC  RDX R64>N >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
      RAX TEST,  C-NE digit JCC,
   X64RT:RECORD-CLOSE,  RET, ;

\ The die line's text room in the frame: the rest holds " 0x", 16 hex digits,
\ " lr 0x", 16 hex digits and the newline.
FAULT-FRAME 42 - constant DIE-LINE-ROOM

variable DIE-CELL
: DIE-LBL ( -- label ) DIE-CELL @ >LABEL ;

\ DIE ( rdi = the exit status, rsi = the text, 1 to DIE-LINE-ROOM bytes, rdx =
\ its length, rax = a value, rcx = nonzero to print it ): entered by a jump, so
\ the qword at rsp is the lr it prints, and the frame record it opens there
\ names that lr's word to its calls. Writes `<text>[ <rax>] lr <lr>`, each
\ `0x` and 16 hex digits, and a newline to fd 2 in one write, then exits.
: EMIT-DIE-LINE ( -- )
   LBL {: bare:label :}
   DIE-LBL LBL,  X64RT:RECORD-OPEN,
   R12 RDI MOV,  SINK-REG STDERR 1 lshift IMM32,
   RSP FAULT-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   FRAME-REG RSP MOV,  CUR-REG RSP MOV,
   RAX PUSH,  RCX PUSH,
   RDI ZERO-REG,  PUT-LBL CALL,
   RCX POP,  RAX POP,
   RCX TEST,  C-E bare JCC,
   $20 PUT-CHAR,  $30 PUT-CHAR,  $78 PUT-CHAR,  HEX,
   bare LBL,
   $20 PUT-CHAR,  $6C PUT-CHAR,  $72 PUT-CHAR,  $20 PUT-CHAR,
   $30 PUT-CHAR,  $78 PUT-CHAR,
   RAX FRAME-REG FAULT-FRAME CELL + MEM-OFF LOAD,  HEX,
   $A PUT-CHAR,
   FLUSH,
   RDI R12 MOV,  OS-EXIT, ;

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

: DIE-LINE-SITE, ( str n n bool -- )
   X64CODE:LBL {: t:str status:n flag:n leaving:bool msg:label :}
   t STR:LEN {: u:n :}
   u 0= u DIE-LINE-ROOM > or IF t BAD-DIE-TEXT THEN
   X64ASM:RDI status IMM32,  X64ASM:RSI msg X64CODE:MOVABS,  X64ASM:RDX u IMM32,  X64ASM:RCX flag IMM32,
   leaving IF X64CODE:ASM-SINK X64ASM:ENC-LEAVE THEN
   DIE-LBL X64CODE:JMP,
   msg t X64CODE:DATA-AFTER ;

: VALUE-TO-RAX, ( X64ASM:r64 -- ) {: reg:X64ASM:r64 :}
   reg X64ASM:R64>N X64ASM:RAX X64ASM:R64>N <> IF X64ASM:RAX reg MOV, THEN ;

public
\ A jump to DIE with the text and the exit status. The caller places its own
\ label before it, and rsp where its qword is the lr.
: DIE-LINE, ( str n -- )  0 false DIE-LINE-SITE, ;

\ DIE-LINE, that also prints the register's value; the register is copied
\ first, so it may be any of rax, rcx, rdx, rsi and rdi.
: DIE-LINE-VALUE, ( str n X64ASM:r64 -- )
   {: t:str status:n reg:X64ASM:r64 :}
   reg VALUE-TO-RAX,  t status 1 false DIE-LINE-SITE, ;

\ DIE-LINE, from inside a frame record: the record closes (leave) just before
\ the jump, so the lr at [rsp] is the record's return address.
: DIE-LINE-LEAVE, ( str n -- )  0 true DIE-LINE-SITE, ;

\ DIE-LINE-VALUE, from inside a frame record, as DIE-LINE-LEAVE, closes it.
: DIE-LINE-VALUE-LEAVE, ( str n X64ASM:r64 -- )
   {: t:str status:n reg:X64ASM:r64 :}
   reg VALUE-TO-RAX,  t status 1 true DIE-LINE-SITE, ;

private
\ Opens a record with its code and message in the sink r10: rsp drops
\ FAULT-FRAME, r9 = its start and r8 the cursor.
: FAULT-BEGIN, ( str str -- FAULT-RECORD:record )
   FAULT-OPEN
   RSP FAULT-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   FRAME-REG RSP MOV,  CUR-REG RSP MOV,
   PIECE, ;

public
\ FAULT-BEGIN, in the sink SINK, finds.
: FAULT-OPEN, ( str str -- FAULT-RECORD:record )  SINK,  FAULT-BEGIN, ;

\ FAULT-OPEN, for a fault thrown in the thread whose DATA is in the register,
\ which is not r10 or r11, by READER-SINK,'s rule.
: FAULT-OPEN-THROWN, ( str str X64ASM:r64 -- FAULT-RECORD:record )
   {: r:X64ASM:r64 :}  SINK,  r READER-SINK,  FAULT-BEGIN, ;

\ The text at rsi, rdx bytes, in the open part, escaped for a JSON record.
\ Clobbers rax, rcx, rsi, rdx, rdi and r11.
: FAULT-PUT, ( FAULT-RECORD:record -- FAULT-RECORD:record )
   ESCAPED,  PUT-LBL CALL, ;

\ Note `in`: the word whose code holds the address in rdi, read from the
\ records at rsi; rsi = 0 when the site cannot trust the dictionary. With no
\ such word, note `at` and the address. Leaves rcx = that word's record, 0 for
\ none, from the same scan.
: FAULT-IN, ( FAULT-RECORD:record -- FAULT-RECORD:record )
   LBL LBL {: at:label done:label :}
   FAULT-IN {: was:n :}
   OWNER-LBL CALL,
   RSI TEST,  C-E at JCC,
   RCX PUSH,  RSI PUSH,  RDX PUSH,
   PIECE,
   RDX POP,  RSI POP,  ESCAPED,  PUT-LBL CALL,
   done JMP,
   at LBL,
   RSI PUSH,  RDI PUSH,
   was FAULT-AT  PIECE,
   RAX POP,  HEX,
   done LBL,
   RCX POP, ;

\ A note with the register's value in decimal.
: FAULT-NUMBER, ( FAULT-RECORD:record str X64ASM:r64 -- FAULT-RECORD:record )
   {: k:str r:X64ASM:r64 :}
   r PUSH,
   k FAULT-RECORD:NOTE+  PIECE,
   X64ASM:RAX POP,  DEC-LBL X64CODE:CALL, ;

\ A note with the address in the register, `0x` and 16 hex digits.
: FAULT-ADDRESS, ( FAULT-RECORD:record str X64ASM:r64 -- FAULT-RECORD:record )
   {: k:str r:X64ASM:r64 :}
   r PUSH,
   k FAULT-RECORD:FAULT-ADDRESS  PIECE,
   X64ASM:RAX POP,  HEX, ;

\ Ends the record with its help and exits with the status.
: FAULT-STOP, ( FAULT-RECORD:record str n -- )
   {: h:str status:n :}
   h FAULT-RECORD:FAULT-STOP
   PIECE,  FLUSH,
   RDI status IMM32,  OS-EXIT, ;

\ Ends the record with its help, none for an empty text, and returns, rsp as
\ FAULT-OPEN, found it.
: FAULT-KEEP, ( FAULT-RECORD:record str -- )
   FAULT-KEEP
   PIECE,  FLUSH,
   RSP FAULT-FRAME >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ Makes the routines' labels: a site emitted after it in the stream reaches the
\ routines, which EMIT-FAULT-RECORD emits.
: LABELS ( -- )
   LBL PUT-CELL !  LBL OWNER-CELL !  LBL DEC-CELL !  LBL DIE-CELL ! ;

\ Emits the routines, the die line's included, where no control falls in:
\ each a record of its own, named after its crash.f twin's label.
: EMIT-FAULT-RECORD ( -- )
   LBL {: end:label :}
   s" (FAULT-PUT)" PUT-LBL LABEL>N OWNER-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FAULT-OWNER)" OWNER-LBL LABEL>N DEC-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FAULT-DEC)" DEC-LBL LABEL>N DIE-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DIE-LINE)" DIE-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EMIT-FAULT-PUT  EMIT-FAULT-OWNER  EMIT-FAULT-DEC  EMIT-DIE-LINE
   end LBL, ;

;using   \ FIXED-LAYOUT
;using
;using
;using
;package
