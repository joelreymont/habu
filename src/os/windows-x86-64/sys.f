\ sys.f -- windows-x86-64 OS seam: KERNEL32 calls under the Linux seam's names
\ and register contracts.
\
\ THE CONTRACT. A seam word keeps every register but rax, rcx and r11, as
\ `syscall` does, so shared code calls either seam the same way. Under the
\ Microsoft x64 convention a callee keeps rbx, rbp, rdi, rsi and r12-r15 and
\ may clobber rax, rcx, rdx, r8-r11 and xmm0-xmm5: WIN-FRAME, saves rdx, r8, r9
\ and r10 itself. xmm0-xmm5 are not kept.
\
\ THE FRAME. WIN-FRAME, takes n argument cells upward from rax, argument 1
\ first; WIN-CALL, points rax at the ones the caller pushed, last first, and
\ drops them after the call. From the aligned rsp: the 32-byte home space,
\ arguments 5..n, then the rsp of the four saves, which reloads rsp after the
\ call since a callee returns with rsp as it was.
\
\ THE IMPORT SLOT. The image loads at its fixed base FIXED-LAYOUT:IMAGE-VA. A
\ KERNEL32 function's address is read at run time from its IAT slot: the base,
\ plus the IAT's RVA (the u32 at base + PE:IAT-RVA-OFF), plus PE:SLOT-OFF of
\ its import row.
\
\ THE WRITE MAPPING. OS-WRITE, answers as the Linux write(2) row does: rax the
\ bytes written and CF clear, or rax -errno and CF set: -EBADF for an invalid
\ handle, -ENOSPC for a full disk, -EPIPE for a pipe whose reader has gone,
\ -EINVAL for an invalid parameter and -EIO for every other failure. The boot
\ and crash code write through it too, before the seam's rows and their whole
\ mapping exist.

HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/os/windows/pe.f
require src/os/fixed-layout.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f

using X64ASM
using X64CODE

$1000 constant MEM-COMMIT
$2000 constant MEM-RESERVE
$8000 constant MEM-RELEASE
1 constant PAGE-NOACCESS
4 constant PAGE-READWRITE

\ ---- the call ----------------------------------------------------------------
\ rax = KERNEL32 import `name`'s address, read from its IAT slot; r11 is spent.
: IMPORT-ADDR, ( str -- ) {: name:str :}
   name PE:IMPORT-SLOT PE:SLOT-OFF {: slot:n :}
   11 >R32 FIXED-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 R11 PE:IAT-RVA-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX R11 ASM-SINK ENC-ADD-RR
   RAX RAX slot MEM-OFF ASM-SINK ENC-MOV-RM ;

32 constant HOME-BYTES              \ the home space a Win64 callee may write

\ The frame's home space and arguments 5..n, in bytes; the entry rsp sits above.
: FRAME-BYTES ( n -- n ) 4 - 0 max 8 * HOME-BYTES + ;

\ With rax argument 1's address and argument i at rax + 8 * (i - 1): saves rdx,
\ r8, r9 and r10, builds THE FRAME and loads rcx, rdx, r8 and r9. rax and r10
\ keep their values.
: WIN-FRAME, ( n -- ) {: n:n :}
   n FRAME-BYTES {: saved:n :}
   RDX ASM-SINK ENC-PUSH  R8 ASM-SINK ENC-PUSH
   R9 ASM-SINK ENC-PUSH  R10 ASM-SINK ENC-PUSH
   R11 RSP ASM-SINK ENC-MOV-RR
   RSP RSP saved 8 + negate MEM-OFF ASM-SINK ENC-LEA
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   R11 RSP saved MEM-OFF ASM-SINK ENC-MOV-MR
   n 4 - 0 max 0 ?do
      RCX RAX i 4 + 8 * MEM-OFF ASM-SINK ENC-MOV-RM
      RCX RSP i 8 * HOME-BYTES + MEM-OFF ASM-SINK ENC-MOV-MR
   loop
   n 0 > if RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM then
   n 1 > if RDX RAX 8 MEM-OFF ASM-SINK ENC-MOV-RM then
   n 2 > if R8 RAX 16 MEM-OFF ASM-SINK ENC-MOV-RM then
   n 3 > if R9 RAX 24 MEM-OFF ASM-SINK ENC-MOV-RM then ;

\ Undoes WIN-FRAME, n after the call; rax keeps the answer.
: WIN-UNFRAME, ( n -- ) {: n:n :}
   RSP RSP n FRAME-BYTES MEM-OFF ASM-SINK ENC-MOV-RM
   R10 ASM-SINK ENC-POP  R9 ASM-SINK ENC-POP
   R8 ASM-SINK ENC-POP  RDX ASM-SINK ENC-POP ;

\ Calls KERNEL32 import `name` with the n arguments the caller pushed, last
\ first; rax answers. Keeps every register but rax, rcx and r11.
: WIN-CALL, ( str n -- ) {: name:str n:n :}
   RAX RSP ASM-SINK ENC-MOV-RR                    \ rax = argument 1's address
   n WIN-FRAME,
   name IMPORT-ADDR,
   RAX ASM-SINK ENC-CALL-REG
   n WIN-UNFRAME,
   n 0 > if RSP RSP n 8 * MEM-OFF ASM-SINK ENC-LEA then ;

\ WIN-CALL, of the function whose address r10 holds, as GetProcAddress answers
\ one outside KERNEL32.
: WIN-CALL-R10, ( n -- ) {: n:n :}
   RAX RSP ASM-SINK ENC-MOV-RR
   n WIN-FRAME,
   R10 ASM-SINK ENC-CALL-REG
   n WIN-UNFRAME,
   n 0 > if RSP RSP n 8 * MEM-OFF ASM-SINK ENC-LEA then ;

\ ---- the runtime's OS calls ----------------------------------------------------
\ rax = the handle descriptor rdi names: 0, 1 and 2 name GetStdHandle(-10 -
\ fd); any other value is the handle itself.
: STD-HANDLE, ( -- )
   LBL {: have:label :}
   RAX RDI ASM-SINK ENC-MOV-RR
   RDI 2 >IMM8 ASM-SINK ENC-CMP-RI8  C-A have JCC,
   RCX -10 >IMM32 ASM-SINK ENC-MOV-RI32
   RCX RDI ASM-SINK ENC-SUB-RR
   RCX ASM-SINK ENC-PUSH
   s" GetStdHandle" 1 WIN-CALL,
   have LBL, ;

\ rax = -errno when rcx holds the Win32 code, else unchanged; errno 0 makes rax
\ 0. READ-ROW and WRITE-MAP, map their failures with it. Clobbers r11.
: ERRNO-IF, ( n n -- ) {: code:n errno:n :}
   R11 errno negate >IMM32 ASM-SINK ENC-MOV-RI32
   RCX code >IMM32 ASM-SINK ENC-CMP-RI32
   C-E RAX R11 ASM-SINK ENC-CMOVCC ;

\ rax = -errno for the Win32 code in rcx, by THE WRITE MAPPING. Clobbers r11.
: WRITE-MAP, ( -- )
   RAX -5 >IMM32 ASM-SINK ENC-MOV-RI32           \ -EIO
   6 9 ERRNO-IF,                                 \ ERROR_INVALID_HANDLE: EBADF
   39 28 ERRNO-IF,  112 28 ERRNO-IF,             \ ERROR_HANDLE_DISK_FULL, ERROR_DISK_FULL: ENOSPC
   109 32 ERRNO-IF,  232 32 ERRNO-IF,            \ ERROR_BROKEN_PIPE, ERROR_NO_DATA: EPIPE
   87 22 ERRNO-IF, ;                             \ ERROR_INVALID_PARAMETER: EINVAL

\ Carry set when rax is a -errno, clear when it is a count. Clobbers rcx.
: ERRNO-CARRY, ( -- )
   RCX -4096 >IMM32 ASM-SINK ENC-MOV-RI32
   RCX RAX ASM-SINK ENC-CMP-RR ;

\ rdi the descriptor, rsi the address, rdx the length. WriteFile's BOOL, its
\ written count and GetLastError's code are 32 bits wide, so each is read
\ zero-extended. It passes no OVERLAPPED, so an overlapped socket or file fails.
: OS-WRITE, ( -- )
   LBL {: wrote:label :}
   STD-HANDLE,
   RAX ASM-SINK ENC-PUSH                          \ the written cell
   RCX RSP ASM-SINK ENC-MOV-RR
   11 >R32 11 >R32 ASM-SINK ENC-XOR32-RR
   R11 ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
   RDX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   s" WriteFile" 5 WIN-CALL,
   1 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   0 >R32 RSP MEM-AT ASM-SINK ENC-MOV32-RM
   R11 ASM-SINK ENC-POP
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE wrote JCC,
   s" GetLastError" 0 WIN-CALL,
   1 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   WRITE-MAP,
   wrote LBL,
   ERRNO-CARRY, ;

\ Ends the process with status edi. Never returns: the ud2 tells a link's reach
\ walk that control ends there.
: OS-EXIT, ( -- )
   RDI ASM-SINK ENC-PUSH
   s" ExitProcess" 1 WIN-CALL,  UD2, ;

\ Blocks the calling thread for good: Sleep(INFINITE), entered again if it ever
\ returns.
: OS-PARK, ( -- )
   LBL {: wait:label :}
   wait LBL,
   1 >R32 $FFFFFFFF >IMM32 ASM-SINK ENC-MOV32-RI32
   RCX ASM-SINK ENC-PUSH
   s" Sleep" 1 WIN-CALL,
   wait JMP, ;

\ rax 0 answers -n with carry set; any other rax answers itself, carry clear.
: NULL-FAILS, ( n -- ) {: errno:n :}
   R11 errno negate >IMM32 ASM-SINK ENC-MOV-RI32
   RAX RAX ASM-SINK ENC-TEST-RR
   C-E RAX R11 ASM-SINK ENC-CMOVCC
   ERRNO-CARRY, ;

\ Pushes n as the next WIN-CALL, argument, through rcx.
: PUSH-IMM, ( n -- ) {: v:n :}
   v 0 >= v $FFFFFFFF <= and if RCX v IMM32, else RCX v IMM64, then
   RCX ASM-SINK ENC-PUSH ;

\ VirtualAlloc of the four arguments pushed; NULL answers -ENOMEM.
: ALLOC, ( -- )  s" VirtualAlloc" 4 WIN-CALL,  12 NULL-FAILS, ;

\ rsi bytes in; rax their fresh read-write address, carry on failure.
: MAP-ANON, ( -- )
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT MEM-RESERVE or PUSH-IMM,
   RSI ASM-SINK ENC-PUSH  0 PUSH-IMM,  ALLOC, ;

\ n bytes no access may touch; rax their address, carry on failure.
: MAP-RESERVE, ( n -- ) {: len:n :}
   PAGE-NOACCESS PUSH-IMM,  MEM-RESERVE PUSH-IMM,
   len PUSH-IMM,  0 PUSH-IMM,  ALLOC, ;

\ rdi in; the n bytes there become read-write; rax rdi, carry on failure.
: MAP-COMMIT, ( n -- ) {: len:n :}
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,
   len PUSH-IMM,  RDI ASM-SINK ENC-PUSH  ALLOC, ;

\ Frees the whole block mapped at rdi, whatever rsi; rax 0, carry on failure.
: UNMAP, ( -- )
   MEM-RELEASE PUSH-IMM,  0 PUSH-IMM,  RDI ASM-SINK ENC-PUSH
   s" VirtualFree" 3 WIN-CALL,
   1 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   R11 -22 >IMM32 ASM-SINK ENC-MOV-RI32           \ -EINVAL
   RAX ZERO-REG,
   RCX RCX ASM-SINK ENC-TEST-RR
   C-E RAX R11 ASM-SINK ENC-CMOVCC
   ERRNO-CARRY, ;

\ rdi the block, rsi its bytes, rdx the new length; rax a fresh block with rdi's first
\ min(rsi, rdx) bytes, zero quadwords unstored, rdi freed; carry keeps rdi: Windows cannot move private pages.
: REMAP, ( -- )
   LBL LBL LBL LBL LBL {: whole:label skip:label tail:label freed:label done:label :}
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT MEM-RESERVE or PUSH-IMM,
   RDX ASM-SINK ENC-PUSH  0 PUSH-IMM,  ALLOC,  C-B done JCC,
   RDI ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   RCX RSI ASM-SINK ENC-MOV-RR
   RCX RDX ASM-SINK ENC-CMP-RR  C-A RCX RDX ASM-SINK ENC-CMOVCC
   RSI RDI ASM-SINK ENC-MOV-RR  RDI RAX ASM-SINK ENC-MOV-RR
   whole LBL,
      RCX 8 >IMM8 ASM-SINK ENC-CMP-RI8  C-B tail JCC,
      R11 RSI MEM-AT ASM-SINK ENC-MOV-RM
      R11 R11 ASM-SINK ENC-TEST-RR  C-E skip JCC,
      R11 RDI MEM-AT ASM-SINK ENC-MOV-MR
      skip LBL,
      RSI 8 >IMM8 ASM-SINK ENC-ADD-RI8  RDI 8 >IMM8 ASM-SINK ENC-ADD-RI8
      RCX 8 >IMM8 ASM-SINK ENC-SUB-RI8  whole JMP,
   tail LBL,
   ASM-SINK ENC-REP-MOVSB
   RSI RSP 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RDI RSP 16 MEM-OFF ASM-SINK ENC-MOV-RM
   MEM-RELEASE PUSH-IMM,  0 PUSH-IMM,  RDI ASM-SINK ENC-PUSH
   s" VirtualFree" 3 WIN-CALL,
   1 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RSP MEM-AT ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE freed JCC,
   MEM-RELEASE PUSH-IMM,  0 PUSH-IMM,  RAX ASM-SINK ENC-PUSH
   s" VirtualFree" 3 WIN-CALL,
   RAX -22 >IMM32 ASM-SINK ENC-MOV-RI32           \ -EINVAL
   freed LBL,
   RSP RSP 24 MEM-OFF ASM-SINK ENC-LEA
   ERRNO-CARRY,
   done LBL, ;

;using
;using
