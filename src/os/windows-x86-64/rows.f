\ rows.f - the windows-x86-64 seam's OS row groups, package X64KERNEL.
\
\ env-match compares two names as Windows finds a variable: both decoded
\ from WTF-8 into one scratch mapping of two bytes per name byte, the entry's
\ name first, then CompareStringOrdinal ignoring case. A query that is empty
\ or not WTF-8 names no variable.
HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/task-abi.f
require src/habu/fault-record.f
require src/habu/primitive-registry.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/windows-x86-64/sys.f
require src/os/windows-x86-64/boot.f
require src/habu/kernel-x64.f

package X64KERNEL
using X64ASM
using X64CODE
using X64RT

2 constant CSTR-EQUAL
$3D constant EQUALS-BYTE
\ A NAME=value variable holds at most 32767 UTF-16 units, each at most three
\ WTF-8 bytes: a longer query names none, and every count fits an int.
98301 constant NAME-MOST
1000000000 constant NS-PER-S
\ FILETIME counts 100 ns ticks from 1601; 1970 is this many seconds later.
10000000 constant TICKS-PER-S
11644473600 constant S-1601-TO-1970
3 constant ERROR-PATH-NOT-FOUND
109 constant ERROR-BROKEN-PIPE
\ ReadFile and WriteFile count in a DWORD; a longer request moves at most
\ this, as Linux's read and write cap one near 2^31.
$7FFFFFFF constant IO-MOST
4 constant ARG-REGS                        \ rcx, rdx, r8, r9; xmm0-3

\ r8 = the length of the name in the entry at rdi; an entry with no `=` past
\ index 0 jumps to `miss`. Clobbers rax.
: ENTRY-NAME-LEN, ( label -- ) {: miss:label :}
   X64CODE:LBL {: scan:label :}
   R8 ZERO-REG,
   scan X64CODE:LBL,
   RAX RDI R8 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E miss JCC,
   R8 ASM-SINK ENC-INC
   R8 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-E scan JCC,
   RAX EQUALS-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE scan JCC,
   R8 ASM-SINK ENC-DEC ;

: BELOW, ( n label -- ) {: n:n to:label :}
   RAX n >IMM32 ASM-SINK ENC-CMP-RI32  C-B to JCC, ;

\ rax gains the six bits of the continuation byte at rsi, which it passes; at
\ rdi, the end, or at another byte it jumps to bad. Clobbers rcx.
: CONT-BITS, ( label -- ) {: bad:label :}
   RSI RDI ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RCX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM  RSI ASM-SINK ENC-INC
   RCX $80 >IMM32 ASM-SINK ENC-XOR-RI32
   RCX $40 >IMM8 ASM-SINK ENC-CMP-RI8  C-AE bad JCC,
   RAX 6 >IMM8 ASM-SINK ENC-SHL-RI8  RAX RCX ASM-SINK ENC-OR-RR ;

\ rax = the code point of the lead in rax, its mask bits, and n continuation
\ bytes; below least, an overlong form, it jumps to bad.
: TAIL, ( label n n n -- ) {: bad:label mask:n n:n least:n :}
   RAX mask >IMM8 ASM-SINK ENC-AND-RI8
   n 0 ?do bad CONT-BITS, loop
   least bad BELOW, ;

\ rax = the code point WTF-8 spells at rsi, which it passes; a malformed form
\ jumps to bad. Clobbers rcx.
: DECODE, ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: two:label three:label done:label :}
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM  RSI ASM-SINK ENC-INC
   $80 done BELOW,  $C0 bad BELOW,  $E0 two BELOW,  $F0 three BELOW,
   RAX $F8 >IMM32 ASM-SINK ENC-CMP-RI32  C-AE bad JCC,
   bad $07 3 $10000 TAIL,
   RAX $10FFFF >IMM32 ASM-SINK ENC-CMP-RI32  C-A bad JCC,  done JMP,
   three X64CODE:LBL,  bad $0F 2 $800 TAIL,  done JMP,
   two X64CODE:LBL,  bad $1F 1 $80 TAIL,
   done X64CODE:LBL, ;

\ Compares rcx's top six bits of sixteen with n, whose low ten are zero.
: TOP6, ( n -- ) {: n:n :}
   RCX $FC00 >IMM32 ASM-SINK ENC-AND-RI32
   RCX n >IMM32 ASM-SINK ENC-CMP-RI32 ;

\ Jumps to bad when rax is a low surrogate and the unit before r11, past the
\ start in [rsp], a high one: WTF-8 spells their pair in four bytes.
: SPLIT-PAIR, ( label -- ) {: bad:label :}
   X64CODE:LBL {: ok:label :}
   RCX RAX ASM-SINK ENC-MOV-RR  $DC00 TOP6,  C-NE ok JCC,
   R11 RSP MEM-AT ASM-SINK ENC-CMP-RM  C-E ok JCC,
   RCX R11 -2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   $D800 TOP6,  C-E bad JCC,
   ok X64CODE:LBL, ;

\ The low 16 bits of r at r11, which it passes.
: UNIT!, ( r64 -- ) {: r:r64 :}
   r R64>N >R16 R11 MEM-AT ASM-SINK ENC-MOV16-MR
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ The code point in rax, past U+FFFF, as a surrogate pair at r11.
: PAIR!, ( -- )
   RAX $10000 >IMM32 ASM-SINK ENC-SUB-RI32
   RCX RAX ASM-SINK ENC-MOV-RR  RCX 10 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX $D800 >IMM32 ASM-SINK ENC-ADD-RI32  RCX UNIT!,
   RAX $3FF >IMM32 ASM-SINK ENC-AND-RI32
   RAX $DC00 >IMM32 ASM-SINK ENC-ADD-RI32  RAX UNIT!, ;

\ The code point in rax as UTF-16 at r11, which it passes; a split pair
\ jumps to bad.
: UNITS!, ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL {: one:label done:label :}
   $10000 one BELOW,  PAIR!,  done JMP,
   one X64CODE:LBL,  bad SPLIT-PAIR,  RAX UNIT!,
   done X64CODE:LBL, ;

\ rsi = src, rdi = src + len, r11 = dst, also pushed above rsi's and rdi's
\ own values.
: WALK-OPEN, ( r64 r64 r64 -- ) {: src:r64 len:r64 dst:r64 :}
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   src ASM-SINK ENC-PUSH  len ASM-SINK ENC-PUSH  dst ASM-SINK ENC-PUSH
   R11 ASM-SINK ENC-POP  RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP
   RDI RSI RDI 1 0 MEM-IDX ASM-SINK ENC-LEA  R11 ASM-SINK ENC-PUSH ;

\ rax = the units from dst, in [rsp], to r11; rdi and rsi come back.
: WALK-CLOSE, ( -- )
   RAX R11 ASM-SINK ENC-MOV-RR  RAX RSP MEM-AT ASM-SINK ENC-SUB-RM
   RAX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   R11 ASM-SINK ENC-POP  RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP ;

\ rax = the UTF-16 units the len WTF-8 bytes at src make at dst, which has
\ room for len units; 0 for len 0 or bytes not WTF-8. Clobbers rcx, r11.
: TO-UTF16, ( r64 r64 r64 -- ) {: src:r64 len:r64 dst:r64 :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label bad:label done:label :}
   src len dst WALK-OPEN,
   next X64CODE:LBL,
   RSI RDI ASM-SINK ENC-CMP-RR  C-AE done JCC,
   bad DECODE,  bad UNITS!,  next JMP,
   bad X64CODE:LBL,  R11 RSP MEM-AT ASM-SINK ENC-MOV-RM
   done X64CODE:LBL,  WALK-CLOSE, ;

\ rax = the query's units in the scratch at r9, past the name's r8 units.
: QUERY-AT, ( -- )  RAX R9 R8 2 0 MEM-IDX ASM-SINK ENC-LEA ;

\ r9 = a scratch mapping of 2 * (r8 + rdx) bytes; rsi moves to r10. A failed
\ mapping closes the row's frame record and dies.
: SCRATCH, ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   R10 RSI ASM-SINK ENC-MOV-RR
   RSI RDX R8 1 0 MEM-IDX ASM-SINK ENC-LEA
   RSI RSI ASM-SINK ENC-ADD-RR
   MAP-ANON,  C-B failed JCC,
   R9 RAX ASM-SINK ENC-MOV-RR  done JMP,
   failed X64CODE:LBL,  RECORD-CLOSE,
   s" hb: mapping an environment name's scratch failed"
   EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   done X64CODE:LBL, ;

\ rdx = r8 + 1 when the name at r9, rdi units, equals the query after it,
\ r10 units, ignoring case; else -1.
: NAMES-EQUAL, ( -- )
   1 PUSH-IMM,  R10 ASM-SINK ENC-PUSH
   QUERY-AT,  RAX ASM-SINK ENC-PUSH
   RDI ASM-SINK ENC-PUSH  R9 ASM-SINK ENC-PUSH
   s" CompareStringOrdinal" 5 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RDX R8 1 MEM-OFF ASM-SINK ENC-LEA
   RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   RAX CSTR-EQUAL >IMM8 ASM-SINK ENC-CMP-RI8
   C-NE RDX RCX ASM-SINK ENC-CMOVCC ;

\ ( entry query -- n ). Between the calls rdi holds the entry, then the
\ name's units; r10 the query, then its units.
: ENV-MATCH-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: miss:label differ:label free:label done:label :}
   RDX POP,  RSI POP,  RDI POP,
   RDX NAME-MOST >IMM32 ASM-SINK ENC-CMP-RI32  C-A miss JCC,
   miss ENTRY-NAME-LEN,
   SCRATCH,
   RDI R8 R9 TO-UTF16,
   RDI RAX ASM-SINK ENC-MOV-RR
   QUERY-AT,  R10 RDX RAX TO-UTF16,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E differ JCC,
   R10 RAX ASM-SINK ENC-MOV-RR
   NAMES-EQUAL,  free JMP,
   differ X64CODE:LBL,
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   free X64CODE:LBL,
   RDI R9 ASM-SINK ENC-MOV-RR  UNMAP,  done JMP,
   miss X64CODE:LBL,
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   RDX PUSH, ;

\ rax = the cell KERNEL32 function `name` fills through its one argument, a
\ pointer to a machine-stack cell.
: QUERY-CELL, ( str -- ) {: name:str :}
   0 PUSH-IMM,  RCX RSP ASM-SINK ENC-MOV-RR  RCX ASM-SINK ENC-PUSH
   name 1 WIN-CALL,
   RAX ASM-SINK ENC-POP ;

\ ( -- ns ) The performance counter in nanoseconds: count * 10^9 / frequency
\ through rdx:rax, whose quotient fits 64 bits for 584 years of uptime.
\ Neither query fails on Windows XP or later.
: MONO-ROW ( -- )
   s" QueryPerformanceFrequency" QUERY-CELL,  RAX ASM-SINK ENC-PUSH
   s" QueryPerformanceCounter" QUERY-CELL,
   RCX NS-PER-S IMM32,  RCX ASM-SINK ENC-MUL
   RCX ASM-SINK ENC-POP  RCX ASM-SINK ENC-DIV
   RAX PUSH, ;

\ ( -- seconds ) The system time in whole seconds since 1970, floored as
\ gettimeofday's seconds are: ticks / 10^7 from 1601, then shifted to 1970.
: EPOCH-ROW ( -- )
   s" GetSystemTimeAsFileTime" QUERY-CELL,
   RDX ZERO-REG,  RCX TICKS-PER-S IMM32,  RCX ASM-SINK ENC-DIV
   RCX S-1601-TO-1970 IMM64,  RAX RCX ASM-SINK ENC-SUB-RR
   RAX PUSH, ;

\ ( -- ns ) The precise system time in nanoseconds since 1970: the 100 ns ticks
\ from 1601, less 1970's, times 100.
: EPOCH-NS-ROW ( -- )
   s" GetSystemTimePreciseAsFileTime" QUERY-CELL,
   RCX S-1601-TO-1970 TICKS-PER-S * IMM64,  RAX RCX ASM-SINK ENC-SUB-RR
   RAX RAX 100 >IMM32 ASM-SINK ENC-IMUL-RRI32
   RAX PUSH, ;

\ ( -- pid ) GetCurrentProcessId answers a DWORD.
: GETPID-ROW ( -- )
   s" GetCurrentProcessId" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX PUSH, ;

\ ---- read and write -------------------------------------------------------
\ An overlapped handle gets an OVERLAPPED with a fresh manual-reset event and
\ is waited for: given none, ReadFile and WriteFile fail on a socket with
\ ERROR_INVALID_PARAMETER and can report a pipe's transfer done before it is.
\ Its offsets stay 0, which a pipe or socket ignores; an overlapped file, which
\ has no position, is moved at byte 0. A synchronous handle gets none, which
\ would move its file position to the offset.

\ The transfer's machine-stack frame at r8: the DWORD the transfer moved, the
\ OVERLAPPED, then NtQueryInformationFile's IO_STATUS_BLOCK and answer.
0 constant XF-MOVED
8 constant XF-OVL
XF-OVL OS-FILE-ABI:OVL-BYTES + constant XF-IOSB
XF-IOSB OS-FILE-ABI:IOSB-BYTES + constant XF-MODE
XF-MODE 8 + constant XF-BYTES

\ Pushes the address of the frame's field at offset n. Clobbers rcx.
: FIELD-PUSH, ( n -- ) {: off:n :}
   RCX R8 off MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH ;

\ Jumps to sync unless handle rdi is overlapped: its FileModeInformation holds
\ neither synchronous flag. The image imports from KERNEL32 alone, so ntdll's
\ query is found by name on each call; a failed lookup or query reads as
\ synchronous.
: OVERLAPPED?, ( label -- ) {: sync:label :}
   X64CODE:LBL X64CODE:LBL {: dll:label fn:label :}
   dll s\" n\zt\zd\zl\zl\z.\zd\zl\zl\z\z\z" X64CODE:DATA-AFTER
   fn s\" NtQueryInformationFile\z" X64CODE:DATA-AFTER
   RCX dll MOVABS,  RCX ASM-SINK ENC-PUSH
   s" GetModuleHandleW" 1 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E sync JCC,
   RCX fn MOVABS,  RCX ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   s" GetProcAddress" 2 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E sync JCC,
   R10 RAX ASM-SINK ENC-MOV-RR
   OS-FILE-ABI:FILE-MODE-INFO PUSH-IMM,  4 PUSH-IMM,
   XF-MODE FIELD-PUSH,  XF-IOSB FIELD-PUSH,  RDI ASM-SINK ENC-PUSH
   5 WIN-CALL-R10,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR             \ the NTSTATUS
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE sync JCC,
   0 >R32 R8 XF-MODE MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX OS-FILE-ABI:MODE-SYNCHRONOUS >IMM32 ASM-SINK ENC-AND-RI32  C-NE sync JCC, ;

\ r9 = GetLastError's code, r10 = 0. Clobbers rax, rcx and r11.
: XF-FAILED, ( -- )
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   R9 RAX ASM-SINK ENC-MOV-RR  R10 ZERO-REG, ;

\ r9 = the DWORD the transfer moved, r10 = 1.
: XF-COUNT, ( -- )
   9 >R32 R8 XF-MOVED MEM-OFF ASM-SINK ENC-MOV32-RM
   R10 1 IMM32, ;

\ ReadFile or WriteFile, `name`, of at most IO-MOST of the rdx bytes at rsi
\ through the handle in rax: rcx 1 and rax the bytes moved, or rcx 0 and rax
\ GetLastError's code. Lowers rdx to IO-MOST when it is above; clobbers rdi
\ and r8-r11.
: XFER, ( str -- ) {: name:str :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: sync:label made:label failed:label close:label moved:label done:label :}
   X64CODE:LBL {: sent:label :}
   RCX IO-MOST IMM32,
   RDX RCX ASM-SINK ENC-CMP-RR  C-A RDX RCX ASM-SINK ENC-CMOVCC
   RDI RAX ASM-SINK ENC-MOV-RR
   RSP XF-BYTES >IMM32 ASM-SINK ENC-SUB-RI32
   R8 RSP ASM-SINK ENC-MOV-RR
   sync OVERLAPPED?,
   RCX ZERO-REG,
   OS-FILE-ABI:OVL-BYTES 0 ?do
      RCX R8 XF-OVL i + MEM-OFF ASM-SINK ENC-MOV-MR
   8 +loop
   0 PUSH-IMM,  0 PUSH-IMM,  1 PUSH-IMM,  0 PUSH-IMM,
   s" CreateEventW" 4 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE made JCC,
   XF-FAILED,  done JMP,
   made X64CODE:LBL,
   RAX R8 XF-OVL OS-FILE-ABI:OVL-EVENT + MEM-OFF ASM-SINK ENC-MOV-MR
   XF-OVL FIELD-PUSH,  XF-MOVED FIELD-PUSH,
   RDX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   name 5 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE moved JCC,
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX OS-FILE-ABI:ERROR-IO-PENDING >IMM32 ASM-SINK ENC-CMP-RI32  C-E moved JCC,
   R9 RAX ASM-SINK ENC-MOV-RR  R10 ZERO-REG,  close JMP,
   \ Done at once or pending, GetOverlappedResult answers the count and outcome.
   moved X64CODE:LBL,
   1 PUSH-IMM,  XF-MOVED FIELD-PUSH,  XF-OVL FIELD-PUSH,  RDI ASM-SINK ENC-PUSH
   s" GetOverlappedResult" 4 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E failed JCC,
   XF-COUNT,  close JMP,
   failed X64CODE:LBL,  XF-FAILED,
   close X64CODE:LBL,
   RAX R8 XF-OVL OS-FILE-ABI:OVL-EVENT + MEM-OFF ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-PUSH
   s" CloseHandle" 1 WIN-CALL,
   done JMP,
   sync X64CODE:LBL,
   RCX ZERO-REG,  RCX ASM-SINK ENC-PUSH  XF-MOVED FIELD-PUSH,
   RDX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   name 5 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE sent JCC,
   XF-FAILED,  done JMP,
   sent X64CODE:LBL,  XF-COUNT,
   done X64CODE:LBL,
   RSP XF-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RAX R9 ASM-SINK ENC-MOV-RR  RCX R10 ASM-SINK ENC-MOV-RR ;

\ Pushes rax, or -1 when it is -errno, which goes to the errno cell; the cell
\ takes 0 otherwise.
: ERRNO-PUSH, ( -- )  ERRNO-CARRY, FS-SYS-PUSH ;

\ ( fd addr len -- n ) A handle that is not open fails with
\ ERROR_INVALID_HANDLE: -EBADF; an invalid argument with ERROR_INVALID_PARAMETER:
\ -EINVAL, as POSIX read answers. A pipe whose writer closed fails with
\ ERROR_BROKEN_PIPE: end of file, 0, as success with no bytes is. Any other
\ failure is -EIO.
: READ-ROW ( -- )
   X64CODE:LBL {: done:label :}
   RDX POP, RSI POP, RDI POP,
   STD-HANDLE,
   s" ReadFile" XFER,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RCX RAX ASM-SINK ENC-MOV-RR
   RAX -5 >IMM32 ASM-SINK ENC-MOV-RI32           \ -EIO
   6 9 ERRNO-IF,                                 \ ERROR_INVALID_HANDLE: EBADF
   87 22 ERRNO-IF,                               \ ERROR_INVALID_PARAMETER: EINVAL
   ERROR-BROKEN-PIPE 0 ERRNO-IF,                 \ end of file
   done X64CODE:LBL,
   ERRNO-PUSH, ;

\ ( fd addr len -- n )
: WRITE-ROW ( -- )
   X64CODE:LBL {: done:label :}
   RDX POP, RSI POP, RDI POP,
   STD-HANDLE,
   s" WriteFile" XFER,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RCX RAX ASM-SINK ENC-MOV-RR  WRITE-MAP,
   done X64CODE:LBL,
   ERRNO-PUSH, ;

\ ---- the file rows ------------------------------------------------------------
\ A path is NUL-terminated WTF-8 made UTF-16, a descriptor a HANDLE, a failure
\ -1 with GetLastError's code as an errno in the errno cell.

1 constant EPERM
2 constant ENOENT
3 constant ESRCH
4 constant EINTR
5 constant EIO
6 constant ENXIO
9 constant EBADF
11 constant EAGAIN
12 constant ENOMEM
13 constant EACCES
17 constant EEXIST
18 constant EXDEV
20 constant ENOTDIR
21 constant EISDIR
22 constant EINVAL
23 constant ENFILE
24 constant EMFILE
28 constant ENOSPC
29 constant ESPIPE
32 constant EPIPE
34 constant ERANGE
36 constant ENAMETOOLONG
38 constant ENOSYS
39 constant ENOTEMPTY
40 constant ELOOP
61 constant ENODATA
116 constant ESTALE

$80000000 constant GENERIC-READ
$80 constant READ-ATTRIBUTES
7 constant SHARE-ALL
3 constant OPEN-EXISTING
\ BACKUP_SEMANTICS opens a directory too; OPEN_REPARSE_POINT opens a link, not
\ what it names.
$02000000 constant BACKUP-SEMANTICS
$00200000 constant OPEN-REPARSE
1 constant ATTR-READONLY
$10 constant ATTR-DIRECTORY
$400 constant ATTR-REPARSE
\ A reparse tag with this bit names another file: a symbolic link or a
\ junction.
$20000000 constant NAME-SURROGATE
9 constant ATTRIBUTE-TAG-INFO
2 constant W-OK
OS-FILE-ABI:WIDE-UNITS constant WIDE-UNITS

\ The stat64 layout's fields FS-ABI does not name.
0 constant STAT-DEV-OFF                 \ 32 bits
6 constant STAT-NLINK-OFF               \ 16 bits
8 constant STAT-INO-OFF

\ BY_HANDLE_FILE_INFORMATION.
20 constant INFO-WRITE-TIME
28 constant INFO-VOLUME
32 constant INFO-SIZE-HIGH
40 constant INFO-LINKS
44 constant INFO-INDEX-HIGH

\ The path rows' frame at r10. PF-FULL holds the full path FULL-PATH, builds,
\ in WIDE-UNITS, and GetFullPathNameW's answer, which must not overlap its
\ input; PF-ROOT and PF-END point into it.
0 constant PF-HANDLE
8 constant PF-SAVED                     \ rax across CloseHandle
16 constant PF-TAG                      \ FILE_ATTRIBUTE_TAG_INFO
24 constant PF-INFO                     \ BY_HANDLE_FILE_INFORMATION
80 constant PF-ROOT                     \ past PF-FULL's root
88 constant PF-END                      \ past PF-FULL's path
96 constant PF-WIDE                     \ the UTF-16 path; realpath's answer
PF-WIDE WIDE-UNITS 2 * + constant PF-FULL
PF-FULL WIDE-UNITS 2 * + 15 + -16 and constant PF-BYTES
\ Windows commits a stack one guard page at a time: a frame wider than a page
\ is opened a page at a time, each touched.
4096 constant STACK-PAGE
PF-BYTES 1- STACK-PAGE / constant PF-PAGES

\ (WIN-ERRNO), which SYSCALLS, makes and WIN-ERRNO-HELPER, emits.
variable WIN-ERRNO-CELL
: WIN-ERRNO-LBL ( -- label ) WIN-ERRNO-CELL @ >LABEL ;

\ (WIN-PATH-ERRNO), which SYSCALLS, makes and PATH-ERRNO-HELPER, emits.
variable PATH-ERRNO-CELL
: PATH-ERRNO-LBL ( -- label ) PATH-ERRNO-CELL @ >LABEL ;

\ (WIN-LONG-ERRNO), which SYSCALLS, makes and LONG-ERRNO-HELPER, emits.
variable LONG-ERRNO-CELL
: LONG-ERRNO-LBL ( -- label ) LONG-ERRNO-CELL @ >LABEL ;

\ rcx = errno when eax holds code.
: ERRNO-OF, ( n n -- ) {: code:n errno:n :}
   R11 errno IMM32,
   RAX code >IMM32 ASM-SINK ENC-CMP-RI32
   C-E RCX R11 ASM-SINK ENC-CMOVCC ;

\ (WIN-ERRNO): rax = -errno for GetLastError's code, as OS-FILE:WIN>ERRNO maps
\ it, EIO for a code with no POSIX twin, inside a frame record. Keeps every
\ register but rax, rcx and r11.
: WIN-ERRNO-HELPER, ( -- )
   X64CODE:LBL {: end:label :}
   s" (WIN-ERRNO)" WIN-ERRNO-LBL LABEL>N end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   WIN-ERRNO-LBL X64CODE:LBL,  RECORD-OPEN,
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RCX EIO IMM32,
   2 ENOENT ERRNO-OF,       3 ENOENT ERRNO-OF,
   15 ENOENT ERRNO-OF,      53 ENOENT ERRNO-OF,
   67 ENOENT ERRNO-OF,      123 ENOENT ERRNO-OF,
   161 ENOENT ERRNO-OF,     4 EMFILE ERRNO-OF,
   5 EACCES ERRNO-OF,       19 EACCES ERRNO-OF,
   32 EACCES ERRNO-OF,      33 EACCES ERRNO-OF,
   6 EBADF ERRNO-OF,        8 ENOMEM ERRNO-OF,
   14 ENOMEM ERRNO-OF,      17 EXDEV ERRNO-OF,
   39 ENOSPC ERRNO-OF,      112 ENOSPC ERRNO-OF,
   80 EEXIST ERRNO-OF,      183 EEXIST ERRNO-OF,
   87 EINVAL ERRNO-OF,      1113 EINVAL ERRNO-OF,
   122 ENAMETOOLONG ERRNO-OF,
   206 ENAMETOOLONG ERRNO-OF,
   145 ENOTEMPTY ERRNO-OF,  267 ENOTDIR ERRNO-OF,
   1921 ELOOP ERRNO-OF,
   109 EPIPE ERRNO-OF,      232 EPIPE ERRNO-OF,
   RAX RCX ASM-SINK ENC-MOV-RR  RAX ASM-SINK ENC-NEG
   RECORD-CLOSE,  X64CODE:RET,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

\ r10 = a fresh PF-BYTES frame on the machine stack. Clobbers rcx.
: PATH-FRAME-OPEN, ( -- )
   PF-PAGES 0 ?do
      RSP STACK-PAGE >IMM32 ASM-SINK ENC-SUB-RI32
      RCX RSP MEM-AT ASM-SINK ENC-MOV-RM
   loop
   RSP PF-BYTES PF-PAGES STACK-PAGE * - >IMM32 ASM-SINK ENC-SUB-RI32
   RCX RSP MEM-AT ASM-SINK ENC-MOV-RM
   R10 RSP ASM-SINK ENC-MOV-RR ;

\ rdi = the address of the NUL unit that ends PF-WIDE's path. Clobbers rcx.
: WIDE-END, ( -- )
   X64CODE:LBL X64CODE:LBL {: scan:label done:label :}
   RDI R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   scan X64CODE:LBL,
   RCX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8  scan JMP,
   done X64CODE:LBL, ;

\ rdi steps back to the separator before it in PF-WIDE, which becomes NUL; at
\ the path's start it jumps to the label. Clobbers rcx.
: CUT-PARENT, ( label -- ) {: none:label :}
   X64CODE:LBL X64CODE:LBL {: back:label cut:label :}
   back X64CODE:LBL,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   RDI RCX ASM-SINK ENC-CMP-RR  C-BE none JCC,
   RDI 2 >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RCX [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-E cut JCC,
   RCX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE back JCC,
   cut X64CODE:LBL,
   RCX ZERO-REG,  1 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR ;

\ (WIN-PATH-ERRNO): rax as (WIN-ERRNO), but ERROR-PATH-NOT-FOUND answers ENOTDIR
\ when PF-WIDE's deepest existing ancestor is no directory. Cuts PF-WIDE. Its
\ frame record closes before the tail jump to (WIN-ERRNO).
: PATH-ERRNO-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: up:label missing:label out:label end:label :}
   X64CODE:LBL {: other:label :}
   s" (WIN-PATH-ERRNO)" PATH-ERRNO-LBL LABEL>N end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   PATH-ERRNO-LBL X64CODE:LBL,  RECORD-OPEN,
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX ERROR-PATH-NOT-FOUND >IMM8 ASM-SINK ENC-CMP-RI8
   C-NE other JCC,
   RDI ASM-SINK ENC-PUSH  WIDE-END,
   up X64CODE:LBL,
   missing CUT-PARENT,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   s" GetFileAttributesW" 1 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RCX $FFFFFFFF IMM32,
   RAX RCX ASM-SINK ENC-CMP-RR  C-E up JCC,
   RAX ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32  C-NE missing JCC,
   RAX ENOTDIR negate >IMM32 ASM-SINK ENC-MOV-RI32  out JMP,
   missing X64CODE:LBL,
   RAX ENOENT negate >IMM32 ASM-SINK ENC-MOV-RI32
   out X64CODE:LBL,
   RDI ASM-SINK ENC-POP  RECORD-CLOSE,  X64CODE:RET,
   other X64CODE:LBL,  RECORD-CLOSE,  WIN-ERRNO-LBL JMP,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

: PATH-FRAME-CLOSE, ( -- )  RSP PF-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ Jumps to the label when the BOOL in eax is FALSE.
: ?FALSE, ( label -- ) {: to:label :}
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E to JCC, ;

\ `\\?\` and `UNC\` as four UTF-16 units each, read as one cell.
$005C003F005C005C constant VERBATIM-UNITS
$005C0043004E0055 constant UNC-UNITS

\ Jumps to the label unless the unit at frame offset off is `/` or `\`.
\ Clobbers rax.
: ?SEP, ( n label -- ) {: off:n no:label :}
   X64CODE:LBL {: yes:label :}
   RAX R10 off MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC,
   RAX [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-NE no JCC,
   yes X64CODE:LBL, ;

\ Jumps to the label unless the unit at frame offset off is c. Clobbers rax.
: ?UNIT, ( n n label -- ) {: off:n c:n no:label :}
   RAX R10 off MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX c >IMM8 ASM-SINK ENC-CMP-RI8  C-NE no JCC, ;

\ Jumps to the label when the units at frame offset off start `\\?\`, `\\.\` or
\ the NT form `\??\`, which Win32 takes only with backslashes. Clobbers rax.
: ?DEVICE, ( n label -- ) {: off:n to:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: dos:label mark:label no:label :}
   off [char] \ dos ?UNIT,  off 2 + [char] ? dos ?UNIT,
   off 4 + [char] ? dos ?UNIT,  off 6 + [char] \ dos ?UNIT,  to JMP,
   dos X64CODE:LBL,
   off no ?SEP,  off 2 + no ?SEP,
   RAX R10 off 4 + MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] ? >IMM8 ASM-SINK ENC-CMP-RI8  C-E mark JCC,
   RAX [char] . >IMM8 ASM-SINK ENC-CMP-RI8  C-NE no JCC,
   mark X64CODE:LBL,
   off 6 + no ?SEP,  to JMP,
   no X64CODE:LBL, ;

\ Jumps to the label when the UTF-16 unit in r64 is `/` or `\`.
: ?IS-SEP, ( r64 label -- ) {: r:r64 to:label :}
   r [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E to JCC,
   r [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-E to JCC, ;

\ Stores the unit in ax at rcx and steps rcx and rdi past their units.
: UNIT-STEP, ( -- )
   0 >R16 RCX MEM-AT ASM-SINK ENC-MOV16-MR
   RCX 2 >IMM8 ASM-SINK ENC-ADD-RI8  RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ PF-FULL = the base PF-WIDE's path is resolved against, PF-END past it, and
\ rdi = where the rest of the path starts: for `X:\` that root; for `X:` and a
\ name drive X's working directory, GetFullPathNameW of `X:` alone; for a
\ share its `\\server\share\` as given, `/` made `\`; else GetCurrentDirectoryW's
\ working directory. Jumps to the label when Windows answers none or not less
\ than WIDE-UNITS. Clobbers rax, rcx, r9 and r11.
: BASE, ( label -- ) {: long:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: other:label first:label share:label cwd:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: answered:label absolute:label copy:label sep:label :}
   X64CODE:LBL {: based:label :}
   R11 R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX $20 >IMM8 ASM-SINK ENC-OR-RI8
   RAX [char] a >IMM8 ASM-SINK ENC-SUB-RI8
   RAX [char] z [char] a - >IMM8 ASM-SINK ENC-CMP-RI8  C-A other JCC,
   RAX R11 2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] : >IMM8 ASM-SINK ENC-CMP-RI8  C-NE other JCC,
   RDI R11 4 MEM-OFF ASM-SINK ENC-LEA
   RAX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX absolute ?IS-SEP,
   \ r9 keeps the unit the cut overwrites; WIN-CALL, keeps rdi and r9.
   R9 RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RCX ZERO-REG,  1 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   0 PUSH-IMM,
   RCX R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   WIDE-UNITS PUSH-IMM,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   s" GetFullPathNameW" 4 WIN-CALL,
   9 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   answered JMP,
   absolute X64CODE:LBL,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   0 >R16 R10 PF-FULL MEM-OFF ASM-SINK ENC-MOV16-MR
   RAX [char] : IMM32,  0 >R16 R10 PF-FULL 2 + MEM-OFF ASM-SINK ENC-MOV16-MR
   RAX [char] \ IMM32,  0 >R16 R10 PF-FULL 4 + MEM-OFF ASM-SINK ENC-MOV16-MR
   RCX R10 PF-FULL 6 + MEM-OFF ASM-SINK ENC-LEA
   based JMP,
   other X64CODE:LBL,
   RDI R11 ASM-SINK ENC-MOV-RR
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX first ?IS-SEP,  cwd JMP,
   first X64CODE:LBL,
   RAX R11 2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX share ?IS-SEP,
   cwd X64CODE:LBL,
   RCX R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   WIDE-UNITS PUSH-IMM,
   s" GetCurrentDirectoryW" 2 WIN-CALL,
   answered X64CODE:LBL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E long JCC,
   RAX WIDE-UNITS >IMM32 ASM-SINK ENC-CMP-RI32  C-AE long JCC,
   RCX R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA
   RCX RAX ASM-SINK ENC-ADD-RR  RCX RAX ASM-SINK ENC-ADD-RR
   based JMP,
   \ The share's units through the separator after its name, r9 counting
   \ separators.
   share X64CODE:LBL,
   R9 ZERO-REG,
   RCX R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA
   copy X64CODE:LBL,
   RAX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E based JCC,
   RAX sep ?IS-SEP,
   UNIT-STEP,  copy JMP,
   sep X64CODE:LBL,
   RAX [char] \ IMM32,  UNIT-STEP,
   R9 ASM-SINK ENC-INC
   R9 4 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE copy JCC,
   based X64CODE:LBL,
   RCX R10 PF-END MEM-OFF ASM-SINK ENC-MOV-MR ;

\ PF-ROOT = past the root of PF-FULL's path to PF-END: `X:` and the separator
\ after it, or a share's `\\server\share` and the separator after it, else
\ none. A path in PF-WIDE that starts with a separator keeps only that root;
\ another drops a `\` that ends it above the root. Clobbers rax, rcx and r11.
: ROOT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: share:label server:label name:label host:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: gap:label last:label past:label sep:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: rooted:label cut:label done:label :}
   RCX R10 PF-END MEM-OFF ASM-SINK ENC-MOV-RM
   R11 R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA
   RAX R11 2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] : >IMM8 ASM-SINK ENC-CMP-RI8  C-NE share JCC,
   R11 4 >IMM8 ASM-SINK ENC-ADD-RI8  past JMP,
   share X64CODE:LBL,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX server ?IS-SEP,  rooted JMP,
   server X64CODE:LBL,
   RAX R11 2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX name ?IS-SEP,  rooted JMP,
   name X64CODE:LBL,
   R11 4 >IMM8 ASM-SINK ENC-ADD-RI8
   host X64CODE:LBL,
   R11 RCX ASM-SINK ENC-CMP-RR  C-AE rooted JCC,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX gap ?IS-SEP,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8  host JMP,
   gap X64CODE:LBL,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8
   last X64CODE:LBL,
   R11 RCX ASM-SINK ENC-CMP-RR  C-AE rooted JCC,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX sep ?IS-SEP,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8  last JMP,
   past X64CODE:LBL,
   R11 RCX ASM-SINK ENC-CMP-RR  C-AE rooted JCC,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX sep ?IS-SEP,  rooted JMP,
   sep X64CODE:LBL,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8
   rooted X64CODE:LBL,
   R11 R10 PF-ROOT MEM-OFF ASM-SINK ENC-MOV-MR
   RAX R10 PF-WIDE MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX cut ?IS-SEP,
   RCX R11 ASM-SINK ENC-CMP-RR  C-BE done JCC,
   RAX RCX -2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   RCX 2 >IMM8 ASM-SINK ENC-SUB-RI8
   RCX R10 PF-END MEM-OFF ASM-SINK ENC-MOV-MR  done JMP,
   cut X64CODE:LBL,
   R11 R10 PF-END MEM-OFF ASM-SINK ENC-MOV-MR
   done X64CODE:LBL, ;

\ Jumps to the label when the units at r11 are a segment of k dots, `.` or
\ `..`. Clobbers rax.
: ?DOTS, ( n label -- ) {: k:n to:label :}
   X64CODE:LBL {: no:label :}
   k 0 ?do
      RAX R11 i 2 * MEM-OFF ASM-SINK ENC-MOVZX-16-RM
      RAX [char] . >IMM8 ASM-SINK ENC-CMP-RI8  C-NE no JCC,
   loop
   RAX R11 k 2 * MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E to JCC,
   RAX to ?IS-SEP,
   no X64CODE:LBL, ;

\ The rest of PF-WIDE's path from rdi collapsed in place, NUL after: its empty
\ and `.` segments dropped and each `..` with the segment kept before it, or
\ with none kept with PF-FULL's last segment above PF-ROOT, which moves
\ PF-END; `\` between the segments kept, and after them when the path ends in
\ a separator. Keeps rdi; clobbers rax, rcx, r9 and r11.
: COLLAPSE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: seg:label skip:label up:label back:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: outer:label popped:label keep:label copy:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: compacted:label trail:label ended:label :}
   R9 RDI ASM-SINK ENC-MOV-RR  R11 RDI ASM-SINK ENC-MOV-RR
   seg X64CODE:LBL,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E compacted JCC,
   RAX skip ?IS-SEP,
   1 skip ?DOTS,  2 up ?DOTS,
   keep JMP,
   skip X64CODE:LBL,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8  seg JMP,
   up X64CODE:LBL,
   R11 4 >IMM8 ASM-SINK ENC-ADD-RI8
   R9 RDI ASM-SINK ENC-CMP-RR  C-E outer JCC,
   back X64CODE:LBL,
   R9 2 >IMM8 ASM-SINK ENC-SUB-RI8
   R9 RDI ASM-SINK ENC-CMP-RR  C-E seg JCC,
   RAX R9 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E seg JCC,
   back JMP,
   outer X64CODE:LBL,
   R9 R10 PF-END MEM-OFF ASM-SINK ENC-MOV-RM
   RCX R10 PF-ROOT MEM-OFF ASM-SINK ENC-MOV-RM
   X64CODE:LBL {: pop:label :}
   pop X64CODE:LBL,
   R9 RCX ASM-SINK ENC-CMP-RR  C-BE popped JCC,
   R9 2 >IMM8 ASM-SINK ENC-SUB-RI8
   RAX R9 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE pop JCC,
   popped X64CODE:LBL,
   R9 R10 PF-END MEM-OFF ASM-SINK ENC-MOV-MR
   R9 RDI ASM-SINK ENC-MOV-RR  seg JMP,
   keep X64CODE:LBL,
   R9 RDI ASM-SINK ENC-CMP-RR  C-E copy JCC,
   RCX [char] \ IMM32,  1 >R16 R9 MEM-AT ASM-SINK ENC-MOV16-MR
   R9 2 >IMM8 ASM-SINK ENC-ADD-RI8
   copy X64CODE:LBL,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E seg JCC,
   RAX seg ?IS-SEP,
   0 >R16 R9 MEM-AT ASM-SINK ENC-MOV16-MR
   R9 2 >IMM8 ASM-SINK ENC-ADD-RI8  R11 2 >IMM8 ASM-SINK ENC-ADD-RI8
   copy JMP,
   compacted X64CODE:LBL,
   R11 RDI ASM-SINK ENC-CMP-RR  C-E ended JCC,
   RAX R11 -2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX trail ?IS-SEP,  ended JMP,
   trail X64CODE:LBL,
   RCX [char] \ IMM32,  1 >R16 R9 MEM-AT ASM-SINK ENC-MOV16-MR
   R9 2 >IMM8 ASM-SINK ENC-ADD-RI8
   ended X64CODE:LBL,
   RCX ZERO-REG,  1 >R16 R9 MEM-AT ASM-SINK ENC-MOV16-MR ;

\ Jumps to the label when rdi is past PF-FULL's last unit, the last a path's
\ NUL may fill. Clobbers rcx.
: ?ROOM, ( label -- ) {: long:label :}
   RCX R10 PF-FULL WIDE-UNITS 1- 2 * + MEM-OFF ASM-SINK ENC-LEA
   RDI RCX ASM-SINK ENC-CMP-RR  C-A long JCC, ;

\ PF-FULL's path to PF-END, then the collapsed rest at rdi, if any, after a `\`
\ unless either has one there, NUL after: r9 = its units, r11 = PF-FULL. Jumps
\ to the label when they and the NUL pass WIDE-UNITS. Clobbers rax, rcx and rdi.
: JOIN-REST, ( label -- ) {: long:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: apart:label copy:label counted:label :}
   R11 RDI ASM-SINK ENC-MOV-RR
   RDI R10 PF-END MEM-OFF ASM-SINK ENC-MOV-RM
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E copy JCC,
   RCX RDI -2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RCX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE apart JCC,
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE copy JCC,
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8  copy JMP,
   apart X64CODE:LBL,
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E copy JCC,
   long ?ROOM,
   RCX [char] \ IMM32,  1 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8
   copy X64CODE:LBL,
   long ?ROOM,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   0 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E counted JCC,
   RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8  R11 2 >IMM8 ASM-SINK ENC-ADD-RI8
   copy JMP,
   counted X64CODE:LBL,
   R11 R10 PF-FULL MEM-OFF ASM-SINK ENC-LEA
   R9 RDI ASM-SINK ENC-MOV-RR  R9 R11 ASM-SINK ENC-SUB-RR
   R9 1 >IMM8 ASM-SINK ENC-SHR-RI8 ;

\ PF-WIDE as `\\?\` and its full path, `\\?\UNC\` for a share, which Win32 takes
\ past MAX_PATH; a device path stays, as does the empty path. GetFullPathNameW
\ strips a last component's trailing spaces and dots and an inner one's
\ trailing dot, and makes a reserved name such as NUL, CON or COM1 its device,
\ so it gets no component of the path: the base comes from BASE, and the rest
\ follows it as COLLAPSE, leaves it, every component but an empty, `.` or `..`
\ one as given and `/` made `\`, as on Linux. OS-FILE's >VERBATIM
\ (src/lib/os-file/windows.f) follows the same rule. Fails when the full path,
\ or `\\?\` and it, passes WIDE-UNITS with its NUL.
: FULL-PATH, ( label -- ) {: fail:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: device:label copy:label long:label done:label :}
   X64CODE:LBL {: plain:label :}
   PF-WIDE done ?DEVICE,
   RAX R10 PF-WIDE MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   long BASE,  ROOT,  COLLAPSE,  long JOIN-REST,
   PF-FULL device ?DEVICE,
   RCX VERBATIM-UNITS IMM64,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-MOV-MR
   RDI R10 PF-WIDE 8 + MEM-OFF ASM-SINK ENC-LEA
   PF-FULL plain ?SEP,  PF-FULL 2 + plain ?SEP,
   R9 WIDE-UNITS 7 - >IMM32 ASM-SINK ENC-CMP-RI32  C-A long JCC,
   RCX UNC-UNITS IMM64,
   RCX R10 PF-WIDE 8 + MEM-OFF ASM-SINK ENC-MOV-MR
   RDI R10 PF-WIDE 16 + MEM-OFF ASM-SINK ENC-LEA
   R11 4 >IMM8 ASM-SINK ENC-ADD-RI8
   copy JMP,
   plain X64CODE:LBL,
   R9 WIDE-UNITS 5 - >IMM32 ASM-SINK ENC-CMP-RI32  C-A long JCC,
   copy JMP,
   device X64CODE:LBL,
   RDI R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   copy X64CODE:LBL,
   RAX R11 MEM-AT ASM-SINK ENC-MOVZX-16-RM
   0 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   R11 2 >IMM8 ASM-SINK ENC-ADD-RI8  RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE copy JCC,
   done JMP,
   long X64CODE:LBL,
   RAX ENAMETOOLONG negate >IMM32 ASM-SINK ENC-MOV-RI32  fail JMP,
   done X64CODE:LBL, ;

\ The NUL-terminated WTF-8 path at rsi, kept, as UTF-16 at PF-WIDE, made full.
\ Fails -EINVAL on bad WTF-8, (WIN-LONG-ERRNO)'s errno for a component past
\ NAME-MAX, else -ENAMETOOLONG; clobbers rax rcx rdi r9 r11.
: WIDE-PATH, ( label -- ) {: fail:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: count:label counted:label next:label one:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: bad:label long:label out:label done:label :}
   RDI RSI ASM-SINK ENC-MOV-RR
   count X64CODE:LBL,
   RAX RDI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E counted JCC,
   RDI ASM-SINK ENC-INC  count JMP,
   counted X64CODE:LBL,
   R11 R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  R11 ASM-SINK ENC-PUSH
   R9 R10 PF-WIDE WIDE-UNITS 1- 2 * + MEM-OFF ASM-SINK ENC-LEA
   next X64CODE:LBL,
   RSI RDI ASM-SINK ENC-CMP-RR  C-AE done JCC,
   bad DECODE,
   $10000 one BELOW,
   RCX R11 4 MEM-OFF ASM-SINK ENC-LEA
   RCX R9 ASM-SINK ENC-CMP-RR  C-A long JCC,
   PAIR!,  next JMP,
   one X64CODE:LBL,
   bad SPLIT-PAIR,
   RCX R11 2 MEM-OFF ASM-SINK ENC-LEA
   RCX R9 ASM-SINK ENC-CMP-RR  C-A long JCC,
   RAX UNIT!,  next JMP,
   bad X64CODE:LBL,
   RAX EINVAL negate >IMM32 ASM-SINK ENC-MOV-RI32  out JMP,
   long X64CODE:LBL,
   RAX ENAMETOOLONG negate >IMM32 ASM-SINK ENC-MOV-RI32
   out X64CODE:LBL,
   RCX ASM-SINK ENC-POP  fail JMP,
   done X64CODE:LBL,
   RCX ZERO-REG,  RCX UNIT!,  RCX ASM-SINK ENC-POP
   LONG-ERRNO-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE fail JCC,
   fail FULL-PATH, ;

\ rax = CreateFileW of the path at PF-WIDE for the access, sharing everything,
\ an existing file, with the flags in r9.
: OPEN-FLAGGED, ( n -- ) {: access:n :}
   0 PUSH-IMM,  R9 ASM-SINK ENC-PUSH  OPEN-EXISTING PUSH-IMM,  0 PUSH-IMM,
   SHARE-ALL PUSH-IMM,  access PUSH-IMM,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   s" CreateFileW" 7 WIN-CALL, ;

: OPEN-WIDE, ( n n -- ) {: access:n flags:n :}
   R9 flags IMM32,  access OPEN-FLAGGED, ;

\ r9 = flags or extra, but flags alone when r8 to rsi is `.` or a drive such as
\ `C:`: their working directory's path may end in a link. Clobbers rax and rcx.
: CWD-FLAGS, ( n n -- ) {: flags:n extra:n :}
   R9 flags extra or IMM32,
   extra 0= if exit then
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: drive:label cwd:label done:label :}
   RCX RSI ASM-SINK ENC-MOV-RR  RCX R8 ASM-SINK ENC-SUB-RR
   RAX R8 MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE drive JCC,
   RAX [char] . >IMM8 ASM-SINK ENC-CMP-RI8  C-E cwd JCC,
   done JMP,
   drive X64CODE:LBL,
   RCX 2 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   RCX R8 1 MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RCX [char] : >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   RAX $20 >IMM8 ASM-SINK ENC-OR-RI8
   RAX [char] a >IMM8 ASM-SINK ENC-SUB-RI8
   RAX [char] z [char] a - >IMM8 ASM-SINK ENC-CMP-RI8  C-A done JCC,
   cwd X64CODE:LBL,
   R9 flags IMM32,
   done X64CODE:LBL, ;

\ Jumps to the label when rax is INVALID_HANDLE_VALUE.
: ?INVALID, ( label -- ) {: to:label :}
   RAX -1 >IMM32 ASM-SINK ENC-CMP-RI32  C-E to JCC, ;

\ CloseHandle of PF-HANDLE; rax comes back.
: CLOSE-HELD, ( -- )
   RAX R10 PF-SAVED MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-RM  RCX ASM-SINK ENC-PUSH
   s" CloseHandle" 1 WIN-CALL,
   RAX R10 PF-SAVED MEM-OFF ASM-SINK ENC-MOV-RM ;

\ NAME_MAX, which NTFS shares: CreateFileW answers ERROR_INVALID_NAME for a
\ longer component, where POSIX answers ENAMETOOLONG.
255 constant NAME-MAX
267 constant ERROR-DIRECTORY

\ (WIN-LONG-ERRNO): rax = 0 when no component of PF-WIDE's path passes NAME-MAX
\ units, else -errno as Linux's walk, links followed, fails first, as OS-FILE's
\ LONG-ERRNO: ENAMETOOLONG for the path's first component; else the path cut
\ before that component, made full, fails with its own errno, or answers
\ ENAMETOOLONG when it is a directory and ENOTDIR when not. Made full, the cut
\ path's `..` collapses by name, as in every path row, so a file or missing
\ folder before it does not fail as it does in Linux's walk. Cuts PF-WIDE only
\ when it answers an errno. Clobbers rcx, rdi, r9 and r11, inside a frame
\ record.
: LONG-ERRNO-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label sep:label next:label cut:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: failed:label opened:label shut:label none:label :}
   X64CODE:LBL X64CODE:LBL {: out:label end:label :}
   s" (WIN-LONG-ERRNO)" LONG-ERRNO-LBL LABEL>N end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   LONG-ERRNO-LBL X64CODE:LBL,  RECORD-OPEN,
   RDI R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   R9 ZERO-REG,
   \ `X:` and a name name it in drive X's working directory: the count starts
   \ past the drive.
   RAX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX $20 >IMM8 ASM-SINK ENC-OR-RI8
   RAX [char] a >IMM8 ASM-SINK ENC-SUB-RI8
   RAX [char] z [char] a - >IMM8 ASM-SINK ENC-CMP-RI8  C-A scan JCC,
   RAX RDI 2 MEM-OFF ASM-SINK ENC-MOVZX-16-RM
   RAX [char] : >IMM8 ASM-SINK ENC-CMP-RI8  C-NE scan JCC,
   RDI 4 >IMM8 ASM-SINK ENC-ADD-RI8
   scan X64CODE:LBL,
   RAX RDI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E sep JCC,
   RAX [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-E sep JCC,
   R9 ASM-SINK ENC-INC
   R9 NAME-MAX >IMM32 ASM-SINK ENC-CMP-RI32  C-A cut JCC,
   next JMP,
   sep X64CODE:LBL,
   R9 ZERO-REG,
   next X64CODE:LBL,
   RDI 2 >IMM8 ASM-SINK ENC-ADD-RI8  scan JMP,
   cut X64CODE:LBL,
   RDI NAME-MAX 2 * >IMM32 ASM-SINK ENC-SUB-RI32
   RAX ENAMETOOLONG negate >IMM32 ASM-SINK ENC-MOV-RI32
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   RDI RCX ASM-SINK ENC-CMP-RR  C-E out JCC,
   RCX ZERO-REG,  1 >R16 RDI MEM-AT ASM-SINK ENC-MOV16-MR
   out FULL-PATH,
   READ-ATTRIBUTES BACKUP-SEMANTICS OPEN-WIDE,
   RAX -1 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE opened JCC,
   \ A file link opened with a trailing separator answers ERROR_DIRECTORY
   \ whatever it resolves to, so the cut path opens again without it.
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX ERROR-DIRECTORY >IMM32 ASM-SINK ENC-CMP-RI32  C-NE failed JCC,
   WIDE-END,
   RCX ZERO-REG,  1 >R16 RDI -2 MEM-OFF ASM-SINK ENC-MOV16-MR
   READ-ATTRIBUTES BACKUP-SEMANTICS OPEN-WIDE,
   RAX -1 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE opened JCC,
   failed X64CODE:LBL,
   PATH-ERRNO-LBL CALL,  out JMP,
   opened X64CODE:LBL,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-MR
   8 PUSH-IMM,
   RCX R10 PF-TAG MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   ATTRIBUTE-TAG-INFO PUSH-IMM,
   RAX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandleEx" 4 WIN-CALL,
   R11 ENOTDIR negate >IMM32 ASM-SINK ENC-MOV-RI32
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E shut JCC,
   0 >R32 R10 PF-TAG MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32  C-E shut JCC,
   R11 ENAMETOOLONG negate >IMM32 ASM-SINK ENC-MOV-RI32
   shut X64CODE:LBL,
   RAX R11 ASM-SINK ENC-MOV-RR
   CLOSE-HELD,  out JMP,
   none X64CODE:LBL,
   RAX ZERO-REG,
   out X64CODE:LBL,
   RECORD-CLOSE,  X64CODE:RET,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

\ ( path -- fd|-1 ) Opened for reading, sharing read, write and delete; a
\ directory opens too.
: OPEN-RD-ROW ( -- )
   X64CODE:LBL {: done:label :}
   RSI POP,
   PATH-FRAME-OPEN,
   done WIDE-PATH,
   GENERIC-READ BACKUP-SEMANTICS OPEN-WIDE,
   RAX -1 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE done JCC,
   PATH-ERRNO-LBL CALL,
   done X64CODE:LBL,
   PATH-FRAME-CLOSE,  ERRNO-PUSH, ;

\ ( path -- fd|-1 ) The directory the path names, opened as OPEN-RD-ROW opens
\ one; a file that is not one is closed again and fails ENOTDIR.
: OPEN-DIR-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: failed:label held:label dir:label done:label :}
   RSI POP,
   PATH-FRAME-OPEN,
   done WIDE-PATH,
   GENERIC-READ BACKUP-SEMANTICS OPEN-WIDE,
   failed ?INVALID,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R10 PF-INFO MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandle" 2 WIN-CALL,
   held ?FALSE,
   8 >R32 R10 PF-INFO MEM-OFF ASM-SINK ENC-MOV32-RM
   R8 ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32  C-NE dir JCC,
   RAX ENOTDIR negate >IMM32 ASM-SINK ENC-MOV-RI32  CLOSE-HELD,  done JMP,
   held X64CODE:LBL,
   WIN-ERRNO-LBL CALL,  CLOSE-HELD,  done JMP,
   dir X64CODE:LBL,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-RM  done JMP,
   failed X64CODE:LBL,
   PATH-ERRNO-LBL CALL,
   done X64CODE:LBL,
   PATH-FRAME-CLOSE,  ERRNO-PUSH, ;

\ ( fd -- ) CloseHandle of the handle the descriptor names. As Linux's close,
\ it answers nothing and leaves the errno cell alone.
: CLOSE-ROW ( -- )
   RDI POP,  STD-HANDLE,
   RAX ASM-SINK ENC-PUSH
   s" CloseHandle" 1 WIN-CALL, ;

\ r9 = 1 when the path from r8 to rsi ends `/`, `\`, `/.` or `\.`, which only a
\ directory satisfies; else 0.
: TRAILING, ( -- )
   X64CODE:LBL X64CODE:LBL {: yes:label done:label :}
   R9 ZERO-REG,
   RSI R8 ASM-SINK ENC-CMP-RR  C-E done JCC,
   RAX RSI -1 MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RAX [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC,
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC,
   RAX [char] . >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   RCX RSI ASM-SINK ENC-MOV-RR  RCX R8 ASM-SINK ENC-SUB-RR
   RCX 2 >IMM8 ASM-SINK ENC-CMP-RI8  C-B done JCC,
   RAX RSI -2 MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RAX [char] / >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC,
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   yes X64CODE:LBL,
   R9 1 IMM32,
   done X64CODE:LBL, ;

\ Jumps to the label when r9 marks the path TRAILING, read and the attributes
\ in r lack ATTR-DIRECTORY: POSIX answers ENOTDIR there, Windows a file's mode.
: ?NOTDIR, ( r64 label -- ) {: attrs:r64 to:label :}
   X64CODE:LBL {: done:label :}
   attrs ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32  C-NE done JCC,
   R9 R9 ASM-SINK ENC-TEST-RR  C-NE to JCC,
   done X64CODE:LBL, ;

\ ( path mode -- 0|-1 ) W_OK fails EACCES for a read-only file; Windows has no
\ execute bit.
: ACCESS-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: failed:label notdir:label ok:label done:label :}
   RDX POP,  RSI POP,
   PATH-FRAME-OPEN,
   R8 RSI ASM-SINK ENC-MOV-RR
   done WIDE-PATH,
   TRAILING,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   s" GetFileAttributesW" 1 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RCX $FFFFFFFF IMM32,
   RAX RCX ASM-SINK ENC-CMP-RR  C-E failed JCC,
   RAX notdir ?NOTDIR,
   RAX ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32  C-NE ok JCC,
   RDX W-OK >IMM32 ASM-SINK ENC-TEST-RI32  C-E ok JCC,
   RAX ATTR-READONLY >IMM32 ASM-SINK ENC-TEST-RI32  C-E ok JCC,
   RAX EACCES negate >IMM32 ASM-SINK ENC-MOV-RI32  done JMP,
   notdir X64CODE:LBL,
   RAX ENOTDIR negate >IMM32 ASM-SINK ENC-MOV-RI32  done JMP,
   ok X64CODE:LBL,
   RAX ZERO-REG,  done JMP,
   failed X64CODE:LBL,
   PATH-ERRNO-LBL CALL,
   done X64CODE:LBL,
   PATH-FRAME-CLOSE,  ERRNO-PUSH, ;

\ rax = the u32 pair at frame offset off, high then low, as one number.
: HL@, ( n -- ) {: off:n :}
   0 >R32 R10 off MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX 32 >IMM8 ASM-SINK ENC-SHL-RI8
   1 >R32 R10 off 4 + MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX RCX ASM-SINK ENC-OR-RR ;

\ The facts PF-INFO and PF-TAG hold, r8 the attributes, into the stat64 layout
\ at rdi: a link's mode for a name-surrogate reparse point, ctime the last
\ write, since Windows keeps no change time there. Clobbers rax, rcx, rdx, r11.
: STAT-FILL, ( -- )
   X64CODE:LBL {: moded:label :}
   RCX FS-ABI:S-IFREG $1B6 or IMM32,
   R11 FS-ABI:S-IFREG $124 or IMM32,
   R8 ATTR-READONLY >IMM32 ASM-SINK ENC-TEST-RI32
   C-NE RCX R11 ASM-SINK ENC-CMOVCC
   R11 FS-ABI:S-IFDIR $1FF or IMM32,
   R8 ATTR-DIRECTORY >IMM32 ASM-SINK ENC-TEST-RI32
   C-NE RCX R11 ASM-SINK ENC-CMOVCC
   R8 ATTR-REPARSE >IMM32 ASM-SINK ENC-TEST-RI32  C-E moded JCC,
   0 >R32 R10 PF-TAG MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX ATTR-REPARSE >IMM32 ASM-SINK ENC-TEST-RI32  C-E moded JCC,
   0 >R32 R10 PF-TAG 4 + MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX NAME-SURROGATE >IMM32 ASM-SINK ENC-TEST-RI32  C-E moded JCC,
   RCX FS-ABI:S-IFLNK $1FF or IMM32,
   moded X64CODE:LBL,
   1 >R16 RDI FS-ABI:STAT-MODE-OFF MEM-OFF ASM-SINK ENC-MOV16-MR
   0 >R32 R10 PF-INFO INFO-VOLUME + MEM-OFF ASM-SINK ENC-MOV32-RM
   0 >R32 RDI STAT-DEV-OFF MEM-OFF ASM-SINK ENC-MOV32-MR
   0 >R32 R10 PF-INFO INFO-LINKS + MEM-OFF ASM-SINK ENC-MOV32-RM
   RCX $FFFF IMM32,
   RAX RCX ASM-SINK ENC-CMP-RR  C-A RAX RCX ASM-SINK ENC-CMOVCC
   0 >R16 RDI STAT-NLINK-OFF MEM-OFF ASM-SINK ENC-MOV16-MR
   PF-INFO INFO-INDEX-HIGH + HL@,
   RAX RDI STAT-INO-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   PF-INFO INFO-SIZE-HIGH + HL@,
   RAX RDI FS-ABI:STAT-SIZE-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   \ The FILETIME's ticks from 1601 split exactly, since 1970 is a whole
   \ second later.
   RAX R10 PF-INFO INFO-WRITE-TIME + MEM-OFF ASM-SINK ENC-MOV-RM
   RDX ZERO-REG,  RCX TICKS-PER-S IMM32,  RCX ASM-SINK ENC-DIV
   RCX S-1601-TO-1970 IMM64,  RAX RCX ASM-SINK ENC-SUB-RR
   RDX RDX 100 >IMM32 ASM-SINK ENC-IMUL-RRI32
   RAX RDI FS-ABI:STAT-MTIME-SEC-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDI FS-ABI:STAT-CTIME-SEC-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   RDX RDI FS-ABI:STAT-MTIME-NS-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   RDX RDI FS-ABI:STAT-CTIME-NS-OFF MEM-OFF ASM-SINK ENC-MOV-MR ;

\ ( path buf -- 0|-1 ) The stat64 layout of the file opened for its attributes
\ with the extra CreateFileW flags; OPEN-REPARSE stats a link itself.
: STAT-ROW ( n -- ) {: extra:n :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: tagged:label notdir:label held:label failed:label done:label :}
   RDX POP,  RSI POP,
   PATH-FRAME-OPEN,
   R8 RSI ASM-SINK ENC-MOV-RR
   done WIDE-PATH,
   BACKUP-SEMANTICS extra CWD-FLAGS,
   READ-ATTRIBUTES OPEN-FLAGGED,
   failed ?INVALID,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R10 PF-INFO MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandle" 2 WIN-CALL,
   held ?FALSE,
   TRAILING,
   8 >R32 R10 PF-INFO MEM-OFF ASM-SINK ENC-MOV32-RM
   R8 notdir ?NOTDIR,
   R8 ATTR-REPARSE >IMM32 ASM-SINK ENC-TEST-RI32  C-E tagged JCC,
   8 PUSH-IMM,
   RCX R10 PF-TAG MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   ATTRIBUTE-TAG-INFO PUSH-IMM,
   RCX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-RM  RCX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandleEx" 4 WIN-CALL,
   held ?FALSE,
   tagged X64CODE:LBL,
   RDI RDX ASM-SINK ENC-MOV-RR
   STAT-FILL,
   RAX ZERO-REG,
   CLOSE-HELD,  done JMP,
   notdir X64CODE:LBL,
   RAX ENOTDIR negate >IMM32 ASM-SINK ENC-MOV-RI32  CLOSE-HELD,  done JMP,
   held X64CODE:LBL,
   WIN-ERRNO-LBL CALL,  CLOSE-HELD,  done JMP,
   failed X64CODE:LBL,
   PATH-ERRNO-LBL CALL,
   done X64CODE:LBL,
   PATH-FRAME-CLOSE,  ERRNO-PUSH, ;

\ ( fd buf -- 0|-1 ) The stat64 layout of the file the descriptor's handle
\ names, as STAT-ROW fills it, in a frame of the fields below PF-ROOT alone.
: FSTAT-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: tagged:label failed:label done:label :}
   RDX POP,  RDI POP,
   RSP PF-ROOT >IMM32 ASM-SINK ENC-SUB-RI32
   R10 RSP ASM-SINK ENC-MOV-RR
   STD-HANDLE,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R10 PF-INFO MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandle" 2 WIN-CALL,
   failed ?FALSE,
   8 >R32 R10 PF-INFO MEM-OFF ASM-SINK ENC-MOV32-RM
   R8 ATTR-REPARSE >IMM32 ASM-SINK ENC-TEST-RI32  C-E tagged JCC,
   8 PUSH-IMM,
   RCX R10 PF-TAG MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   ATTRIBUTE-TAG-INFO PUSH-IMM,
   RCX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-RM  RCX ASM-SINK ENC-PUSH
   s" GetFileInformationByHandleEx" 4 WIN-CALL,
   failed ?FALSE,
   tagged X64CODE:LBL,
   RDI RDX ASM-SINK ENC-MOV-RR
   STAT-FILL,
   RAX ZERO-REG,  done JMP,
   failed X64CODE:LBL,
   WIN-ERRNO-LBL CALL,
   done X64CODE:LBL,
   RSP PF-ROOT >IMM32 ASM-SINK ENC-ADD-RI32
   ERRNO-PUSH, ;

\ rsi = the unit PF-WIDE's DOS path starts at: past `\\?\`; for `\\?\UNC\`,
\ its C, made `\`, so the path reads `\\server\share`.
: DOS-START, ( -- )
   X64CODE:LBL {: done:label :}
   RSI R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA
   RAX RSI MEM-AT ASM-SINK ENC-MOV-RM
   RCX VERBATIM-UNITS IMM64,
   RAX RCX ASM-SINK ENC-CMP-RR  C-NE done JCC,
   RSI 8 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RSI MEM-AT ASM-SINK ENC-MOV-RM
   RCX UNC-UNITS IMM64,
   RAX RCX ASM-SINK ENC-CMP-RR  C-NE done JCC,
   RSI 4 >IMM8 ASM-SINK ENC-ADD-RI8
   RCX [char] \ IMM32,
   1 >R16 RSI MEM-AT ASM-SINK ENC-MOV16-MR
   done X64CODE:LBL, ;

\ The r9 bytes at r8 with each `\` made `/`. Clobbers rax, rcx and r11.
: SLASHES, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label keep:label done:label :}
   RCX ZERO-REG,
   R11 [char] / IMM32,
   next X64CODE:LBL,
   RCX R9 ASM-SINK ENC-CMP-RR  C-AE done JCC,
   RAX R8 RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX [char] \ >IMM8 ASM-SINK ENC-CMP-RI8  C-NE keep JCC,
   11 >R8 R8 RCX 1 0 MEM-IDX ASM-SINK ENC-MOV8-MR
   keep X64CODE:LBL,
   RCX ASM-SINK ENC-INC  next JMP,
   done X64CODE:LBL, ;

\ ( pathz dst capacity -- length | -1 | -2 ) The final path, links followed,
\ as NUL-terminated WTF-8 with `/` separators, C:/... or //server/share/...;
\ -2 when it does not fit, -1 with the errno. The errno cell takes 0 unless
\ the answer is -1.
: REALPATH-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: short:label kept:label held:label failed:label :}
   X64CODE:LBL X64CODE:LBL {: fail:label done:label :}
   RDX POP,  R8 POP,  RSI POP,
   PATH-FRAME-OPEN,
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE short JCC,
   fail WIDE-PATH,
   READ-ATTRIBUTES BACKUP-SEMANTICS OPEN-WIDE,
   failed ?INVALID,
   RAX R10 PF-HANDLE MEM-OFF ASM-SINK ENC-MOV-MR
   0 PUSH-IMM,  WIDE-UNITS PUSH-IMM,
   RCX R10 PF-WIDE MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-PUSH
   s" GetFinalPathNameByHandleW" 4 WIN-CALL,
   held ?FALSE,
   CLOSE-HELD,
   RAX WIDE-UNITS >IMM32 ASM-SINK ENC-CMP-RI32  C-AE short JCC,
   DOS-START,
   RSI ASM-SINK ENC-PUSH
   RDI ZERO-REG,  false X64BOOT:TO-WTF8,
   RSI ASM-SINK ENC-POP
   RDI RDX ASM-SINK ENC-CMP-RR  C-A short JCC,
   R9 RDI ASM-SINK ENC-MOV-RR  R9 ASM-SINK ENC-DEC
   RDI R8 ASM-SINK ENC-MOV-RR  true X64BOOT:TO-WTF8,
   SLASHES,
   RAX R9 ASM-SINK ENC-MOV-RR  kept JMP,
   short X64CODE:LBL,
   RAX -2 >IMM32 ASM-SINK ENC-MOV-RI32
   kept X64CODE:LBL,
   RCX ZERO-REG,
   RCX DATA-REG FS-ABI:ERRNO-OFF MEM-OFF ASM-SINK ENC-MOV-MR  done JMP,
   held X64CODE:LBL,
   WIN-ERRNO-LBL CALL,  CLOSE-HELD,  fail JMP,
   failed X64CODE:LBL,
   PATH-ERRNO-LBL CALL,
   fail X64CODE:LBL,
   RCX RAX ASM-SINK ENC-MOV-RR  RCX ASM-SINK ENC-NEG
   RCX DATA-REG FS-ABI:ERRNO-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   RAX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   PATH-FRAME-CLOSE,  RAX PUSH, ;

\ ---- errno text --------------------------------------------------------------
\ strerror-r states glibc's text for errno 0 and each errno OS-FILE names on
\ Windows, and glibc's "Unknown error N" for any other.

: UNKNOWN$ ( -- str ) s" Unknown error " ;
\ Below rsp: "Unknown error " and a C int's sign and digits.
32 constant TEXT-BYTES

\ Jumps to known with r8 at the text and r9 its length when rax holds errno e.
: TEXT-OF, ( n str label -- ) {: e:n text:str known:label :}
   X64CODE:LBL X64CODE:LBL {: next:label at:label :}
   RAX e >IMM32 ASM-SINK ENC-CMP-RI32  C-NE next JCC,
   R8 at LEA-REL,  R9 text STR:LEN IMM32,  known JMP,
   next X64CODE:LBL,
   at text X64CODE:DATA-AFTER ;

: TEXTS, ( label -- ) {: known:label :}
   0 s" Success" known TEXT-OF,
   EPERM s" Operation not permitted" known TEXT-OF,
   ENOENT s" No such file or directory" known TEXT-OF,
   ESRCH s" No such process" known TEXT-OF,
   EINTR s" Interrupted system call" known TEXT-OF,
   EIO s" Input/output error" known TEXT-OF,
   ENXIO s" No such device or address" known TEXT-OF,
   EBADF s" Bad file descriptor" known TEXT-OF,
   ENOMEM s" Cannot allocate memory" known TEXT-OF,
   EACCES s" Permission denied" known TEXT-OF,
   EEXIST s" File exists" known TEXT-OF,
   EXDEV s" Invalid cross-device link" known TEXT-OF,
   ENOTDIR s" Not a directory" known TEXT-OF,
   EISDIR s" Is a directory" known TEXT-OF,
   EINVAL s" Invalid argument" known TEXT-OF,
   ENFILE s" Too many open files in system" known TEXT-OF,
   EMFILE s" Too many open files" known TEXT-OF,
   ENOSPC s" No space left on device" known TEXT-OF,
   ESPIPE s" Illegal seek" known TEXT-OF,
   ERANGE s" Numerical result out of range" known TEXT-OF,
   ENAMETOOLONG s" File name too long" known TEXT-OF,
   ENOSYS s" Function not implemented" known TEXT-OF,
   ENOTEMPTY s" Directory not empty" known TEXT-OF,
   ELOOP s" Too many levels of symbolic links" known TEXT-OF,
   ENODATA s" No data available" known TEXT-OF,
   EAGAIN s" Resource temporarily unavailable" known TEXT-OF,
   EPIPE s" Broken pipe" known TEXT-OF,
   ESTALE s" Stale file handle" known TEXT-OF, ;

\ r8 = "Unknown error N" below rsp + TEXT-BYTES, r9 its length, for the C int
\ in rax. Clobbers rax, rcx, rdx, rsi and rdi.
: UNKNOWN-TEXT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: positive:label unsigned:label head:label :}
   R9 RAX ASM-SINK ENC-MOV-RR
   RSI RSP TEXT-BYTES MEM-OFF ASM-SINK ENC-LEA
   RAX RAX ASM-SINK ENC-TEST-RR  C-GE positive JCC,
   RAX ASM-SINK ENC-NEG
   positive X64CODE:LBL,
   DIGITS,
   R9 R9 ASM-SINK ENC-TEST-RR  C-GE unsigned JCC,
   RSI ASM-SINK ENC-DEC
   RCX [char] - IMM32,  1 >R8 RSI MEM-AT ASM-SINK ENC-MOV8-MR
   unsigned X64CODE:LBL,
   RSI UNKNOWN$ STR:LEN >IMM8 ASM-SINK ENC-SUB-RI8
   R8 RSI ASM-SINK ENC-MOV-RR  RDI RSI ASM-SINK ENC-MOV-RR
   RSI head LEA-REL,  RCX UNKNOWN$ STR:LEN IMM32,  ASM-SINK ENC-REP-MOVSB
   R9 RSP TEXT-BYTES MEM-OFF ASM-SINK ENC-LEA
   R9 R8 ASM-SINK ENC-SUB-RR
   head UNKNOWN$ X64CODE:DATA-AFTER ;

\ ( n ^u8 n -- n ) The twin of glibc's __xpg_strerror_r, reading errno n as a
\ C int.
: STRERROR-R-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: known:label copy:label done:label :}
   R11 POP,  R10 POP,  RAX POP,
   RAX 0 >R32 ASM-SINK ENC-MOVSXD-RR
   RSP TEXT-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   known TEXTS,
   UNKNOWN-TEXT,
   RDX EINVAL IMM32,  copy JMP,
   known X64CODE:LBL,
   RDX ZERO-REG,  RCX ERANGE IMM32,
   R11 R9 ASM-SINK ENC-CMP-RR  C-BE RDX RCX ASM-SINK ENC-CMOVCC
   copy X64CODE:LBL,
   R11 R11 ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX R11 -1 MEM-OFF ASM-SINK ENC-LEA
   RCX R9 ASM-SINK ENC-CMP-RR  C-A RCX R9 ASM-SINK ENC-CMOVCC
   RDI R10 ASM-SINK ENC-MOV-RR  RSI R8 ASM-SINK ENC-MOV-RR  ASM-SINK ENC-REP-MOVSB
   RAX ZERO-REG,  0 >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
   done X64CODE:LBL,
   RSP TEXT-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   RDX PUSH, ;

public

\ The seam answers these rows, FFI,'s and TASK,'s alone: a reached call to any
\ other row is the link's E-LINK-FOREIGN-WORD.
: SYSCALLS, ( -- )
   X64CODE:LBL WIN-ERRNO-CELL !  X64CODE:LBL PATH-ERRNO-CELL !
   X64CODE:LBL LONG-ERRNO-CELL !
   s" read" [: READ-ROW ;] FPRIM
   s" write" [: WRITE-ROW ;] FPRIM
   s" map-anon" [: MAP-ANON-ROW ;] FPRIM
   \ VirtualAlloc places a reservation at its 64 KiB allocation granularity.
   s" map-align" [: RAX 65536 IMM32,  RAX PUSH, ;] PRIM
   s" munmap" [: MUNMAP-ROW ;] FPRIM
   \ Windows runs no memory hook: the note is dropped.
   s" block-note" [: DSP 2 CELL * >IMM8 ASM-SINK ENC-SUB-RI8 ;] PRIM
   s" mremap" [: MREMAP-ROW ;] FPRIM
   s" env-match" [: ENV-MATCH-ROW ;] FPRIM
   s" epoch-seconds" [: EPOCH-ROW ;] FPRIM
   s" epoch-ns" [: EPOCH-NS-ROW ;] FPRIM
   s" mono-ns" [: MONO-ROW ;] FPRIM
   s" getpid" [: GETPID-ROW ;] FPRIM
   s" open-rd" [: OPEN-RD-ROW ;] FPRIM
   s" open-dir" [: OPEN-DIR-ROW ;] FPRIM
   \ CreateFileW waits for no writer, so open-rd's row serves.
   s" open-nowait" [: OPEN-RD-ROW ;] FPRIM
   s" close" [: CLOSE-ROW ;] FPRIM
   s" access" [: ACCESS-ROW ;] FPRIM
   s" stat64" [: 0 STAT-ROW ;] FPRIM
   s" lstat64" [: OPEN-REPARSE STAT-ROW ;] FPRIM
   s" fstat64" [: FSTAT-ROW ;] FPRIM
   s" realpath" [: REALPATH-ROW ;] FPRIM
   \ errno-cell: the thread's last-error value, TEB.LastErrorValue at $68 past
   \ the TEB gs:$30 holds, which GetLastError reads and SetLastError writes;
   \ Zig's std.os.windows.GetLastError reads teb().LastErrorValue the same way.
   s" errno-cell" [: RAX $30 ASM-SINK ENC-MOV-GS  RAX $68 >IMM8 ASM-SINK ENC-ADD-RI8  RAX PUSH, ;] PRIM
   s" strerror-r" [: STRERROR-R-ROW ;] FPRIM
   WIN-ERRNO-HELPER,  PATH-ERRNO-HELPER,  LONG-ERRNO-HELPER, ;

private

\ Outbound C calls publish a per-thread VM frame for callback-entry.
0 constant CBO-ARG
8 constant CBO-COUNT
16 constant CBO-FN
24 constant CBO-CLAIM
32 constant CBO-XDS
40 constant CBO-NDICT
48 constant CBO-CP
56 constant CBO-BYTES

\ Claims the region for this thread before publishing its VM frame; a nested
\ call keeps the claim, another thread dies 106. Keeps rax, r10 and r11.
: CB-ENTER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: held:label busy:label done:label past:label :}
   RSP CBO-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RSP CBO-ARG MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBO-COUNT MEM-OFF ASM-SINK ENC-MOV-MR
   R11 RSP CBO-FN MEM-OFF ASM-SINK ENC-MOV-MR
   X64BOOT:CB-SELF,
   R9 RAX ASM-SINK ENC-MOV-RR
   R8 DATA-REG CB-OWNER MEM-OFF ASM-SINK ENC-LEA
   RCX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RCX R9 ASM-SINK ENC-CMP-RR  C-E held JCC,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE busy JCC,
   RAX ZERO-REG,
   R9 R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE busy JCC,
   RCX 1 IMM32,  done JMP,
   held X64CODE:LBL,  RCX ZERO-REG,
   done X64CODE:LBL,
   RCX RSP CBO-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-CP MEM-OFF ASM-SINK ENC-MOV-MR
   DSP DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   NDICT-REG DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   CP-REG DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RSP CBO-ARG MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBO-COUNT MEM-OFF ASM-SINK ENC-MOV-RM
   R11 RSP CBO-FN MEM-OFF ASM-SINK ENC-MOV-RM
   past JMP,
   busy X64CODE:LBL,
   \ The record's `in` is the return address, in the row's frame record.
   s" E-CALLBACK" FAULT-RECORD:CB-CONTEXT-BUSY$ X64CRASH:FAULT-OPEN,
   RDI FRAME-REG CELL MEM-OFF ASM-SINK ENC-MOV-RM  RSI DBASE@,
   RDX NDICT-REG ASM-SINK ENC-MOV-RR  X64CRASH:FAULT-IN,
   FAULT-RECORD:CB-CONTEXT-BUSY-HELP$ EXIT-STATUS:CALLBACK X64CRASH:FAULT-STOP,
   past X64CODE:LBL, ;

\ Restores the previous frame before releasing a claim; x86 stores are
\ ordered, so the release needs no fence. Keeps every register but r8.
: CB-LEAVE, ( -- )
   X64CODE:LBL {: kept:label :}
   R8 RSP CBO-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-CP MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   RSP CBO-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   R8 R8 ASM-SINK ENC-TEST-RR  C-E kept JCC,
   R8 ZERO-REG,
   R8 DATA-REG CB-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   kept X64CODE:LBL, ;

\ Calls r10 under the Microsoft convention with n argument cells from rax up,
\ all read before a callback can push over them, and pushes the answer.
: FFI-CALL, ( n -- ) {: n:n :}
   CB-ENTER,
   n WIN-FRAME,  R10 FOREIGN-CALL,  n WIN-UNFRAME,
   CB-LEAVE,
   RAX PUSH, ;

\ ffi-call-n ( argbuf nargs fn -- ret ): argbuf's eight cells, whatever nargs
\ is.
: FFI-CALL-N-BODY ( -- )
   R10 POP,  DROP,  RAX POP,  8 FFI-CALL, ;

\ ffi-call-k ( x1 .. xk fn -- n ), k from 0 to 8: x1, the deepest cell, is
\ argument 1.
: FFI-CALL-K-BODY ( n -- ) {: k:n :}
   R10 POP,
   k 0 > if  DSP k CELL * >IMM8 ASM-SINK ENC-SUB-RI8  then
   RAX DSP ASM-SINK ENC-MOV-RR
   k FFI-CALL, ;

\ ffi-call-abi(-r) ( argbuf fpbuf stackbuf nstack fn -- n|r ): argbuf[k] and
\ fpbuf[k] fill both registers of argument k < 4, stackbuf the rest in order.
: FFI-CALL-ABI-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: counted:label next:label copied:label :}
   R10 POP,  R11 POP,  RSI POP,  RDX POP,  RAX POP,
   R11 R11 ASM-SINK ENC-TEST-RR  C-GE counted JCC,
   R11 ZERO-REG,
   counted X64CODE:LBL,
   CB-ENTER,
   RDI RSP ASM-SINK ENC-MOV-RR                    \ the callee keeps rdi
   RCX R11 ASM-SINK ENC-MOV-RR  RCX 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RSP RCX ASM-SINK ENC-SUB-RR
   RSP HOME-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   next X64CODE:LBL,
   R11 R11 ASM-SINK ENC-TEST-RR  C-E copied JCC,
   R11 ASM-SINK ENC-DEC
   RCX RSI R11 8 0 MEM-IDX ASM-SINK ENC-MOV-RM
   RCX RSP R11 8 HOME-BYTES MEM-IDX ASM-SINK ENC-MOV-MR
   next JMP,
   copied X64CODE:LBL,
   ARG-REGS 0 ?do  i >XMM RDX i CELL * MEM-OFF ASM-SINK ENC-MOVSD-RM  loop
   RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX RAX 8 MEM-OFF ASM-SINK ENC-MOV-RM
   R8 RAX 16 MEM-OFF ASM-SINK ENC-MOV-RM
   R9 RAX 24 MEM-OFF ASM-SINK ENC-MOV-RM
   R10 FOREIGN-CALL,
   RSP RDI ASM-SINK ENC-MOV-RR
   CB-LEAVE, ;

\ The Microsoft x64 twin of linux-x86-64/rows.f TASK-ENTRY,: a thread start
\ routine whose one argument, in rcx, is the TASK-ABI descriptor. The callee
\ keeps rbx rbp rdi rsi r12-r15 and xmm6-xmm15: the VM's six registers, rdi
\ and rsi, which Habu code uses as scratch, and xmm6-xmm15, which compiled
\ code's float vregs and row sha256-blocks write, are saved. The thread keeps
\ its fault handler's stack before the body (X64BOOT:SIGNAL-STACK,). As on
\ Linux it writes the TCB address into the task's region and, once the body
\ returns, DONE into the status through xchg's release; never RUNNING, which
\ TASK:ACTIVATE stores before the thread starts. As on Linux, r13 is 0 from
\ before the first push, C's r13 reaching its cell through r11.
: SAVE-VM, ( -- )
   R11 DATA-REG ASM-SINK ENC-MOV-RR  DATA-REG ZERO-REG,
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   INDEX-REG ASM-SINK ENC-PUSH  RBP ASM-SINK ENC-PUSH  DSP ASM-SINK ENC-PUSH
   R11 ASM-SINK ENC-PUSH  NDICT-REG ASM-SINK ENC-PUSH  CP-REG ASM-SINK ENC-PUSH ;
: RESTORE-VM, ( -- )
   CP-REG ASM-SINK ENC-POP  NDICT-REG ASM-SINK ENC-POP  DATA-REG ASM-SINK ENC-POP
   DSP ASM-SINK ENC-POP  RBP ASM-SINK ENC-POP  INDEX-REG ASM-SINK ENC-POP
   RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP ;

6 constant XMM-KEPT                      \ the first callee-kept register
10 constant XMM-KEPT-N

: XMM-SLOT ( n -- xmm mem )
   dup XMM-KEPT + >XMM  RSP rot XMM-BYTES * MEM-OFF ;

: SAVE-XMM, ( -- )
   RSP XMM-KEPT-N XMM-BYTES * >IMM32 ASM-SINK ENC-SUB-RI32
   XMM-KEPT-N 0 ?do  i XMM-SLOT ASM-SINK ENC-MOVDQU-MR  loop ;

: RESTORE-XMM, ( -- )
   XMM-KEPT-N 0 ?do  i XMM-SLOT ASM-SINK ENC-MOVDQU-RM  loop
   RSP XMM-KEPT-N XMM-BYTES * >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ A pad cell after the eight pushes and the ten saved xmm registers aligns the
\ call of the xt, as Linux's does; the frame record chain starts there, at
\ rbp 0.
: TASK-ENTRY, ( -- )
   SAVE-VM,  SAVE-XMM,  RSP CELL >IMM8 ASM-SINK ENC-SUB-RI8
   INDEX-REG RCX ASM-SINK ENC-MOV-RR           \ the descriptor across the call
   X64BOOT:SIGNAL-STACK,
   RCX INDEX-REG ASM-SINK ENC-MOV-RR
   DATA-REG RCX TASK-ABI:REGION-OFF MOV-LOAD,
   DSP RCX TASK-ABI:STACK-OFF MOV-LOAD,
   NDICT-REG RCX TASK-ABI:NDICT-OFF MOV-LOAD,
   CP-REG RCX TASK-ABI:CP-OFF MOV-LOAD,
   RCX DATA-REG TASK-TCB-CELL MOV-STORE,
   RAX RCX TASK-ABI:XT-OFF MOV-LOAD,
   FRAME-REG ZERO-REG,
   ASM-SINK ENC-CODE-SYNC  RAX ASM-SINK ENC-CALL-REG
   RCX DATA-REG TASK-TCB-CELL MOV-LOAD,
   RAX TASK-ABI:DONE IMM32,
   RAX RCX TASK-ABI:STATUS-OFF MEM-OFF ASM-SINK ENC-XCHG-MR
   RAX ZERO-REG,
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8
   RESTORE-XMM,  RESTORE-VM,
   RET, ;

\ task-entry ( -- n ): push the entry's address and jump over it, so the entry
\ lies inside the row's record.
: TASK-ENTRY-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: entry:label done:label :}
   RAX entry MOVABS,  RAX PUSH,  done JMP,
   entry X64CODE:LBL,  TASK-ENTRY,
   done X64CODE:LBL, ;

\ A thread-pool work routine on the WRITE-ABI frame in rcx, which it leaves
\ alone once DONE is set; the BOOL and GetLastError's code are 32 bits wide.
: WRITE-ENTRY, ( -- )
   RBX ASM-SINK ENC-PUSH
   RBX RCX ASM-SINK ENC-MOV-RR
   RAX RBX WRITE-ABI:OVL-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   RAX RBX WRITE-ABI:MOVED-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   RAX RBX WRITE-ABI:LEN-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   RAX RBX WRITE-ABI:DATA-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   RAX RBX WRITE-ABI:HANDLE-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   s" WriteFile" 5 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RBX WRITE-ABI:ANSWER-OFF MOV-STORE,
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RBX WRITE-ABI:CAUSE-OFF MOV-STORE,
   RAX RBX WRITE-ABI:DONE-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   s" SetEvent" 1 WIN-CALL,
   RBX ASM-SINK ENC-POP
   RAX ZERO-REG,
   RET, ;

\ write-entry ( -- n ): the routine's address; the routine lies inside the
\ row's record.
: WRITE-ENTRY-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: entry:label done:label :}
   RAX entry MOVABS,  RAX PUSH,  done JMP,
   entry X64CODE:LBL,  WRITE-ENTRY,
   done X64CODE:LBL, ;

\ A thread-pool wait callback on the WRITE-ABI frame in rcx, which it leaves
\ alone once DONE is set, so the frame may then be freed.
: CLOSE-ENTRY, ( -- )
   RBX ASM-SINK ENC-PUSH
   RBX RCX ASM-SINK ENC-MOV-RR
   RAX RBX WRITE-ABI:HANDLE-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   s" CloseHandle" 1 WIN-CALL,
   RAX RBX WRITE-ABI:DONE-OFF MOV-LOAD,  RAX ASM-SINK ENC-PUSH
   s" SetEvent" 1 WIN-CALL,
   RBX ASM-SINK ENC-POP
   RET, ;

\ close-entry ( -- n ): the routine's address; the routine lies inside the
\ row's record.
: CLOSE-ENTRY-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: entry:label done:label :}
   RAX entry MOVABS,  RAX PUSH,  done JMP,
   entry X64CODE:LBL,  CLOSE-ENTRY,
   done X64CODE:LBL, ;

0 constant CBT-INTEGER
$40 constant CBT-FLOATS
CB-FRAME-STACK constant CBT-STACK
$88 constant CBT-SLOT
$90 constant CBT-ROW
$98 constant CBT-REGION
$A0 constant CBT-ROW-CLAIM
$A8 constant CBT-OWNER-CLAIM
$B0 constant CBT-OUTER
$B8 constant CBT-SELF
$C0 constant CBT-HANDLER            \ the HND-CELL this entry replaced
$C8 constant CBT-BYTES              \ entry rsp becomes 16-byte aligned
\ C's return address, above the band, the saved xmm and the eight pushes.
CBT-BYTES XMM-KEPT-N XMM-BYTES * + 8 cells + constant CBT-LR

\ Dies 106 at the label with the slot and C's return address; rbx and r12
\ carry them across FAULT-OPEN,, which moves rsp and never writes either.
: CB-DIE, ( str str label -- ) {: msg:str help:str at:label :}
   at X64CODE:LBL,
   RBX RSP CBT-SLOT MEM-OFF ASM-SINK ENC-MOV-RM
   R12 RSP CBT-LR MEM-OFF ASM-SINK ENC-MOV-RM
   s" E-CALLBACK" msg X64CRASH:FAULT-OPEN,
   s" slot" RBX X64CRASH:FAULT-NUMBER,
   s" caller" R12 X64CRASH:FAULT-ADDRESS,
   help EXIT-STATUS:CALLBACK X64CRASH:FAULT-STOP, ;

\ ZF is set when rax holds a caller row's owner. It clobbers rcx.
: CALLER-OWNER?, ( -- )
   RCX RAX ASM-SINK ENC-MOV-RR
   RCX 3 >IMM8 ASM-SINK ENC-AND-RI8
   RCX CB-BINDING-CALLER >IMM8 ASM-SINK ENC-CMP-RI8 ;

\ The band: C's register arguments, the slot and this thread's pointer. C's
\ stack arguments start past its return address and home space.
: CB-SAVE-ARGS, ( -- )
   RCX RSP CBT-INTEGER MEM-OFF ASM-SINK ENC-MOV-MR
   RDX RSP CBT-INTEGER CELL + MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBT-INTEGER 2 CELL * + MEM-OFF ASM-SINK ENC-MOV-MR
   R9 RSP CBT-INTEGER 3 CELL * + MEM-OFF ASM-SINK ENC-MOV-MR
   ARG-REGS 0 ?do  i >XMM RSP CBT-FLOATS i CELL * + MEM-OFF
      ASM-SINK ENC-MOVSD-MR  loop
   RAX RSP CBT-LR CELL + HOME-BYTES + MEM-OFF ASM-SINK ENC-LEA
   RAX RSP CBT-STACK MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBT-SLOT MEM-OFF ASM-SINK ENC-MOV-MR
   X64BOOT:CB-SELF,
   RAX RSP CBT-SELF MEM-OFF ASM-SINK ENC-MOV-MR ;

\ A caller row is entered by adding 4 to its owner, claim 2, and left by
\ subtracting 4; its region is this thread's own, which CB-TLS-GET answers.
\ A thread that claims the owner keeps its fault handler's stack from then on.
\ HND-CELL holds 0 from before DATA loads, and the way out puts the caller's
\ back, as at habu1.f BCALLBACK-THUNK.
: CB-THUNK, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL
   {: row-read:label row-wait:label row-held:label owner-held:label
      owner-kept:label row-kept:label no-table:label row-busy:label
      unbound:label owner-busy:label no-frame:label no-xt:label
      defined:label done:label row-claimed:label caller-row:label
      region-found:label caller-leave:label no-region:label :}
   SAVE-VM,  SAVE-XMM,
   RSP CBT-BYTES >IMM32 ASM-SINK ENC-SUB-RI32
   CB-SAVE-ARGS,
   R11 SHARED-DATA,
   R11 R11 CB-BINDINGS MEM-OFF ASM-SINK ENC-MOV-RM
   R11 R11 ASM-SINK ENC-TEST-RR  C-E no-table JCC,
   R10 RSP CBT-SLOT MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 CB-BINDING-BYTES >IMM8 ASM-SINK ENC-IMUL-RRI8
   R11 R10 ASM-SINK ENC-ADD-RR
   R11 RSP CBT-ROW MEM-OFF ASM-SINK ENC-MOV-MR
   R8 R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-LEA
   R9 RSP CBT-SELF MEM-OFF ASM-SINK ENC-MOV-RM
   row-read X64CODE:LBL,
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   CALLER-OWNER?,  C-E caller-row JCC,
   RAX R9 ASM-SINK ENC-CMP-RR  C-E row-held JCC,
   RAX CB-BINDING-BUSY >IMM8 ASM-SINK ENC-CMP-RI8  C-E row-wait JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE row-busy JCC,
   R9 R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   CALLER-OWNER?,  C-E row-read JCC,
   RAX CB-BINDING-BUSY >IMM8 ASM-SINK ENC-CMP-RI8  C-E row-wait JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE row-busy JCC,
   R10 1 IMM32,  row-claimed JMP,
   row-held X64CODE:LBL,  R10 ZERO-REG,
   row-claimed X64CODE:LBL,
   R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   R11 RSP CBT-ROW MEM-OFF ASM-SINK ENC-MOV-RM
   R11 R11 MEM-AT ASM-SINK ENC-MOV-RM
   R11 R11 ASM-SINK ENC-TEST-RR  C-E unbound JCC,
   region-found X64CODE:LBL,
   R11 RSP CBT-REGION MEM-OFF ASM-SINK ENC-MOV-MR
   R8 R11 CB-OWNER MEM-OFF ASM-SINK ENC-LEA
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RAX R9 ASM-SINK ENC-CMP-RR  C-E owner-held JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE owner-busy JCC,
   R9 R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE owner-busy JCC,
   X64BOOT:SIGNAL-STACK,
   R11 RSP CBT-REGION MEM-OFF ASM-SINK ENC-MOV-RM
   R10 1 IMM32,  done JMP,
   owner-held X64CODE:LBL,  R10 ZERO-REG,
   done X64CODE:LBL,
   R10 RSP CBT-OWNER-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   R10 R11 CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E no-frame JCC,
   R8 SHARED-DATA,
   R8 R8 CB-XTS MEM-OFF ASM-SINK ENC-MOV-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E no-xt JCC,
   R10 RSP CBT-SLOT MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 5 CELL * >IMM8 ASM-SINK ENC-IMUL-RRI8     \ five cells per descriptor
   R8 R8 R10 1 0 MEM-IDX ASM-SINK ENC-MOV-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E no-xt JCC,
   R10 R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBT-OUTER MEM-OFF ASM-SINK ENC-MOV-MR
   RSP R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-MR
   R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBT-HANDLER MEM-OFF ASM-SINK ENC-MOV-MR
   R10 ZERO-REG,  R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   DSP R11 CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   DATA-REG R11 ASM-SINK ENC-MOV-RR
   NDICT-REG R11 CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   CP-REG R11 CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   FRAME-REG ZERO-REG,                               \ the frame record chain starts here
   ASM-SINK ENC-CODE-SYNC  R8 ASM-SINK ENC-CALL-REG
   R11 RSP CBT-REGION MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   R10 NDICT-REG ASM-SINK ENC-CMP-RR  C-NE defined JCC,
   R10 R11 CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   R10 CP-REG ASM-SINK ENC-CMP-RR  C-NE defined JCC,
   R10 RSP CBT-OUTER MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBT-HANDLER MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBT-OWNER-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E owner-kept JCC,
   R10 ZERO-REG,
   R10 R11 CB-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   owner-kept X64CODE:LBL,
   R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E row-kept JCC,
   R11 RSP CBT-ROW MEM-OFF ASM-SINK ENC-MOV-RM
   R10 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE caller-leave JCC,
   R10 ZERO-REG,
   R10 R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   row-kept X64CODE:LBL,
   RAX RSP CBT-INTEGER MEM-OFF ASM-SINK ENC-MOV-RM
   XMM0 RSP CBT-FLOATS MEM-OFF ASM-SINK ENC-MOVSD-RM
   RSP CBT-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RESTORE-XMM,  RESTORE-VM,
   RET,
   \ rax is the owner read, r8 its cell; rsp is 16-byte aligned for the C call,
   \ which takes the key in rcx and may write the home space under rsp.
   caller-row X64CODE:LBL,
      RCX RAX 4 MEM-OFF ASM-SINK ENC-LEA
      RCX R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR  C-NE row-read JCC,
      R10 2 IMM32,  R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
      R11 SHARED-DATA,
      RAX R11 CB-TLS-GET MEM-OFF ASM-SINK ENC-MOV-RM
      RAX RAX ASM-SINK ENC-TEST-RR  C-E unbound JCC,
      RCX R11 CB-TLS-KEY MEM-OFF ASM-SINK ENC-MOV-RM
      RSP HOME-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
      RAX FOREIGN-CALL,                             \ C: rax rcx rdx r8-r11 are lost
      RSP HOME-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
      RAX RAX ASM-SINK ENC-TEST-RR  C-E no-region JCC,
      R11 RAX ASM-SINK ENC-MOV-RR
      R9 RSP CBT-SELF MEM-OFF ASM-SINK ENC-MOV-RM
      region-found JMP,
   \ r11 is the row.
   caller-leave X64CODE:LBL,
      RAX R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-MOV-RM
      RCX RAX -4 MEM-OFF ASM-SINK ENC-LEA
      RCX R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-LOCK-CMPXCHG-MR  C-NE caller-leave JCC,
      row-kept JMP,
   row-wait X64CODE:LBL,  ASM-SINK ENC-NOP  row-read JMP,
   FAULT-RECORD:CB-NO-TABLE$ FAULT-RECORD:CB-NO-TABLE-HELP$ no-table CB-DIE,
   FAULT-RECORD:CB-BUSY$ FAULT-RECORD:CB-BUSY-HELP$ row-busy CB-DIE,
   FAULT-RECORD:CB-UNBOUND$ FAULT-RECORD:CB-UNBOUND-HELP$ unbound CB-DIE,
   FAULT-RECORD:CB-NO-REGION$ FAULT-RECORD:CB-NO-REGION-HELP$ no-region CB-DIE,
   FAULT-RECORD:CB-OWNER-BUSY$ FAULT-RECORD:CB-OWNER-BUSY-HELP$
      owner-busy CB-DIE,
   FAULT-RECORD:CB-NO-FRAME$ FAULT-RECORD:CB-NO-FRAME-HELP$ no-frame CB-DIE,
   FAULT-RECORD:CB-NO-XT$ FAULT-RECORD:CB-NO-XT-HELP$ no-xt CB-DIE,
   FAULT-RECORD:CB-DEFINED$ FAULT-RECORD:CB-DEFINED-HELP$ defined CB-DIE, ;

variable CB-THUNK-CELL
: CB-THUNK-LBL ( -- label ) CB-THUNK-CELL @ >LABEL ;

\ Answers the shared thunk; every callback stub is compiler-owned.
: CALLBACK-ENTRY-BODY ( -- )
   RAX CB-THUNK-LBL MOVABS,  RAX PUSH, ;

\ Saved callback stubs name this exact kernel entry. Its record follows the
\ public primitive's completed record, so their code spans are disjoint.
: CB-THUNK-HELPER, ( -- )
   X64CODE:LBL {: end:label :}
   s" (CALLBACK-THUNK)" CB-THUNK-LBL LABEL>N end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   CB-THUNK-LBL X64CODE:LBL,  CB-THUNK,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

public

: FFI, ( -- )
   s" dlopen-entry" [: s" LoadLibraryW" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" dlsym-entry" [: s" GetProcAddress" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" ffi-call-n" [: FFI-CALL-N-BODY ;] FPRIM
   s" ffi-call-0" [: 0 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-1" [: 1 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-2" [: 2 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-3" [: 3 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-4" [: 4 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-5" [: 5 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-6" [: 6 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-7" [: 7 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-8" [: 8 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-abi" [: FFI-CALL-ABI-BODY  RAX PUSH, ;] FPRIM
   s" ffi-call-abi-r"
      [: FFI-CALL-ABI-BODY  RAX XMM0 ASM-SINK ENC-MOVQ-RX  RAX PUSH, ;] FPRIM ;
: TASK, ( -- )
   s" task-entry" [: TASK-ENTRY-BODY ;] PRIM
   s" write-entry" [: WRITE-ENTRY-BODY ;] PRIM
   s" close-entry" [: CLOSE-ENTRY-BODY ;] PRIM
   X64CODE:LBL CB-THUNK-CELL !
   s" callback-entry" [: CALLBACK-ENTRY-BODY ;] PRIM
   CB-THUNK-HELPER, ;
: PROFILER, ( -- ) ;

\ Some prims.f rows have no Windows body: a call to one is rejected by name.
: PRIMS-COMPLETE ( -- ) ;

;using
;using
;using
;package
