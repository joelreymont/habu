\ elf.f - the ELF writer for Linux arm64 and x86-64. The kernel object
\ supplies the libc names its GOT binds.
\ The file is the header page, the code, the read-write tail at the next cell
\ and the carrier, with no padding between them but the tail's alignment and
\ the carrier's. Each PT_LOAD's address is congruent to its file offset modulo
\ PAGE-BYTES, the largest page any of the machine's kernels uses. The text
\ maps the file from offset 0 to the code's end; the tail loads PAGE-BYTES
\ above the address that follows the code, so the two never share a kernel
\ page, and code finds the tail through its program header's p_vaddr.
\
\ The code region runs from the first page past the text and the read-write
\ tail to REACH-END, past which a branch would not reach back to the text. Its
\ address and size are in a program header of this writer's own type,
\ PT-CODE-REGION, which an engine's boot reads and maps and which a stripped
\ program leaves. The header is no PT_LOAD: the kernel backs a load that holds
\ no file bytes with private memory it charges whole at exec, so a machine with
\ less than the region's size would kill the program there. So the range is not
\ reserved before the boot maps it: the brk heap starts past the carrier and
\ the kernel places mappings far above, but one a library asks for at a low
\ address (x86-64's MAP_32BIT) can lie in it.
\
\ The carrier holds what the boot stores and moves into the DATA window; its
\ bytes end the file. The linker gives the address of its first byte, which
\ lies at the first file offset past the tail congruent to that address, so a
\ linker that predicts the offset pads nothing. Its read-write PT_LOAD maps
\ the file from the PAGE-BYTES boundary at or below that byte, at the address
\ less the byte's offset in its page, but starts past the program headers: the
\ kernel gives the loader, as AT_PHDR, the address in the last load that holds
\ them, and the boot moves the carrier's pages away.
\
\ A PT_NOTE holds the file's GNU build id: the first 20 bytes of the SHA-256 of
\ the whole file with the id's bytes zero. perf and gdb find the
\ note only as a section, so five section headers end the header page's tables:
\ the null one, .note.gnu.build-id, .dynstr, .dynamic, without which readelf
\ warns of the PT_DYNAMIC, and .shstrtab.
\
\ OPEN reads the extents of such an executable: the ELF header, its seven
\ program headers (the text's PT_LOAD, the read-write tail's PT_LOAD, PT_INTERP,
\ PT_DYNAMIC, PT-CODE-REGION, the carrier's PT_LOAD and PT_NOTE), the
\ note, the interpreter path, the hash, symbol, string and relocation tables the
\ dynamic section names, and the section names and headers. The code starts at
\ the entry, and the text's PT_LOAD maps the file from offset 0, so a file offset
\ is an address less that load's. Offsets come from these headers, never from the
\ inspecting host.
\ CODE-OFF and DATA-VA are the target's, FIXED-LAYOUT's, which the `using`
\ below keeps from reading bare; it closes before this file ends.

require src/core/exit-status.f
require src/core/bytes.f
require src/core/sha256.f
require src/compiler/target.f
require src/habu/layout.f
require src/os/fixed-layout.f
require src/os/image-bytes.f
require src/os/import-names.f
require src/lib/fmt.f
require src/lib/le.f
require src/lib/string.f
using IMAGE-BYTES
using FIXED-LAYOUT   \ the guard
package ELF
$7F constant ELF-MAG0
69 constant ELF-MAG1
76 constant ELF-MAG2
70 constant ELF-MAG3
2 constant ELFCLASS64
1 constant ELFDATA2LSB
1 constant EV-CURRENT
2 constant ET-EXEC
$B7 constant EM-AARCH64
62 constant EM-X86-64
$401 constant ELF-R-AARCH64-GLOB-DAT
6 constant ELF-R-X86-64-GLOB-DAT
1 constant PT-LOAD
2 constant PT-DYNAMIC
3 constant PT-INTERP
4 constant PT-NOTE
$68616275 constant PT-CODE-REGION    \ in PT_LOOS to PT_HIOS, which the kernel and ld.so skip
1 constant PF-X
2 constant PF-W
4 constant PF-R
5 constant PF-RX
6 constant PF-RW
64 constant ELF-HDR-SZ
56 constant ELF-PHDR-SZ
7 constant ELF-PHDR-N
ELF-PHDR-SZ ELF-PHDR-N * ELF-HDR-SZ + constant ELF-PHDRS-END
\ Where the file's first byte maps.
variable VMBASE
$C0 constant ELF-DYNAMIC-SZ

\ The build id's note: the owner's length, the id's, the type, the owner's
\ name and the id.
4 constant NOTE-OWNER-SZ
$554E47 constant NOTE-OWNER          \ "GNU" and its NUL, little-endian
3 constant NT-GNU-BUILD-ID
20 constant ELF-ID-SZ
16 constant NOTE-ID-OFF
NOTE-ID-OFF ELF-ID-SZ + constant ELF-NOTE-SZ
ELF-PHDRS-END constant ELF-NOTE-OFF
ELF-NOTE-OFF ELF-NOTE-SZ + constant ELF-INTERP-OFF

64 constant ELF-SHDR-SZ
5 constant ELF-SHDR-N
1 constant NOTE-SHDR                 \ the section headers' indexes
2 constant DYNSTR-SHDR
3 constant DYNAMIC-SHDR
4 constant NAMES-SHDR
3 constant SHT-STRTAB
6 constant SHT-DYNAMIC
7 constant SHT-NOTE
2 constant SHF-A
3 constant SHF-WA
: SECTION-NAMES$ ( -- str )
   s\" \z.note.gnu.build-id\z.dynstr\z.dynamic\z.shstrtab\z" ;
1 constant NOTE-NAME                 \ the names' offsets in SECTION-NAMES$
20 constant DYNSTR-NAME
28 constant DYNAMIC-NAME
37 constant NAMES-NAME

TYPED-VARIABLE ARCH CTARGET:arch

\ The writer holds ELF's numbers for two architectures; any other stops it.
: NO-MACHINE ( -- )
   s" elf: no ELF machine for the architecture" EXIT-STATUS:IMAGE die ;

\ The architecture's loader path, e_machine, GOT relocation type and page bytes.
: ARCH-ENTRY ( CTARGET:arch -- str n n n )
   MATCH CTARGET:arch
      aarch64 OF s" /lib/ld-linux-aarch64.so.1" EM-AARCH64
         ELF-R-AARCH64-GLOB-DAT PROT-PAGE-MAX ENDOF
      x86-64 OF s" /lib64/ld-linux-x86-64.so.2" EM-X86-64
         ELF-R-X86-64-GLOB-DAT $1000 ENDOF
      ptx OF NO-MACHINE ENDOF
      a32 OF NO-MACHINE ENDOF
      thumb2 OF NO-MACHINE ENDOF
      c66x OF NO-MACHINE ENDOF
      wasm OF NO-MACHINE ENDOF
   ;MATCH ;

\ The bytes an x86-64 rel32 reaches back.
$80000000 constant REL32-REACH

\ The end of the code region beside text at va: each of the region's bytes lies
\ within a branch's reach of va, and the region below the next fixed address.
: REACH-END ( n CTARGET:arch -- n ) {: va:n arch:CTARGET:arch :}
   arch MATCH CTARGET:arch
      aarch64 OF va BL-REACH + ENDOF
      x86-64 OF va REL32-REACH + FIXED-LAYOUT:DATA-VA min ENDOF
      ptx OF NO-MACHINE ENDOF
      a32 OF NO-MACHINE ENDOF
      thumb2 OF NO-MACHINE ENDOF
      c66x OF NO-MACHINE ENDOF
      wasm OF NO-MACHINE ENDOF
   ;MATCH
   arch ARCH-ENTRY nip nip nip negate and ;
: INTERPRETER$ ( -- str ) ARCH @ ARCH-ENTRY 2drop drop ;
: E-MACHINE ( -- n ) ARCH @ ARCH-ENTRY 2drop nip ;
: GOT-RELOC ( -- n ) ARCH @ ARCH-ENTRY drop nip nip ;
: ELF-INTERP-SZ ( -- n ) INTERPRETER$ STR:LEN 1+ ;
24 constant ELF-SYM-SZ
24 constant ELF-RELA-ENT-SZ
4 constant DT-HASH
5 constant DT-STRTAB
6 constant DT-SYMTAB
7 constant DT-RELA
8 constant DT-RELASZ
9 constant DT-RELAENT
10 constant DT-STRSZ
11 constant DT-SYMENT
1 constant DT-NEEDED
30 constant DT-FLAGS
21 constant DT-DEBUG
8 constant DF-BIND-NOW

\ The GOT follows the dynamic section and ends the read-write tail.
ELF-DYNAMIC-SZ constant ELF-GOT-OFF

public
\ The bytes a load's address and file offset agree modulo, and an engine's
\ carried DATA pages hold: the base page of an x86-64 kernel, the largest one
\ of an ARM64 kernel.
: PAGE-BYTES ( CTARGET:arch -- n )
   ARCH-ENTRY nip nip nip ;

\ The libc symbols the loader binds into the GOT of the tree's kernel, in slot
\ order, by C name; the kernel object carries them to the link.
: IMPORT$ ( n -- str )
   case
      0 of s" dlopen" endof
      1 of s" dlsym" endof
      2 of s" realpath" endof
      3 of s" clock_gettime" endof
      4 of s" calloc" endof
      5 of s" realloc" endof
      6 of s" free" endof
      7 of s" mallopt" endof
      8 of s" __errno_location" endof
      9 of s" __xpg_strerror_r" endof
      s" elf: no such import" EXIT-STATUS:IMAGE die
   endcase ;
10 constant IMPORTS

\ The trim threshold every Linux start-up gives glibc's malloc, before any
\ thread allocates: mallopt(M_TRIM_THRESHOLD, this). Habu's own heap is not
\ glibc's: the C libraries a program loads allocate here, on every thread that
\ calls them. glibc's own threshold rises to twice the largest freed
\ mmapped chunk (up to 64 MiB): each non-main arena keeps that much free
\ memory resident in its top chunk, which malloc_trim does not shrink. A fixed
\ one trims a top that reaches it down to the top pad, HEAP-PAD-BYTES. glibc
\ trims only on a free that coalesces to 64 KiB or more (malloc.c _int_free),
\ so a lower one gives back no more, and glibc frees no arena: an ended
\ thread's keeps what its last frees left, cached or under 64 KiB, and the
\ larger free parts that lie under small freed blocks, 130 to 180 KB measured.
\ A thread that fills and frees more than this over and over faults its pages
\ in anew each time, about 1 us each. Setting it also stops glibc raising the
\ mmap threshold above its 128 KiB start, so each block of 128 KiB or more is
\ its own mmap and munmap. The mmap threshold stays at its start: raised, it
\ puts those blocks back in the arenas, where a trim frees only the memory
\ above the highest block in use.
65536 constant HEAP-TRIM-BYTES
private
\ The top pad, mallopt(M_TOP_PAD, this): what a trim leaves at an arena's top,
\ kept for good once its threads have ended; glibc's own is 128 KiB. A thread's
\ arena grows page by page whatever the pad, and only the main thread's by
\ fewer calls with one: at 0, 1 to 16 threads that take and free 400000 small
\ blocks each and a load of a large program take the processor time they take
\ at 128 KiB, to 3 %, and the main thread's 400000 blocks 65 ms for 61.
0 constant HEAP-PAD-BYTES
public

\ The slot whose C name this is; the build dies on a name the table lacks.
: IMPORT-SLOT ( str -- n )
   {: s:str :}
   IMPORTS 0 ?do i IMPORT$ s STR:= if i unloop exit then loop
   SB-RESET  s" elf: no such import " SB-APPEND  s SB-APPEND
   SB$ EXIT-STATUS:IMAGE die ;

\ Slot n's cell, as a byte offset from the read-write tail's start.
: SLOT-OFF ( n -- n ) 8 * ELF-GOT-OFF + ;
private

: LIBC$ ( -- str ) s" libc.so.6" ;

: ELF-ALIGN8 ( n -- n ) 7 + -8 and ;

: ELF-RW-SZ ( -- n ) IMPORT-NAMES:COUNT SLOT-OFF ;
: ELF-HASH-OFF ( -- n ) ELF-INTERP-OFF ELF-INTERP-SZ + ELF-ALIGN8 ;
\ The two counts, one bucket and a chain cell per symbol, the null one included.
: ELF-HASH-SZ ( -- n ) IMPORT-NAMES:COUNT 4 + 4 * ;
: ELF-DYNSYM-OFF ( -- n ) ELF-HASH-OFF ELF-HASH-SZ + ELF-ALIGN8 ;
: ELF-DYNSTR-OFF ( -- n ) ELF-DYNSYM-OFF IMPORT-NAMES:COUNT 1 + ELF-SYM-SZ * + ;
\ The string table opens with a NUL, then holds the names, then libc's.
: ELF-LIBC-OFF ( -- n ) IMPORT-NAMES:SPAN@ STR:LEN 1 + ;
: ELF-DYNSTR-SZ ( -- n ) ELF-LIBC-OFF LIBC$ STR:LEN + 1 + ;
: ELF-RELA-OFF ( -- n ) ELF-DYNSTR-OFF ELF-DYNSTR-SZ + ELF-ALIGN8 ;
: ELF-RELA-SZ ( -- n ) IMPORT-NAMES:COUNT ELF-RELA-ENT-SZ * ;
: ELF-NAMES-OFF ( -- n ) ELF-RELA-OFF ELF-RELA-SZ + ;
: ELF-NAMES-SZ ( -- n ) SECTION-NAMES$ STR:LEN ;
: ELF-SHDRS-OFF ( -- n ) ELF-NAMES-OFF ELF-NAMES-SZ + ELF-ALIGN8 ;
: ELF-TABLES-END ( -- n ) ELF-SHDRS-OFF ELF-SHDR-SZ ELF-SHDR-N * + ;
public
variable CODELEN

\ The file offset of a carrier that follows code of n bytes and a GOT binding
\ the import names given, unpadded. It sets the names BUILD sets.
: CARRIER-OFF ( n str -- n )
   IMPORT-NAMES:SPAN!
   FIXED-LAYOUT:CODE-OFF + ELF-ALIGN8 ELF-RW-SZ + ;
private
PTR-VARIABLE TEXT
PTR-VARIABLE CARRIER-A
variable CARRIER-N
variable CARRIER-BASE                \ the address of the carrier's first byte

: ELF-PAGE ( -- n ) ARCH @ PAGE-BYTES ;

: ELF-PAGE-UP ( n -- n ) ELF-PAGE 1- + ELF-PAGE negate and ;

public
: TEXTSZ ( -- n )  FIXED-LAYOUT:CODE-OFF CODELEN @ + ;

private
\ The read-write tail's file offset.
: ELF-RW-AT ( -- n ) TEXTSZ ELF-ALIGN8 ;

\ The carrier's first byte's offset in its page, and its file offset: the
\ first past the read-write tail with that offset in its page.
: ELF-CARRIER-IN ( -- n ) CARRIER-BASE @ ELF-PAGE 1- and ;
: ELF-CARRIER-AT ( -- n )
   ELF-RW-AT ELF-RW-SZ +  ELF-CARRIER-IN -  ELF-PAGE-UP  ELF-CARRIER-IN + ;

\ The buffer fits the file BUILD-ELF writes.
: ELF-MSIZE! ( -- ) ELF-CARRIER-AT CARRIER-N @ + MSIZE! ;

: ELF-VA ( n -- n )
   VMBASE @ + ;

: ELF-RW-VA ( -- n )
   VMBASE @ ELF-RW-AT + ELF-PAGE + ;

\ The code region's first address and the one after its last.
: ELF-REGION-VA ( -- n ) ELF-RW-VA ELF-RW-SZ + ELF-PAGE-UP ;
: ELF-REGION-END ( -- n )
   VMBASE @ FIXED-LAYOUT:CODE-OFF + ARCH @ REACH-END ;

: ELF-SLOT-VA ( n -- n )
   SLOT-OFF ELF-RW-VA + ;

: ELF-IDENT ( -- )
   ELF-MAG0 IMG-M8  ELF-MAG1 IMG-M8  ELF-MAG2 IMG-M8  ELF-MAG3 IMG-M8
   ELFCLASS64 IMG-M8  ELFDATA2LSB IMG-M8  EV-CURRENT IMG-M8  0 IMG-M8  0 IMG-M8
   7 M-LEN M-ZEROS-LEN ;

: ELF-HDR, ( -- )
   ELF-IDENT
   ET-EXEC IMG-M16
   E-MACHINE IMG-M16
   EV-CURRENT IMG-M32
   VMBASE @ FIXED-LAYOUT:CODE-OFF + IMG-M64
   ELF-HDR-SZ IMG-M64
   ELF-SHDRS-OFF IMG-M64
   0 IMG-M32
   ELF-HDR-SZ IMG-M16  ELF-PHDR-SZ IMG-M16  ELF-PHDR-N IMG-M16
   ELF-SHDR-SZ IMG-M16  ELF-SHDR-N IMG-M16  NAMES-SHDR IMG-M16 ;

: ELF-PHDR, ( n n n n n n n -- ) {: typ flags off va filesz memsz align :}
   typ IMG-M32
   flags IMG-M32
   off IMG-M64
   va IMG-M64
   va IMG-M64
   filesz IMG-M64
   memsz IMG-M64
   align IMG-M64 ;

: ELF-RX-PHDR, ( -- )
   PT-LOAD PF-RX 0 VMBASE @ TEXTSZ dup ELF-PAGE ELF-PHDR, ;

: ELF-RW-PHDR, ( -- )
   PT-LOAD PF-RW ELF-RW-AT ELF-RW-VA ELF-RW-SZ dup ELF-PAGE ELF-PHDR, ;

: ELF-INTERP-PHDR, ( -- )
   PT-INTERP PF-R ELF-INTERP-OFF ELF-INTERP-OFF ELF-VA ELF-INTERP-SZ dup 1
   ELF-PHDR, ;

: ELF-DYNAMIC-PHDR, ( -- )
   PT-DYNAMIC PF-RW ELF-RW-AT ELF-RW-VA ELF-DYNAMIC-SZ dup 8 ELF-PHDR, ;

: ELF-REGION-PHDR, ( -- )
   ELF-REGION-VA {: va:n :}
   PT-CODE-REGION PF-RX 0 va 0 ELF-REGION-END va - ELF-PAGE ELF-PHDR, ;

\ From the carrier's page boundary, or past the program headers when that is 0.
: ELF-CARRIER-PHDR, ( -- )
   ELF-CARRIER-AT ELF-CARRIER-IN - {: page:n :}
   page ELF-PHDRS-END max {: off:n :}
   PT-LOAD PF-RW off  CARRIER-BASE @ ELF-CARRIER-IN - off + page -
   ELF-CARRIER-AT CARRIER-N @ + off -  dup  ELF-PAGE ELF-PHDR, ;

: ELF-NOTE-PHDR, ( -- )
   PT-NOTE PF-R ELF-NOTE-OFF ELF-NOTE-OFF ELF-VA ELF-NOTE-SZ dup 4
   ELF-PHDR, ;

\ The loads ascend by address: text, read-write tail, carrier.
: ELF-PHDRS, ( -- )
   ELF-RX-PHDR,
   ELF-RW-PHDR,
   ELF-INTERP-PHDR,
   ELF-DYNAMIC-PHDR,
   ELF-REGION-PHDR,
   ELF-CARRIER-PHDR,
   ELF-NOTE-PHDR, ;

\ The id is zero here, as BUILD-ID! hashes it.
: ELF-NOTE, ( -- )
   ELF-NOTE-OFF M-OFF M-PAD-OFF
   NOTE-OWNER-SZ IMG-M32  ELF-ID-SZ IMG-M32  NT-GNU-BUILD-ID IMG-M32
   NOTE-OWNER IMG-M32
   ELF-ID-SZ M-ZEROS ;

: ELF-INTERP, ( -- )
   ELF-INTERP-OFF M-OFF M-PAD-OFF
   INTERPRETER$ M-BYTES
   0 IMG-M8 ;

: NEXT-SYM ( n -- n ) 1 + dup IMPORT-NAMES:COUNT > if drop 0 then ;

\ The bucket holds the first symbol and each chain cell the next; the null
\ symbol, 0, ends the chain.
: ELF-HASH, ( -- )
   ELF-HASH-OFF M-OFF M-PAD-OFF
   1 IMG-M32  IMPORT-NAMES:COUNT 1 + IMG-M32  0 NEXT-SYM IMG-M32  0 IMG-M32
   IMPORT-NAMES:COUNT 1 + 1 ?do i NEXT-SYM IMG-M32 loop ;

: ELF-SYM-NULL, ( -- )
   ELF-SYM-SZ M-ZEROS ;

: ELF-SYM, ( n -- ) {: nameoff :}
   nameoff IMG-M32  $12 IMG-M8  0 IMG-M8  0 IMG-M16  0 IMG-M64  0 IMG-M64 ;

: ELF-DYNSYM, ( -- )
   ELF-DYNSYM-OFF M-OFF M-PAD-OFF
   ELF-SYM-NULL,
   0 begin dup IMPORT-NAMES:END? 0= while
      dup 1 + ELF-SYM,  IMPORT-NAMES:NEXT-AT
   repeat drop ;

: ELF-DYNSTR, ( -- )
   ELF-DYNSTR-OFF M-OFF M-PAD-OFF
   0 IMG-M8
   IMPORT-NAMES:SPAN@ M-BYTES
   LIBC$ M-BYTES 0 IMG-M8 ;

: ELF-R-INFO ( n -- n )
   32 lshift GOT-RELOC or ;

: ELF-RELA, ( -- )
   ELF-RELA-OFF M-OFF M-PAD-OFF
   IMPORT-NAMES:COUNT 0 ?do
      i ELF-SLOT-VA IMG-M64  i 1 + ELF-R-INFO IMG-M64  0 IMG-M64
   loop ;

: ELF-SHDR, ( n n n n n n n n n -- )
   {: name typ flags va off size link align entry :}
   name IMG-M32
   typ IMG-M32
   flags IMG-M64
   va IMG-M64
   off IMG-M64
   size IMG-M64
   link IMG-M32
   0 IMG-M32
   align IMG-M64
   entry IMG-M64 ;

: ELF-NOTE-SHDR, ( -- )
   NOTE-NAME SHT-NOTE SHF-A ELF-NOTE-OFF ELF-VA ELF-NOTE-OFF ELF-NOTE-SZ
   0 4 0 ELF-SHDR, ;

: ELF-DYNSTR-SHDR, ( -- )
   DYNSTR-NAME SHT-STRTAB SHF-A ELF-DYNSTR-OFF ELF-VA ELF-DYNSTR-OFF
   ELF-DYNSTR-SZ 0 1 0 ELF-SHDR, ;

: ELF-DYNAMIC-SHDR, ( -- )
   DYNAMIC-NAME SHT-DYNAMIC SHF-WA ELF-RW-VA ELF-RW-AT ELF-DYNAMIC-SZ
   DYNSTR-SHDR 8 16 ELF-SHDR, ;

: ELF-NAMES-SHDR, ( -- )
   NAMES-NAME SHT-STRTAB 0 0 ELF-NAMES-OFF ELF-NAMES-SZ 0 1 0 ELF-SHDR, ;

: ELF-SECTIONS, ( -- )
   ELF-NAMES-OFF M-OFF M-PAD-OFF
   SECTION-NAMES$ M-BYTES
   ELF-SHDRS-OFF M-OFF M-PAD-OFF
   ELF-SHDR-SZ M-ZEROS
   ELF-NOTE-SHDR,
   ELF-DYNSTR-SHDR,
   ELF-DYNAMIC-SHDR,
   ELF-NAMES-SHDR, ;

: ELF-RX-META, ( -- )
   ELF-NOTE,
   ELF-INTERP,
   ELF-HASH,
   ELF-DYNSYM,
   ELF-DYNSTR,
   ELF-RELA,
   ELF-SECTIONS,
   FIXED-LAYOUT:CODE-OFF M-OFF M-PAD-OFF ;

: ELF-DYN, ( n n -- ) {: tag val :}
   tag IMG-M64
   val IMG-M64 ;

\ The loader writes its r_debug's address into DT_DEBUG's value, where a
\ debugger finds the link map; the read-write load holds the section so it can.
: ELF-DYNAMIC, ( -- )
   DT-HASH     ELF-HASH-OFF ELF-VA ELF-DYN,
   DT-STRTAB   ELF-DYNSTR-OFF ELF-VA ELF-DYN,
   DT-SYMTAB   ELF-DYNSYM-OFF ELF-VA ELF-DYN,
   DT-STRSZ    ELF-DYNSTR-SZ ELF-DYN,
   DT-SYMENT   ELF-SYM-SZ ELF-DYN,
   DT-RELA     ELF-RELA-OFF ELF-VA ELF-DYN,
   DT-RELASZ   ELF-RELA-SZ ELF-DYN,
   DT-RELAENT  ELF-RELA-ENT-SZ ELF-DYN,
   DT-NEEDED   ELF-LIBC-OFF ELF-DYN,
   DT-FLAGS    DF-BIND-NOW ELF-DYN,
   DT-DEBUG    0 ELF-DYN,
   0 0 ELF-DYN, ;

: ELF-GOT, ( -- )
   IMPORT-NAMES:COUNT 0 ?do 0 IMG-M64 loop ;

: ELF-RW-AT, ( n -- ) {: off :}
   off M-OFF M-PAD-OFF
   ELF-DYNAMIC,
   ELF-GOT, ;

: ELF-CARRIER, ( -- )
   ELF-CARRIER-AT M-OFF M-PAD-OFF
   CARRIER-A @ CARRIER-N @ >str M-BYTES ;

SHA256-CTX-BYTES SCRATCH-BUFFER: ID-CTX
32 SCRATCH-BUFFER: ID-SUM

: BUILD-ID! ( -- )
   ID-CTX MBUF MLEN@ >str ID-SUM SHA256-IN
   ID-SUM  MBUF ELF-NOTE-OFF + NOTE-ID-OFF +  ELF-ID-SZ BYTE-COPY ;

: BUILD-ELF ( -- )
   ELF-REGION-VA ELF-REGION-END >= if
      s" elf: the text leaves no code region within a branch's reach" EXIT-STATUS:IMAGE die
   then
   ELF-TABLES-END FIXED-LAYOUT:CODE-OFF > if
      SB-RESET  s" elf: " SB-APPEND  IMPORT-NAMES:COUNT FMT:SB-U
      s"  imports outgrow the header page's " SB-APPEND
      FIXED-LAYOUT:CODE-OFF FMT:SB-U
      s"  bytes" SB-APPEND  SB$ EXIT-STATUS:IMAGE die
   then
   ELF-MSIZE! M-RESET
   ELF-HDR,
   ELF-PHDRS,
   ELF-RX-META,
   TEXT @ CODELEN @ >str M-BYTES
   ELF-RW-AT ELF-RW-AT,
   ELF-CARRIER,
   M-HERE MLEN!
   BUILD-ID! ;

: CARRIER! ( n str -- )
   dup STR:LEN CARRIER-N ! STR:DATA CARRIER-A ! CARRIER-BASE ! ;

public
\ The ELF file for the architecture: the code maps at the first address, the
\ GOT binds the import names, the carrier's bytes load at the second address.
: BUILD ( str n str n str CTARGET:arch -- img )
   ARCH !
   CARRIER!
   IMPORT-NAMES:SPAN!
   FIXED-LAYOUT:CODE-OFF - VMBASE !
   dup STR:LEN CODELEN ! STR:DATA TEXT !
   BUILD-ELF IMG-PHASE ;

private

TYPED-VARIABLE FILE IMAGE-BYTES:image SCRATCH-ONLY
variable RX-HDR
variable RW-HDR
variable REGION-HDR
variable CARRIER-HDR
variable INTERP-HDR
variable DYN-HDR
variable NOTE-HDR
variable HASH-AT
variable SYM-AT
variable SYM-ENT
variable STR-AT
variable STR-BYTES
variable RELA-AT
variable RELA-ENT
variable RELA-BYTES

: CHECK ( bool str -- ) {: ok:bool why:str :}
   ok 0= if why EXIT-STATUS:DATAERR die then ;

\ A program header's fields.
: P-OFF ( n -- n ) FILE swap 8 + U64@ ;
: P-VA ( n -- n ) FILE swap 16 + U64@ ;
: P-FILESZ ( n -- n ) FILE swap 32 + U64@ ;
: P-MEMSZ ( n -- n ) FILE swap 40 + U64@ ;
: P-ALIGN ( n -- n ) FILE swap 48 + U64@ ;

: RX-VA ( -- n ) RX-HDR @ P-VA ;
: VA>OFF ( n -- n ) RX-VA - ;
: RW-OFF ( -- n ) RW-HDR @ P-OFF ;
: INTERP-BYTES ( -- n ) INTERP-HDR @ P-FILESZ ;
: NOTE-BYTES ( -- n ) NOTE-HDR @ P-FILESZ ;
\ The hash table's header, buckets and chains: one chain per symbol.
: HASH-BYTES ( -- n )
   FILE HASH-AT @ U32@ FILE HASH-AT @ 4 + U32@ + 2 + 4 * ;
: SYM-BYTES ( -- n ) FILE HASH-AT @ 4 + U32@ SYM-ENT @ * ;
: TEXT-ALIGN ( -- n ) RX-HDR @ P-ALIGN ;

: SHDRS-AT ( -- n ) FILE 40 U64@ ;
: SHDRS-BYTES ( -- n ) FILE 58 U16@ FILE 60 U16@ * ;
: SHDR-AT ( n -- n ) ELF-SHDR-SZ * SHDRS-AT + ;
\ A section header's fields, by its index.
: S-TYPE ( n -- n ) FILE swap SHDR-AT 4 + U32@ ;
: S-OFF ( n -- n ) FILE swap SHDR-AT 24 + U64@ ;
: S-SIZE ( n -- n ) FILE swap SHDR-AT 32 + U64@ ;

public

: MAGIC? ( str -- bool ) {: image:str :}
   image STR:LEN ELF-HDR-SZ < if false exit then
   image STR:DATA LE:U32@ $464C457F = ;

\ The ELF header and the program headers after it.
: HEADERS-BYTES ( -- n )
   FILE 32 U64@ FILE 56 U16@ FILE 54 U16@ * + ;
: TABLES-BYTES ( -- n )
   NOTE-BYTES INTERP-BYTES + HASH-BYTES + SYM-BYTES +
   STR-BYTES @ + RELA-BYTES @ +
   NAMES-SHDR S-SIZE + SHDRS-BYTES + ;
: TEXT-OFF ( -- n ) FILE 24 U64@ VA>OFF ;
: TEXT-LIMIT ( -- n ) RX-HDR @ P-FILESZ ;
: RW-BYTES ( -- n ) RW-HDR @ P-FILESZ ;

private

: CHECK-HEADER ( -- )
   FILE {: f:^ :}
   f 4 U8@ ELFCLASS64 =  f 5 U8@ ELFDATA2LSB = and
   f 6 U8@ EV-CURRENT = and  f 16 U16@ ET-EXEC = and
   f 18 U16@ dup EM-AARCH64 = swap EM-X86-64 = or and
   f 20 U32@ EV-CURRENT = and
   s" elf: not a supported 64-bit little-endian executable" CHECK
   f 32 U64@ f 52 U16@ =  f 52 U16@ ELF-HDR-SZ = and
   f 54 U16@ ELF-PHDR-SZ = and  f 56 U16@ ELF-PHDR-N = and
   s" elf: not seven program headers after the header" CHECK
   f 58 U16@ ELF-SHDR-SZ =  f 60 U16@ ELF-SHDR-N = and
   f 62 U16@ NAMES-SHDR = and
   s" elf: not five section headers with the names' last" CHECK ;

: UNIQUE! ( n ^n -- ) {: off:n slot:^ :}
   slot @ 0= s" elf: two program headers of one kind" CHECK
   off slot ! ;

: RW-LOAD? ( n -- bool ) {: off:n :}
   FILE off U32@ PT-LOAD = FILE off 4 + U32@ PF-RW = and ;

\ Every header but a read-write load, which RW-PHDR places once the text's
\ address is known.
: PHDR ( n -- ) {: off:n :}
   off RW-LOAD? if exit then
   FILE off U32@ FILE off 4 + U32@ {: kind:n flags:n :}
   kind PT-LOAD = flags PF-RX = and if off RX-HDR UNIQUE! exit then
   kind PT-INTERP = flags PF-R = and if off INTERP-HDR UNIQUE! exit then
   kind PT-NOTE = flags PF-R = and if off NOTE-HDR UNIQUE! exit then
   kind PT-CODE-REGION = flags PF-RX = and if off REGION-HDR UNIQUE! exit then
   kind PT-DYNAMIC = flags PF-RW = and
   s" elf: a program header the linker does not write" CHECK
   off DYN-HDR UNIQUE! ;

\ Of the read-write loads, in header order, which ELF keeps ascending by
\ address, the first is the read-write tail and the second the carrier.
: RW-PHDR ( n -- ) {: off:n :}
   off RW-LOAD? 0= if exit then
   RW-HDR @ 0= if off RW-HDR ! exit then
   off CARRIER-HDR UNIQUE! ;

: PHDR-AT ( n -- n ) ELF-PHDR-SZ * FILE 32 U64@ + ;

: PHDRS ( -- )
   0 RX-HDR ! 0 RW-HDR ! 0 REGION-HDR ! 0 CARRIER-HDR ! 0 INTERP-HDR !
   0 DYN-HDR ! 0 NOTE-HDR !
   FILE 56 U16@ 0 ?do i PHDR-AT PHDR loop
   FILE 56 U16@ 0 ?do i PHDR-AT RW-PHDR loop ;

: POW2? ( n -- bool ) {: n:n :}
   n 0 > n n 1- and 0= and ;

\ The machine CHECK-HEADER took.
: FILE-ARCH ( -- CTARGET:arch )
   FILE 18 U16@ EM-AARCH64 = if CTARGET-ARCH:AARCH64 else CTARGET-ARCH:X86-64 then ;

\ The code region runs from the page past the read-write load to the reach.
: CHECK-REGION ( -- )
   REGION-HDR @ {: r:n :}
   RW-HDR @ P-VA RW-BYTES +  TEXT-ALIGN 1- +  TEXT-ALIGN negate and  r P-VA =
   FILE 24 U64@ FILE-ARCH REACH-END  r P-VA r P-MEMSZ + = and
   r P-FILESZ 0= and  r P-ALIGN TEXT-ALIGN = and
   s" elf: the code region does not run from the read-write load to the reach" CHECK ;

\ The read-write load's end, where the carrier's bytes may start.
: RW-END ( -- n ) RW-OFF RW-BYTES + ;

\ The carrier's load ends the file and starts past the headers, in the page that
\ holds or follows the read-write load's end, at an address congruent to it.
: CHECK-CARRIER ( -- )
   CARRIER-HDR @ {: c:n :}
   c P-OFF TEXT-ALIGN 1- invert and {: page:n :}
   c P-VA c P-OFF - TEXT-ALIGN mod 0=  c P-OFF HEADERS-BYTES >= and
   page TEXT-ALIGN + RW-END > and  page RW-END TEXT-ALIGN + < and
   c P-OFF c P-FILESZ + FILE LEN = and  c P-FILESZ c P-MEMSZ = and
   c P-ALIGN TEXT-ALIGN = and
   s" elf: the carrier's load does not end the file" CHECK
   FILE c P-OFF c P-FILESZ EXTENT drop ;

\ The text's load maps the file from its first byte at a page boundary, and
\ the read-write load maps what follows at the next cell, a page above the
\ address that follows the text.
: CHECK-LOADS ( -- )
   TEXT-ALIGN POW2? s" elf: the text's page is not a power of two" CHECK
   RX-HDR @ P-OFF 0= TEXT-LIMIT RX-HDR @ P-MEMSZ = and
   RX-VA TEXT-ALIGN mod 0= and
   s" elf: the text's load does not map the file from a page boundary" CHECK
   FILE 0 TEXT-LIMIT EXTENT drop
   RW-OFF  TEXT-LIMIT 7 + -8 and =  RW-HDR @ P-VA  RX-VA RW-OFF + TEXT-ALIGN + = and
   RW-BYTES RW-HDR @ P-MEMSZ = and RW-HDR @ P-ALIGN TEXT-ALIGN = and
   s" elf: the read-write load does not follow the text" CHECK
   FILE RW-OFF RW-BYTES EXTENT drop
   CHECK-REGION
   CHECK-CARRIER
   TEXT-OFF HEADERS-BYTES > TEXT-OFF TEXT-LIMIT <= and
   s" elf: the entry is not in the text's load past the headers" CHECK ;

: DYN-ENTRY ( n n -- ) {: tag:n val:n :}
   tag DT-HASH = if val VA>OFF HASH-AT ! exit then
   tag DT-STRTAB = if val VA>OFF STR-AT ! exit then
   tag DT-SYMTAB = if val VA>OFF SYM-AT ! exit then
   tag DT-RELA = if val VA>OFF RELA-AT ! exit then
   tag DT-RELASZ = if val RELA-BYTES ! exit then
   tag DT-RELAENT = if val RELA-ENT ! exit then
   tag DT-STRSZ = if val STR-BYTES ! exit then
   tag DT-SYMENT = if val SYM-ENT ! then ;

\ True when the walk meets the DT_NULL entry that ends the section.
: DYN-WALK ( -- bool )
   DYN-HDR @ P-OFF {: at:n :}
   DYN-HDR @ P-FILESZ 16 / 0 ?do
      at i 16 * + {: e:n :}
      FILE e U64@ 0= if true unloop exit then
      FILE e U64@ FILE e 8 + U64@ DYN-ENTRY
   loop false ;

: DYN-RESET ( -- )
   -1 HASH-AT ! -1 SYM-AT ! -1 SYM-ENT ! -1 STR-AT !
   -1 STR-BYTES ! -1 RELA-AT ! -1 RELA-ENT ! -1 RELA-BYTES ! ;

: TABLES? ( -- bool )
   HASH-AT @ 0 >= SYM-AT @ 0 >= and STR-AT @ 0 >= and
   RELA-AT @ 0 >= and STR-BYTES @ 0 >= and RELA-BYTES @ 0 >= and
   SYM-ENT @ ELF-SYM-SZ = and RELA-ENT @ ELF-RELA-ENT-SZ = and
   RELA-BYTES @ ELF-RELA-ENT-SZ mod 0= and ;

\ The dynamic section opens the read-write load.
: CHECK-DYNAMIC ( -- )
   DYN-HDR @ P-OFF RW-OFF = DYN-HDR @ P-VA RW-HDR @ P-VA = and
   DYN-HDR @ P-FILESZ RW-BYTES <= and
   DYN-HDR @ P-FILESZ 16 mod 0= and
   s" elf: the dynamic section is not at the read-write load" CHECK
   DYN-RESET DYN-WALK
   s" elf: the dynamic section has no end" CHECK
   TABLES? s" elf: the dynamic section lacks a table the linker writes"
   CHECK ;

\ Answers where the table at off with size bytes ends, given where the one
\ before it ends.
: NEXT ( n n n -- n ) {: end:n off:n size:n :}
   off end >= size 0 >= and
   s" elf: the tables before the text overlap" CHECK
   FILE off size EXTENT drop
   off size + ;

\ The note is the one BUILD writes, whatever its id.
: CHECK-NOTE ( -- )
   NOTE-HDR @ P-OFF {: at:n :}
   at NOTE-HDR @ P-VA VA>OFF =  NOTE-BYTES ELF-NOTE-SZ = and
   s" elf: the note's offset is not its address or its size is wrong" CHECK
   FILE at U32@ NOTE-OWNER-SZ =  FILE at 4 + U32@ ELF-ID-SZ = and
   FILE at 8 + U32@ NT-GNU-BUILD-ID = and  FILE at 12 + U32@ NOTE-OWNER = and
   s" elf: the note is not a 20-byte GNU build id" CHECK ;

: CHECK-SECTION ( n n n n -- ) {: idx:n kind:n off:n size:n :}
   idx S-TYPE kind =  idx S-OFF off = and  idx S-SIZE size = and
   s" elf: a section header the linker does not write" CHECK ;

: CHECK-SECTIONS ( -- )
   NOTE-SHDR SHT-NOTE NOTE-HDR @ P-OFF NOTE-BYTES CHECK-SECTION
   DYNSTR-SHDR SHT-STRTAB STR-AT @ STR-BYTES @ CHECK-SECTION
   DYNAMIC-SHDR SHT-DYNAMIC DYN-HDR @ P-OFF DYN-HDR @ P-FILESZ CHECK-SECTION ;

\ The tables lie in the linker's order between the headers and the text.
: CHECK-TABLES ( -- )
   INTERP-HDR @ P-OFF INTERP-HDR @ P-VA VA>OFF =
   s" elf: the interpreter's offset is not its address" CHECK
   CHECK-NOTE CHECK-SECTIONS
   HEADERS-BYTES
   NOTE-HDR @ P-OFF NOTE-BYTES NEXT
   INTERP-HDR @ P-OFF INTERP-BYTES NEXT
   HASH-AT @ HASH-BYTES NEXT
   SYM-AT @ SYM-BYTES NEXT
   STR-AT @ STR-BYTES @ NEXT
   RELA-AT @ RELA-BYTES @ NEXT
   NAMES-SHDR S-OFF NAMES-SHDR S-SIZE NEXT
   SHDRS-AT SHDRS-BYTES NEXT
   TEXT-OFF <= s" elf: the tables before the text pass it" CHECK ;

public

: OPEN ( str -- ) {: image:str :}
   image MAGIC? s" elf: not an ELF file" CHECK
   image s" elf" FILE IMAGE!
   CHECK-HEADER PHDRS CHECK-LOADS CHECK-DYNAMIC CHECK-TABLES ;

\ The opened image's GNU build id, its 20 bytes in the image.
: BUILD-ID$ ( -- str )
   FILE NOTE-HDR @ P-OFF NOTE-ID-OFF + ELF-ID-SZ EXTENT ELF-ID-SZ >str ;

\ The opened image's carrier: the file offset of its first byte, the first its
\ load maps past the read-write load, and its length to the file's end.
: CARRIER ( -- n n )
   CARRIER-HDR @ P-OFF RW-END max {: at:n :}
   at  FILE LEN at - ;

;package
;using   \ FIXED-LAYOUT
;using
