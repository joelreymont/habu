\ pe.f - the PE32+ writer and reader for Windows x64: BUILD writes a console
\ executable whose code is the .text section at the image's first page past
\ the headers, whose .idata section imports the names the link gives from
\ KERNEL32.dll, and whose .data section holds the carrier the link gives.
\
\ FIXED BASE, NO RELOCATIONS. The link resolves every address at write time
\ and runs no relocation at boot, so the image loads only at its ImageBase: the
\ header marks relocations stripped and leaves DYNAMICBASE and HIGH_ENTROPY_VA
\ clear, so Windows neither moves the image nor places it by ASLR, and early
\ allocations stay below the fixed DATA window. Large-address-aware lets that
\ window lie above 2 GiB. A port without fixed mappings needs full relocation
\ (docs/xcomp.md "Porting").
\
\ FILE OFFSET = RVA. SectionAlignment and FileAlignment are both one page, so
\ each section's bytes sit in the file at its RVA: the headers fill the first
\ page, .text starts at RVA $1000, the entry, .idata at the next page and
\ .data at the page after .idata. The carrier cannot map at a fixed address
\ apart from the image: an image is one span from its base, SizeOfImage being
\ 32 bits, so start-up reads .data's RVA at header offset CARRIER-RVA-OFF.
\
\ THE IAT IS FOUND IN THE HEADER. The IAT data directory's RVA is the u32 at
\ file offset IAT-RVA-OFF, $128 since e_lfanew is $40. A slot's address is the
\ image base, plus that RVA, plus SLOT-OFF. The loader writes each import's
\ address there. A kernel's code reads slot n of the IMPORT$ it was built with;
\ its kernel object carries those names in slot order, and BUILD is given them.
\
\ .idata holds, in order: KERNEL32.dll's descriptor and the null one, the
\ lookup table, the IAT, the hint/name entries, the DLL's name, then the
\ exception table and its unwind info, 4-byte aligned. Both tables hold each
\ hint/name entry's RVA, in the names' order, and end in a zero cell.
\
\ ONE FRAME HANDLER FOR ALL OF .text. The exception table (data directory 3)
\ holds one RUNTIME_FUNCTION spanning .text, whose UNWIND_INFO, version 1 with
\ UNW_FLAG_EHANDLER, no prologue and no unwind codes, names the frame handler
\ BUILD is given. Windows' frame-by-frame search for an exception's handler
\ passes only frames a table covers: the table lets an exception a DLL called
\ from Habu code leaves unhandled reach a handler.
\
\ DETERMINISTIC. TimeDateStamp and CheckSum are 0, and every byte comes from
\ the code, its address, its frame handler's RVA, the import names and the
\ carrier.
\
\ OPEN reads the extents of such an executable from its own headers: the DOS,
\ PE and optional headers, the section table, and .text, .idata and .data.

require src/core/exit-status.f
require src/os/image-bytes.f
require src/os/import-names.f
require src/lib/le.f
require src/lib/string.f
using IMAGE-BYTES
package PE
$8664 constant MACHINE-AMD64
\ RELOCS_STRIPPED, EXECUTABLE_IMAGE and LARGE_ADDRESS_AWARE.
$0023 constant IMAGE-FLAGS
$0100 constant NX-COMPAT
3 constant SUBSYSTEM-CONSOLE
$20B constant PE32+-MAGIC
\ CNT_CODE, MEM_EXECUTE and MEM_READ.
$60000020 constant TEXT-FLAGS
\ CNT_INITIALIZED_DATA, MEM_READ and MEM_WRITE.
$C0000040 constant DATA-FLAGS
$800000 constant STACK-RESERVE
$1000 constant SECTION-ALIGN
$40 constant PE-OFF
20 constant COFF-SZ
240 constant OPT-SZ
40 constant SECTION-SZ
3 constant SECTIONS
16 constant DIRECTORIES
1 constant IMPORT-DIR
3 constant EXCEPTION-DIR
12 constant IAT-DIR
20 constant DESCRIPTOR-SZ
\ Where the file's first byte maps.
variable VMBASE
\ A RUNTIME_FUNCTION: the begin, end and unwind info RVAs.
12 constant FUNCTION-SZ
\ UNWIND_INFO's first byte: version 1 in bits 0-2, UNW_FLAG_EHANDLER (1) in
\ bits 3-7.
$09 constant UNWIND-HEAD
$1000 constant TEXT-RVA

public
\ The KERNEL32.dll functions the kernel calls, in IAT slot order.
: IMPORT$ ( n -- str )
   case
      0 of s" VirtualAlloc" endof
      1 of s" GetStdHandle" endof
      2 of s" WriteFile" endof
      3 of s" ExitProcess" endof
      4 of s" AddVectoredExceptionHandler" endof
      5 of s" Sleep" endof
      6 of s" VirtualFree" endof
      7 of s" GetCommandLineW" endof
      8 of s" GetEnvironmentStringsW" endof
      9 of s" LoadLibraryW" endof
      10 of s" GetProcAddress" endof
      11 of s" CompareStringOrdinal" endof
      12 of s" QueryPerformanceCounter" endof
      13 of s" QueryPerformanceFrequency" endof
      14 of s" GetCurrentProcessId" endof
      15 of s" ReadFile" endof
      16 of s" GetLastError" endof
      17 of s" GetSystemTimeAsFileTime" endof
      18 of s" SetEvent" endof
      19 of s" CloseHandle" endof
      20 of s" CreateFileMappingW" endof
      21 of s" MapViewOfFileEx" endof
      22 of s" UnmapViewOfFile" endof
      23 of s" CreateFileW" endof
      24 of s" GetFileAttributesW" endof
      25 of s" GetFileInformationByHandle" endof
      26 of s" GetFileInformationByHandleEx" endof
      27 of s" GetFinalPathNameByHandleW" endof
      28 of s" QueryFullProcessImageNameW" endof
      29 of s" GetSystemTimePreciseAsFileTime" endof
      30 of s" GetFullPathNameW" endof
      31 of s" SetThreadStackGuarantee" endof
      32 of s" SetUnhandledExceptionFilter" endof
      33 of s" TerminateProcess" endof
      34 of s" GetModuleHandleW" endof
      35 of s" CreateEventW" endof
      36 of s" GetOverlappedResult" endof
      37 of s" GetCurrentDirectoryW" endof
      s" pe: no such import" EXIT-STATUS:IMAGE die
   endcase ;
38 constant IMPORTS

\ The slot whose name this is; the build dies on a name the table lacks.
: IMPORT-SLOT ( str -- n )
   {: s:str :}
   IMPORTS 0 ?do i IMPORT$ s STR:= if i unloop exit then loop
   SB-RESET  s" pe: no such import " SB-APPEND  s SB-APPEND
   SB$ EXIT-STATUS:IMAGE die ;

\ Slot n's cell, as a byte offset from the IAT's start.
: SLOT-OFF ( n -- n ) 8 * ;

\ The u32 holding the IAT's RVA: the IAT data directory, among the directories
\ that end the optional header.
PE-OFF 4 + COFF-SZ + OPT-SZ + DIRECTORIES IAT-DIR - 8 * - constant IAT-RVA-OFF
private

: DLL$ ( -- str ) s" KERNEL32.dll" ;

variable CODELEN
PTR-VARIABLE TEXT
variable HANDLER-RVA
variable CARRIER-N
PTR-VARIABLE CARRIER-A

: PAGE-UP ( n -- n ) SECTION-ALIGN 1- + SECTION-ALIGN negate and ;

: HEADERS-SIZE ( -- n )
   PE-OFF 4 + COFF-SZ + OPT-SZ + SECTIONS SECTION-SZ * + PAGE-UP ;
: IDATA-RVA ( -- n ) TEXT-RVA CODELEN @ PAGE-UP + ;

\ A hint/name entry: a u16 hint, the name and its NUL, padded to even.
: HINT-SIZE ( str -- n ) STR:LEN 4 + -2 and ;

\ The lookup table and the IAT each hold a cell per import and a zero cell.
: THUNKS-SZ ( -- n ) IMPORT-NAMES:COUNT 1 + 8 * ;
\ KERNEL32.dll's import descriptor and the null one that ends the table.
: DESCRIPTORS-SZ ( -- n ) DESCRIPTOR-SZ 2 * ;
: ILT-OFF ( -- n ) DESCRIPTORS-SZ ;
: IAT-OFF ( -- n ) ILT-OFF THUNKS-SZ + ;
: HINTS-OFF ( -- n ) IAT-OFF THUNKS-SZ + ;

\ From a hint/name entry's offset and its name's offset in the names, the
\ next entry's and the next name's.
: HINT-STEP ( n n -- n n )
   dup IMPORT-NAMES:NAME-AT HINT-SIZE rot + swap IMPORT-NAMES:NEXT-AT ;

: HINTS-SZ ( -- n )
   0 0 begin dup IMPORT-NAMES:END? 0= while HINT-STEP repeat drop ;

: DLL-OFF ( -- n ) HINTS-OFF HINTS-SZ + ;
: FUNCTION-OFF ( -- n ) DLL-OFF DLL$ STR:LEN + 1 + 3 + -4 and ;
: UNWIND-OFF ( -- n ) FUNCTION-OFF FUNCTION-SZ + ;
\ The unwind info is its four header bytes and the handler's RVA.
: IDATA-SZ ( -- n ) UNWIND-OFF 8 + ;
: CARRIER-RVA ( -- n ) IDATA-RVA IDATA-SZ PAGE-UP + ;
: IMAGE-SIZE ( -- n ) CARRIER-RVA CARRIER-N @ PAGE-UP + ;

: IDATA-AT ( n -- n ) IDATA-RVA + ;

: SIGNATURE, ( -- )
   s" MZ" M-BYTES
   $3C M-OFF M-PAD-OFF  PE-OFF IMG-M32
   PE-OFF M-OFF M-PAD-OFF  s" PE" M-BYTES  0 IMG-M16 ;

: COFF, ( -- )
   MACHINE-AMD64 IMG-M16  SECTIONS IMG-M16
   0 IMG-M32  0 IMG-M32  0 IMG-M32
   OPT-SZ IMG-M16  IMAGE-FLAGS IMG-M16 ;

: DIRECTORY, ( n -- )
   case
      IMPORT-DIR of 0 IDATA-AT IMG-M32  DESCRIPTORS-SZ IMG-M32 endof
      EXCEPTION-DIR of FUNCTION-OFF IDATA-AT IMG-M32  FUNCTION-SZ IMG-M32 endof
      IAT-DIR of IAT-OFF IDATA-AT IMG-M32  THUNKS-SZ IMG-M32 endof
      0 IMG-M64
   endcase ;

\ Linker version 0.0, OS and subsystem version 6.2, image version 0.0.
: OPTIONAL, ( -- )
   PE32+-MAGIC IMG-M16  0 IMG-M8  0 IMG-M8
   CODELEN @ PAGE-UP IMG-M32
   IDATA-SZ PAGE-UP CARRIER-N @ PAGE-UP + IMG-M32  0 IMG-M32
   TEXT-RVA IMG-M32  TEXT-RVA IMG-M32
   VMBASE @ IMG-M64
   SECTION-ALIGN IMG-M32  SECTION-ALIGN IMG-M32
   6 IMG-M16  2 IMG-M16  0 IMG-M16  0 IMG-M16  6 IMG-M16  2 IMG-M16
   0 IMG-M32  IMAGE-SIZE IMG-M32  HEADERS-SIZE IMG-M32  0 IMG-M32
   SUBSYSTEM-CONSOLE IMG-M16  NX-COMPAT IMG-M16
   STACK-RESERVE IMG-M64  $1000 IMG-M64  $100000 IMG-M64  $1000 IMG-M64
   0 IMG-M32  DIRECTORIES IMG-M32
   DIRECTORIES 0 ?do i DIRECTORY, loop ;

public
\ The u32 holding .text's VirtualSize, the code's byte count: the first
\ section header's, past its 8-byte name.
PE-OFF 4 + COFF-SZ + OPT-SZ + 8 + constant TEXT-SIZE-OFF
\ The u32 holding .data's VirtualAddress, the carrier's RVA: the third section
\ header's, past its name and VirtualSize.
PE-OFF 4 + COFF-SZ + OPT-SZ + 2 SECTION-SZ * + 12 + constant CARRIER-RVA-OFF
private

\ The raw data is the section padded to a page, at its RVA in the file.
: SECTION, ( str n n n -- ) {: name:str size:n rva:n flags:n :}
   name M-BYTES  8 name STR:LEN - M-ZEROS
   size IMG-M32  rva IMG-M32  size PAGE-UP IMG-M32  rva IMG-M32
   0 IMG-M32  0 IMG-M32  0 IMG-M16  0 IMG-M16  flags IMG-M32 ;

: HEADERS, ( -- )
   SIGNATURE,
   COFF,
   OPTIONAL,
   s" .text" CODELEN @ TEXT-RVA TEXT-FLAGS SECTION,
   s" .idata" IDATA-SZ IDATA-RVA DATA-FLAGS SECTION,
   s" .data" CARRIER-N @ CARRIER-RVA DATA-FLAGS SECTION, ;

: DESCRIPTORS, ( -- )
   ILT-OFF IDATA-AT IMG-M32  0 IMG-M32  0 IMG-M32
   DLL-OFF IDATA-AT IMG-M32  IAT-OFF IDATA-AT IMG-M32
   DESCRIPTOR-SZ M-ZEROS ;

: THUNKS, ( -- )
   HINTS-OFF 0 begin dup IMPORT-NAMES:END? 0= while
      over IDATA-AT IMG-M64  HINT-STEP
   repeat 2drop
   0 IMG-M64 ;

: HINT, ( str -- ) {: name:str :}
   0 IMG-M16  name M-BYTES  name HINT-SIZE name STR:LEN - 2 - M-ZEROS ;

: HINTS, ( -- )
   0 begin dup IMPORT-NAMES:END? 0= while
      dup IMPORT-NAMES:NAME-AT HINT,  IMPORT-NAMES:NEXT-AT
   repeat drop ;

: EXCEPTIONS, ( -- )
   FUNCTION-OFF IDATA-AT M-OFF M-PAD-OFF
   TEXT-RVA IMG-M32  TEXT-RVA CODELEN @ + IMG-M32  UNWIND-OFF IDATA-AT IMG-M32
   UNWIND-HEAD IMG-M8  0 IMG-M8  0 IMG-M8  0 IMG-M8
   HANDLER-RVA @ IMG-M32 ;

: IDATA, ( -- )
   DESCRIPTORS,
   THUNKS,
   THUNKS,
   HINTS,
   DLL$ M-BYTES  0 IMG-M8
   EXCEPTIONS, ;

: BUILD-PE ( -- )
   IMAGE-SIZE MSIZE!  M-RESET
   HEADERS,
   TEXT-RVA M-OFF M-PAD-OFF
   TEXT @ CODELEN @ >str M-BYTES
   IDATA-RVA M-OFF M-PAD-OFF
   IDATA,
   CARRIER-RVA M-OFF M-PAD-OFF
   CARRIER-A @ CARRIER-N @ >str M-BYTES
   IMAGE-SIZE M-OFF M-PAD-OFF
   M-HERE MLEN! ;

public
\ The program as a PE32+ file whose code maps at the address given, the
\ image base past one page, whose frame handler is at the code offset given
\ next, importing the names given, its .data holding the carrier given last.
: BUILD ( str n n str str -- img )
   dup STR:LEN CARRIER-N ! STR:DATA CARRIER-A !
   IMPORT-NAMES:SPAN!
   TEXT-RVA + HANDLER-RVA !
   TEXT-RVA - VMBASE !
   dup STR:LEN CODELEN ! STR:DATA TEXT !
   BUILD-PE
   IMG-PHASE ;

private

TYPED-VARIABLE FILE IMAGE-BYTES:image SCRATCH-ONLY
variable SIG-AT                      \ the PE signature's offset, e_lfanew
variable TABLE-AT

: CHECK ( bool str -- ) {: ok:bool why:str :}
   ok 0= if why EXIT-STATUS:DATAERR die then ;

\ The file offset of the optional header's field at off.
: OPT-AT ( n -- n ) SIG-AT @ 4 + COFF-SZ + + ;

\ Section i's header and its VirtualSize, SizeOfRawData and PointerToRawData.
: SECTION-AT ( n -- n ) SECTION-SZ * TABLE-AT @ + ;
: S-SIZE ( n -- n ) FILE swap SECTION-AT 8 + U32@ ;
: S-RAW ( n -- n ) FILE swap SECTION-AT 16 + U32@ ;
: S-OFF ( n -- n ) FILE swap SECTION-AT 20 + U32@ ;

: NAMED? ( n str -- bool ) {: i:n name:str :}
   FILE i SECTION-AT name STR:LEN EXTENT name STR:LEN >str name STR:=
   FILE i SECTION-AT name STR:LEN + U8@ 0= and ;

public

\ The 64-byte DOS header's MZ, and the PE signature at the offset its e_lfanew
\ holds.
: MAGIC? ( str -- bool ) {: image:str :}
   image STR:LEN $40 < if false exit then
   image STR:DATA LE:U16@ $5A4D = 0= if false exit then
   image STR:DATA $3C + LE:U32@ {: at:n :}
   at 4 + image STR:LEN > if false exit then
   image STR:DATA at + LE:U32@ $4550 = ;

\ The DOS, PE and optional headers, which end where the section table starts.
: HEADERS-BYTES ( -- n ) TABLE-AT @ ;
: TABLE-BYTES ( -- n ) FILE SIG-AT @ 6 + U16@ SECTION-SZ * ;
: TEXT-OFF ( -- n ) 0 S-OFF ;
: TEXT-END ( -- n ) TEXT-OFF 0 S-SIZE + ;
\ .idata's and the carrier's file offset and length.
: IDATA ( -- n n ) 1 S-OFF 1 S-SIZE ;
: CARRIER ( -- n n ) 2 S-OFF 2 S-SIZE ;

private

\ SizeOfHeaders holds the section table, and each section's raw data holds its
\ VirtualSize bytes, starting where the one before it ends; the last ends the file.
: CHECK-SECTIONS ( -- )
   FILE SIG-AT @ 6 + U16@ SECTIONS =
   0 s" .text" NAMED? and  1 s" .idata" NAMED? and  2 s" .data" NAMED? and
   s" pe: not the .text, .idata and .data sections the linker writes" CHECK
   FILE 60 OPT-AT U32@ {: headers:n :}
   HEADERS-BYTES TABLE-BYTES + headers <=
   s" pe: the section table passes SizeOfHeaders" CHECK
   headers
   SECTIONS 0 ?do
      i S-OFF = i S-SIZE i S-RAW <= and
      s" pe: a section's raw data does not follow the one before it" CHECK
      FILE i S-OFF i S-RAW EXTENT drop
      i S-OFF i S-RAW +
   loop
   FILE LEN = s" pe: the sections do not end the file" CHECK ;

public

: OPEN ( str -- ) {: image:str :}
   image MAGIC? s" pe: not a PE file" CHECK
   image s" pe" FILE IMAGE!
   FILE $3C U32@ SIG-AT !
   FILE SIG-AT @ 4 + U16@ MACHINE-AMD64 =
   FILE 0 OPT-AT U16@ PE32+-MAGIC = and
   s" pe: not a PE32+ x64 image" CHECK
   0 OPT-AT FILE SIG-AT @ 20 + U16@ + TABLE-AT !
   CHECK-SECTIONS ;
;package
;using
