\ macho.f - the Mach-O writer for Darwin ARM64: the canonical unsigned image of
\ the program in icode's CODE (BUILD-IMAGE), which src/os/macos/sign2.f then
\ signs ad hoc.
\
\ DYNAMIC, WITH NO C. AMFI kills a static arm64 executable, so the image is
\ dyld-loaded and links libSystem, yet its code is all emitted machine code.
\ The header is MH_EXECUTE for ARM64 with NOUNDEFS, DYLDLINK, TWOLEVEL and,
\ while PIE? is set, PIE. The load commands, in order: __PAGEZERO, 4 GiB with
\ no file bytes; __TEXT at VMBASE, sized to its content in 16 KB pages, __text
\ at CODE-OFF; __DATA_CONST, whose __got holds one cell per import BUILD-IMAGE
\ is given, which dyld binds to libSystem; __LINKEDIT, the chained-fixups blob,
\ which the signer grows; LC_DYLD_CHAINED_FIXUPS, whose starts name the
\ __DATA_CONST segment offset so dyld rewrites the GOT before LC_MAIN runs;
\ /usr/lib/dyld; LC_MAIN at CODE-OFF; libSystem; and two macOS Homebrew
\ runpaths, or the explicit iOS device LC_BUILD_VERSION. sign2.f adds
\ LC_CODE_SIGNATURE in macOS header slack; iOS is signed during packaging.
\
\ DETERMINISTIC. The self-rebuild gate compares successive images. macOS
\ omits optional commands; iOS requires LC_BUILD_VERSION and LC_UUID. The
\ device UUID is derived from the unsigned image with the UUID bytes zeroed,
\ so identical inputs produce identical images.
\
\ OPEN reads the container extents of the signed executable; an unsigned one is
\ rejected. Offsets come from load commands and section records, never from the
\ inspecting host.
require src/core/exit-status.f
require src/core/sha256.f
require src/arch/arm64/icode.f
require src/os/image-bytes.f
require src/os/import-names.f
require src/lib/le.f
require src/lib/string.f
using A64ICODE
using IMAGE-BYTES
package MACHO
$FEEDFACF constant MH-MAGIC64
$0100000C constant CPU-ARM64
2         constant MH-EXECUTE
$00000085 constant MH-FLAGS-BASE     \ NOUNDEFS|DYLDLINK|TWOLEVEL
$00200000 constant MH-PIE
variable PIE?   -1 PIE? !

: MH-FLAGS ( -- n )  MH-FLAGS-BASE  PIE? @ IF MH-PIE or THEN ;
$19       constant LC-SEG64
$0E       constant LC-DYLINKER
$80000028 constant LC-MAIN
$0C       constant LC-DYLIB
$8000001C constant LC-RPATH
$80000034 constant LC-DYLD-CHAINED-FIXUPS
$1D       constant LC-CODE-SIG
$32       constant LC-BUILD-VERSION
$1B       constant LC-UUID
2         constant PLATFORM-IOS
\ Where the file's first byte maps; BUILD-IMAGE stores it.
variable VMBASE
$4000     constant MACHO-PAGE
$4000     constant DATA-CONST-SIZE

public
\ The libSystem functions and variables dyld binds into the GOT of the tree's
\ kernel, in slot order, by C name; the kernel object carries them to the link.
: IMPORT$ ( n -- str )
   case
      0 of s" dlopen" endof
      1 of s" dlsym" endof
      2 of s" realpath" endof
      3 of s" fork" endof
      4 of s" mach_vm_remap" endof
      5 of s" mach_task_self_" endof
      6 of s" calloc" endof
      7 of s" realloc" endof
      8 of s" free" endof
      9 of s" __error" endof
      10 of s" strerror_r" endof
      s" macho: no such import" EXIT-STATUS:IMAGE die
   endcase ;
11 constant IMPORTS

\ The slot whose C name this is; the build dies on a name the table lacks.
: IMPORT-SLOT ( str -- n )
   {: s:str :}
   IMPORTS 0 ?do i IMPORT$ s STR:= if i unloop exit then loop
   SB-RESET  s" macho: no such import " SB-APPEND  s SB-APPEND
   SB$ EXIT-STATUS:IMAGE die ;

\ A device kernel records imports while emitting. The original table
\ travels in its kernel object; the final link retains only live slots.
DYNAMIC-BUFFER IOS-NAMES u8
variable IOS-NAMES-U
DYNAMIC-BUFFER LIVE-NAMES u8
variable LIVE-NAMES-U
DYNAMIC-BUFFER LIVE-MAP n

: IOS-IMPORTS-RESET ( -- ) 0 IOS-NAMES-U ! ;
: IOS-IMPORTS$ ( -- str ) IOS-NAMES-U @ 0= if s" " exit then 0 IOS-NAMES IOS-NAMES-U @ >str ;

: IOS-IMPORT-SLOT ( str -- n )
   {: name:str :}
   IOS-IMPORTS$ IMPORT-NAMES:SPAN!
   0 0
   begin dup IMPORT-NAMES:END? 0= while
      dup IMPORT-NAMES:NAME-AT name STR:= if drop exit then
      IMPORT-NAMES:NEXT-AT swap 1+ swap
   repeat drop
   IOS-NAMES-U @ {: at:n :}
   at name STR:LEN + 1+ IOS-NAMES-RESERVE
   name STR:DATA at IOS-NAMES name STR:LEN BYTE-COPY
   0 at name STR:LEN + IOS-NAMES c!
   name STR:LEN 1+ IOS-NAMES-U +! ;

private

\ A target-unavailable reference names a slot of the original name table.
: IMPORT-NAME$ ( n -- str )
   0 swap 0 ?do IMPORT-NAMES:NEXT-AT loop
   IMPORT-NAMES:NAME-AT ;

: LIVE-ONE ( n n n -- n n )
   {: slot:n at:n idx:n :}
   at IMPORT-NAMES:NAME-AT {: name:str :}
   idx LIVE-MAP @ -2 = if
      slot idx LIVE-MAP !
      LIVE-NAMES-U @ {: dst:n :}
      dst name STR:LEN + 1+ LIVE-NAMES-RESERVE
      name STR:DATA dst LIVE-NAMES name STR:LEN BYTE-COPY
      0 dst name STR:LEN + LIVE-NAMES c!
      name STR:LEN 1+ LIVE-NAMES-U +!
      slot 1+
   else slot then
   at name STR:LEN + 1+ ;

public

\ Select in original slot order, regardless of the order of live sites.
\ Retained references get the new slot; deleted code gets no GOT entry.
: LIVE-IMPORTS ( str -- str )
   IMPORT-NAMES:SPAN!
   IMPORT-NAMES:COUNT {: count:n :}
   count LIVE-MAP-RESERVE
   count 0 ?do -1 i LIVE-MAP ! loop
   REFS 0 ?do
      i REF-KIND FX-UNAVAILABLE = if
         SB-RESET s" iOS target does not support " SB-APPEND
         i REF-TARGET IMPORT-NAME$ SB-APPEND
         SB$ EXIT-STATUS:REJECTED die
      then
      i REF-KIND FX-IMPORT = if
         i REF-TARGET {: slot:n :}
         slot 0< slot count >= or if
            s" macho: reference to an absent import slot" EXIT-STATUS:IMAGE die
         then
         -2 slot LIVE-MAP !
      then
   loop
   0 LIVE-NAMES-U !
   0 0 count 0 ?do i LIVE-ONE loop 2drop
   REFS 0 ?do
      i REF-KIND FX-IMPORT = if
         i REF-TARGET LIVE-MAP @ i REF-TARGET!
      then
   loop
   LIVE-NAMES-U @ 0= if s" " exit then
   0 LIVE-NAMES LIVE-NAMES-U @ >str ;

\ Slot n's cell, as a byte offset from the GOT's start.
: SLOT-OFF ( n -- n ) 8 * ;
private

\ Darwin's plain realpath is its legacy entry, which reads every parent
\ directory of a relative path; C programs link realpath$DARWIN_EXTSN.
: SUFFIX$ ( str -- str )
   s" realpath" STR:= if s" $DARWIN_EXTSN" else s" " then ;

\ A name's symbol is an underscore, the name, then the suffix.
: SYMBOL-LEN ( str -- n )
   {: s:str :}
   s SUFFIX$ STR:LEN s STR:LEN + 1 + ;

: SYMBOL, ( str -- )
   {: s:str :}
   s" _" M-BYTES  s M-BYTES  s SUFFIX$ M-BYTES ;

\ From a symbol's offset in the symbol strings and its name's in the imports to
\ the next one's.
: STEP ( n n -- n n )
   dup IMPORT-NAMES:NAME-AT SYMBOL-LEN 1 + rot + swap IMPORT-NAMES:NEXT-AT ;

\ The symbol strings open with a NUL, and each symbol ends in one.
: SYMBOLS-BYTES ( -- n )
   1 0 begin dup IMPORT-NAMES:END? 0= while STEP repeat drop ;

: MACHO-GOT-BYTES ( -- n ) IMPORT-NAMES:COUNT SLOT-OFF ;

\ The fixups header and image starts ($38), one page's segment starts (24), the
\ imports and the symbol strings; the blob pads them to a cell.
: MACHO-FIXUPS-USED ( -- n )
   $38 24 + IMPORT-NAMES:COUNT 4 * + SYMBOLS-BYTES + ;

: MACHO-FIXUPS-SIZE ( -- n ) MACHO-FIXUPS-USED 7 + -8 and ;

$10       constant SG-READ-ONLY
$6        constant S-NON-LAZY-SYMBOL-POINTERS
6         constant DYLD-CHAINED-PTR-64-OFFSET
public
variable CODELEN
private

: DATA-CONST-BYTES ( -- n )
   MACHO-GOT-BYTES MACHO-PAGE 1- + MACHO-PAGE 1- invert and
   DATA-CONST-SIZE max ;

: DATA-CONST-PAGES ( -- n ) DATA-CONST-BYTES MACHO-PAGE / ;

: MACHO-FIXUPS-BYTES ( -- n )
   DATA-CONST-PAGES 1- 2 * 3 + -4 and MACHO-FIXUPS-SIZE + ;

: MACHO-STARTS-BYTES ( -- n )
   24 DATA-CONST-PAGES 1- 2 * + 3 + -4 and ;

: ASM-CODELEN! ( -- )
   ASM-LEN CODELEN ! ;

public
: ASM-CODE ( -- asm )
   ASM-CODELEN!
   ASM-PHASE ;

: TEXT-BYTES ( n -- n ) CODE-OFF + $3FFF + $3FFF invert and ;
: TEXTSZ ( -- n ) CODELEN @ TEXT-BYTES ;
private
PTR-VARIABLE SIGA  variable SIGU
: SIGA@ ( -- ^u8 )
   SIGA @ ;

: SIGA! ( ^u8 -- )
   SIGA ! ;

public
: SET-SIGID ( str -- ) {: s:str :}
   s STR:DATA SIGA!
   s STR:LEN SIGU ! ;

private
: SIG-IDLEN ( -- n )  SIGU @ 1 + ;
88        constant CD-HDR
$1000     constant CS-PAGE
32        constant CS-HASH

: NCSLOTS ( n -- n )   CS-PAGE 1 - +  CS-PAGE / ;

: HASH-OFF ( -- n )  CD-HDR SIG-IDLEN + ;

: CD-SIZE ( n -- n )   NCSLOTS CS-HASH *  HASH-OFF + ;

: SB-SIZE ( n -- n )   CD-SIZE 20 + ;

: MACHO-FILE-BYTES ( -- n ) TEXTSZ DATA-CONST-BYTES + MACHO-FIXUPS-BYTES + ;

\ The buffer fits the file BUILD-MACHO writes and its signature.
: MACHO-MSIZE! ( -- )
   MACHO-FILE-BYTES dup SB-SIZE + MSIZE! ;

variable LE-OFF                      \ file offset of the __LINKEDIT LC (sign post-pass)
variable LE-BASE-SIZE
32 constant MH-HDR-SZ
variable NCMDS
variable UUID-OFF
SHA256-CTX-BYTES SCRATCH-BUFFER: UUID-CTX
32 SCRATCH-BUFFER: UUID-SUM

: IOS-UUID, ( -- )
   LC-UUID IMG-M32 24 IMG-M32
   M-HERE UUID-OFF ! 16 M-ZEROS ;

: IOS-UUID! ( -- )
   UUID-CTX MBUF MLEN@ >str UUID-SUM SHA256-IN
   UUID-SUM 6 + c@ $0F and $40 or >U8 UUID-SUM 6 + c!
   UUID-SUM 8 + c@ $3F and $80 or >U8 UUID-SUM 8 + c!
   UUID-SUM MBUF UUID-OFF @ + 16 BYTE-COPY ;

: LC+ ( -- )
   NCMDS @ 1 + NCMDS ! ;

\ The link resolves the final DATA addresses after the entire text is
\ laid. Use the writer's own text and GOT extents before emitting commands.
: LINKOFF ( n -- n ) DATA-CONST-BYTES + ;

: VA+ ( n -- n ) VMBASE @ + ;

public
: IOS-GOT-VA ( n n -- n )
   {: va:n textlen:n :}
   va CODE-OFF - textlen TEXT-BYTES + ;

: IOS-DATA-VA ( n n str -- n )
   {: va:n textlen:n imports:str :}
   imports IMPORT-NAMES:SPAN!
   va CODE-OFF - textlen TEXT-BYTES LINKOFF + ;
private

: SEGX, ( str n n n n n n n n -- )
   {: s:str vma:n vmsz:n foff:n fsz:n prot:n nsects:n extra:n flags:n :}
   LC-SEG64 IMG-M32   72 extra + IMG-M32
   s M-NAME16
   vma IMG-M64  vmsz IMG-M64  foff IMG-M64  fsz IMG-M64
   prot IMG-M32  prot IMG-M32  nsects IMG-M32  flags IMG-M32 ;

: SEG, ( str n n n n n n n -- )
   0 SEGX, ;

: SECT, ( str str n n n n n -- )
   {: ns:str ss:str addr:n size:n off:n al:n fl:n :}
   ns M-NAME16   ss M-NAME16
   addr IMG-M64  size IMG-M64  off IMG-M32  al IMG-M32
   0 IMG-M32  0 IMG-M32  fl IMG-M32  0 IMG-M32 0 IMG-M32 0 IMG-M32 ;

: DYLINKER, ( -- )
   LC-DYLINKER IMG-M32  32 IMG-M32  12 IMG-M32
   s" /usr/lib/dyld" {: s:str :}
   s M-BYTES
   32 12 - s STR:LEN - M-LEN M-ZEROS-LEN ;

: MAIN, ( n -- ) {: entryoff :}
   LC-MAIN IMG-M32  24 IMG-M32  entryoff IMG-M64  0 IMG-M64 ;

: DYLIB, ( -- )
   LC-DYLIB IMG-M32  56 IMG-M32  24 IMG-M32
   2 IMG-M32  $054C0000 IMG-M32  $00010000 IMG-M32     \ ts=2, cur=1356.0.0, compat=1.0.0
   s" /usr/lib/libSystem.B.dylib" {: s:str :}
   s M-BYTES
   56 24 - s STR:LEN - M-LEN M-ZEROS-LEN ;

\ The declared device system libraries follow libSystem, whose ordinal
\ remains 1 for every kernel GOT import. No version is invented for a
\ framework the Linux linker has not read from an Apple SDK.
: IOS-DYLIB, ( str -- ) {: path:str :}
   path STR:LEN 25 + 7 + -8 and {: size:n :}
   LC-DYLIB IMG-M32 size IMG-M32 24 IMG-M32
   0 IMG-M32 0 IMG-M32 0 IMG-M32
   path M-BYTES size 24 - path STR:LEN - M-ZEROS
   LC+ ;

: IOS-DYLIBS, ( str -- ) {: names:str :}
   0 begin dup names STR:LEN < while
      dup names STR:DATA + dup ZLEN >str {: path:str :}
      path IOS-DYLIB,
      path STR:LEN 1+ +
   repeat drop ;

\ dyld searches these runpaths for basename dlopen calls. System libraries keep
\ their normal dyld-cache lookup; Homebrew's arm64 prefix is outside that path.
: RPATH, ( str -- ) {: path:str :}
   path STR:LEN 13 + 7 + -8 and {: size:n :}
   LC-RPATH IMG-M32 size IMG-M32 12 IMG-M32
   path M-BYTES
   size 12 - path STR:LEN - M-ZEROS ;

: CHAINED-FIXUPS, ( n -- ) {: linkoff:n :}
   LC-DYLD-CHAINED-FIXUPS IMG-M32
   16 IMG-M32
   linkoff IMG-M32
   MACHO-FIXUPS-BYTES IMG-M32 ;

: DATA-CONST-SEG, ( n -- ) {: textsz:n :}
   s" __DATA_CONST" textsz VA+ DATA-CONST-BYTES textsz DATA-CONST-BYTES 3 1 80 SG-READ-ONLY SEGX,
   s" __got" s" __DATA_CONST" textsz VA+ MACHO-GOT-BYTES textsz 3 S-NON-LAZY-SYMBOL-POINTERS SECT, ;

\ The device's static DATA is zero-filled by dyld, not a large fixed-address
\ mmap. It has no file bytes; __LINKEDIT's virtual address, not its file
\ offset, moves past it. The caller supplies the actual required span.
: ZERO-SPAN ( n -- n ) MACHO-PAGE 1- + MACHO-PAGE 1- invert and ;

: ZERO-DATA-SEG, ( n n -- )
   {: textsz:n bytes:n :}
   textsz LINKOFF {: off:n :}
   s" __DATA" off VA+ bytes ZERO-SPAN off 0 3 1 80 SEG,
   s" __bss" s" __DATA" off VA+ bytes 0 3 1 SECT, ;

: LINKEDIT-SEG, ( n n -- ) {: textsz:n bytes:n :}
   textsz LINKOFF {: linkoff:n :}
   M-HERE LE-OFF !
   s" __LINKEDIT" linkoff bytes ZERO-SPAN + VA+ MACHO-PAGE linkoff MACHO-FIXUPS-BYTES 1 0 0 SEG, ;

\ Whether slot n's chain goes on to the next slot, which it does only within
\ a page: a chain never crosses one.
: NEXT-IN-PAGE? ( n -- bool )
   1 + {: next:n :}
   next IMPORT-NAMES:COUNT <  next SLOT-OFF MACHO-PAGE mod 0<>  and ;

\ A bind per slot: the import's ordinal, the bind bit and, while the next slot
\ is in its page, a next of two 4-byte strides.
: MACHO-GOT, ( -- )
   IMPORT-NAMES:COUNT 0 ?do
      i IMG-M32
      $80000000 i NEXT-IN-PAGE? if $00100000 or then IMG-M32
   loop ;

\ Page n's chain start. The GOT opens the segment and its cells tile a page, so
\ a page holding a slot starts at offset 0; one without has none ($FFFF).
: PAGE-START ( n -- n ) MACHO-PAGE * MACHO-GOT-BYTES < if 0 else $FFFF then ;

\ Each import names libSystem (ordinal 1) and its name's offset.
: MACHO-IMPORTS, ( -- )
   1 0 begin dup IMPORT-NAMES:END? 0= while
      over 9 lshift 1 or IMG-M32  STEP
   repeat 2drop ;

: MACHO-SYMBOLS, ( -- )
   0 IMG-M8
   0 begin dup IMPORT-NAMES:END? 0= while
      dup IMPORT-NAMES:NAME-AT SYMBOL, 0 IMG-M8  IMPORT-NAMES:NEXT-AT
   repeat drop
   MACHO-FIXUPS-SIZE MACHO-FIXUPS-USED - M-ZEROS ;

: MACHO-FIXUPS, ( n bool -- ) {: segoff:n data?:bool :}
   0 IMG-M32                 \ fixups_version
   $20 IMG-M32               \ starts_offset
   $38 MACHO-STARTS-BYTES + IMG-M32  \ imports_offset
   $38 MACHO-STARTS-BYTES + IMPORT-NAMES:COUNT 4 * + IMG-M32  \ symbols_offset
   IMPORT-NAMES:COUNT IMG-M32  \ imports_count
   1 IMG-M32                 \ DYLD_CHAINED_IMPORT
   0 IMG-M32                 \ uncompressed symbol strings
   4 M-ZEROS
   \ A zero-fill segment has no fixup chains. The fourth segment's
   \ zero offset becomes DATA's and the old padding LINKEDIT's.
   data? if 5 else 4 then IMG-M32
   0 IMG-M32  0 IMG-M32  $18 IMG-M32  0 IMG-M32  0 IMG-M32
   MACHO-STARTS-BYTES IMG-M32
   MACHO-PAGE IMG-M16
   DYLD-CHAINED-PTR-64-OFFSET IMG-M16
   segoff IMG-M64
   0 IMG-M32
   DATA-CONST-PAGES IMG-M16
   DATA-CONST-PAGES 0 ?do i PAGE-START IMG-M16 loop
   DATA-CONST-PAGES 1 and 0= if 0 IMG-M16 then
   MACHO-IMPORTS,
   MACHO-SYMBOLS, ;

: MACHO-EXTRA, ( bool -- ) {: data?:bool :}
   MACHO-GOT,
   TEXTSZ DATA-CONST-BYTES + M-OFF M-PAD-OFF
   TEXTSZ data? MACHO-FIXUPS,
   MACHO-FIXUPS-BYTES LE-BASE-SIZE ! ;

\ iOS version values are the Mach-O packed major/minor/patch values from
\ the selected SDK and deployment target. The linker is not an SDK tool,
\ so there are no tool-version entries.
: IOS-VERSION, ( n n -- ) {: minos:n sdk:n :}
   LC-BUILD-VERSION IMG-M32 24 IMG-M32
   PLATFORM-IOS IMG-M32 minos IMG-M32 sdk IMG-M32 0 IMG-M32 ;

: MACHO-CMDS, ( n n n n n str bool -- )
   {: textsz:n textlen:n minos:n sdk:n bytes:n libs:str ios:bool :}
   s" __PAGEZERO" 0 VMBASE @ 0 0 0 0 0 SEG,  LC+
   s" __TEXT" VMBASE @ textsz 0 textsz 5 1 80 SEG,  LC+
      s" __text" s" __TEXT" VMBASE @ CODE-OFF + textlen CODE-OFF 2 $80000400 SECT,
   textsz DATA-CONST-SEG,  LC+
   bytes 0 > if textsz bytes ZERO-DATA-SEG, LC+ then
   textsz bytes LINKEDIT-SEG,  LC+
   textsz LINKOFF CHAINED-FIXUPS,  LC+
   DYLINKER,  LC+
   CODE-OFF MAIN,  LC+
   DYLIB,  LC+
   ios if
      libs IOS-DYLIBS,
      minos sdk IOS-VERSION, LC+
      IOS-UUID, LC+
   else
      s" /opt/homebrew/lib" RPATH, LC+
      s" /opt/homebrew/opt/libpq/lib" RPATH, LC+
   then ;

: MH-HDR, ( -- )
   MH-MAGIC64 IMG-M32  CPU-ARM64 IMG-M32  0 IMG-M32  MH-EXECUTE IMG-M32
   0 IMG-M32  0 IMG-M32  MH-FLAGS IMG-M32  0 IMG-M32 ;

: PATCH-HDR ( -- )
   NCMDS @ 16 M-OFF M-LE32!
   M-HERE MH-HDR-SZ - 20 M-OFF M-LE32! ;

: BUILD-MACHO ( n n n str bool -- )          \ minos, sdk, DATA bytes, libraries, iOS
   {: minos:n sdk:n bytes:n libs:str ios:bool :}
   ASM-CODELEN!  MACHO-MSIZE!  M-RESET  0 NCMDS !
   MH-HDR,
   TEXTSZ CODELEN @ minos sdk bytes libs ios MACHO-CMDS,
   PATCH-HDR
   CODE-OFF M-OFF M-PAD-OFF
   CODE CODELEN @ >str M-BYTES
   TEXTSZ M-OFF M-PAD-OFF
   bytes 0 > MACHO-EXTRA,
   M-HERE MLEN!
   ios if IOS-UUID! then ;

public
\ The program in icode's CODE as a Mach-O file whose code maps at the address,
\ its GOT binding the import names given.
: BUILD-IMAGE ( asm n str -- img )
   IMPORT-NAMES:SPAN!
   CODE-OFF - VMBASE !
   ASM-DROP
   0 0 0 s" " false BUILD-MACHO
   IMG-PHASE ;

\ The unsigned iOS device image of code linked for that platform. The
\ device runtime must supply its own code and imports; never use this
\ entry to relabel a macOS program. SDK and minimum version are explicit,
\ rather than a host version or a guessed default. Apple signing is
\ performed by the app packaging tool, not the macOS ad hoc signer.
: BUILD-IOS-IMAGE ( asm n str n n n str -- img )
   {: code:asm va:n imports:str minos:n sdk:n bytes:n libs:str :}
   imports IMPORT-NAMES:SPAN!
   va CODE-OFF - VMBASE !
   code ASM-DROP
   minos sdk bytes libs true BUILD-MACHO
   IMG-PHASE ;

private

TYPED-VARIABLE FILE IMAGE-BYTES:image SCRATCH-ONLY
variable CMD-END
variable TEXT-CMD
variable DATA-CMD
variable LINK-CMD
variable FIX-CMD
variable SIGN-CMD
variable CURSOR

: CHECK ( bool -- )
   0= if s" macho: invalid Habu Mach-O container" EXIT-STATUS:DATAERR die then ;

: NAME? ( n str -- bool ) {: off:n name:str :}
   FILE off 16 EXTENT name STR:LEN >str name STR:= 0= if false exit then
   name STR:LEN 16 < if FILE off name STR:LEN + U8@ 0= else true then ;

: UNIQUE! ( n ^n -- ) {: off:n slot:^ :}
   slot @ 0= CHECK off slot ! ;

: SEGMENT ( n n -- ) {: off:n size:n :}
   size 72 >= CHECK
   FILE off 64 + U32@ 80 * 72 + size = CHECK
   off 8 + s" __TEXT" NAME? if off TEXT-CMD UNIQUE! exit then
   off 8 + s" __DATA_CONST" NAME? if off DATA-CMD UNIQUE! exit then
   off 8 + s" __LINKEDIT" NAME? if off LINK-CMD UNIQUE! exit then
   off 8 + s" __PAGEZERO" NAME? CHECK
   FILE off 40 + U64@ 0= FILE off 48 + U64@ 0= and CHECK ;

: COMMAND ( n n -- ) {: off:n size:n :}
   FILE off U32@ {: kind:n :}
   kind LC-SEG64 = if off size SEGMENT exit then
   kind LC-DYLD-CHAINED-FIXUPS = if size 16 = CHECK off FIX-CMD UNIQUE! exit then
   kind LC-CODE-SIG = if size 16 = CHECK off SIGN-CMD UNIQUE! then ;

public

: MAGIC? ( str -- bool ) {: image:str :}
   image STR:LEN MH-HDR-SZ < if false exit then
   image STR:DATA LE:U32@ MH-MAGIC64 = ;

: COMMANDS-END ( -- n ) CMD-END @ ;
: TEXT-OFF ( -- n ) FILE TEXT-CMD @ 120 + U32@ ;
: TEXT-END ( -- n ) TEXT-OFF FILE TEXT-CMD @ 112 + U64@ + ;
: TEXT-LIMIT ( -- n ) FILE TEXT-CMD @ 48 + U64@ ;
: TEXT-VA ( -- n ) FILE TEXT-CMD @ 104 + U64@ ;
: DATA-OFF ( -- n ) FILE DATA-CMD @ 40 + U64@ ;
: DATA-BYTES ( -- n ) FILE DATA-CMD @ 48 + U64@ ;
: GOT-BYTES ( -- n ) FILE DATA-CMD @ 112 + U64@ ;
: LINK-OFF ( -- n ) FILE LINK-CMD @ 40 + U64@ ;
: LINK-BYTES ( -- n ) FILE LINK-CMD @ 48 + U64@ ;
: FIXUPS-OFF ( -- n ) FILE FIX-CMD @ 8 + U32@ ;
: FIXUPS-BYTES ( -- n ) FILE FIX-CMD @ 12 + U32@ ;
: SIGN-OFF ( -- n ) FILE SIGN-CMD @ 8 + U32@ ;
: SIGN-BYTES ( -- n ) FILE SIGN-CMD @ 12 + U32@ ;

private

: CHECK-TEXT ( -- )
   FILE TEXT-CMD @ 4 + U32@ 152 = CHECK
   TEXT-CMD @ 72 + s" __text" NAME? CHECK
   TEXT-CMD @ 88 + s" __TEXT" NAME? CHECK
   FILE TEXT-CMD @ 40 + U64@ 0= CHECK
   TEXT-OFF $1000 = CHECK
   FILE TEXT-CMD @ 24 + U64@ TEXT-OFF + TEXT-VA = CHECK
   FILE TEXT-CMD @ 112 + U64@ 0 >= CHECK
   TEXT-END TEXT-OFF >= TEXT-END TEXT-LIMIT <= and CHECK
   FILE 0 TEXT-LIMIT EXTENT drop ;

: CHECK-DATA ( -- )
   FILE DATA-CMD @ 4 + U32@ 152 = CHECK
   DATA-CMD @ 72 + s" __got" NAME? CHECK
   DATA-CMD @ 88 + s" __DATA_CONST" NAME? CHECK
   FILE DATA-CMD @ 120 + U32@ DATA-OFF = CHECK
   GOT-BYTES 7 and 0= CHECK
   DATA-OFF TEXT-LIMIT = CHECK
   DATA-BYTES GOT-BYTES >= CHECK
   FILE DATA-OFF DATA-BYTES EXTENT drop ;

: CHECK-LINK ( -- )
   FILE LINK-CMD @ 4 + U32@ 72 = CHECK
   LINK-OFF DATA-OFF DATA-BYTES + = CHECK
   LINK-OFF LINK-BYTES + FILE LEN = CHECK
   FILE LINK-OFF LINK-BYTES EXTENT drop
   FIXUPS-OFF LINK-OFF = CHECK
   FILE FIXUPS-OFF FIXUPS-BYTES EXTENT drop
   SIGN-OFF FIXUPS-OFF FIXUPS-BYTES + >= CHECK
   SIGN-OFF SIGN-BYTES + FILE LEN = CHECK
   FILE SIGN-OFF SIGN-BYTES EXTENT drop ;

public

: OPEN ( str -- ) {: image:str :}
   image MAGIC? CHECK
   image s" macho" FILE IMAGE!
   FILE 4 U32@ CPU-ARM64 = FILE 12 U32@ MH-EXECUTE = and CHECK
   0 TEXT-CMD ! 0 DATA-CMD ! 0 LINK-CMD ! 0 FIX-CMD ! 0 SIGN-CMD !
   FILE 20 U32@ MH-HDR-SZ + CMD-END !
   CMD-END @ $1000 <= CHECK
   MH-HDR-SZ CURSOR !
   FILE 16 U32@ $1000 8 / <= CHECK
   FILE 16 U32@ 0 ?do
      CURSOR @ {: off:n :}
      off 8 + CMD-END @ <= CHECK
      FILE off 4 + U32@ {: width:n :}
      width 8 >= width 8 mod 0= and CHECK
      width CMD-END @ off - <= CHECK
      off width COMMAND
      off width + CURSOR !
   loop
   CURSOR @ CMD-END @ = CHECK
   TEXT-CMD @ 0 > DATA-CMD @ 0 > and LINK-CMD @ 0 > and
      FIX-CMD @ 0 > and SIGN-CMD @ 0 > and CHECK
   CHECK-TEXT CHECK-DATA CHECK-LINK ;

;package
;using
;using
