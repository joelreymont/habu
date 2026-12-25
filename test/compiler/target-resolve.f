\ Target resolution acceptance. Each printed label is repeatable with
\ `bin/hb --load test/compiler/target-resolve.f`.
require src/lib/test/assert.f
require src/compiler/target/model.f
require src/compiler/target.f
require src/os/macos/macho.f
require src/os/image-bytes.f
require src/arch/arm64/icode.f
require src/arch/arm64/asm.f
require src/habu/address-carrier.f
require src/os/ios-aarch64/libc.f
require src/arch/arm64/mnem.f
require src/lib/le.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/process.f
require src/lib/engine-candidate.f
require src/lib/memory.f
require src/lib/time.f

package TARGET-RESOLVE-TEST
private

: DARWIN ( -- RTARGET:resolved-target )
   s" aarch64-apple-darwin" RTARGET:RESOLVE ;
: LINUX ( -- RTARGET:resolved-target )
   s" aarch64-unknown-linux-gnu" RTARGET:RESOLVE ;
: X64 ( -- RTARGET:resolved-target )
   s" x86_64-unknown-linux-gnu" RTARGET:RESOLVE ;
: WINDOWS ( -- RTARGET:resolved-target )
   s" aarch64-pc-windows-msvc" RTARGET:RESOLVE ;
: WASM ( -- RTARGET:resolved-target )
   s" wasm32-unknown-unknown" RTARGET:RESOLVE ;

: T01 ( -- )
   s" T01 aliases" T-LABEL
   s" macos-aarch64" RTARGET:RESOLVE DARWIN RTARGET:SAME? TTRUE
   s" linux-aarch64" RTARGET:RESOLVE LINUX RTARGET:SAME? TTRUE
   s" linux-x86-64" RTARGET:RESOLVE X64 RTARGET:SAME? TTRUE ;

: T03 ( -- )
   s" T03 unsupported Windows CORE and supported Wasm CORE" T-LABEL
   WINDOWS RTARGET:CORE MATCH RTARGET:core-result
      supported OF drop false ENDOF
      unsupported OF true ENDOF
   ;MATCH TTRUE
   WASM RTARGET:CORE MATCH RTARGET:core-result
      supported OF drop true ENDOF
      unsupported OF false ENDOF
   ;MATCH TTRUE ;

: T04 ( -- )
   s" T04 iOS is a distinct Darwin ARM64 device target" T-LABEL
   s" ios-aarch64" RTARGET:RESOLVE {: ios :}
   s" aarch64-apple-ios" RTARGET:RESOLVE ios RTARGET:SAME? TTRUE
   ios DARWIN RTARGET:SAME? 0= TTRUE
   ios RTARGET:OS@ RTARGET-OS:IOS RTARGET-OS:EQ TTRUE
   ios RTARGET:IMAGE@ RTARGET-IMAGE:MACHO RTARGET-IMAGE:EQ TTRUE
   ios RTARGET:CORE MATCH RTARGET:core-result
      supported OF CTARGET:ABI@ CTARGET-ABI:AAPCS64-DARWIN CTARGET-ABI:EQ ENDOF
      unsupported OF false ENDOF
   ;MATCH TTRUE ;

\ Exercise the actual image writer twice in one process: it must distinguish
\ the device platform and not leak iOS settings into the next macOS image.
: IMAGE-FIXTURE ( -- )
   A64ICODE:ASM-INIT 0 0 A64ICODE:MOVZ, A64ICODE:RET, ;
: FIELD32 ( n -- n ) IMAGE-BYTES:MBUF swap + LE:U32@ ;
variable VERSIONS
variable UUIDS
variable RPATHS
variable CURSOR
variable DATA-SEG
variable LINK-SEG
variable FIXUPS-CMD
: CHECK-CMDS ( bool -- )
   {: ios:bool :}
   0 VERSIONS ! 0 UUIDS ! 0 RPATHS ! 32 CURSOR !
   0 DATA-SEG ! 0 LINK-SEG ! 0 FIXUPS-CMD !
   16 FIELD32 0 ?do
      CURSOR @ {: off:n :}
      off FIELD32 {: cmd:n :}
      off 4 + FIELD32 {: size:n :}
      cmd $32 = if
         1 VERSIONS +!
         size 24 T=
         off 8 + FIELD32 2 T=
         off 12 + FIELD32 $110000 T=
         off 16 + FIELD32 $1B0100 T=
         off 20 + FIELD32 0 T=
      then
      cmd $1B = if
         1 UUIDS +!
         size 24 T=
         IMAGE-BYTES:MBUF off 14 + + c@ $F0 and $40 T=
         IMAGE-BYTES:MBUF off 16 + + c@ $C0 and $80 T=
      then
      cmd $19 = if
         IMAGE-BYTES:MBUF off 8 + + {: name:^ :}
         name 6 >str s" __DATA" STR:= name 6 + c@ 0= and if off DATA-SEG ! then
         name 10 >str s" __LINKEDIT" STR:= if off LINK-SEG ! then
      then
      cmd $80000034 = if off FIXUPS-CMD ! then
      cmd $8000001C = if 1 RPATHS +! then
      cmd $1D <> TTRUE
      size CURSOR +!
   loop
   CURSOR @ 32 - 20 FIELD32 T=
   VERSIONS @ ios if 1 else 0 then T=
   UUIDS @ ios if 1 else 0 then T=
   RPATHS @ ios if 0 else 2 then T=
   $1000 FIELD32 $D2800000 T=
   $1004 FIELD32 $D65F03C0 T=
   ios if
      DATA-SEG @ {: d:n :}
      d 0 > TTRUE
      d 4 + FIELD32 152 T=
      IMAGE-BYTES:MBUF d 24 + + LE:U64@ $100008000 T=
      d 32 + FIELD32 $8000 T=
      d 40 + FIELD32 $8000 T=
      d 48 + FIELD32 0 T=
      d 56 + FIELD32 3 T=
      d 60 + FIELD32 3 T=
      d 112 + FIELD32 $6008 T=
      d 120 + FIELD32 0 T=
      d 136 + FIELD32 1 T=
      IMAGE-BYTES:MBUF LINK-SEG @ 24 + + LE:U64@ $100010000 T=
      LINK-SEG @ 40 + FIELD32 $8000 T=
      FIXUPS-CMD @ 8 + FIELD32 {: f:n :}
      f 32 + FIELD32 5 T=
      f 44 + FIELD32 $18 T=
      f 48 + FIELD32 0 T=
      f 52 + FIELD32 0 T=
   else
      DATA-SEG @ 0 T=
      IMAGE-BYTES:MBUF LINK-SEG @ 24 + + LE:U64@ $100008000 T=
      FIXUPS-CMD @ 8 + FIELD32 32 + FIELD32 4 T=
   then ;

: T05 ( -- )
   s" T05 native Mach-O device platform" T-LABEL
   IMAGE-FIXTURE
   MACHO:ASM-CODE $100001000 s" " $110000 $1B0100 $6008 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   true CHECK-CMDS
   IMAGE-FIXTURE
   MACHO:ASM-CODE $100001000 s" " MACHO:BUILD-IMAGE IMG-DROP
   false CHECK-CMDS ;

\ The actual arm64 address pair reaches a cell near the end of the writable
\ section without a fixed process address. Both addresses receive dyld's
\ slide. The GOT still binds its ordinary import and DATA adds no file bytes.
\ Use the exact carrier shapes the native emitter leaves for final link.
: DATA-CHAIN ( n n -- )
   {: reg:n top:n :}
   reg 0 top A64ASM:MOVZHW A64ICODE:EMITW
   top 0 ?do reg 0 top i - 1- A64ASM:MOVKHW A64ICODE:EMITW loop ;

: DATA-FIXTURE ( -- )
   A64ICODE:ASM-INIT
   1 2 DATA-CHAIN
   2 1 DATA-CHAIN
   3 2 DATA-CHAIN
   0 42 A64ICODE:MOVZ,
   0 1 0 A64ICODE:STR,
   0 2 0 A64ICODE:LDR,
   A64ICODE:RET,
   $100001000 A64ICODE:ASM-LEN s\" calloc\x00" MACHO:IOS-DATA-VA $5FF8 + {: cell:n :}
   cell $100001000 A64ICODE:CODE true ADDRESS-CARRIER:SET-LINKED-VALUE
   cell $10000100C A64ICODE:CODE 12 + true ADDRESS-CARRIER:SET-LINKED-VALUE
   0 $100001014 A64ICODE:CODE 20 + true ADDRESS-CARRIER:SET-LINKED-VALUE ;

: T06 ( -- )
   s" T06 iOS writable data does not enlarge the file" T-LABEL
   DATA-FIXTURE
   MACHO:ASM-CODE $100001000 s\" calloc\x00" $110000 $1B0100 0 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   IMAGE-BYTES:MLEN@ {: before:n :}
   DATA-FIXTURE
   MACHO:ASM-CODE $100001000 s\" calloc\x00" $110000 $1B0100 $6008 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   IMAGE-BYTES:MLEN@ before T=
   $1000 FIELD32 $90000061 T=
   $1004 FIELD32 $913FE021 T=
   $1008 FIELD32 $D503201F T=
   $100C FIELD32 $90000062 T=
   $1010 FIELD32 $913FE042 T=
   $1014 FIELD32 $D2C00003 T=
   $1018 FIELD32 $F2A00003 T=
   $101C FIELD32 $F2800003 T=
   $1020 FIELD32 $D2800540 T=
   $1024 FIELD32 $F9000020 T=
   $1028 FIELD32 $F9400040 T=
   $102C FIELD32 $D65F03C0 T=
   $4000 FIELD32 0 T=
   $4004 FIELD32 $80000000 T= ;

2 TYPED-BUFFER KEPT n

\ A cut drops an unused address pair and moves the live ones. Their DATA
\ offsets are not code-label numbers, including the first byte's offset 0.
: T07 ( -- )
   s" T07 iOS kernel DATA references survive code removal" T-LABEL
   A64ICODE:ASM-INIT
   4 $100 A64ICODE:DATA-ADDRESS,
   1 $5FF8 A64ICODE:DATA-ADDRESS,
   2 0 A64ICODE:DATA-ADDRESS,
   0 42 A64ICODE:MOVZ,
   0 1 0 A64ICODE:STR,
   0 1 0 A64ICODE:LDR,
   A64ICODE:RET,
   2 0 KEPT !
   A64ICODE:ASM-CP @ 1 KEPT !
   0 KEPT 1 0 A64ICODE:CUT
   $100001000 dup A64ICODE:ASM-LEN s" " MACHO:IOS-DATA-VA
   A64ICODE:DATA-BASE!
   MACHO:ASM-CODE $100001000 s" " $110000 $1B0100 $6008 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   $1000 FIELD32 $90000061 T=
   $1004 FIELD32 $913FE021 T=
   $1008 FIELD32 $F0000022 T=
   $100C FIELD32 $91000042 T=
   $1010 FIELD32 $D2800540 T=
   $1014 FIELD32 $F9000020 T=
   $1018 FIELD32 $F9400020 T=
   $101C FIELD32 $D65F03C0 T= ;

\ The final image must not bind the import from a cut routine; retained loads
\ still name their original functions after the GOT is compacted.
: T08 ( -- )
   s" T08 device imports follow retained code" T-LABEL
   A64ICODE:ASM-INIT
   MACHO:IOS-IMPORTS-RESET
   s" fork" MACHO:IOS-IMPORT-SLOT A64ICODE:UNAVAILABLE,
   16 s" calloc" MACHO:IOS-IMPORT-SLOT A64ICODE:IMPORT-ADDRESS,
   16 s" free" MACHO:IOS-IMPORT-SLOT A64ICODE:IMPORT-ADDRESS,
   16 s" calloc" MACHO:IOS-IMPORT-SLOT A64ICODE:IMPORT-ADDRESS,
   A64ICODE:RET,
   1 0 KEPT !
   A64ICODE:ASM-CP @ 1 KEPT !
   0 KEPT 1 0 A64ICODE:CUT
   MACHO:IOS-IMPORTS$ MACHO:LIVE-IMPORTS {: imports:str :}
   imports s\" calloc\x00free\x00" STR:= TTRUE
   $100001000 dup A64ICODE:ASM-LEN MACHO:IOS-GOT-VA A64ICODE:IMPORT-BASE!
   MACHO:ASM-CODE $100001000 imports $110000 $1B0100 $6008 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   $1000 FIELD32 $F0000010 T=
   $1004 FIELD32 $F9400210 T=
   $1008 FIELD32 $F0000010 T=
   $100C FIELD32 $F9400610 T=
   $1010 FIELD32 $F0000010 T=
   $1014 FIELD32 $F9400210 T=
   $1018 FIELD32 $D65F03C0 T=
   32 CURSOR !
   IMAGE-BYTES:MBUF 16 + LE:U32@ 0 ?do
      CURSOR @ FIELD32 $80000034 = if
         CURSOR @ 8 + FIELD32 16 + FIELD32 2 T=
      then
      CURSOR @ 4 + FIELD32 CURSOR +!
   loop ;

\ Multiple call sites share a libc thunk, including one used before DATA
\ exists. The final image names the C entries and the one errno function.
: BRANCH-DEST ( n -- n )
   dup FIELD32 $03FFFFFF and 4 * + ;

: T09 ( -- )
   s" T09 shared device libc calls" T-LABEL
   A64ICODE:ASM-INIT
   MACHO:IOS-IMPORTS-RESET
   IOS-LIBC:RESET
   s" write" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL,
   s" write" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL,
   s" open" IOS--LIBC-CALL--SHAPE:VARIADIC-INT IOS-LIBC:CALL,
   s" pipe" IOS--LIBC-CALL--SHAPE:PIPE-RESULT IOS-LIBC:CALL,
   A64ICODE:RET,
   IOS-LIBC:FINISH
   MACHO:IOS-IMPORTS$ MACHO:LIVE-IMPORTS {: imports:str :}
   imports s\" write\x00open\x00pipe\x00__error\x00" STR:= TTRUE
   $100001000 dup A64ICODE:ASM-LEN MACHO:IOS-GOT-VA A64ICODE:IMPORT-BASE!
   MACHO:ASM-CODE $100001000 imports $110000 $1B0100 $6008 s" " MACHO:BUILD-IOS-IMAGE IMG-DROP
   $1008 BRANCH-DEST $101C BRANCH-DEST T=
   $1030 BRANCH-DEST $1044 BRANCH-DEST <> TTRUE
   $1008 BRANCH-DEST $1030 BRANCH-DEST <> TTRUE ;

\ Exercise the real CLI, kernel-object emission and stripped linker. Linux
\ can inspect the device executable but cannot execute its Apple imports.
PATH-CAP BUFFER: IOS-SRC
PATH-CAP BUFFER: IOS-OUT
variable DYLIBS

: CHECK-DEVICE ( str -- ) {: bytes:str :}
   bytes STR:DATA LE:U32@ $FEEDFACF T=
   bytes STR:DATA 4 + LE:U32@ $100000C T=
   bytes STR:DATA 12 + LE:U32@ 2 T=
   0 VERSIONS ! 0 DATA-SEG ! 0 FIXUPS-CMD ! 0 DYLIBS ! 32 CURSOR !
   bytes STR:DATA 16 + LE:U32@ 0 ?do
      bytes STR:DATA CURSOR @ + {: cmd:^ :}
      cmd LE:U32@ $32 = if
         cmd 8 + LE:U32@ 2 T=
         cmd 12 + LE:U32@ $120000 T=
         cmd 16 + LE:U32@ $120100 T=
         1 VERSIONS +!
      then
      cmd LE:U32@ $19 = if
         cmd 8 + 6 >str s" __DATA" STR:= cmd 14 + c@ 0= and if
            cmd 48 + LE:U64@ 0 T=
            cmd 32 + LE:U64@ 0 > TTRUE
            1 DATA-SEG +!
         then
      then
      cmd LE:U32@ $C = if
         cmd cmd 8 + LE:U32@ + dup ZLEN >str
         DYLIBS @ case
            0 of s" /usr/lib/libSystem.B.dylib" endof
            1 of s" /usr/lib/libobjc.A.dylib" endof
            2 of s" /System/Library/Frameworks/UIKit.framework/UIKit" endof
            s" unexpected dylib" swap
         endcase T$=
         1 DYLIBS +!
      then
      cmd LE:U32@ $80000034 = if 1 FIXUPS-CMD +! then
      cmd LE:U32@ $1D <> TTRUE
      cmd 4 + LE:U32@ CURSOR +!
   loop
   VERSIONS @ 1 T= DATA-SEG @ 1 T= FIXUPS-CMD @ 1 T= DYLIBS @ 3 T=
   bytes s" _sigaction" STR:CONTAINS? TTRUE
   bytes s" _mmap" STR:CONTAINS? TTRUE
   bytes s" _dlsym" STR:CONTAINS? TTRUE
   bytes s" UIApplicationMain" STR:CONTAINS? TTRUE
   bytes s" objc_msgSend" STR:CONTAINS? TTRUE
   bytes s" HabuSceneDelegate" STR:CONTAINS? TTRUE
   bytes s" Habu on iOS" STR:CONTAINS? TTRUE
   bytes s" Habu handled the tap!" STR:CONTAINS? TTRUE
   bytes s" setFrame:" STR:CONTAINS? TTRUE
   bytes s" tapped:" STR:CONTAINS? TTRUE
   bytes s" _NSConcreteGlobalBlock" STR:CONTAINS? TTRUE
   bytes s" enumerateObjectsUsingBlock:" STR:CONTAINS? TTRUE
   \ Native entries are appended to their accessors. Check independent
   \ ARM64 encodings for the exact leaf forward/copy/dispose sequences.
   bytes s" _Block_object_assign" STR:CONTAINS? TTRUE
   bytes s" _Block_object_dispose" STR:CONTAINS? TTRUE
   bytes s\" \xE2\x03\x01\xAA\x10\x18\x40\xF9\x01\x14\x40\xF9\x00\x10\x40\xF9\x00\x02\x1F\xD6" STR:CONTAINS? TTRUE
   bytes s\" \x30\x1C\x40\xF9\x21\x10\x40\xF9\x00\x80\x00\x91\x62\x00\x80\xD2\x00\x02\x1F\xD6" STR:CONTAINS? TTRUE
   bytes s\" \x10\x20\x40\xF9\x00\x10\x40\xF9\x61\x00\x80\xD2\x00\x02\x1F\xD6" STR:CONTAINS? TTRUE
   bytes s" _fork" STR:CONTAINS? 0= TTRUE ;

: READ-DEVICE ( str n ^u8 NUM:alloc-byte-len -- )
   drop {: path:str size:n buf:^ :}
   buf path buf size FS:READ-ALL >str CHECK-DEVICE ;

: DEVICE-BYTES ( str -- ) {: path:str :}
   path FS:FILE-SIZE {: size:n :}
   path size size MEM:BYTES-ALLOC-LEN ['] READ-DEVICE MEM:WITH-BYTES ;

: DEVICE-BUILD ( CMD:command str str -- CMD:command n )
   {: src:str out:str :}
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/hb-build.f" CMD:ARG+ s" --" CMD:ARG+
   s" --target" CMD:ARG+ s" ios-aarch64" CMD:ARG+
   s" --ios-minos" CMD:ARG+ s" 120000" CMD:ARG+
   s" --ios-sdk" CMD:ARG+ s" 120100" CMD:ARG+
   src CMD:ARG+ s" -o" CMD:ARG+ out CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: DEVICE-CASE ( CMD:command str -- CMD:command ) {: dir:str :}
   dir s" app.f" IOS-SRC FS:JOIN-PATH IOS-SRC swap >str {: src:str :}
   dir s" app" IOS-OUT FS:JOIN-PATH IOS-OUT swap >str {: out:str :}
   s" test/fixtures/ios-hello.f" out DEVICE-BUILD {: rc:n :}
   rc 0 T=
   rc 0= if out DEVICE-BYTES then
   src s" : MAIN ( -- ) fork drop ;" FS:WRITE-ALL
   src out DEVICE-BUILD {: denied:n :}
   denied 70 T=
   CMD:ERR$ s" iOS target does not support fork" STR:CONTAINS? TTRUE
   ;

: T10 ( -- )
   s" T10 UIKit device AOT and unavailable process primitive" T-LABEL
   s" habu-ios-aot" FS:MKTEMP-DIR {: dir:str :}
   [: [: dir DEVICE-CASE ;] CMD:WITH-COMMAND ;] [: dir FS:REMOVE-TREE ;] finally ;

: ARTIFACT ( -- )
   s" target-resolve profile=" type RTARGET:HOST-TARGET RTARGET:PROFILE$ type cr
   s" target-resolve windows-core=unsupported" type cr ;

: RUN ( -- )
   T-RESET T01 T03 T04 T05 T06 T07 T08 T09 T10 ARTIFACT T-REPORT ;
RUN
;package
