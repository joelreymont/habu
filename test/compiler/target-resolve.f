\ Target resolution acceptance. Each printed label is repeatable with
\ `bin/hb --load test/compiler/target-resolve.f`.
require src/lib/test/assert.f
require src/compiler/target/model.f
require src/compiler/target.f
require src/os/macos/macho.f
require src/os/image-bytes.f
require src/arch/arm64/icode.f
require src/arch/arm64/mnem.f
require src/lib/le.f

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
variable RPATHS
variable CURSOR
: CHECK-CMDS ( bool -- )
   {: ios:bool :}
   0 VERSIONS ! 0 RPATHS ! 32 CURSOR !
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
      cmd $8000001C = if 1 RPATHS +! then
      cmd $1D <> TTRUE
      size CURSOR +!
   loop
   CURSOR @ 32 - 20 FIELD32 T=
   VERSIONS @ ios if 1 else 0 then T=
   RPATHS @ ios if 0 else 2 then T=
   $1000 FIELD32 $D2800000 T=
   $1004 FIELD32 $D65F03C0 T= ;

: T05 ( -- )
   s" T05 native Mach-O device platform" T-LABEL
   IMAGE-FIXTURE
   MACHO:ASM-CODE $100001000 s" " $110000 $1B0100 MACHO:BUILD-IOS-IMAGE IMG-DROP
   true CHECK-CMDS
   IMAGE-FIXTURE
   MACHO:ASM-CODE $100001000 s" " MACHO:BUILD-IMAGE IMG-DROP
   false CHECK-CMDS ;

: ARTIFACT ( -- )
   s" target-resolve profile=" type RTARGET:HOST-TARGET RTARGET:PROFILE$ type cr
   s" target-resolve windows-core=unsupported" type cr ;

: RUN ( -- )
   T-RESET T01 T03 T04 T05 ARTIFACT T-REPORT ;
RUN
;package
