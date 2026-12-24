\ Target resolution acceptance. Each printed label is repeatable with
\ `bin/hb --load test/compiler/target-resolve.f`.
require src/lib/test/assert.f
require src/compiler/target/model.f
require src/compiler/target.f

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

: ARTIFACT ( -- )
   s" target-resolve profile=" type RTARGET:HOST-TARGET RTARGET:PROFILE$ type cr
   s" target-resolve windows-core=unsupported" type cr ;

: RUN ( -- )
   T-RESET T01 T03 T04 ARTIFACT T-REPORT ;
RUN
;package
