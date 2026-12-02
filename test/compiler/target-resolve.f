\ Target resolution acceptance. Each printed label is repeatable with
\ `bin/hb --load test/compiler/target-resolve.f`.
require src/lib/test/assert.f
require src/compiler/target/model.f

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

: ARTIFACT ( -- )
   s" target-resolve profile=" type RTARGET:HOST-TARGET RTARGET:PROFILE$ type cr
   s" target-resolve windows-core=unsupported" type cr ;

: RUN ( -- )
   T-RESET T01 T03 ARTIFACT T-REPORT ;
RUN
;package
