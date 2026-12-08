\ app-end.f - a stripped program's entry, loaded after the program's source.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/os-limit.f
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if] require src/lib/process-reaper.f [then]
HB-TARGET-WASM? 0= [if] require src/lib/fd.f [then]

package APP-END
private

\ PROCESS:REAPER-ENTRY, zero in a program that never starts a reaper.
TYPED-VARIABLE REAPER [ -- ]
CAST: XT>N ( [ -- ] -- n )
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
' PROCESS:REAPER-ENTRY REAPER !
[then]

\ A Wasm module has no descriptors.
HB-TARGET-WASM? 0= [if] : STANDARD ( -- ) FD:OPEN-STANDARD ; [then]
HB-TARGET-WASM? [if] : STANDARD ( -- ) ; [then]

\ MAIN arrives as an input: this entry serves every program, so it knows
\ nothing of whether MAIN returns.
: RUN ( [ -- ] -- )
   catch {: rc:n :}
   rc 0= if exit then
   REJECTION:RELEASE
   rc 0 >  rc 256 <  and if rc throw then
   rc ERROR:UNCAUGHT
   rc ERROR:STATUS throw ;

: ENTRY ( -- )
   REAPER @ XT>N 0<> if REAPER @ execute then
   ['] STANDARD RUN
   OS-LIMIT:RAISE-OPEN-FILES
   ['] MAIN RUN ;

' ENTRY APP-ENTRY:XT-CELL!
;package
