\ app-end.f - a stripped program's entry, loaded after the program's source.
require src/core/exit-status.f
require src/lib/error.f
require src/lib/os-limit.f
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if] require src/lib/process-reaper.f [then]

package APP-END
private

\ PROCESS:REAPER-ENTRY, zero in a program that never starts a reaper.
TYPED-VARIABLE REAPER [ -- ]
CAST: XT>N ( [ -- ] -- n )
HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
' PROCESS:REAPER-ENTRY REAPER !
[then]

: ENTRY ( -- )
   REAPER @ XT>N 0<> if REAPER @ execute then
   OS-LIMIT:RAISE-OPEN-FILES
   ['] MAIN catch {: rc:n :}
   rc 0= if exit then
   REJECTION:RELEASE
   rc 0 >  rc 256 <  and if rc throw then
   rc ERROR:UNCAUGHT
   rc ERROR:STATUS throw ;

' ENTRY APP-ENTRY:XT-CELL!
;package
