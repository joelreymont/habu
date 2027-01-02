\ signal-children.f - programs that end by a signal raised at themselves, and the
\ raise and sigaction words they share with src/lib/signal-test.f.

require src/lib/at-exit.f
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/signal.f

package SIGNAL-TEST
private

\ The record layout, spelled apart from the library's so a wrong library arm
\ fails the suite.
: SA-FLAGS-OFF ( -- n )
   HB-TARGET-LINUX? if $88 else $0C then ;

: SA-RESETHAND ( -- n )
   HB-TARGET-LINUX? if $80000000 else 4 then ;

\ One buffer of the larger record ($98 on glibc/aarch64, $10 on macOS) serves
\ both, exactly as the library's does, so only the offset needs an arm.
$98 constant SA-BUF-BYTES

create SA-ACT SA-BUF-BYTES allot
create SA-OLD SA-BUF-BYTES allot

PROCESS-SYMBOLS

FUNCTION: SIGACTION-CALL sigaction ( n ^u8 ^u8 -- i32 )
;FUNCTION

: ZERO-BYTES ( ^u8 n -- ) {: a:^ u :}
   0 begin dup u < while
      0 over a + c!
      1+
   repeat drop ;

: RAISE ( n -- ) {: sig:n :}
   getpid sig kill 0 <> if E-PROC-OUTPUT throw then ;

\ Hands back the disposition a signal is carrying, by installing the one it is
\ expected to hold over it: the record sigaction returns in oldact is the
\ assertion, and the disposition is where it was when this returns.
: SET-DISPOSITION ( n n n -- ) {: sig:n handler:n flags:n :}
   SA-ACT SA-BUF-BYTES ZERO-BYTES
   SA-OLD SA-BUF-BYTES ZERO-BYTES
   handler SA-ACT cell-view !
   flags SA-ACT SA-FLAGS-OFF + cell-view !
   sig SA-ACT SA-OLD SIGACTION-CALL 0 <> if E-PROC-OUTPUT throw then ;

\ Raises SIGTERM at itself and answers it as a program that caught stops does.
: STOP-SELF ( -- )
   SIGNAL:SIGTERM RAISE
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF s" signal-test: stopped" swap SIGNAL:DIE-OF ENDOF
      timeout OF s" signal-test: no SIGTERM taken" 3 die ENDOF
   ;MATCH ;

public

\ Started with SIGUSR1 ignored, it lives on through the first raise.
: RAISES-CHILD ( -- )
   SIGNAL:SIGUSR1 RAISE
   SIGNAL:SIGUSR2 RAISE ;

\ The throwing action runs before the registry's, which was added first.
: DIE-CHILD ( str -- ) {: path:str :}
   SIGNAL:INIT
   SIGNAL:SIGTERM SIGNAL:CATCH
   path FS:CLEANUP+
   [: E-FS-IO throw ;] AT-EXIT:ADD
   STOP-SELF ;

\ The read end closed under it, RELEASE's drain read fails, and DIE-OF still
\ ends the child by the signal.
: BROKEN-DIE-CHILD ( -- )
   SIGNAL:INIT
   SIGNAL:SIGTERM SIGNAL:CATCH
   SIGNAL:FD FD>N close-rc drop
   s" signal-test: stopped" SIGNAL:SIGTERM SIGNAL:DIE-OF ;

\ RELEASE cleared the stub's bit, so a stub still installed sends the signal
\ on. SA_RESETHAND puts SIG_DFL back as the stub enters, so the child dies of
\ it: a stub that wrote it to the re-armed pipe would leave the child running.
: RESEND-CHILD ( -- )
   SIGNAL:INIT
   SIGNAL:SIGUSR1 SIGNAL:CATCH
   SIGNAL:RELEASE drop
   SIGNAL:INIT
   SIGNAL:SIGUSR1 SIGNAL-ABI:STUB SA-RESETHAND SET-DISPOSITION
   SIGNAL:SIGUSR1 RAISE ;

;package
