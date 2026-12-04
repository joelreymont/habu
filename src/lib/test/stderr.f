\ stderr.f - a test's hold on fd 2, package STDERR. CAPTURE sends fd 2 to the
\ file at a path, created empty or truncated, until ;CAPTURE gives the process
\ its own stderr back. A rejected copy or redirection throws FD's
\ E-PROC-OUTPUT. CAPTURING runs a word under a capture and answers the file's
\ text, removing the file.
\ STORAGE CLASS. PROCESS-WIDE: fd 2 and the descriptor saving it belong to the
\ process, so one capture is open at a time.

require src/lib/error.f
require src/lib/arena.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/os-file.f

package STDERR

private

-9610 constant E-FIRST
-9619 constant E-LAST

public

-9610 constant E-STATE      \ CAPTURE while one is open, ;CAPTURE while none is

private

variable SAVED              \ the process's own stderr while a capture is open, else 0

\ fd 2 writes to fd's file, and fd closes whether or not that is rejected.
: REDIRECT-TO ( fd -- )
   {: from:fd :}
   [: from FD:STDERR! ;] [: from FD>N OS-FILE:CLOSE ;] finally ;

: SAVE ( -- ) FD:STDERR FD:DUPLICATE FD>N SAVED ! ;

: DROP-SAVED ( -- ) SAVED @ OS-FILE:CLOSE  0 SAVED ! ;

public

: CAPTURE ( str -- )
   {: path:str :}
   SAVED @ 0<> if E-STATE throw then
   path s" " FS:WRITE-ALL
   path FS:OPEN-APPEND-FD >FD {: file:fd :}
   [: SAVE ;] catch {: copied:n :}
   copied 0<> if file FD>N OS-FILE:CLOSE copied throw then
   [: file REDIRECT-TO ;] catch {: moved:n :}
   moved 0<> if DROP-SAVED moved throw then ;

: ;CAPTURE ( -- )
   SAVED @ {: saved:n :}
   saved 0= if E-STATE throw then
   0 SAVED !
   saved >FD REDIRECT-TO ;

private

\ Nothing writes the file once its capture has ended, so its size bounds it.
: READ-WHOLE ( str ^ARENA:arena -- str )
   {: path:str a:^ :}
   a path FS:FILE-SIZE ARENA:ALLOC {: at:^ cap:n :}
   at  path at cap FS:READ-ALL >str ;

public

\ Answers the code xt threw, 0 for none, and the text it wrote to fd 2, which
\ the arena holds; the capture ends whether or not xt threw.
: CAPTURING ( [ -- ] str ^ARENA:arena -- n str )
   {: run path:str a:^ :}
   path CAPTURE
   run catch ;CAPTURE
   path a READ-WHOLE
   path FS:REMOVE-FILE ;

;package
