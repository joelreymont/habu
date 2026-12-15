\ memory.f - BROWSER-MEMORY-TEST: the memory src/lib/browser/host-cli.mjs's
\ --memory line reports, for the browser tests that check a module frees its
\ deliveries. FREED runs a module once and four times with the same steps and
\ asserts both runs end with the same memory; MEMORY reads the line from a
\ test's own captured output and fails a case when it finds none. bun must be
\ on PATH.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/assert.f
require src/lib/time.f

package BROWSER-MEMORY-TEST
private

8192 constant CAP
CAP BUFFER: OUT
CAP BUFFER: ERR
PATH-CAP BUFFER: EXE

: ARG+ ( str -- ) PROC-ARGV+ ;

\ The number on the "memory" line host-cli's --memory prints after the
\ output's other lines, or none when the output has no such line or its number
\ does not parse.
: LINE-NUMBER ( str -- option<n> )
   {: out:str :}
   out s\" \nmemory " STR:FIND-SUB MATCH option
      none OF -1 ENDOF
      some OF IDX>N 8 + ENDOF
   ;MATCH {: at:n :}
   at 0< if OPTION:NONE exit then
   out STR:DATA at + out STR:LEN at - >str STR:TRIM STR:>NUMBER? ;

public

\ The number on the "memory" line of host-cli's output, and true. It counts
\ one case: an output with no memory line, or one whose number does not parse,
\ fails the case under the current label, shows the output whole, and answers
\ 0 false.
: MEMORY ( str -- n bool )
   {: out:str :}
   T-NEXT
   out LINE-NUMBER MATCH option
      none OF
         s" host-cli's output has no memory line with a number; the output:"
         T-ASSERT-DETAIL out type cr 0 false
      ENDOF
      some OF true ENDOF
   ;MATCH ;

private

\ The memory after host-cli runs the module at the path with the steps staged
\ count times, and whether its output had one; the run's exit and its memory
\ line are checked under the label, its stderr shown when it failed.
: MEMORY-AFTER ( str str [ -- ] n -- n bool )
   {: label:str mod:str steps count:n :}
   PROC-ARGV-RESET
   s" src/lib/browser/host-cli.mjs" ARG+ mod ARG+
   count 0 ?do steps execute loop
   s" --memory" ARG+
   s" bun" EXE RESOLVE-EXECUTABLE {: eu:n :}
   EXE eu >str OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   rc 0<> if ERR erru LEN>N >str type cr then
   label T-LABEL rc 0 T=
   OUT outu LEN>N >str MEMORY ;

public

: FREED ( str str [ -- ] -- )
   {: label:str mod:str steps :}
   label mod steps 1 MEMORY-AFTER {: one:n one-read:bool :}
   label mod steps 4 MEMORY-AFTER {: four:n four-read:bool :}
   one-read four-read and if label T-LABEL four one T= then ;

;package
