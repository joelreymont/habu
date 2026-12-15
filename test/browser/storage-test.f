\ storage-test.f - test/browser/storage.f's module under bun: its dynamic buffer
\ and the deliveries src/lib/browser/host-cli.mjs reserves through the module
\ share one allocator (src/lib/browser/event.f). The module is built by
\ tools/hb-build.f and validated by wasm-tools; test/wasm/device.f runs it.

\ The fetch is answered with a file of several pages, so the fetched bytes take
\ pages between the buffer's first two and the ones it grows into. A second run
\ types 1000 keystrokes, each freed in its run, and ends with the same memory as
\ the first; a check the module failed shows as its throw code.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/assert.f
require src/arch/wasm/profile.f
require test/wasm/harness.f
require test/browser/memory.f
require src/lib/time.f

package BROWSER-STORAGE-TEST
private

4096 constant CAP
CAP BUFFER: OUT
CAP BUFFER: ERR
variable OUT-U
PATH-CAP BUFFER: EXE
PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: MOD
variable MOD-U
PATH-CAP BUFFER: FILE
variable FILE-U
DYNAMIC-BUFFER PAYLOAD u8

: ARG+ ( str -- ) PROC-ARGV+ ;

: SETUP ( -- )
   s" browser-storage" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY d STR:LEN DIR-U !
   d s" storage.wasm" MOD FS:JOIN-PATH MOD-U !
   d s" payload.bin" FILE FS:JOIN-PATH FILE-U !
   s" browser storage: module, payload and output in " type d type cr ;

: SPAWN ( str -- n )
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   outu LEN>N OUT-U !
   rc 0<> if ERR erru LEN>N >str type cr then
   rc ;

: BUILD ( -- n )
   s" test/browser/storage.f" MOD MOD-U @ >str WASM-HARNESS:BUILD ;

: SUM ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do 31 * s STR:DATA i + c@ + $FFFFFFFF and loop ;

: PAYLOAD! ( -- n )
   WPROF:PAGE-BYTES 8 * 13 + {: u:n :}
   u PAYLOAD-RESERVE
   u 0 ?do i i 509 / + >U8 i PAYLOAD c! loop
   FILE FILE-U @ >str 0 PAYLOAD u >str FS:WRITE-ALL
   0 PAYLOAD u >str SUM ;

: WANT ( n -- str )
   {: sum:n :}
   SB-RESET
   S\" hello\ntext loading\nfetch fixture\ntext " SB-APPEND
   sum FMT:SB-U 10 SB-APPEND-C
   S\" text 3,4\n" SB-APPEND
   SB$ ;

: HOST ( bool -- n )
   {: repeated:bool :}
   PROC-ARGV-RESET
   s" src/lib/browser/host-cli.mjs" ARG+ MOD MOD-U @ >str ARG+
   s" --answer" ARG+ s" 200" ARG+ FILE FILE-U @ >str ARG+
   s" --pointer" ARG+ s" 3" ARG+ s" 4" ARG+ s" 1" ARG+ s" 0" ARG+
   repeated if
      s" --repeat-typed" ARG+ s" a" ARG+ s" 500" ARG+
      s" --repeat-typed" ARG+ s" b" ARG+ s" 500" ARG+
   then
   s" --memory" ARG+
   s" bun" EXE RESOLVE-EXECUTABLE {: u:n :}
   EXE u >str SPAWN ;

\ Asserts host-cli's memory line starts right after the output's first n
\ bytes, so nothing follows the text the caller compared exactly.
: MEMORY-NEXT ( n -- )
   {: at:n :}
   OUT-U @ at - 0 max {: u:n :}
   s" the memory line follows the expected output at once" T-LABEL
   OUT at + u >str s" memory " STR:STARTS-WITH? TTRUE ;

public

: RUN ( -- )
   T-RESET
   SETUP
   s" storage browser module builds" T-LABEL
   BUILD {: rc:n :}
   rc 0 T=
   rc 0<> if T-REPORT exit then
   s" it validates" T-LABEL
   MOD MOD-U @ >str WASM-HARNESS:VALID? TTRUE
   PAYLOAD! {: sum:n :}
   sum WANT {: want:str :}
   s" the buffer grows beside the fetched bytes, keeps them, and its freed pages return cleared" T-LABEL
   false HOST {: status:n :}
   status 0 T=
   OUT want STR:LEN >str want T$=
   want STR:LEN MEMORY-NEXT
   OUT OUT-U @ >str BROWSER-MEMORY-TEST:MEMORY {: base:n base-read:bool :}
   DIR DIR-U @ >str s" payload.bin" FILE FS:JOIN-PATH FILE-U !
   s" each freed keystroke's pages serve the next, and the fetched bytes keep their checksum" T-LABEL
   true HOST 0 T=
   sum WANT drop
   s\" text typed 1000\n" SB-APPEND
   SB$ {: all:str :}
   DIR DIR-U @ >str s" actual.txt" FILE FS:JOIN-PATH FILE-U !
   FILE FILE-U @ >str OUT OUT-U @ >str FS:WRITE-ALL
   DIR DIR-U @ >str s" expected.txt" FILE FS:JOIN-PATH FILE-U !
   FILE FILE-U @ >str all FS:WRITE-ALL
   OUT all STR:LEN >str all T$=
   all STR:LEN MEMORY-NEXT
   s" 1000 keystrokes leave memory as the first run left it" T-LABEL
   OUT OUT-U @ >str BROWSER-MEMORY-TEST:MEMORY base-read and if base T= else drop then
   T-REPORT ;

;package

BROWSER-STORAGE-TEST:RUN
