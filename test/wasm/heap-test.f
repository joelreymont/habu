\ heap-test.f - src/lib/test/heap-churn.f through HEAP:ALLOCATOR on seeds 1 to
\ 9, each in a module `hb-build --target wasm` builds, validated by wasm-tools
\ and run by bun (test/wasm/harness.f): each must print no block taken or grown
\ with a nonzero byte, none freed or resized with a kept mark changed, E-MEM-MAP
\ for the request over 4 GiB and its highest live bytes, and end with status 0.
\ Wasm memory never shrinks, so a module's size at exit caps the heap's mapped
\ bytes at every step of its run, and a module runs one seed: the mean over the
\ seeds of (memory grown - one region) / highest live must be at most 1.30.
\ test/wasm/device.f runs it. The sources and modules stay in the printed
\ directory.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/test/assert.f
require test/wasm/harness.f

package WASM-HEAP-TEST
private

$100000 constant REGION            \ BLOCK-HEAP's private REGION-BYTES, 1 MiB
\ One seed's ratio moves by about 0.05 with block placement alone, so the bound
\ judges the mean of SEEDS ratios.
9 constant SEEDS
\ In millionths. A nine-seed mean moves about 0.01: 1.30 passes a heap that
\ gives a task's region back (1.25 to 1.27) and fails one that keeps it (1.32).
1300000 constant BOUND

PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: MOD
variable MOD-U
PATH-CAP BUFFER: SRC
variable SRC-U
SEEDS TYPED-BUFFER RATIOS n

: SOURCE$ ( n -- str )
   {: seed:n :}
   SB-RESET
   S\" require src/lib/heap.f\nrequire src/lib/test/heap-churn.f\n: MAIN ( -- ) HEAP:ALLOCATOR " SB-APPEND
   seed FMT:SB-INT
   S\"  HEAP-CHURN:RUN {: u:n c:n r:n h:n :} u . c . r . h . ;\n" SB-APPEND
   SB$ ;

: NAME$ ( n str -- str )
   {: seed:n ext:str :}
   SB-RESET  s" churn-" SB-APPEND  seed FMT:SB-INT  ext SB-APPEND  SB$ ;

: SETUP ( -- )
   s" wasm-heap" FS:MKTEMP-DIR {: s:str :}
   s STR:DATA DIR s STR:LEN BYTE-COPY  s STR:LEN DIR-U !
   s" wasm heap: sources and modules in " type  DIR s STR:LEN >str type cr ;

: PATHS ( n -- )
   {: seed:n :}
   DIR DIR-U @ >str  seed s" .f" NAME$  SRC FS:JOIN-PATH SRC-U !
   DIR DIR-U @ >str  seed s" .wasm" NAME$  MOD FS:JOIN-PATH MOD-U ! ;


\ RUN's answers but the last, one a line, as `.` prints them in the module.
: WANT$ ( -- str )
   SB-RESET  S\" 0\n0\n" SB-APPEND
   E-MEM-MAP FMT:SB-INT  10 SB-APPEND-C  SB$ ;


\ OUT's lines after WANT$'s, the highest live bytes, or 0.
: HIGHEST ( -- n )
   WASM-HARNESS:OUT$ {: s:str :}
   WANT$ {: w:str :}
   s STR:DATA  w STR:LEN s STR:LEN min >str  w T$=
   s STR:DATA w STR:LEN s STR:LEN min +  s STR:LEN w STR:LEN - 0 max >str  STR:RTRIM STR:>NUMBER? MATCH option
      some OF ENDOF
      none OF 0 ENDOF
   ;MATCH ;


\ (memory grown - one region) / highest live, in millionths.
: RATIO ( n -- n )
   {: high:n :}
   WASM-HARNESS:MEMORY-END WASM-HARNESS:MEMORY-START -  REGION -
   1000000 *  high 1 max / ;


: CHURN ( n -- )
   {: seed:n :}
   seed PATHS
   SRC SRC-U @ >str  seed SOURCE$  FS:WRITE-ALL
   SB-RESET  s" seed " SB-APPEND  seed FMT:SB-INT
   s" : 100000 blocks of 100 B to 1 MiB, freed or resized, come zeroed and keep their bytes in a Wasm module" SB-APPEND
   SB$ T-LABEL
   SRC SRC-U @ >str MOD MOD-U @ >str WASM-HARNESS:BUILD 0 T=
   MOD MOD-U @ >str WASM-HARNESS:VALID? TTRUE
   MOD MOD-U @ >str WASM-HARNESS:RUN 0 T=
   HIGHEST {: high:n :}
   high 0 > TTRUE
   high RATIO  seed 1- RATIOS ! ;


: MEAN ( -- n )
   0  SEEDS 0 ?do i RATIOS @ + loop  SEEDS / ;


: SHOW ( n -- )
   {: mean:n :}
   SB-RESET  s" wasm heap: (memory grown - 1 region) / highest live, seeds 1-9:" SB-APPEND
   SEEDS 0 ?do  32 SB-APPEND-C  i RATIOS @ 1000 / 3 FMT:SB-SCALED  loop
   s" , mean " SB-APPEND  mean 1000 / 3 FMT:SB-SCALED  SB$ type cr ;


: BOUNDED ( n -- )
   s" the mean over seeds 1-9 of (memory grown - one region) / highest live is at most 1.30" T-LABEL
   BOUND <= TTRUE ;

public

: RUN ( -- )
   T-RESET
   SETUP
   SEEDS 1+ 1 ?do i CHURN loop
   MEAN {: mean:n :}
   mean SHOW
   mean BOUNDED
   T-REPORT ;

;package

WASM-HEAP-TEST:RUN
