\ pointer-storage-test.f - focused pointer-slot ownership and effect regression.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/habu/verify-source.f
require src/habu/address-cells.f

package POINTER-STORAGE-TEST

PTR-VARIABLE ZERO-SLOT                   \ a declared slot nothing ever writes
create TARGET 0 ,
PTR-VARIABLE SLOT
PERSISTED-PTR-VARIABLE PERSISTED-SLOT
4 PTR-U8-TABLE TABLE-SLOT
PERSISTED-PTR-U8-TABLE-VARIABLE TABLE-HEAD
SCRATCH-VARIABLE SCR-CELL
16 SCRATCH-BUFFER: SCR-BUF

: ZERO-PTR ( -- ^n )
   ZERO-SLOT @ ;

: ADDRESS ( -- ^^n )
   SLOT ;

: RUNTIME ( -- )
   ADDRESS @ ZERO-PTR = TTRUE
   TARGET ADDRESS !
   ADDRESS @ TARGET = TTRUE ;

: SCRATCH-RUNTIME ( -- )
   42 SCR-CELL !  SCR-CELL @ 42 T=
   65 SCR-BUF 15 + c!  SCR-BUF 15 + c@ 65 T= ;

: SAMPLE ( -- ^u8 )
   s" pointer-storage" STR:DATA ;

: TABLE-FIELD ( n -- ^^u8 )
   cells TABLE-SLOT + 0 ptr-field ;

: TABLE-RUNTIME ( -- )
   TABLE-SLOT TABLE-HEAD !
   TABLE-HEAD @ TABLE-SLOT = TTRUE
   SAMPLE 0 TABLE-FIELD !
   0 TABLE-FIELD @ SAMPLE = TTRUE ;

variable FILL-STEP

: ENTRIES ( -- n ) ADDRESS-CELLS:LIVE-SPAN nip ;

\ Allots until a one-byte step no longer fits, then gives back room bytes.
: FILL-DATA ( n -- ) {: room:n :}
   $100000 FILL-STEP !
   begin FILL-STEP @ 0 <> while
      [: FILL-STEP @ allot ;] catch 0<> if FILL-STEP @ 2 / FILL-STEP ! then
   repeat
   room negate allot ;

\ A table larger than the data left declares none of its cells.
: OVERSIZED-TABLE ( -- )
   here NULL-PTR - {: start:n :}  ENTRIES {: before:n :}
   4096 FILL-DATA
   [: s" 1024 PERSISTED-PTR-U8-TABLE OVERSIZED" evaluate-closed ;] catch {: rc:n :}
   start here NULL-PTR - - allot
   rc E-DATA-SPACE T=
   ENTRIES before T= ;

: VERIFY-EFFECT ( -- )
   [: s" PTR-VARIABLE VS-PTR : VS-ADDR ( -- ^^n ) VS-PTR ;" VERIFY:SOURCE-BUF ;]
   catch 0 T=
   [: s" PERSISTED-PTR-VARIABLE VPS-PTR : VPS-ADDR ( -- ^^n ) VPS-PTR ;" VERIFY:SOURCE-BUF ;]
   catch 0 T=
   [: s" SCRATCH-VARIABLE VS-SCR : VS-SCR-A ( -- ^n ) VS-SCR ;" VERIFY:SOURCE-BUF ;]
   catch 0 T=
   [: s" SCRATCH-VARIABLE VS-SCR2 : VS-SCR2-A ( -- ^^u8 ) VS-SCR2 ;" VERIFY:SOURCE-BUF ;]
   catch 0<> TTRUE ;

\ PTR-U8-TABLE and PERSISTED-PTR-U8-TABLE-VARIABLE spell the pointee in the
\ does> clause, so the published effect carries no type variable, `trust-raw`
\ has nothing to seal, and the cell admits exactly the type named, both
\ directions. The raw form is the control: it absorbs a scalar pointee, all
\ DYNAMIC-BUFFER's control head needs; a raw cell rejecting a pointer pointee is
\ test/compiler/raw-cell-pointer-rejections.f's case. The pre-scan compiles
\ nothing: DPT, DPH and DPR bind through the checker overlay only while the
\ neutral scope holding the scan is open, so the probes ask
\ VERIFY:CANDIDATE-IN-SCOPE there.
: REG-DECLARED-CELLS ( -- )
   s\" 4 PTR-U8-TABLE DPT\nPERSISTED-PTR-U8-TABLE-VARIABLE DPH\nPTR-VARIABLE DPR"
   VERIFY:SOURCE-BUF-IN-SCOPE ;

: VERIFY-DECLARED-POINTEE ( -- ) [:
   REG-DECLARED-CELLS
   s" DP-BASE ( -- ^^u8 ) DPT" VERIFY:CANDIDATE-IN-SCOPE -1 T=
   s" DP-READ ( -- ^^u8 ) DPH @" VERIFY:CANDIDATE-IN-SCOPE -1 T=
   s" DP-STORE ( ^u8 -- ) 0 cells DPT + 0 ptr-field !" VERIFY:CANDIDATE-IN-SCOPE -1 T=
   s" DP-RAW-SCALAR ( -- ^u8 ) DPR @" VERIFY:CANDIDATE-IN-SCOPE -1 T=
   s" DP-BASE-WRONG ( -- ^^n ) DPT" VERIFY:CANDIDATE-IN-SCOPE 0 T=
   s" DP-READ-WRONG ( -- ^u8 ) DPH @" VERIFY:CANDIDATE-IN-SCOPE 0 T=
   s" DP-STORE-WRONG ( n -- ) 0 cells DPT + 0 ptr-field !" VERIFY:CANDIDATE-IN-SCOPE 0 T=
   s" DP-HEAD-WRONG ( ^^n -- ) DPH !" VERIFY:CANDIDATE-IN-SCOPE 0 T=
   ;] CHECK:SCOPED ;

: RUN ( -- )
   T-RESET
   RUNTIME
   SCRATCH-RUNTIME
   TABLE-RUNTIME
   OVERSIZED-TABLE
   VERIFY-EFFECT
   VERIFY-DECLARED-POINTEE
   T-REPORT ;

RUN

;package
