\ compile-floor.f - the tier-0 per-definition compile floor: its mean and least.
\   bin/hb --load tools/compile-floor.f [-- FLOOR-MS]   with FLOOR-MS: reject
\   a larger trivial-t0 mean, E-FLOOR-EXCEEDED. One line, us per definition:
\   floor: trivial-t0 <us> least-trivial-t0 <us>

\ THREAD-CPU-NS moves in 15.625 ms ticks on Windows.
HB-TARGET-WINDOWS? 0= ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/f64-text.f
require src/lib/argv.f
require src/lib/time-cpu.f
require src/lib/fd.f
require src/core/exit-status.f
require src/lib/adt/result.f

-7701 s" the mean tier-0 compile time of a trivial definition is above the floor given"
   ERROR:FAULT E-FLOOR-EXCEEDED
-7702 s" a measured set's source or prefix does not fit its buffer" ERROR:FAULT E-FLOOR-CAPACITY

package COMPILE-FLOOR
private

100 constant SET-N                 \ definitions per measured set
5 constant ROUNDS                  \ every set is compiled once per round
$2000 constant SRC-CAP             \ source bytes for one set
1000 constant NS-PER-US
1000 constant US-PER-MS
$0A constant LF

create SRC SRC-CAP allot
create SRC-OFF SET-N cells allot
create SRC-LEN SET-N cells allot
variable SRC-FILL

8 constant PREFIX-CAP
create LIVE-PREFIX PREFIX-CAP allot
variable PREFIX-U                  \ length of the prefix in LIVE-PREFIX
variable SET-LIVE?                 \ that set is defined and not yet removed

$7FFFFFFFFFFFFFFF constant NO-LEAST \ above any least: the first sample replaces it
variable SET-NS                    \ the set's CPU ns, summed over every round
variable SET-LEAST                 \ the set's cheapest definition in any round
variable BOUND-US                  \ ratchet floor in us; read only when a floor was given

\ ---- rejection ----------------------------------------------------------------

: EMIT-ERR ( str -- ) {: msg:str :}
   FD:STDERR FD>N msg write msg STR:LEN <> if
      s" compile-floor: stderr write failed" EXIT-STATUS:IOERR die
   then ;

: REJECT ( str n -- ) {: msg:str thrown :}
   msg EMIT-ERR
   thrown throw ;

\ ---- building one set, before the clock starts ------------------------------
\ The built set and its teardown load through `evaluate-closed`: definitions
\ and undefines leave no cell.

: SRC+ ( str n -- ) {: s:str ix :}
   SRC-FILL @ s STR:LEN + SRC-CAP > if E-FLOOR-CAPACITY throw then
   SRC-FILL @ SRC-OFF ix cells + !
   s STR:LEN SRC-LEN ix cells + !
   s STR:DATA SRC SRC-FILL @ + s STR:LEN BYTE-COPY
   SRC-FILL @ s STR:LEN + SRC-FILL ! ;

: BUILD-SET ( str str -- ) {: px:str tx:str :}
   px STR:LEN PREFIX-CAP > if E-FLOOR-CAPACITY throw then
   px STR:DATA LIVE-PREFIX px STR:LEN BYTE-COPY
   px STR:LEN PREFIX-U !
   0 SRC-FILL !
   SET-N 0 ?do
      SB-RESET
      s" : " SB-APPEND  px SB-APPEND  i 1+ FMT:SB-U  tx SB-APPEND
      SB$ i SRC+
   loop ;

: DEF$ ( n -- str ) {: ix :}
   SRC SRC-OFF ix cells + @ +  SRC-LEN ix cells + @ >str ;

\ ---- the measured window ----------------------------------------------------
\ Thread CPU time leaves out the neighbours' slices and a slow core only adds
\ time: a least is the fastest core's cost; ROUNDS outlast a slow stretch.

: COMPILE-ONE ( n -- n )           \ CPU nanoseconds for one definition
   TIME:THREAD-CPU-NS swap
   DEF$ evaluate-closed
   TIME:THREAD-CPU-NS swap - ;

: COMPILE-SET ( -- )
   SET-N 0 ?do
      i COMPILE-ONE
      dup SET-NS +!
      SET-LEAST @ min SET-LEAST !
   loop ;

: MEAN-US ( -- n )  SET-NS @ NS-PER-US / SET-N ROUNDS * / ;

: LEAST-US ( -- n )  SET-LEAST @ NS-PER-US / ;

: RESET-SET ( -- )
   0 SET-NS !
   NO-LEAST SET-LEAST ! ;

\ Every round rebuilds the same names and the engine rejects a redefinition,
\ so TEARDOWN removes a measured set before the next is built.
: UNDEF-ONE ( n -- ) {: ix :}
   SB-RESET
   s" undefine " SB-APPEND
   LIVE-PREFIX PREFIX-U @ >str SB-APPEND  ix FMT:SB-U

   SB$ evaluate-closed ;

: TEARDOWN ( -- )
   SET-LIVE? @ 0= if exit then
   SET-N 0 ?do i 1+ UNDEF-ONE loop
   0 SET-LIVE? ! ;

\ TEARDOWN leads, so at most one set is ever live and LIVE-PREFIX always names
\ it: the removal happens before BUILD-SET overwrites the prefix it needs.
\ COMPILE-SET defines every name in the set or throws, so TEARDOWN's count is
\ exact; a throw leaves SET-LIVE? clear and the partial set in the dictionary,
\ reachable only if compiling `1 +` fails, which kills the run anyway.
: MEASURE ( str str -- ) {: px:str tx:str :}
   TEARDOWN
   px tx BUILD-SET
   COMPILE-SET
   1 SET-LIVE? ! ;

: RUN-TIER0 ( -- )
   s" V" s"  ( n -- n ) 1 + ; " MEASURE ;

: REPORT ( -- )
   SB-RESET
   s" floor: trivial-t0 " SB-APPEND  MEAN-US FMT:SB-U
   s"  least-trivial-t0 " SB-APPEND  LEAST-US FMT:SB-U
   SB$ type cr ;

\ ---- the ratchet ------------------------------------------------------------
\ The mean carries the cores, so ratchet on a quiet machine.

: FLOOR-US ( str -- n )       \ "0.5" -> 500
   F64-TEXT:PARSE MATCH result
     ok OF US-PER-MS s>f f* f>s ENDOF
     err OF drop s" floor must be a decimal number of milliseconds" ARGV:FAIL ENDOF
   ;MATCH ;

: RATCHET ( -- )
   ARGV:POS# 0= if exit then
   MEAN-US BOUND-US @ <= if exit then
   SB-RESET
   s" compile-floor: trivial-t0 " SB-APPEND  MEAN-US FMT:SB-U
   s"  us is above the floor of " SB-APPEND  BOUND-US @ FMT:SB-U
   s"  us" SB-APPEND  LF SB-APPEND-C
   SB$ E-FLOOR-EXCEEDED REJECT ;

\ The floor is read and converted BEFORE anything is measured, so a malformed
\ argument costs a usage line rather than a measurement.
: CONFIG ( -- )
   s" bin/hb --load tools/compile-floor.f -- [floor-ms]" ARGV:USAGE!
   ARGV:PARSE
   0 1 ARGV:EXPECT-POS
   ARGV:POS# 0= if exit then
   0 ARGV:POS$ FLOOR-US BOUND-US ! ;

\ On the rejecting paths a measured set is still standing: MAIN removes it
\ through `finally`, so the caller gets its dictionary back.
: PUT-BACK ( -- )
   TEARDOWN ;

: MEASURE-ALL ( -- )
   RESET-SET
   ROUNDS 0 ?do
      RUN-TIER0
   loop
   REPORT
   RATCHET ;

public

\ CONFIG runs first, so a usage failure has nothing to remove. Everything after
\ it is inside the cleanup's reach.
: MAIN ( -- )
   CONFIG
   [: MEASURE-ALL ;] [: PUT-BACK ;] finally ;

;package

COMPILE-FLOOR:MAIN
