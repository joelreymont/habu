\ hashmap-test.f - coverage for HM:HASH64 / HM:PROBE / HM:PROBE-PAIR / HM:CLEAR.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/hashmap.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/adt/result.f

8 constant HMT-CAP
create HMT-K HMT-CAP cells allot
create HMT-U HMT-CAP cells allot
create HMT-KB HMT-CAP cells allot

: HMT-PAIR ( n n -- n ) {: a:n b:n :}
   HMT-K HMT-KB HMT-U HMT-CAP a b HM:PROBE-PAIR ;

\ Slots written directly, so the case owes the hash nothing: each slot holds one
\ cell of (0, 0), none both.
: HMT-PAIRS ( -- )
   HMT-CAP 0 ?do  65536 HMT-K i cells + !  0 HMT-KB i cells + !  -1 HMT-U i cells + !  loop
   0 HMT-K 1 cells + !  65536 HMT-KB 1 cells + !
   s" a slot holding one cell of the pair never answers it" T-LABEL
   [: 0 0 HMT-PAIR drop ;] E-HM-FULL TTHROWSQ
   s" a filled pair answers its own slot" T-LABEL
   0 65536 HMT-PAIR 1 T= ;

: HMT-SLOT ( n -- n ) {: key:n :} HMT-K HMT-U HMT-CAP key HM:PROBE ;
: HMT-INS ( n -- ) {: key:n :}        \ insert if absent (mark slot used)
   key HMT-SLOT {: s:n :}
   HMT-U s cells + @ 0= if key HMT-K s cells + ! -1 HMT-U s cells + ! then ;

\ full-table fixture: a power-of-two table with every slot occupied by a distinct
\ key, so probing an absent key must exhaust the scan and throw rather than hang.
4 constant HMF-CAP
create HMF-K HMF-CAP cells allot
create HMF-U HMF-CAP cells allot
: HMF-FILL ( -- )                     \ slots written directly, so the fill owes the hash nothing
   HMF-U HMF-CAP HM:CLEAR
   0 HMF-K 0 cells + !  -1 HMF-U 0 cells + !
   1 HMF-K 1 cells + !  -1 HMF-U 1 cells + !
   2 HMF-K 2 cells + !  -1 HMF-U 2 cells + !
   3 HMF-K 3 cells + !  -1 HMF-U 3 cells + ! ;


\ Probe-length regression. A hash whose entropy never reaches the bits PROBE
\ masks leaves the table CORRECT but linear - every probe confirms its candidate
\ against keys[] - so only a probe count, never an equality, catches it. Both
\ shapes hold HMP-N distinct keys in HMP-CAP slots: load 0.5, mean 1.5 probes.
8192 constant HMP-CAP
4096 constant HMP-N
2 constant HMP-BOUND                  \ mean probes allowed per successful lookup
40 constant HMP-HIGH-SHIFT            \ key entropy parked above bit 33

create HMP-K HMP-CAP cells allot
create HMP-U HMP-CAP cells allot
variable HMP-TOTAL
variable HMP-I


: HMP-HOME ( n -- n ) {: key:n :}     \ slot the probe starts at
   key HM:HASH64 HMP-CAP 1- and ;


: HMP-COST+ ( n n -- ) {: slot:n key:n :}
   slot key HMP-HOME - HMP-CAP 1- and 1+  \ ( n ) displacement from home, +1 probe
   HMP-TOTAL @ + HMP-TOTAL ! ;


: HMP-INS ( n -- ) {: key:n :}        \ insert an absent key, counting its probes
   HMP-K HMP-U HMP-CAP key HM:PROBE {: slot:n :}
   slot key HMP-COST+
   key HMP-K slot cells + !
   -1 HMP-U slot cells + ! ;


: HMP-PROBES ( n -- n ) {: shift:n :} \ total probes for HMP-N keys whose entropy sits at `shift`
   HMP-U HMP-CAP HM:CLEAR
   0 HMP-TOTAL !
   0 HMP-I !
   begin HMP-I @ HMP-N < while
      HMP-I @ shift lshift HMP-INS
      HMP-I @ 1+ HMP-I !
   repeat
   HMP-TOTAL @ ;


: HMP-LIMIT ( -- n ) HMP-N HMP-BOUND * ;


\ A bound keeps both sides: a label alone leaves a failure with no measurement.
: HMP-UNDER-BOUND ( n -- ) {: total:n :}
   total HMP-LIMIT >= if
      s" assert: probes " type total FMT:.INT s"  limit " type HMP-LIMIT FMT:.INT cr
   then
   total HMP-LIMIT < TTRUE ;

\ Distinct tables are caller-owned. These Tasks insert simultaneously, then the
\ parent probes every key after joining. A shared probe cursor loses keys even
\ though neither Task touches the other's table.
50000 constant HMC-N
$20000 constant HMC-CAP
$10000 TASK:TASK HMC-A
$10000 TASK:TASK HMC-B
create HMC-AK HMC-CAP cells allot
create HMC-AU HMC-CAP cells allot
create HMC-BK HMC-CAP cells allot
create HMC-BU HMC-CAP cells allot

: HMC-INSERT ( ^n ^n n -- )
   {: keys:^ used:^ key:n :}
   keys used HMC-CAP key HM:PROBE {: slot:n :}
   used slot cells + @ 0= if
      key keys slot cells + !
      -1 used slot cells + !
   then ;

: HMC-FILL-A ( -- )
   HMC-N 0 ?do HMC-AK HMC-AU i 1+ HMC-INSERT loop
   0 TASK:RETURN ;

: HMC-FILL-B ( -- )
   HMC-N 0 ?do HMC-BK HMC-BU i HMC-N + 1+ HMC-INSERT loop
   0 TASK:RETURN ;

: HMC-JOIN ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

: HMC-LOST ( ^n ^n n -- n )
   {: keys:^ used:^ base:n :}
   0 HMC-N 0 ?do
      i base + 1+ {: key:n :}
      keys used HMC-CAP key HM:PROBE {: slot:n :}
      used slot cells + @ 0= keys slot cells + @ key <> or if 1+ then
   loop ;

: HMC-RUN ( -- )
   HMC-AU HMC-CAP HM:CLEAR
   HMC-BU HMC-CAP HM:CLEAR
   ['] HMC-FILL-A HMC-A TASK:ACTIVATE
   ['] HMC-FILL-B HMC-B TASK:ACTIVATE
   HMC-A HMC-JOIN
   HMC-B HMC-JOIN
   s" first Task retains every key in its own table" T-LABEL
   HMC-AK HMC-AU 0 HMC-LOST 0 T=
   s" second Task retains every key in its own table" T-LABEL
   HMC-BK HMC-BU HMC-N HMC-LOST 0 T= ;


: HM-RUN ( -- )
   T-RESET
   \ HM:HASH64 is fmix64: known answers recomputed from murmur3's published
   \ constants, so a changed constant or a non-wrapping multiply shows up here
   5  HM:HASH64 $D66AD737D54C5575 T=
   17 HM:HASH64 $EB269B691FF3FB36 T=
   HMT-U HMT-CAP HM:CLEAR
   5 HMT-INS  17 HMT-INS  4 HMT-INS
   \ 5 -> slot 5 ; 17 -> slot 6 ; 4 shares 5's home slot and probes past both
   5  HMT-SLOT 5 T=
   17 HMT-SLOT 6 T=
   4  HMT-SLOT 7 T=
   5 HMT-SLOT 5 T=
   HMT-U 3 cells + @ 0 T=
   HMT-U 99 HMT-SLOT cells + @ 0 T=
   HMT-U HMT-CAP HM:CLEAR
   HMT-U 5 cells + @ 0 T=
   [: HMF-FILL  HMF-K HMF-U HMF-CAP 99 HM:PROBE drop ;] E-HM-FULL TTHROWSQ
   \ cap=0 makes the mask an identity that returns an out-of-bounds slot: rejected
   [: HMT-K HMT-U 0 12345 HM:PROBE drop ;] E-HM-CAP TTHROWSQ
   \ cap=3 is not a power of two, so the mask probes only a subset: rejected
   [: HMT-K HMT-U 3 5 HM:PROBE drop ;] E-HM-CAP TTHROWSQ
   [: HMT-U 3 HM:CLEAR ;] E-HM-CAP TTHROWSQ
   HMT-PAIRS
   \ key entropy confined to the low 12 bits: the dense frame-index shape
   s" low 12-bit keys stay under the probe bound" T-LABEL
   0 HMP-PROBES HMP-UNDER-BOUND
   \ key entropy only above bit 33, where a fold that never mixes it down into
   \ the masked slot bits degenerates the table into a scan
   s" keys above bit 33 stay under the probe bound" T-LABEL
   HMP-HIGH-SHIFT HMP-PROBES HMP-UNDER-BOUND
   HMC-RUN ;

HM-RUN
T-REPORT
