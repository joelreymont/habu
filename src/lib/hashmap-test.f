\ hashmap-test.f - coverage for HM:HASH64 / HM:PROBE / HM:PROBE-PAIR / HM:CLEAR,
\ with probing checked against a model of drawn tables as a property.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/hashmap.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/property.f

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

\ CLEAR checked through probes and a count of used slots, never a slot read by
\ index, so the case owes the hash nothing.
: HMT-HIT? ( n -- bool ) {: key:n :} HMT-U key HMT-SLOT cells + @ 0<> ;
: HMT-COUNT ( -- n ) 0  HMT-CAP 0 ?do HMT-U i cells + @ 0<> if 1+ then loop ;
: HMT-CLEARS ( -- )
   HMT-U HMT-CAP HM:CLEAR
   5 HMT-INS  17 HMT-INS  4 HMT-INS
   HMT-U HMT-CAP HM:CLEAR
   s" CLEAR leaves no slot used" T-LABEL
   HMT-COUNT 0 T=
   s" a key inserted before CLEAR misses after it" T-LABEL
   5 HMT-HIT? TFALSE  17 HMT-HIT? TFALSE  4 HMT-HIT? TFALSE
   s" a key inserted after CLEAR is found" T-LABEL
   17 HMT-INS  17 HMT-HIT? TTRUE  HMT-COUNT 1 T=
   T-LABEL-CLEAR ;

\ ---- property ----------------------------------------------------------------
\ Model: distinct keys drawn into a 2^k table each land in an empty slot and
\ probe to it afterwards; an absent key answers an empty slot, or throws
\ E-HM-FULL once every slot is used. A pair's key is its two cells; a single
\ key keeps the second at 0.

2000 constant HMR-CASES
TYPED-VARIABLE HMR-RUN PROP:config
256 constant HMR-MOST                 \ cap at k = 8
create HMR-K HMR-MOST cells allot
create HMR-KB HMR-MOST cells allot
create HMR-U HMR-MOST cells allot
create HMR-MA HMR-MOST cells allot    \ model: each inserted key
create HMR-MB HMR-MOST cells allot
create HMR-MS HMR-MOST cells allot    \ and the slot it landed in
variable HMR-N
variable HMR-CAP
variable HMR-AT

: HMR-PROBE ( n n bool -- n )
   {: a:n b:n pair:bool :}
   pair if HMR-K HMR-KB HMR-U HMR-CAP @ a b HM:PROBE-PAIR exit then
   HMR-K HMR-U HMR-CAP @ a HM:PROBE ;

: HMR-IN? ( n -- bool ) {: s:n :} s 0 >=  s HMR-CAP @ <  and ;

: HMR-HAS? ( n n -- bool )
   {: a:n b:n :}
   HMR-N @ 0 ?do
      HMR-MA i cells + @ a =  HMR-MB i cells + @ b =  and
      if true unloop exit then
   loop false ;

\ Where PROBE starts; it biases the draw only, so it is no oracle.
: HMR-HOME ( n n bool -- n )
   {: a:n b:n pair:bool :}
   a  pair if HM:HASH64 b xor then  HM:HASH64  HMR-CAP @ 1- and ;

\ The first x from start whose key, (x, 0) or (a, x), starts at home.
: HMR-NEAR ( n n n bool -- n )
   {: start:n a:n home:n pair:bool :}
   start begin
      pair if a over else dup 0 then pair HMR-HOME home <>
   while 1+ repeat ;

\ A fresh key, or half the time one sharing an inserted key's home, and for
\ a pair its first cell too, so chains grow long and wrap past the end.
: HMR-DRAW ( bool -- n n )
   {: pair:bool :}
   HMR-N @ 0=  2 PROP:RND% 0=  or if
      PROP:RND  pair if PROP:RND else 0 then exit
   then
   HMR-N @ PROP:RND% cells {: j:n :}
   HMR-MA j + @ {: a:n :}
   a  HMR-MB j + @  pair HMR-HOME {: home:n :}
   PROP:RND a home pair HMR-NEAR {: x:n :}
   pair if a x else x 0 then ;

: HMR-SAY-KEY ( n n bool -- )
   {: a:n b:n pair:bool :}
   s" key " a PROP:NOTE-N  pair if s" and " b PROP:NOTE-N then ;

: HMR-EMPTY ( n -- )
   {: s:n :}
   s HMR-IN? 0= if
      s" PROBE answered a slot outside the table" PROP:FAIL
   then
   HMR-U s cells + @ 0<> if s" PROBE answered a filled slot" PROP:FAIL then ;

\ An absent key answers an empty slot, which it then fills.
: HMR-ADD ( n n bool -- )
   {: a:n b:n pair:bool :}
   a b pair HMR-PROBE {: s:n :}
   s HMR-EMPTY
   a HMR-K s cells + !  b HMR-KB s cells + !  -1 HMR-U s cells + !
   HMR-N @ cells {: m:n :}
   a HMR-MA m + !  b HMR-MB m + !  s HMR-MS m + !
   HMR-N @ 1+ HMR-N ! ;

: HMR-STEP ( bool -- )
   {: pair:bool :}
   pair HMR-DRAW {: a:n b:n :}
   a b HMR-HAS? if exit then
   a b pair HMR-SAY-KEY
   a b pair HMR-ADD ;

: HMR-FILL ( bool -- )
   {: pair:bool :}
   begin HMR-N @ HMR-CAP @ <  32 PROP:MORE?  and while
      pair HMR-STEP
   repeat ;

\ The i-th inserted key probes to the slot it landed in.
: HMR-KEPT ( n bool -- )
   {: i:n pair:bool :}
   HMR-MA i cells + @ {: a:n :}
   HMR-MB i cells + @ {: b:n :}
   a b pair HMR-PROBE  HMR-MS i cells + @ {: got:n want:n :}
   got want = if exit then
   s" lost " PROP:NOTE  a b pair HMR-SAY-KEY
   got want s" PROBE slot" PROP:AGREE ;

: HMR-FREE ( n -- n ) begin dup 0 HMR-HAS? while 1+ repeat ;

\ One more absent key answers an empty slot, or E-HM-FULL in a full table.
: HMR-ABSENT ( bool -- )
   {: pair:bool :}
   PROP:RND HMR-FREE {: x:n :}
   s" absent " x PROP:NOTE-N
   [: x 0 pair HMR-PROBE HMR-AT ! ;] catch {: code:n :}
   HMR-N @ HMR-CAP @ = if
      code E-HM-FULL s" PROBE in a full table threw" PROP:AGREE exit
   then
   code 0<> if code throw then
   HMR-AT @ HMR-EMPTY ;

: HMR-OK? ( bool -- bool )
   {: pair:bool :}
   8 PROP:RND% 1+ {: k:n :}
   s" k " k PROP:NOTE-N
   1 k lshift HMR-CAP !
   HMR-U HMR-CAP @ HM:CLEAR  0 HMR-N !
   pair HMR-FILL
   HMR-N @ 0 ?do i pair HMR-KEPT loop
   pair HMR-ABSENT  true ;

: HMR-PROPERTIES ( -- )
   HMR-CASES HMR-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED HMR-RUN PROP-CONFIG:SEED !
   s" PROBE keeps every key of a drawn table" T-LABEL
   HMR-RUN [: false HMR-OK? ;] PROP:CHECK TTRUE
   s" PROBE-PAIR keeps every pair of a drawn table" T-LABEL
   HMR-RUN [: true HMR-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;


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
   HMT-CLEARS
   \ cap=0 makes the mask an identity that returns an out-of-bounds slot: rejected
   [: HMT-K HMT-U 0 12345 HM:PROBE drop ;] E-HM-CAP TTHROWSQ
   \ cap=3 is not a power of two, so the mask probes only a subset: rejected
   [: HMT-K HMT-U 3 5 HM:PROBE drop ;] E-HM-CAP TTHROWSQ
   [: HMT-U 3 HM:CLEAR ;] E-HM-CAP TTHROWSQ
   HMT-PAIRS
   HMR-PROPERTIES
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
