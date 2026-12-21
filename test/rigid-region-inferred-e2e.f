\ A definition whose effect is inferred from a fresh-region producer mints a new
\ region per call, exactly as a declared producer does: two calls never share an
\ allocation, one call's shared outputs still do. Every case is checked in this
\ one process, as rigid-region-suite.f's are.

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/test/eval.f

package RIGID-REGION-INFERRED-TEST

\ The producers are `defer` declarations with no body; no case runs them.
defer RI-ONE ( -- fresh-region-a )
defer RI-PAIR ( -- fresh-region-a fresh-region-a )
defer RI-DIFF ( -- fresh-region-a fresh-region-b )
: RI-SAME ( x x -- ) 2drop ;
: RI-USE-INF RI-ONE ;
: RI-USE-PAIR RI-PAIR ;
: RI-USE-DIFF RI-DIFF ;
: RI-NEST RI-USE-INF ;

\ The cases read prose, and a run under `tools/check.f --json-errors` starts in
\ JSON.
TYPED-VARIABLE RI-JSON-WAS bool   REJECTION:JSON@ RI-JSON-WAS !   false REJECTION:JSON!

: REJECTED ( str -- )
   REJECTION:CAPTURE  TEST-EVAL:RC 70 T=
   REJECTION:BUFFER$ s" E-RIGID-REGION-MISMATCH" STR:CONTAINS? TTRUE ;

T-RESET
s" two calls of an inferred producer are two regions" T-LABEL
s" : RI-T3 RI-USE-INF RI-USE-INF RI-SAME ;" REJECTED
s" a declared producer's region differs from an inferred one's" T-LABEL
s" : RI-T4 RI-ONE RI-USE-INF RI-SAME ;" REJECTED
s" an inferred producer of an inferred producer mints per call" T-LABEL
s" : RI-T5 RI-NEST RI-NEST RI-SAME ;" REJECTED
s" a nested and a direct inferred producer are two regions" T-LABEL
s" : RI-T6 RI-NEST RI-USE-INF RI-SAME ;" REJECTED
s" an inferred producer keeps two distinct identities distinct" T-LABEL
s" : RI-TD RI-USE-DIFF RI-SAME ;" REJECTED
s" an inferred consumer of a region its body minted is rejected" T-LABEL
s" : RI-F RI-ONE RI-SAME ;" REJECTED
s" a declared producer wrapper mints per call" T-LABEL
s" : RI-USE-DECL ( -- fresh-region-a ) RI-ONE ; : RI-T7 RI-USE-DECL RI-USE-DECL RI-SAME ;" REJECTED
s" one call's shared identities stay shared" T-LABEL
s" : RI-TP RI-USE-PAIR RI-SAME ;" TEST-EVAL:RC 0 T=
T-REPORT
\ Diagnostics leave the capture and take back the format found, so a file loaded
\ after this one in the same process reports as usual.
REJECTION:BUFFER-OFF  RI-JSON-WAS @ REJECTION:JSON!
;package
