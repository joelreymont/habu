\ rigid-region-suite.f - checker fixtures for the rigid host-allocation identity
\ domains: a host allocation's REGION, EXTENT and GENERATION are fresh atoms
\ (fresh-region-*, fresh-extent-*, fresh-gen-*) minted per constructor call and
\ shared across that call's outputs, which `^T` and ordinary type variables
\ cannot name. Two accesses to one allocation certify; two allocations, a
\ recreated owner or a stale generation reject with a named reason.

\ Run standalone:  bin/hb < test/rigid-region-suite.f   (exit 0 + "test: ok"; dies on miss)

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/allocator.f
require src/lib/vector.f

\ The whole suite is one package, and that is what lets the fixture words below
\ be DEFINITIONS at all. A test file may not publish new global names (the
\ package diff lint reports every one), and the abstract boundaries this suite
\ invents have to be reachable by BARE name from the candidates it hands the
\ checker - a candidate is certified with this package still open, so bare
\ lookup finds the private tails here before it reaches the global wordlist.
\ Nothing is exported: the report is called below, inside the package.
package RIGID-REGION

\ Host/index constructors and equality consumers. `space-global` is a concrete
\ device atom; the rigid identities sit in the following early slots.
\
\ The constructors are `defer` declarations: each is an abstract boundary this
\ suite invents, with no checked body: a `defer` states the word and its effect
\ with no implementation. None is bound or run: every case
\ certifies a candidate, and a call would be rejected with E-DEFER-UNSET
\ (rc 70).
: RR-UEQ ( matrix<space-global,a,b,f32> matrix<space-global,a,b,f32> -- ) drop drop ;
: RR-UONE ( matrix<space-global,a,f32,f32> matrix<space-global,a,f32,f32> -- ) drop drop ;
: RR-UBOX ( span<space-global,f32,x> span<space-global,f32,x> -- ) drop drop ;
\ one call, two outputs sharing region AND generation
defer RR-SHARE ( -- matrix<space-global,fresh-region-a,fresh-gen-g,f32> matrix<space-global,fresh-region-a,fresh-gen-g,f32> )
\ equal extent (shared), distinct region
defer RR-XRGN ( -- matrix<space-global,fresh-region-a,fresh-extent-x,f32> matrix<space-global,fresh-region-b,fresh-extent-x,f32> )
\ shared region, distinct extent
defer RR-XEXT ( -- matrix<space-global,fresh-region-a,fresh-extent-x,f32> matrix<space-global,fresh-region-a,fresh-extent-y,f32> )
\ shared region, distinct generation
defer RR-XGEN ( -- matrix<space-global,fresh-region-a,fresh-gen-g,f32> matrix<space-global,fresh-region-a,fresh-gen-h,f32> )
\ region-only owner (each call is a fresh allocation)
defer RR-OWN ( -- matrix<space-global,fresh-region-a,f32,f32> )
\ a region and a generation carried in the SAME slot of two boxes
defer RR-BOXR ( -- span<space-global,f32,fresh-region-a> )
defer RR-BOXG ( -- span<space-global,f32,fresh-gen-a> )
\ a mask identity (fresh-mask-*): the shared RIGID-FRESH domain every fresh atom
\ other than region, extent and generation mints from.
defer RR-BOXM ( -- span<space-global,f32,fresh-mask-a> )
\ one call, two outputs sharing ONE mask id (the equal-id ⇒ unify anchor).
defer RR-SHM ( -- span<space-global,f32,fresh-mask-a> span<space-global,f32,fresh-mask-a> )

\ Three co-resident identities on one owner (region, extent, generation); the
\ consumer binds them with non-reserved vars a/b/c, and each producer is one
\ allocation whose two outputs share all three ids.
: RR-UEQ3 ( matrix<space-global,a,b,c> matrix<space-global,a,b,c> -- ) drop drop ;
defer RR-SHARE3 ( -- matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-g> matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-g> )
defer RR-XRGN3 ( -- matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-g> matrix<space-global,fresh-region-b,fresh-extent-x,fresh-gen-g> )
defer RR-XEXT3 ( -- matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-g> matrix<space-global,fresh-region-a,fresh-extent-y,fresh-gen-g> )
defer RR-XGEN3 ( -- matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-g> matrix<space-global,fresh-region-a,fresh-extent-x,fresh-gen-h> )
\ RR-UEQ3's shape with the region slot spelled `r`: the single letters n, f and
\ r are the reserved int, bool and float cons (checker.f CT-INIT, TOK-TYPE),
\ resolved before the type-variable branch, so `r` never binds a fresh-region
\ atom. Identity variables avoid n, f and r.
: RR-U3R ( matrix<space-global,r,b,c> matrix<space-global,r,b,c> -- ) drop drop ;

\ Region-generic words, for a body whose own inputs declare a fresh region. A
\ mut-view is exclusive, so the two-view consumer is a `defer` (a body that drops
\ one is rejected).
: RR-MPASS ( matrix<space-global,a,f32,f32> -- matrix<space-global,a,f32,f32> ) ;
: RR-VPASS ( mut-view<p,q,a,u8> -- mut-view<p,q,a,u8> ) ;
: RR-VTAKE ( [ mut-view<p,q,a,u8> -- ] -- ) drop ;
defer RR-VSAME ( mut-view<p,q,a,u8> mut-view<p,q,a,u8> -- )

\ Words with fresh inputs: a caller hands each the allocation it holds.
defer RR-MFRESH ( matrix<space-global,fresh-region-b,f32,f32> -- matrix<space-global,fresh-region-b,f32,f32> )
defer RR-MF2 ( matrix<space-global,fresh-region-b,f32,f32> matrix<space-global,fresh-region-c,f32,f32> -- )
defer RR-MMIX ( matrix<space-global,a,f32,f32> matrix<space-global,fresh-region-b,f32,f32> -- )
defer RR-SFRESH ( span<space-global,f32,fresh-region-b> -- )
defer RR-GFRESH ( span<space-global,f32,fresh-gen-b> -- )
\ A mut-view's third argument is a region, so a caller's quantifier there may
\ be passed to a fresh input; a matrix's is any type.
defer RR-VFRESH ( mut-view<p,q,fresh-region-b,u8> -- mut-view<p,q,fresh-region-b,u8> )
defer RR-VMF2 ( mut-view<p,q,fresh-region-b,u8> matrix<space-global,fresh-region-c,f32,f32> -- )
\ An inferred word that forwards its two inputs to RR-MF2's fresh inputs.
: RR-FWD2 RR-MF2 ;

\ Region-generic callees of a quotation, and one whose quotation's output region
\ is its own fresh input's.
: RR-QTW ( [ -- matrix<space-global,a,f32,f32> ] -- matrix<space-global,a,f32,f32> matrix<space-global,a,f32,f32> ) dup execute swap execute ;
: RR-QPAIR ( matrix<space-global,a,f32,f32> [ -- matrix<space-global,a,f32,f32> ] -- matrix<space-global,a,f32,f32> matrix<space-global,a,f32,f32> ) execute ;
: RR-QTWX ( [ -- x ] -- x x ) dup execute swap execute ;
: RR-QRUN ( [ -- x ] -- x ) execute ;
: RR-QTAKE ( [ matrix<space-global,a,f32,f32> -- matrix<space-global,a,f32,f32> ] -- ) drop ;
defer RR-QB ( matrix<space-global,fresh-region-b,f32,f32> [ -- matrix<space-global,fresh-region-b,f32,f32> ] -- matrix<space-global,fresh-region-b,f32,f32> matrix<space-global,fresh-region-b,f32,f32> )
\ A word that mints an allocation, hands it to a callback and returns it
\ (ALLOC-DISPOSE's shape), and a region-generic callee that applies a callback.
defer RR-ADISP ( [ matrix<space-global,fresh-region-b,f32,f32> -- ] -- matrix<space-global,fresh-region-b,f32,f32> )
: RR-QAPP ( matrix<space-global,a,f32,f32> [ matrix<space-global,a,f32,f32> -- matrix<space-global,a,f32,f32> matrix<space-global,a,f32,f32> ] -- matrix<space-global,a,f32,f32> matrix<space-global,a,f32,f32> ) execute ;
\ A word and a region-generic callee whose region leaves only through what the
\ callback it is handed returns.
defer RR-GIVEX ( [ matrix<space-global,fresh-region-b,f32,f32> -- x ] -- x )
: RR-APPX ( matrix<space-global,a,f32,f32> [ matrix<space-global,a,f32,f32> -- x ] -- x ) execute ;
\ Words whose region sits two quotations deep: in what a callback is handed,
\ and in what a returned quotation returns.
defer RR-GIVE2 ( [ [ -- matrix<space-global,fresh-region-b,f32,f32> ] -- x ] -- x )
defer RR-GIVEP ( [ [ -- matrix<space-global,fresh-region-a,f32,f32> ] -- x y ] -- x y )
defer RR-MKQF ( -- [ -- matrix<space-global,fresh-region-b,f32,f32> ] )
\ An inferred word that returns a quotation minting a region.
: RR-MKL [: RR-OWN ;] ;

\ Memory that holds a region's name: a record family whose region no field
\ uses, a vector of it in one allocation, and words that bind its region.
STRUCTURE rr-pair<a> DERIVE addr FIELD n n ;STRUCTURE
defer RR-RVEC ( -- ^VEC:vector<rr-pair<fresh-region-q>> )
DEFLINEAR RIGID-REGION:rr-tok
: RR-PID ( ^rr-pair<a> -- ^rr-pair<a> ) ;
defer RR-LUSE ( ^rr-pair<RIGID-REGION:rr-tok> -- )
defer RR-SH ( init<p,n> -- )

\ A region's handle, a word that allocates a record in it from a width naming
\ the region, and records open in a field's type and in a view's scope.
STRUCTURE rr-rgn<q> DERIVE addr FIELD al ^ALLOC:allocator ;STRUCTURE
defer RR-TIE ( ^rr-rgn<q> width-in<q,t> -- ^t )
\ A record pointing into its own region, and a record of each made in a region.
STRUCTURE rr-link<a> DERIVE addr FIELD to ^rr-pair<a> ;STRUCTURE
: RR-PIN ( ALLOC:region<c> -- ^rr-pair<c> ) [type] rr-pair<c> ALLOC:NEW-IN ;
: RR-LIN ( ALLOC:region<c> -- ^rr-link<c> ) [type] rr-link<c> ALLOC:NEW-IN ;
\ A record holding a region's handle.
STRUCTURE rr-hold<a> DERIVE addr FIELD r ALLOC:region<a> ;STRUCTURE
STRUCTURE rr-box<a> DERIVE addr FIELD v a ;STRUCTURE
STRUCTURE rr-sv<p,s> FIELD v read-view<p,s,u8> ;STRUCTURE
\ A record holding another region's record by value, one pointing into another
\ region, and a generic word over a width naming a region.
STRUCTURE rr-two<a,b> DERIVE addr FIELD inner rr-pair<b> ;STRUCTURE
STRUCTURE rr-ref<w,c> DERIVE addr FIELD to ^rr-pair<c> ;STRUCTURE
: RR-GW ( width-in<q,t> -- n ) width-in>n ;

T-RESET

\ Non-quiet candidate check that captures the rendered diagnostic into a buffer
\ (kept off stderr) so a reject's NAMED reason can be asserted.
\ The cases read prose, and a run under `tools/check.f --json-errors` starts in
\ JSON.
variable RR-JSON-WAS   REJECTION:JSON @ RR-JSON-WAS !   false REJECTION:JSON !
: RR-CHECK ( str -- n ) REJECTION:CAPTURE CHECK-CANDIDATE! ;
: RR-DIAG? ( str -- bool ) REJECTION:BUFFER$ swap STR:CONTAINS? ;

\ (1) two accesses within one region+generation certify.
s" C-CERT ( -- ) RR-SHARE RR-UEQ"  RR-CHECK -1 T=
\ (2) equal-sized cross-region unification rejects — named region mismatch.
s" C-XRGN ( -- ) RR-XRGN RR-UEQ"   RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (3) extent mismatch rejects — named extent mismatch.
s" C-XEXT ( -- ) RR-XEXT RR-UEQ"   RR-CHECK 0 T=
s" rigid host: extent mismatch" RR-DIAG? TTRUE
\ (4) generation mismatch rejects — named stale generation.
s" C-XGEN ( -- ) RR-XGEN RR-UEQ"   RR-CHECK 0 T=
s" rigid host: stale mutation generation" RR-DIAG? TTRUE
\ (5) numeric-handle authority: a region id and a generation id that are
\ NUMERICALLY EQUAL (both the first mint of their domain) must NOT unify.
s" C-XDOM ( -- ) RR-BOXR RR-BOXG RR-UBOX"  RR-CHECK 0 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
\ (6) recreated-owner reuse rejects — a fresh allocation gets a fresh region.
s" C-REUSE ( -- ) RR-OWN RR-OWN RR-UONE"   RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (8) THREE co-resident identities bind: two accesses to one owner certify — the
\ >=3-fresh-atom case is SOUND, no unifier limit.
s" C-CERT3 ( -- ) RR-SHARE3 RR-UEQ3"  RR-CHECK -1 T=
\ (9) region mismatch among three identities still rejects, named region.
s" C-XRGN3 ( -- ) RR-XRGN3 RR-UEQ3"    RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (10) extent mismatch among three identities rejects, named extent.
s" C-XEXT3 ( -- ) RR-XEXT3 RR-UEQ3"    RR-CHECK 0 T=
s" rigid host: extent mismatch" RR-DIAG? TTRUE
\ (11) generation mismatch among three identities rejects, named stale generation.
s" C-XGEN3 ( -- ) RR-XGEN3 RR-UEQ3"    RR-CHECK 0 T=
s" rigid host: stale mutation generation" RR-DIAG? TTRUE
\ (12) RR-U3R is C-CERT3's shape with the region variable spelled `r`, the float
\ con, so the same allocation rejects: the naming trap, not a binding limit.
s" C-RSVD3 ( -- ) RR-SHARE3 RR-U3R"    RR-CHECK 0 T=
\ (13) mask domain, equal-id anchor: one call's two outputs share ONE
\ mask id, so the equal-id consumer certifies — the mask domain unifies ON id.
s" C-MSK= ( -- ) RR-SHM RR-UBOX"           RR-CHECK -1 T=
\ (14) two SEPARATE mask allocations get distinct ids and reject: no wrap-reuse,
\ no false unify. A wrapped id colliding with the still-live first would flip
\ THIS reject to a certify — the exact soundness hole the guard closes.
s" C-MSKX ( -- ) RR-BOXM RR-BOXM RR-UBOX"  RR-CHECK 0 T=
\ (16) a body holds a fresh region its inputs declare as one identity: it passes
\ to a region-generic word, directly or as a callback's input, and one name in
\ two inputs is one region.
s" C-FPASS ( mut-view<p,q,fresh-region-b,u8> -- mut-view<p,q,fresh-region-b,u8> ) RR-VPASS"  RR-CHECK -1 T=
s" C-FCB ( [ mut-view<p,q,fresh-region-b,u8> -- ] -- ) RR-VTAKE"  RR-CHECK -1 T=
s" C-FSELF ( mut-view<p,q,fresh-region-b,u8> mut-view<p,q,fresh-region-b,u8> -- ) RR-VSAME"  RR-CHECK -1 T=
\ (17) two declared fresh regions are two allocations.
s" C-F2 ( mut-view<p,q,fresh-region-b,u8> mut-view<p,q,fresh-region-c,u8> -- ) RR-VSAME"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (18) an input's region is not a new one: an output-only fresh region pairs
\ only with a region the body mints (CHECK-FRESH-OUTPUT).
s" C-FNEW ( mut-view<p,q,fresh-region-b,u8> -- mut-view<p,q,fresh-region-c,u8> ) RR-VPASS"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (19) an input's fresh region is not one the body mints.
s" C-FOWN ( matrix<space-global,fresh-region-b,f32,f32> -- ) RR-OWN RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (20) a declared region quantifier cannot be specialized to a fresh region.
s" C-FQNT ( mut-view<p,q,a,u8> mut-view<p,q,fresh-region-b,u8> -- ) RR-VSAME"  RR-CHECK 0 T=
s" must stay parametric" RR-DIAG? TTRUE
\ (21) declared fresh identities keep their domains.
s" C-FDOM ( span<space-global,f32,fresh-region-b> span<space-global,f32,fresh-gen-b> -- ) RR-UBOX"  RR-CHECK 0 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
\ (22) a fresh region the body supplies, in a callback's input, is one the body
\ mints; handed an input's region instead, it is rejected.
s" C-FMINT ( [ matrix<space-global,fresh-region-b,f32,f32> -- ] -- matrix<space-global,fresh-region-b,f32,f32> ) drop RR-OWN"  RR-CHECK -1 T=
s" C-FCBIN ( matrix<space-global,fresh-region-b,f32,f32> [ matrix<space-global,fresh-region-c,f32,f32> -- ] -- ) execute"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" fresh-region-c" RR-DIAG? TTRUE
\ (23) two fresh regions the body supplies are two allocations.
s" C-F2MINT ( -- matrix<space-global,fresh-region-b,f32,f32> matrix<space-global,fresh-region-c,f32,f32> ) RR-OWN dup"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" fresh-region-c" RR-DIAG? TTRUE
\ (24) a body-supplied fresh name of another domain holds no identity a call
\ minted, and a declared quantifier does not become a body-supplied region.
s" C-FGCB ( [ span<space-global,f32,fresh-gen-b> -- ] -- ) RR-BOXG swap execute"  RR-CHECK 0 T=
s" C-FQCB ( matrix<space-global,a,f32,f32> [ matrix<space-global,fresh-region-b,f32,f32> -- ] -- ) execute"  RR-CHECK 0 T=
s" must stay parametric" RR-DIAG? TTRUE
\ (25) a does> clause holds fresh regions as a colon body does: (16)'s pass is
\ admitted and takes a checked caller's allocation, a minted output region
\ reaches a checked caller, and (18)'s new output region is rejected.
s" : RR-DFPASS ( n -- ) create , does> ( matrix<space-global,fresh-region-b,f32,f32> -- matrix<space-global,fresh-region-b,f32,f32> ) drop RR-MPASS ;"  TEST-EVAL:RC  0 T=
s" 0 RR-DFPASS RR-DFP"  TEST-EVAL:RC  0 T=
s" : RR-DFCALL ( -- matrix<space-global,fresh-region-c,f32,f32> ) RR-OWN RR-DFP ;"  TEST-EVAL:RC  0 T=
s" : RR-DFOWN ( n -- ) create , does> ( -- matrix<space-global,fresh-region-b,f32,f32> ) drop RR-OWN ;"  TEST-EVAL:RC  0 T=
s" 0 RR-DFOWN RR-DFO"  TEST-EVAL:RC  0 T=
s" : RR-DFUSE ( -- matrix<space-global,fresh-region-b,f32,f32> ) RR-DFO ;"  TEST-EVAL:RC  0 T=
REJECTION:CAPTURE
s" : RR-DFNEW ( n -- ) create , does> ( mut-view<p,q,fresh-region-b,u8> -- mut-view<p,q,fresh-region-c,u8> ) drop RR-VPASS ;"  TEST-EVAL:RC  70 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ A clause passes a caller's quantifier to a fresh input as a colon body does
\ (30): not a generation's, nor a region slot's without a region kind.
REJECTION:CAPTURE
s" : RR-DFGEN ( n -- ) create , does> ( span<space-global,f32,a> -- ) drop RR-GFRESH ;"  TEST-EVAL:RC  70 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-DFANY ( n -- ) create , does> ( matrix<space-global,a,f32,f32> -- matrix<space-global,a,f32,f32> ) drop RR-MFRESH ;"  TEST-EVAL:RC  70 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
\ (26) a call's fresh input is the allocation its caller passes, and so is the
\ name on its output: the caller's own allocation, its input, its quantifier.
s" C-CALLOWN ( -- ) RR-OWN dup RR-MFRESH RR-UONE"  RR-CHECK -1 T=
s" C-CALLREC ( matrix<space-global,fresh-region-b,f32,f32> -- matrix<space-global,fresh-region-b,f32,f32> ) RECURSE"  RR-CHECK -1 T=
s" C-CALLGEN ( mut-view<p,q,a,u8> -- mut-view<p,q,a,u8> ) RR-VFRESH"  RR-CHECK -1 T=
\ (27) two fresh inputs take two allocations; a quantifier beside a fresh input
\ may take its allocation, since a body admits nothing from the two differing.
s" C-CALL2 ( -- ) RR-OWN RR-OWN RR-MF2"  RR-CHECK -1 T=
s" C-CALLMIX ( -- ) RR-OWN dup RR-MMIX"  RR-CHECK -1 T=
\ (28) one allocation into two fresh inputs is rejected, and so is a caller's
\ quantifier, which may be the other input's allocation.
s" C-CALLSAME ( -- ) RR-OWN dup RR-MF2"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-CALLQ2 ( mut-view<p,q,a,u8> -- ) RR-OWN RR-VMF2"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (29) an inferred input cannot hold an allocation its body made: no caller has it.
s" C-INFOWN RR-OWN RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (30) a fresh input takes an identity of its own domain only, as (21): not a
\ generation, nor a caller's quantifier unless a region kind makes it a region.
s" C-CALLXDOM ( -- ) RR-BOXG RR-SFRESH"  RR-CHECK 0 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
s" C-CALLANY ( matrix<space-global,a,f32,f32> -- matrix<space-global,a,f32,f32> ) RR-MFRESH"  RR-CHECK 0 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
s" C-CALLQGEN ( span<space-global,f32,a> -- ) RR-GFRESH"  RR-CHECK 0 T=
s" rigid host: identity domain confusion" RR-DIAG? TTRUE
\ (31) an argument whose type is an undeclared variable takes a new identity, so
\ an inferred forwarder has fresh inputs: two allocations, never one.
s" C-INFFWD ( -- ) RR-OWN RR-OWN RR-FWD2"  RR-CHECK -1 T=
s" C-INFFWD1 ( -- ) RR-OWN dup RR-FWD2"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-INFDUP dup RR-MF2"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
\ (32) a quotation's fresh region, new at each execution, at a direct call, a tick,
\ recursion and an inferred effect (forth.md "Rigid host-allocation identity domains").
s" C-QONCE ( -- ) [: RR-OWN ;] execute RR-MFRESH drop"  RR-CHECK -1 T=
s" C-QSHARE ( -- ) [: RR-OWN dup ;] execute RR-UONE"  RR-CHECK -1 T=
s" C-QDUP2 ( -- ) [: RR-OWN ;] dup execute swap execute RR-MF2"  RR-CHECK -1 T=
s" C-QHELP ( -- ) [: [: dup ;] RR-OWN over execute drop ;] execute swap execute 2drop"  RR-CHECK -1 T=
s" C-QTAKE ( -- ) [: RR-MFRESH ;] RR-QTAKE"  RR-CHECK -1 T=
s" C-QDIR ( -- ) [: RR-OWN ;] dup execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QTICK ( -- ) ['] RR-OWN dup execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QLOCAL ( -- ) [: RR-OWN ;] {: q :} q execute q execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QRS ( -- ) [: RR-OWN ;] >r r@ execute r> execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QNEST ( -- ) [: [: RR-OWN ;] ;] execute dup execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QPAIR ( -- ) [: RR-OWN ;] dup execute swap RR-QPAIR RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QB1 ( -- ) [: RR-OWN ;] dup execute swap RR-QB RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QTW ( -- ) [: RR-OWN ;] RR-QTW RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QTWX ( -- ) [: RR-OWN ;] RR-QTWX RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QRUN2 ( -- ) [: RR-OWN ;] dup RR-QRUN swap RR-QRUN RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBTICK ( -- ) ['] RR-ADISP dup [: drop ;] swap execute swap [: drop ;] swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBLIT ( -- ) [: RR-OWN swap RR-QAPP drop ;] dup [: dup ;] swap execute swap [: dup ;] swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBINTICK ( -- ) ['] RR-GIVEX dup [: ;] swap execute swap [: ;] swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBINLIT ( -- ) [: RR-OWN swap RR-APPX ;] dup [: ;] swap execute swap [: ;] swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBGEN ( -- ) ['] RR-QTWX RR-GIVEP RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QCBREC ( [ [ -- matrix<space-global,fresh-region-a,f32,f32> ] -- x y ] -- x y ) ['] RR-QTWX RECURSE RR-UONE RECURSE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QDEEPTICK ( -- ) ['] RR-GIVE2 dup ['] RR-QRUN swap execute swap ['] RR-QRUN swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QRETTICK ( -- ) ['] RR-MKQF dup execute swap execute execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QRETTWICE ( -- ) RR-MKQF dup execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QINFTWICE ( -- ) RR-MKL dup execute swap execute RR-UONE"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
s" C-QFRESHOUT ( -- [ -- matrix<space-global,fresh-region-b,f32,f32> ] ) [: RR-OWN ;]"  RR-CHECK -1 T=
\ (33) memory may hold a region's name: a vector of one allocation's records, a
\ generic word over one whose region is open, a private cast naming new regions.
s" C-RGAT ( -- ) RR-RVEC 0 VEC:AT drop"  RR-CHECK -1 T=
s" C-RGPUSH ( -- ) RR-RVEC VEC:PUSH drop"  RR-CHECK -1 T=
s" C-RGFIRST ( ^VEC:vector<rr-pair<a>> -- ^rr-pair<a> ) 0 VEC:AT"  RR-CHECK -1 T=
s" CAST: RR>RGN ( ^u8 -- ^rr-pair<fresh-region-q> )"  TEST-EVAL:RC  0 T=
\ (34) memory still holds no other atom, no width, no scope and no linear
\ value bound to the region left open, and `@` reads no record with a linear
\ argument.
REJECTION:CAPTURE
s" CAST: RR>EXT ( ^u8 -- ^rr-pair<fresh-extent-q> )"  TEST-EVAL:RC  70 T=
s" the output hands out an atom" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" CAST: RR>WID ( ^u8 -- ^rr-pair<width<n>> )"  TEST-EVAL:RC  70 T=
s" the output is a width" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" TYPED-VARIABLE RR-TVP ^rr-pair<q>"  TEST-EVAL:RC  70 T=
s" which no storage holds" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" CAST: RR>BOX ( t -- ^rr-pair<t> )"  TEST-EVAL:RC  70 T=
s" the input may hold a linear value" RR-DIAG? TTRUE
s" C-RGSCOPE [: RR-SH ;] swap 0 VEC:AT !"  RR-CHECK 0 T=
s" scoped storage" RR-DIAG? TTRUE
s" C-RGLIN 0 VEC:AT RR-PID RR-LUSE"  RR-CHECK 0 T=
s" stored type would hold a linear value" RR-DIAG? TTRUE
s" C-RGFETCH ( ^rr-pair<RIGID-REGION:rr-tok> -- rr-pair<RIGID-REGION:rr-tok> ) @"  RR-CHECK 0 T=
s" may be linear or exclusive, and memory holds neither" RR-DIAG? TTRUE
\ (35) `[type]` of a record open in its region answers a width naming it,
\ which allocates the record, or a pointer to it, in that region only.
s" : RR-MKP ( ^rr-rgn<c> -- ^rr-pair<c> ) [type] rr-pair<c> RR-TIE ;"  TEST-EVAL:RC  0 T=
s" C-TIEPTR ( ^rr-rgn<c> -- ^^rr-pair<c> ) [type] ^rr-pair<c> RR-TIE"  RR-CHECK -1 T=
s" C-TIEW ( ^rr-rgn<w> -- ^rr-pair<c> ) [type] rr-pair<c> RR-TIE"  RR-CHECK 0 T=
s" must stay a distinct variable" RR-DIAG? TTRUE
s" C-TIENEW ( ^ALLOC:allocator -- ^rr-pair<c> ) [type] rr-pair<c> ALLOC:NEW"  RR-CHECK 0 T=
s" the stack holds ^alloc:allocator width-in<c," RR-DIAG? TTRUE
s" the width names region `c`: give it to a word that takes that region with it" RR-DIAG? TTRUE
s" C-TIELIN ( ^rr-rgn<RIGID-REGION:rr-tok> -- ^rr-pair<RIGID-REGION:rr-tok> ) RR-MKP"  RR-CHECK 0 T=
s" stored type would hold a linear value" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" TYPED-VARIABLE RR-TVW width-in<q,rr-pair<q>>"  TEST-EVAL:RC  70 T=
s" which no storage holds" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" STRUCTURE rr-wf<q> DERIVE addr FIELD w width-in<q,rr-pair<q>> ;STRUCTURE"  TEST-EVAL:RC  70 T=
s" a width is not stored" RR-DIAG? TTRUE
\ (36) a closed record keeps `width<t>`; a record whose width is open, or open
\ in a scope, stays rejected.
s" C-TIENEWN ( ^ALLOC:allocator -- ^rr-pair<n> ) [type] rr-pair<n> ALLOC:NEW"  RR-CHECK -1 T=
s" C-TBOX ( -- ) [type] rr-box<a> drop"  RR-CHECK 0 T=
s" [type] names a type whose width is open" RR-DIAG? TTRUE
s" C-TSV ( -- ) [type] rr-sv<p,s> drop"  RR-CHECK 0 T=
s" [type] names a type open in a scope" RR-DIAG? TTRUE
\ (37) a record made in one ALLOC:>REGION region stores its pointers, never
\ another's. A region holds its allocator's pointer: no public cast makes one.
s" C-INSAME ( ^ALLOC:allocator -- ) ALLOC:>REGION dup RR-PIN swap RR-LIN RR-LINK-TO !"  RR-CHECK -1 T=
s" C-INOTHER ( ^ALLOC:allocator -- ) dup ALLOC:>REGION RR-PIN swap ALLOC:>REGION RR-LIN RR-LINK-TO !"  RR-CHECK 0 T=
s" rigid host: region mismatch" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" public CAST: RR>PUB ( ^ALLOC:allocator -- ALLOC:region<q> )"  TEST-EVAL:RC  70 T=
private
s" mints a pointer or a quotation outside a private section" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" public CAST: RR>PUBN ( n -- ALLOC:region<fresh-region-q> )"  TEST-EVAL:RC  70 T=
private
s" mints a pointer or a quotation outside a private section" RR-DIAG? TTRUE
\ A zeroed region handle is made alone, in a vector or as a field, and read back
\ once `[type]` or a pointer to its record restricts its region. A defer and the
\ word `is` installs in it restrict a record's variable alike.
s" C-FORGE ( ALLOC:region<c> -- ^ALLOC:region<c> ) [type] ALLOC:region<c> ALLOC:NEW-IN"  RR-CHECK -1 T=
s" C-INVEC ( ALLOC:region<c> -- ^ALLOC:region<c> ) 1 [type] ALLOC:region<c> VEC:NEW-IN 0 VEC:AT"  RR-CHECK -1 T=
s" C-HELD ( ALLOC:region<c> -- ^ALLOC:allocator ) [type] rr-hold<c> ALLOC:NEW-IN RR-HOLD-R @ ALLOC:>ALLOCATOR"  RR-CHECK -1 T=
s" C-HELDV ( ^rr-hold<a> -- ALLOC:region<a> ) RR-HOLD-R @"  RR-CHECK -1 T=
s" defer RR-DH ( ^rr-hold<a> -- ALLOC:region<a> ) : RR-WH ( ^rr-hold<a> -- ALLOC:region<a> ) RR-HOLD-R @ ; : RR-SETH ( -- ) ['] RR-WH is RR-DH ;"  TEST-EVAL:RC  0 T=
\ (38) a record holds another region's record only through a pointer; a generic
\ word takes a closed width-in; a pointer's record restricts its variable, so
\ it passes `byte-view` and a caller binding it to a linear type is rejected.
s" C-CROSS ( ALLOC:region<c> ALLOC:region<d> -- ^rr-pair<d> ) drop [type] rr-two<c,d> ALLOC:NEW-IN RR-TWO-INNER"  RR-CHECK 0 T=
s" field `inner` holds `rr-pair<d>`" RR-DIAG? TTRUE
s" C-REF ( ALLOC:region<w> -- ^rr-ref<w,c> ) [type] rr-ref<w,c> ALLOC:NEW-IN"  RR-CHECK -1 T=
s" C-GW ( ALLOC:region<c> -- ALLOC:region<c> n ) [type] rr-pair<c> RR-GW"  RR-CHECK -1 T=
s" C-GWO ( width-in<c,rr-box<a>> -- n ) RR-GW"  RR-CHECK 0 T=
s" takes width-in<q,t>; the stack holds width-in<c,rr-box<a>>" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-H ( ^rr-pair<x> -- ^rr-pair<x> ^u8 ) dup byte-view ; : RR-K ( ^rr-pair<RIGID-REGION:rr-tok> -- ^rr-pair<RIGID-REGION:rr-tok> ^u8 ) RR-H ;"  TEST-EVAL:RC  70 T=
s" linear type for a stored variable" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-XH ( ^rr-pair<x> -- ^rr-pair<x> ) ; : RR-XK ( ^rr-pair<fresh-extent-q> -- ^rr-pair<fresh-extent-q> ) RR-XH ;"  TEST-EVAL:RC  70 T=
s" atom or width for a stored variable" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-QH ( [ ^rr-pair<x> -- ] -- [ ^rr-pair<x> -- ] ) ; : RR-QK ( [ ^rr-pair<RIGID-REGION:rr-tok> -- ] -- [ ^rr-pair<RIGID-REGION:rr-tok> -- ] ) RR-QH ;"  TEST-EVAL:RC  70 T=
s" linear type for a stored variable" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-FH ( rr-box<^rr-pair<x>> -- rr-box<^rr-pair<x>> ) ; : RR-FK ( rr-box<^rr-pair<RIGID-REGION:rr-tok>> -- rr-box<^rr-pair<RIGID-REGION:rr-tok>> ) RR-FH ;"  TEST-EVAL:RC  70 T=
s" linear type for a stored variable" RR-DIAG? TTRUE
REJECTION:CAPTURE
s" : RR-NH ( ^^rr-pair<x> -- ^^rr-pair<x> ) ; : RR-NK ( ^^rr-pair<RIGID-REGION:rr-tok> -- ^^rr-pair<RIGID-REGION:rr-tok> ) RR-NH ;"  TEST-EVAL:RC  70 T=
s" linear type for a stored variable" RR-DIAG? TTRUE
\ (39) a declared output a callee's region specializes is offered the fresh name.
s" C-RGOUT ( ^ALLOC:allocator -- ALLOC:region<c> ) ALLOC:>REGION"  RR-CHECK 0 T=
s" declare `fresh-region-c` in its place: each call makes a new region" RR-DIAG? TTRUE

T-REPORT
\ Diagnostics leave the capture and take back the format found, so a file loaded
\ after this one in the same process reports as usual.
REJECTION:BUFFER-OFF  RR-JSON-WAS @ REJECTION:JSON !
;package
