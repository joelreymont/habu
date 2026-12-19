\ E2E of COM objects Habu implements: one of IUnknown and two methods,
\ answering two IIDs, called through package COM's own call path. A
\ windows-x86-64 program: build it and run its MAIN by hand; it needs COM, so
\ it runs in no suite. Fails on: a method call not reaching its callback; an
\ object reading another's data cell; QueryInterface answering another object,
\ an IID it was not given, a non-null interface with E_NOINTERFACE or no
\ E_POINTER for a null out; a count off COM's rules after QUERY, OWN or an
\ arena's release; an object freed while a reference is held; RELEASE-IF
\ releasing an interface, VARIANT or array its gate refuses, keeping one it
\ allows, asking out of newest-first order, for an empty VARIANT, for an
\ arena the gate ends itself, or not again after a gate's throw, or its gate
\ outliving it, a throw included.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-object.f
require src/lib/com-variant.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/task.f
require src/lib/test/assert.f

package COM-OBJECT-TEST
private

$80004002 constant E-NOINTERFACE
$80004003 constant E-POINTER
$8000FFFF constant E-UNEXPECTED
\ Vtable byte offsets.
0 constant QUERY-SLOT
8 constant ADDREF-SLOT
16 constant RELEASE-SLOT
24 constant ADD-SLOT
32 constant DATA-SLOT

GUID: IUNKNOWN {00000000-0000-0000-c000-000000000046}
GUID: IID-A {6b1e2f30-8d4c-4a7b-9e21-3c5d7f9a0b12}
GUID: IID-B {7c2f3041-9e5d-4b8c-af32-4d6e8fab1c23}
GUID: IID-C {8d304152-af6e-4c9d-b043-5e7f9abc2d34}

create VTBL 5 cells allot
create IIDS 32 allot

CAST: UNKNOWN>N ( COM:unknown -- n )

: ADD-IMPL ( n n n ^u8 -- n )
   {: this:n x:n y:n out:^ :}
   x y + out CELL-VIEW !
   0 ;

: DATA-IMPL ( n ^u8 -- n )
   {: this:n out:^ :}
   this COM:OBJECT-DATA @ out CELL-VIEW !
   0 ;

CALLBACK: ON-ADD ( n n n ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-DATA ( n ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK

' ADD-IMPL ON-ADD-BODY !
' DATA-IMPL ON-DATA-BODY !

: SETUP ( -- )
   VTBL BYTE-VIEW COM:UNKNOWN-ENTRIES
   ON-ADD TASK:CALLER-CONTEXT FFI-CB:ENTRY VTBL 3 cells + !
   ON-DATA TASK:CALLER-CONTEXT FFI-CB:ENTRY VTBL 4 cells + !
   IID-A IIDS BYTE-VIEW 16 BYTE-COPY
   IID-B IIDS BYTE-VIEW 16 + 16 BYTE-COPY ;

: MAKE ( ^ARENA:arena -- COM:unknown )
   VTBL BYTE-VIEW IIDS BYTE-VIEW 2 COM:OBJECT ;

: CELLS-IN ( ^ARENA:arena n -- ^n ) cells ARENA:ALLOC drop CELL-VIEW ;

: ADD ( ^ARENA:arena COM:unknown n n -- n )
   {: a:^ u:COM:unknown x:n y:n :}
   a 1 CELLS-IN {: out:^ :}
   a u ADD-SLOT 3 COM:METHOD x COM:PASS y COM:PASS out FFI:>CELL COM:PASS
   COM:DONE
   out @ ;

: DATA ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a 1 CELLS-IN {: out:^ :}
   a u DATA-SLOT 1 COM:METHOD out FFI:>CELL COM:PASS COM:DONE
   out @ ;

\ The object's reference count: AddRef's answer less the one it added.
: REFS ( ^ARENA:arena COM:unknown -- n )
   {: a:^ u:COM:unknown :}
   a u ADDREF-SLOT 0 COM:METHOD COM:DONE-N drop
   a u RELEASE-SLOT 0 COM:METHOD COM:DONE-N ;

\ QueryInterface's HRESULT, its out the address n (0: null).
: ASK ( ^ARENA:arena COM:unknown ^u8 n -- n )
   {: a:^ u:COM:unknown iid:^ out:n :}
   a u QUERY-SLOT 2 COM:METHOD iid FFI:>CELL COM:PASS out COM:PASS COM:DONE-N ;

: TEST-CALLS ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: one:COM:unknown :}
   a MAKE {: two:COM:unknown :}
   11 one UNKNOWN>N COM:OBJECT-DATA !
   22 two UNKNOWN>N COM:OBJECT-DATA !
   s" a method call reaches its callback" T-LABEL
   a one 2 3 ADD 5 T=
   s" a callback reads its own object's data cell" T-LABEL
   a one DATA 11 T=
   s" a second object's callback reads the second's" T-LABEL
   a two DATA 22 T= ;

: TEST-QUERY ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" OBJECT answers an object of count 1" T-LABEL
   a u REFS 1 T=
   s" QUERY for the first IID answers the same object" T-LABEL
   a u IID-A COM:QUERY UNKNOWN>N u UNKNOWN>N T=
   s" QUERY adds a reference" T-LABEL
   a u REFS 2 T=
   s" QUERY for the second IID answers the same object" T-LABEL
   a u IID-B COM:QUERY UNKNOWN>N u UNKNOWN>N T=
   s" QUERY? answers true for IUnknown" T-LABEL
   a u IUNKNOWN COM:QUERY? TTRUE drop
   s" QUERY? answers false for a third IID" T-LABEL
   a u IID-C COM:QUERY? TFALSE drop
   s" a failed QueryInterface adds no reference" T-LABEL
   a u REFS 4 T=
   a 1 CELLS-IN {: out:^ :}
   -1 out !
   s" QueryInterface answers E_NOINTERFACE for a third IID" T-LABEL
   a u IID-C out FFI:>CELL ASK E-NOINTERFACE T=
   s" and stores a null interface" T-LABEL
   out @ 0 T=
   s" QueryInterface answers E_POINTER for a null out" T-LABEL
   a u IID-A 0 ASK E-POINTER T= ;

: OWN-IN ( COM:unknown ^ARENA:arena -- ) swap COM:OWN drop ;

: TEST-OWN ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" AddRef answers the new count" T-LABEL
   a u ADDREF-SLOT 0 COM:METHOD COM:DONE-N 2 T=
   u [: OWN-IN ;] ARENA:WITH
   s" an arena's release releases the reference OWN gave it" T-LABEL
   a u REFS 1 T= ;

: MAKE-IN ( ^ARENA:arena ^ARENA:arena -- COM:unknown )
   {: second:^ first:^ :}
   first MAKE {: u:COM:unknown :}
   33 u UNKNOWN>N COM:OBJECT-DATA !
   second u IID-A COM:QUERY ;

: TEST-LIFETIME ( ^ARENA:arena -- )
   {: a:^ :}
   ARENA:NEW {: second:^ :}
   second [: MAKE-IN ;] ARENA:WITH {: u:COM:unknown :}
   s" the object outlives its first arena while a second holds it" T-LABEL
   a u DATA 33 T=
   s" the second arena's reference is the one left" T-LABEL
   a u REFS 1 T=
   second ARENA:RELEASE ;

\ A gate's record: how often it was asked, and its answers, bit i the i-th.
STRUCTURE asks DERIVE addr
   FIELD count n
   FIELD script n
;STRUCTURE

CAST: >ASKS ( ^u8 -- ^asks )

: NEW-ASKS ( ^ARENA:arena n -- ^asks )
   {: a:^ script:n :}
   a ASKS-BYTES ARENA:ALLOC drop >ASKS {: k:^ :}
   0 k ASKS-COUNT !
   script k ASKS-SCRIPT !
   k ;

: ANSWER ( ^asks -- bool )
   {: k:^ :}
   k ASKS-COUNT @ {: i:n :}
   i 1+ k ASKS-COUNT !
   k ASKS-SCRIPT @ i rshift 1 and 0<> ;

: ANSWER-THROW ( ^asks -- bool )
   ANSWER drop COM:E-VARIANT throw ;

\ Ends a fresh arena holding one QUERY reference to u through RELEASE-IF, the
\ gate answering by the script; answers how often it was asked.
: GATED ( ^ARENA:arena COM:unknown n -- n )
   {: a:^ u:COM:unknown script:n :}
   a script NEW-ASKS {: k:^ :}
   ARENA:NEW {: g:^ :}
   g u IID-A COM:QUERY drop
   g k ['] ANSWER COM:RELEASE-IF
   k ASKS-COUNT @ ;

\ Gives up the reference a refusing gate kept, none when the gate's refusal
\ was ignored, so that failure leaves the object alive for the later cases.
: LET-GO ( ^ARENA:arena COM:unknown -- )
   {: a:^ u:COM:unknown :}
   a u REFS 1 > if a u RELEASE-SLOT 0 COM:METHOD COM:DONE-N drop then ;

: TEST-GATE ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" a gate answering true is asked once" T-LABEL
   a u -1 GATED 1 T=
   s" and the reference is released" T-LABEL
   a u REFS 1 T=
   s" a gate answering false is asked once" T-LABEL
   a u 0 GATED 1 T=
   s" and the reference is kept" T-LABEL
   a u REFS 2 T=
   a u LET-GO ;

: TEST-GATE-ORDER ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: one:COM:unknown :}
   a MAKE {: two:COM:unknown :}
   a MAKE {: three:COM:unknown :}
   a 3 NEW-ASKS {: k:^ :}
   ARENA:NEW {: g:^ :}
   g one IID-A COM:QUERY drop
   g two IID-A COM:QUERY drop
   g three IID-A COM:QUERY drop
   g k ['] ANSWER COM:RELEASE-IF
   s" the gate is asked once per reference" T-LABEL
   k ASKS-COUNT @ 3 T=
   s" the newest reference is asked first: its true releases it" T-LABEL
   a three REFS 1 T=
   s" the second's true releases the middle one" T-LABEL
   a two REFS 1 T=
   s" the oldest is asked last: its false keeps it" T-LABEL
   a one REFS 2 T=
   a one LET-GO ;

\ An empty VARIANT and one holding u, ended through RELEASE-IF; answers how
\ often the gate was asked.
: GATED-VARIANT ( ^ARENA:arena COM:unknown n -- n )
   {: a:^ u:COM:unknown script:n :}
   a script NEW-ASKS {: k:^ :}
   ARENA:NEW {: g:^ :}
   g COM:VARIANT drop
   u COM:VT-UNKNOWN g COM:VARIANT COM:UNKNOWN>VARIANT
   g COM:VARIANT drop
   g k ['] ANSWER COM:RELEASE-IF
   k ASKS-COUNT @ ;

: TEST-GATE-VARIANT ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" a VARIANT holding an interface is asked, an empty one not" T-LABEL
   a u 0 GATED-VARIANT 1 T=
   s" a VARIANT the gate refuses keeps its interface" T-LABEL
   a u REFS 2 T=
   a u LET-GO
   s" a VARIANT the gate allows is asked once" T-LABEL
   a u -1 GATED-VARIANT 1 T=
   s" and clears its interface" T-LABEL
   a u REFS 1 T= ;

\ An array holding one reference to u, ended through RELEASE-IF; answers how
\ often the gate was asked.
: GATED-ARRAY ( ^ARENA:arena COM:unknown n -- n )
   {: a:^ u:COM:unknown script:n :}
   a script NEW-ASKS {: k:^ :}
   ARENA:NEW {: g:^ :}
   g COM:VT-UNKNOWN 1 COM:NEW-ARRAY {: arr:COM:array :}
   ARENA:NEW {: t:^ :}
   t COM:VARIANT {: x:^ :}
   u COM:VT-UNKNOWN x COM:UNKNOWN>VARIANT
   x arr 0 COM:VARIANT>ELEMENT
   t ARENA:RELEASE
   g k ['] ANSWER COM:RELEASE-IF
   k ASKS-COUNT @ ;

: TEST-GATE-ARRAY ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" an array the gate refuses is asked once" T-LABEL
   a u 0 GATED-ARRAY 1 T=
   s" and keeps its interface" T-LABEL
   a u REFS 2 T=
   a u LET-GO
   s" an array the gate allows is asked once" T-LABEL
   a u -1 GATED-ARRAY 1 T=
   s" and is destroyed, releasing its interface" T-LABEL
   a u REFS 1 T= ;

: THROW-GATED ( ^ARENA:arena ^asks COM:unknown COM:unknown -- )
   {: g:^ k:^ one:COM:unknown two:COM:unknown :}
   g one IID-A COM:QUERY drop
   g two IID-A COM:QUERY drop
   g k ['] ANSWER-THROW COM:RELEASE-IF ;

: TEST-GATE-AFTER ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   s" a gate answering false keeps the reference" T-LABEL
   a u 0 GATED 1 T=
   a u REFS 2 T=
   a u LET-GO
   ARENA:NEW {: g:^ :}
   g u IID-A COM:QUERY drop
   g ARENA:RELEASE
   s" an arena ended after RELEASE-IF returned releases ungated" T-LABEL
   a u REFS 1 T=
   a MAKE {: v:COM:unknown :}
   a 0 NEW-ASKS {: k:^ :}
   ARENA:NEW {: t:^ :}
   s" RELEASE-IF rethrows its gate's code" T-LABEL
   [: t k u v THROW-GATED ;] COM:E-VARIANT TTHROWSQ
   s" a gate that throws is still asked for each remaining release" T-LABEL
   k ASKS-COUNT @ 2 T=
   s" and each release it threw for is left undone" T-LABEL
   a u REFS 2 T=
   a v REFS 2 T=
   a u LET-GO
   a v LET-GO
   ARENA:NEW {: h:^ :}
   h u IID-A COM:QUERY drop
   h ARENA:RELEASE
   s" an arena ended after RELEASE-IF threw releases ungated" T-LABEL
   a u REFS 1 T= ;

\ A gate's record: how often it was asked, and the object it takes a
\ reference to.
STRUCTURE ender DERIVE addr
   FIELD calls n
   FIELD object n
;STRUCTURE

CAST: >ENDER ( ^u8 -- ^ender )
CAST: N>UNKNOWN ( n -- COM:unknown )

\ Refuses, having ended, on its first ask only, an arena of its own holding
\ one more reference to the object.
: ENDING ( ^ender -- bool )
   {: e:^ :}
   e ENDER-CALLS @ 1+ {: i:n :}
   i e ENDER-CALLS !
   i 1 = if
      ARENA:NEW {: own:^ :}
      own e ENDER-OBJECT @ N>UNKNOWN IID-A COM:QUERY drop
      own ARENA:RELEASE
   then
   false ;

: TEST-GATE-OWN ( ^ARENA:arena -- )
   {: a:^ :}
   a MAKE {: u:COM:unknown :}
   a ENDER-BYTES ARENA:ALLOC drop >ENDER {: e:^ :}
   0 e ENDER-CALLS !
   u UNKNOWN>N e ENDER-OBJECT !
   ARENA:NEW {: g:^ :}
   g u IID-A COM:QUERY drop
   g e ['] ENDING COM:RELEASE-IF
   s" a gate is not asked for an arena it ends itself" T-LABEL
   e ENDER-CALLS @ 1 T=
   s" and that arena's references are released" T-LABEL
   a u REFS 2 T=
   a u LET-GO ;

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   SETUP
   a TEST-CALLS
   a TEST-QUERY
   a TEST-OWN
   a TEST-LIFETIME
   a TEST-GATE
   a TEST-GATE-ORDER
   a TEST-GATE-VARIANT
   a TEST-GATE-ARRAY
   a TEST-GATE-AFTER
   a TEST-GATE-OWN ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
