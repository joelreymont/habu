\ E2E of COM objects Habu implements: one of IUnknown and two methods,
\ answering two IIDs, called through package COM's own call path. A
\ windows-x86-64 program: build it and run its MAIN by hand; it needs COM, so
\ it runs in no suite. Fails on: a method call not reaching its callback; an
\ object reading another's data cell; QueryInterface answering another object,
\ an IID it was not given, a non-null interface with E_NOINTERFACE or no
\ E_POINTER for a null out; a count off COM's rules after QUERY, OWN or an
\ arena's release; an object freed while a reference is held.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/com-object.f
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

: RUN ( ^ARENA:arena -- )
   {: a:^ :}
   SETUP
   a TEST-CALLS
   a TEST-QUERY
   a TEST-OWN
   a TEST-LIFETIME ;

global
: MAIN ( -- )
   T-RESET
   [: RUN ;] COM:WITH-STA
   T-REPORT ;
private
;package
