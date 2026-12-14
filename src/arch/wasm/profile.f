\ profile.f - WPROF, the Wasm V1 the backend targets: features, call arity and
\ memory layout. The target contract carries only BASE and SCALAR-FP for wasm
\ (src/compiler/target.f MASK-WASM), so these numbers live here. A Wasm build
\ loads it as a start-up file before `require` exists, after
\ src/habu/stack-abi.f (src/habu/boot-files.f), so it requires nothing.

package WPROF
public

\ The features past scalar core V1's code uses, as wasm-tools' --features list
\ spells them: multi-value for the (status, outputs) signature, and
\ saturating-float-to-int for `f>s`, whose i64.trunc_sat_f64_s truncates,
\ saturates and answers 0 for a NaN, and bulk-memory for clearing reused page runs.
: FEATURES ( -- str )
   s" multi-value,saturating-float-to-int,bulk-memory" ;

\ The most input and output lanes a direct call passes; past either a function
\ takes the aligned frame.
16 constant PARAMS-MAX
16 constant RESULTS-MAX

$10000 constant PAGE-BYTES
$10000 constant PAGES-MAX

\ Page 0 is null. Dynamic mappings lie past the memory's last page, in pages
\ map-anon grows.
$10000 constant CTX-BASE
$11000 constant OUT-BASE                  \ where OUT starts
$1D000 constant ERR-BASE                  \ where ERR starts
$21000 constant STACK-BASE
$10000 constant STACK-BYTES
STACK-BASE STACK-BYTES + constant STACK-END
ERR-BASE OUT-BASE - constant OUT-CAP          \ the bytes OUT starts with
\ The bytes ERR starts with: a record no longer than this, written to an empty
\ ERR, takes no memory.
STACK-BASE ERR-BASE - constant ERR-CAP

\ Each stack grows down from its region's end, its pointer an offset in the region
\ that each access adds to the base in its memarg: below 0 it passes 4 GiB and traps.
STACK-END constant RETURN-BASE
RETURN-BASE STACK-ABI:RETURN-BYTES + constant LOOP-BASE

\ The DATA region holds a build's data space from DATA-VA, offset for offset,
\ header band included; DATA-MAX is a Wasm target's DATA-SIZE.
LOOP-BASE STACK-ABI:LOOP-BYTES + constant DATA-VA
PAGES-MAX PAGE-BYTES * DATA-VA - constant DATA-MAX

\ One eight-byte slot per field, so i64 and i32 fields are all naturally aligned.
\ The data stack's empty pointer and its pointer, offsets in its region.
0 constant CTX-STACK-BASE
8 constant CTX-STACK-TOP
16 constant CTX-OUT-LEN
24 constant CTX-THROW-CODE
\ The fault kind: 0, or a named fault's kind, stored with CTX-FAULT-ADDR just
\ before a trap.
32 constant CTX-FAULT-KIND
40 constant CTX-FAULT-ADDR
48 constant CTX-FREE-HEAD                 \ the first free page run, 0 for none; runs keep it
56 constant CTX-ENV                       \ the record a reading quotation's caller leaves for its entry
64 constant CTX-OUT-BASE                  \ the current OUT's address
72 constant CTX-OUT-CAP                   \ the current OUT's bytes, 0 before the instance's first run
80 constant CTX-ERR-LEN
88 constant CTX-ERR-BASE                  \ the current ERR's address
96 constant CTX-ERR-CAP                   \ the current ERR's bytes, 0 before the instance's first run

\ Address and byte count of the engine's relocated seed records, zero in
\ standalone modules. The active engine copies them into its mutable owner.
104 constant CTX-DICT-BASE
112 constant CTX-DICT-BYTES
120 constant CTX-CODE-NEXT     \ first unused callable-table slot

;package
