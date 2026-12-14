\ Use the production emitter's host-dispatch mode for a closed fixture;
\ the full portable engine uses the same mode while building its owners.
require src/arch/wasm/code.f
require tools/hb-build-lib.f
true WCODE:HOST-DISPATCH !
HB-BUILD-CLI:HBB-MAIN
