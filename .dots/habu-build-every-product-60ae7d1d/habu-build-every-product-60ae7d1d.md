---
title: Build every product as a cross-build with one compiler
status: open
priority: 1
issue-type: task
created-at: "2026-11-04T11:48:45.259779+02:00"
blocks:
  - habu-make-incremental-builds-41fd3214
  - habu-move-the-interpreter-d35780fa
  - habu-run-one-tier-705c2c00
  - habu-read-each-def-f7ce769a
---

Why: Joel, 2026-11-04 (docs/design.md "Machinery being replaced"): an arm64 build is a cross-build whose product is data the build writes, and every machine runs one typed interpreter; the front end is shared and only code generation differs per architecture. What remains of the build and compiler work sits under this dot.

Order (each step lands as small green commits; a later step starts when the one before it lands; Joel, 2026-11-09: arm64 to arm64, then Wasm, then x86-64):
1. The cross-build and the one linker (habu-make-a-file-dfc7e030), under habu-make-incremental-builds-41fd3214. Prerequisite: checker working state outside DATA (habu-take-checker-working-6703bc4f).
2. arm64 end to end: one typed interpreter (habu-move-the-interpreter-d35780fa); the build names (habu-name-the-build-abed309a).
3. Wasm on T0 and the one linker (habu-emit-wasm-from-0d5dab47).
4. x86-64 through the same linker (habu-build-x86-64-3ed6f45d).
5. Deletions: tier 1 (habu-delete-tier-1-f5c44fb4) and the JIT (habu-delete-the-jit-d9fdaf67), held until T0 is as fast.
Beside steps 1-4: one T0 front end (habu-copy-every-tier-86155a25, habu-make-a-cb-6de47af1, habu-read-each-def-f7ce769a, habu-compile-field-loan-5b06237b) under habu-run-one-tier-705c2c00.

Other replacements, not ordered against this one: TRUSTED: and privacy (habu-delete-the-trusted-42b30edd, habu-move-engine-internal-fc2ba551, habu-delete-the-internal-3a818b8a); the hard cutover (habu-drop-schema-and-12ddb887, habu-retire-the-engine-b5850c5c); hooks to plain calls (habu-remove-the-checker-4425bcef, habu-make-the-src-f0bdcbe1, habu-move-type-family-c1875868, habu-simplify-the-lower-2f175f5c); fork only to exec (habu-fork-only-to-59d3557e).

Acceptance cases (defects the replaced machinery shows):
- A stripped or cross-built program names a baked error code and its own (ERROR:NAME$, ERROR:TEXT$). A stripped hb-build of a program that declares a code with ERROR:CODE and logs it and -9690 with LOG:CODE+ exits 0 and names its own code but prints -9690 (LINKER:E-FAILED, a row in hb's data) as the number alone; the same source under hb --load names both.
- One 5-minute deadline bounds each engine build whole, and the build's own timeout names the step that ran out. Today tools/hb-build.f has no deadline of its own: tools/seed.f:17 and tools/chain-run.f:27 kill it from outside at 300000 ms, and the E-PROC-TIMEOUT that follows names no step.
- Once no build stores into the running hb's global, namespace and types wordlist cells (src/habu/linker.f MOVE-IN :5083, RESTORE :5685), DATA-BANDS gains a row for each of BOOT:GLOBAL-WL-CELL, BOOT:NAMESPACE-WL-CELL and BOOT:TYPES-WL-CELL, a store from checked source into each exits 83, and test/seal.f holds a negative case per cell and a store from checked source into CUR-CELL and WIDN-CELL (`data-base WIDN-CELL + @ data-base WIDN-CELL + !`; under the installed hb's --load this and the same store into BOOT:GLOBAL-WL-CELL run and the load exits 0).
- A read or write through a null the checker cannot see (': R ( ptr n -- n ) @ ;' then 'NULL-PTR R') stops with a catchable code, not a segmentation fault.
- A build never publishes a table it grows into the building hb's cells. Today src/lib/ffi-callback.f GROW (:98) and src/lib/task.f ENTRY-GROW (:862) store the new table at `data-base CB-XTS` and `data-base CB-BINDINGS`, the running hb's cells. src/habu/linker.f SAVE (:5065) and RESTORE (:5688) keep neither cell, so a build whose program grows either table while it loads (a CALLBACK: such as src/lib/pg.f:944) can leave hb's cells pointing into the build's dictionary.
- A tree may drop a primitive from src/habu/prims.f and define a word of its name in the same build. Today an engine build of such a tree stops at E-DUPLICATE-DEFINITION, and without the definition at E-UNDEFINED at the first caller: the running hb's own primitive counts as a taken name, but lookup does not find it. It is taken in three checks: the interpreter's DEF-RECORD (src/habu/interpreter.f:1887; also :1370 and DEF-TARGET :2263), through the global probe's fallback to WL:PRIMITIVES (src/habu/xref.f:285); the kernel's def-open (src/habu/habu2.f:1221, alias-record :952, replay-record :1054); and the checker's DUPLICATE? (src/core/checker.f:17486).

Rule (docs/design.md "Machinery being replaced"): no change extends or patches replaced machinery; a defect it shows becomes an acceptance case of the replacement here.
Campaign only; do not dispatch.
Consumers: none meets this today.
Claim: unassigned.
