---
title: "Keep a leaf loop's wide literals and counted limit in registers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:43:46.763721+01:00"
---

Problem: tier 0 on arm64 rebuilds a wide literal (movz/movk) and reloads a counted loop's limit (ldr x17,[x20,#72]; ldur x16,[x17,#-8]) on every iteration of a leaf loop: HIDX-FOLD$'s FNV prime 8.7M and limit 8.7M, SCOPE-CODE-KIND's limit 4.8M, about 22M of the Zen load (/tmp/jb-constcnt, master a26463d3; E-NODE-HASH's loop calls E-KEY, so it is no leaf loop). Design /tmp/jerry-bugs/leaflit-design-result.md: lane A (the limit, about -12.4M) is being built; lane B (wide constants: a constant table, keys and LIT-REG at seven emitter sites) is about -7.6M, all of it HIDX-FOLD$'s prime, and waits on habu-cut-what-calls-1eaeb9db's design. Acceptance: a leaf loop builds each wide literal it uses and reads its limit once per entry; the 9351 programs identical; x86-64 and Wasm output byte-identical unless measured there; the Zen load's instructions lower and cycles not higher. Depends: none.
