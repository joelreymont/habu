---
title: "Keep a leaf loop's wide literals and counted limit in registers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:43:46.763721+01:00"
---

Problem: tier 0 on arm64 rebuilds a wide literal (movz/movk) and reloads a counted loop's limit (ldr x17,[x20,#72]; ldur x16,[x17,#-8]) on every iteration of a leaf loop. Design /tmp/jerry-bugs/leaflit-design-result.md priced it on the Zen load (/tmp/jb-constcnt) when HIDX-FOLD$ folded and hashed a byte at a time; it now does so a cell at a time, so lane B's premise (wide constants, all of its gain HIDX-FOLD$'s FNV prime) is gone, and lane A's gain (the limit, of which HIDX-FOLD$'s loop was 8.7M and SCOPE-CODE-KIND's 4.8M) must be re-measured on master. Acceptance: a leaf loop builds each wide literal it uses and reads its limit once per entry; the 9351 programs identical; x86-64 and Wasm output byte-identical unless measured there; the Zen load's instructions lower and cycles not higher. Depends: none.
