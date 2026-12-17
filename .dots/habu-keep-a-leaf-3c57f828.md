---
title: "Keep a leaf loop's wide literals and counted limit in registers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:43:46.763721+01:00"
---

Problem: tier 0 on arm64 rebuilds a wide literal (movz/movk) and reloads a counted loop's limit (ldr x17,[x20,#72]; ldur x16,[x17,#-8]) on every iteration of a leaf loop: HIDX-FOLD$'s FNV prime 8.7M and limit 8.7M, SCOPE-CODE-KIND's limit 4.8M, E-NODE-HASH's prime 3.6M; leaf-loop literals and limits together about 24M of the Zen load's 12.9G after the address case above (/tmp/jb-constcnt, master a26463d3). Acceptance: a leaf loop builds each wide literal it uses and reads its limit once per entry; the 9351 programs identical; x86-64 and Wasm output byte-identical unless measured there; the Zen load's instructions lower and cycles not higher. Depends: habu-keep-a-kept-cf473498.
