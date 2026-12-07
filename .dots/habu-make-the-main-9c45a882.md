---
title: "Make every word that answers the main region's base private"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:35:04.990754+01:00"
---

Problem: `MAIN-REGION ( -- ^u8 )` and `EXIT-VECTOR ( -- ^n )` (src/habu/layout.f:752 and :756) are public words of BOOT, and `MAIN-BASE ( -- ^n )` (src/lib/task.f:1696) is a public word of TASK, so a checked program writes any of the engine's data cells although `data-base` is private. On Wasm `WKWORDS:DATA-START ( -- ^n )` (src/arch/wasm/kernel-words.f:37) answers the same base.

- `: P ( n -- ) BOOT:MAIN-REGION NCOMP-DISPATCH:DECL-CELL + cell-view ! ;`, `64 P`, `: Z ( -- n ) 1 ;`, one a line: --verify-only passes it, rc 0; the load dies with E-MEMORY-FAULT, rc 110.
- `: XG ( -- ) ;`, `package XP`, `wordlist BOOT:MAIN-REGION 40 + cell-view !`, `EXPORT XG`, `;package`, one a line: it moves the current wordlist, so the load is E-PKG-CONTEXT; --verify-only is rc 0.
- `: Q ( -- ) 12345 BOOT:EXIT-VECTOR ! ;`, `Q`: the load crashes at exit, SIGBUS, rc 135.

After `require src/lib/task.f`:

- `TASK:MAIN-BASE $7F0 + @ TASK:MAIN-BASE $7F0 + !` stores into the cell that holds the global wordlist's id (GLOBAL-WL-CELL, src/habu/boot-cells.f:13), and the same at $30 into the next wordlist id (WIDN-CELL, src/habu/layout.f:158): rc 0 in the load and the check, at top level and in a colon word. A sealed package's wordlist id stored at $7F0 makes the next `: EVIL ( -- n ) 5 ;` E-PKG-CONTEXT in the load.
- `: Z ( -- ) 12345678 TASK:MAIN-BASE $28 + ! ;`, `Z`, `: EVIL ( -- n ) 5 ;` overwrites the current wordlist (CUR-CELL, layout.f:157): the load is E-PKG-CONTEXT, rc 70; --verify-only is rc 0.

The callers that move onto a private import, as `data-base` is imported (`private EXPORT BOOT:data-base`, src/lib/string-option.f:15): MAIN-REGION in src/core/rejection.f:173 and :180, src/core/block-heap.f:115 and src/core/dynamic-storage.f:66; EXIT-VECTOR in src/lib/at-exit.f:53; TASK:MAIN-BASE in src/lib/ffi-callback.f:224 and the tests src/lib/task-test.f:2099, src/lib/ffi-callback-test.f:172, test/ffi-callback-child.f:20 and test/heap-remote.f:78. The Wasm build names WKWORDS:DATA-START for `data-base` at src/arch/wasm/kernel-map.f:31.

Acceptance: each program is E-UNDEFINED at its `BOOT:` or `TASK:` name, rc 70, in the load, tools/check.f and --verify-only, and a program built for Wasm cannot name WKWORDS:DATA-START; test/export-package.f holds the names beside its cases at :767-808, and test/seal.f a store into each of GLOBAL-WL-CELL, TYPES-WL-CELL, CUR-CELL and WIDN-CELL; the linker's own stores into these cells still work. The base reached as a number added to NULL-PTR is habu-checked-src-reads-4f721c9b's.

Depends: none. Claim: unassigned.
