---
title: Move the interpreter into checked Habu
status: open
priority: 2
issue-type: task
created-at: "2026-09-29T12:51:36.389107+03:00"
blocks:
  - habu-compile-definer-bodies-1292d049
  - habu-move-pkgs-using-22f18b81
  - habu-move-evaluate-and-9119f746
  - habu-route-stdin-repl-d7e12895
  - habu-add-the-engine-ebe5d757
  - habu-call-the-unit-ec148ccf
---

Goal: one interpreter, written in checked Habu (src/habu/interpreter.f), runs on every machine with only code generation differing (Joel), and the machine-code interpreter left in src/habu/habu1.f and habu2.f is gone. Acceptance, each with a test: `undefine STR:LEN` from a program, which today retires a sealed package's word, is rejected. A `generates:` claim is checked alike by the load and the check: `: SKIP ( -- ) parse-name drop ; generates: SKIP ( -- ) SKIP FOO : Y ( -- ) FOO ;`, a claim with a wrong effect and a definer that makes its word on one path only are rejected by the load and pass `--verify-only` today. A name is looked up one way: tasks use an index too (src/lib/task.f:23), the linear scans beside it (HIDXP-CELL at habu1.f:3871 and :4878, habu2.f:1827) go, and one name compare and one probe serve every lookup, hashing a name once. A tree that moves where DATA starts builds, and its hb rebuilds itself (habu2.f:1747 ROUTE-HEADER prevents it). The exits C-EXIT-LABEL (habu2.f:316), C-OWNER-FIELD (:426) and LCOMPILEDIE (:2048) print the engine's one fatal-line form. The main thread's and each file's stacks, 64 KiB today (src/habu/stack-abi.f:23, habu2.f:1381), are lazy reservations, while a task's keep their size. A failed REPL line with a task running leaves the session usable, as it does today, held by test/repl-address-cell-rollback.f. Depends: none. Claim: unassigned.
