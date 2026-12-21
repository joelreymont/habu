---
title: Compile a compare with a literal as one step
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T12:40:26.704410+01:00"
---

Problem: tier 0 counts `0 =`, `n =` or `K =` (K a copied word giving a literal) as two steps, a literal (LIT+ src/habu/t0.f:3784) and an operation (OP+ :3843), where `0=` is one, though both compare one cell with a constant. At CALL-COPY-MAX (20, t0.f:3679; STEP+ :3717) a word holding a call stops being copied into its callers when one `0=` becomes `K =`: reproducer /tmp/carl-ntprobe g20.f (copied) and g21.f (not), controls g20k.f, g21p.f, g21z.f; `' W DEBUG:BP+` prints the copy note (debug.f:425). Zen's typed term ids (`t NO-TERM =` for `t 0=`) cost count-all +0.15% when SEND-OF stopped being copied. Acceptance: a compare of a cell with a literal or a copied constant word compiles as one step on arm64, x86-64 and Wasm, emitting what the matching 0-compare emits where one exists; g21.f's W is copied; a test. Depends: none (may share habu-cut-what-calls-1eaeb9db part 2, call steps). Claim: unassigned (Habu owner).
