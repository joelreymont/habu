---
title: "Keep a finally body's stated text past its cleanup's throws"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-21T16:45:29.072946+01:00"
closed-at: "2027-01-01T08:48:40.965805+01:00"
---

Problem: when a finally body throws a code stated through REASON and its cleanup throws (stated or not) or catches a stated throw of its own, the body's code leaves finally but REASON:TEXT$ answers only its declared text: the cleanup's throws are newer (src/lib/reason.f CONTRACT). swai's SOLIDWORKS:WITH loses the body's failure text whenever closing documents fails (stuart). Acceptance: the body's stated text answers at the catch whatever the cleanup threw or caught, on arm64, x86-64 and Wasm, and through c2-invoke, which shares the rule; reason.f's CONTRACT, t0.f's machine and forth.md say so; tests show each case. Settled design: /tmp/jerry-bugs/design-finally-text-result.md (private fixed cells, per-depth text vectors). Depends: none. Claim: jerry, lane jb-finally-text.
