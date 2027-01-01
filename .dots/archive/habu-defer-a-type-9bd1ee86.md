---
title: Defer a type a generated word may register
status: closed
priority: 2
issue-type: task
created-at: "2026-12-20T22:35:33.699016+01:00"
closed-at: "2027-01-01T21:18:04.526960+01:00"
---

Problem: with generates: MK ( -- ) declared and MK MADE reading the name, where MADE's rendered body calls a word that evaluates a type declaration (REG: s" NEWTYPE mc-made" evaluate-closed), tools/check.f --verify-only rejects a later : W ( mc-made -- ) with E-UNKNOWN-SIGNATURE-TYPE (exit 70) while the run accepts it, on master and with the type-deferral fix (review of change zxrlxsky, 2026-12-20). The made word's facts come from the generates: declaration, which cannot state what its rendered body runs. Acceptance: check.f defers (or the run rejects) every such case alike: a top-level run of a declared generated word whose body may evaluate text or register a type defers a later missing type, as an undeclared made word does after the type-deferral fix; a test beside test/signature-nesting.f's made-word cases, failing before. Depends: the type-deferral commit (dot habu-reject-an-unknown-294eff7a) landed. Claim: unassigned.
