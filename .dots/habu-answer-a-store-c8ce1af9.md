---
title: Answer a store the same whatever its input order
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:36:55.888179+01:00"
---

Problem: `: PUT ( ^a a -- ) swap ! ;` with `LX [: ORD ;] PUT` is E-MISMATCH where `[: ORD ;] LX !` loads (/tmp/jerry-ralias/x/o1.f, o2.f; master answers the same): a call pairs its inputs top first, so PUT's `a` is bound by the provided quotation and joins before the strict pointee pair of `^a` states the cell's declared type, which `!`'s order states first. Acceptance: a callee's answer does not depend on the order of its inputs; o2.f loads as o1.f does. Depends: habu-charge-no-entry-53f6ed12. Claim: unassigned.
