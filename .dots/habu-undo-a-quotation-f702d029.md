---
title: Undo a quotation mask written during a trial
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:01:04.712353+01:00"
---

Problem: QX! (src/core/checker.f) writes a quotation's mask with no trail entry, so a WIDEN inside a MOVE-FITS? query or a unify that is undone leaves the narrowed mask on the term (found tracing /tmp/jerry-unm/q/g1.f, /tmp/jerry-mem). The quotation-facts redesign (/tmp/jerry-kai/inf/design-4dd-out.md) deletes the term masks. Acceptance: no mask write survives an undone trial: the redesign deletes QX!, or QX! is trailed. Depends: none. Claim: unassigned.
