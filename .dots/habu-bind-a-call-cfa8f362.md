---
title: "Bind a call's record without looking its name up again"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.226484+01:00"
---

Problem: CK-REC-BIND (src/core/checker.f) maps a call's dictionary record, which the engine's scope search (bare-scope-find, src/habu/habu2.f) found, to the checker's symbol by a second string lookup (SYM-FIND keyed by folded package, visibility and name; the package from the token's qualification, the open package's cells (PKG-LIVE-XT, TOP$) or the name mirror (CK-USED-SYM@)): 2.03% inclusive of the Zen load, SYM-FIND-IN 1.20%. No link from a record to its symbol exists: a record's cells name no symbol, and SYM-REWIND retires symbols and leaves tombstones, so a record can map to another symbol or none over its life. Acceptance: a design (read code; with an adversarial review before any build) for a record-to-symbol link that stays exact across SYM-REWIND, dictionary truncation, undefine and images (a checker table by REC>INDEX filled at publication or first bind, or a record cell, which changes the saved layout), then built; the 9351 programs identical; the Zen load's instructions lower and cycles no higher. Depends: none.
