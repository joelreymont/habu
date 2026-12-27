---
title: Name the store and the failed check in E-CORRUPT
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T22:42:25.256851+01:00"
closed-at: "2026-12-27T10:34:57.846107+01:00"
---

Problem: db.f throws E-CORRUPT bare at about twenty sites (READ-PAGE :1148-1160, ADMIT-ROOT :1237-1247 and others), many generated from lean-habu, so a damaged store reports only "durable tree page or root record is inconsistent" with no store, page or check (store root hunt, 2026-12-26). Acceptance: every E-CORRUPT names the store's root path, the page where there is one, and the check that failed, Rust-style; nothing added on the paths that do not throw; generated words emitted from lean-habu. Depends: none. Claim: unassigned.
