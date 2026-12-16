---
title: "Find a use check's rejection without a search per check"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:20.803884+01:00"
---

Problem: REJECTION:RUN-AT (src/core/rejection.f near :592) binary-searches on every USE-CHECK of an accepted load (0.87%) (Zen load profile on master d1220161, /tmp/jb-zenprof). Acceptance: the answer found without a search per check when the load has no rejections (or the reason it cannot be), the Zen load's instructions lower and cycles no higher. Depends: none.
