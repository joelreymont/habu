---
title: Collect after a start only when writes call for it
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T05:30:51.442203+01:00"
closed-at: "2026-12-24T06:29:40.485161+01:00"
---

Problem: DB's collector runs GC-ATTEMPT on its first pass after every start (src/lib/db.f GC-WORK :3558-3577, retry begins true; spec/DbCollector.tla), so each start reads the whole store whether or not anything was written since the last collection: zend b389de51bf28 on a copy of prod1's imported store (33 GB) read 24 GB in its collector's first 4 minutes, freed nothing and logged nothing (mark, 2026-12-24). On prod1's slower disk every Zen restart would pay that while people ask. Acceptance: a start of a store with nothing written since its last collection reads no more of it than opening does; a store whose writes since its last collection call for one, the writes of a run that ended before collecting included, is still collected; DbCollector.tla and the Lean model follow. Depends: none. Claim: unassigned.
