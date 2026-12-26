---
title: "Resolve a store's root directory once, not at every publication"
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T22:23:06.267765+01:00"
---

Problem: each publication of a local store's root resolves the root file's directory again by realpath (src/lib/fs-mutate.f ATOMIC-REAL ~:691, from db.f's PUBLISH-ROOT ~:2210): with ~3,500 tasks committing, carl measured ~2.6 stack pages touched per task (38 MB) and a path walk per commit (/tmp/carl-jerry-1226d.md, /tmp/carl-wave/report-callmem.md). Acceptance: a commit publishes with no path resolution of the store's directory; renaming or moving the store's directory while it is open behaves as stated in db.f's header; no new public name without Joel. Depends: none. Claim: unassigned.
