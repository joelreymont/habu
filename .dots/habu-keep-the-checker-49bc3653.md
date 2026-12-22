---
title: Keep the checker corpus where it survives
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:10:09.859538+01:00"
---

Problem: the 9351-program corpus that every batch and checker lane compares (/tmp/jb-hold/dumps/{d7,d11,d23}, drawn by test/quotation-facts-test.f -- --dump DIR N SEED, its runner /tmp/jb-hold/runset.f, all.sh, cmp.sh, and the reference outputs o-<tag>-<set>) lives only in spark's /tmp: it was deleted on 2026-12-22 by an unknown process (restored from neubau's copy, sha256 7ae95164 over the sorted programs), spark's /tmp is wiped at boot, and the runner is a Habu tool kept outside the repository. ~/.agents/docs/environment.md: an eval another session will rerun is committed to the repository. Acceptance: the runner and the comparison live in Habu's tools/ (in Habu), the corpus is drawn reproducibly (the generator revision, count and seeds recorded beside them) or kept where a /tmp wipe cannot reach it, and a batch reruns it from a fresh checkout with no /tmp state. Depends: none. Claim: unassigned.
