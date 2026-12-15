---
title: "Make locate's OUTSIDE case independent of what encloses TMPDIR"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T21:35:23.270139+01:00"
---

Problem: test/locate-test.f:280-291 (case OUTSIDE) expects 'LCF-CELL: no repository holds <TMPDIR>/...' but REPO-OF (src/habu/source-search.f:861) walks up from the test's tree, so a TMPDIR inside any repository (e.g. /tmp/tim-van, a link into a maki jj workspace) answers 'no use in <that repository>' and the suite goes red (Maki's habuinstall-report.md, 2026-12-15); test/AGENTS.md asks only for a TMPDIR outside the checkout. Acceptance: the case passes under a TMPDIR inside another repository, or test/AGENTS.md states the requirement and the runner checks it. Depends: none. Claim: unassigned.
