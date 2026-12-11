---
title: "Record a tree's REVISION only for the files it holds"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:50:20.476952+01:00"
---

Problem: a Tender release recorded Habu REVISION 4ba3dfeb while the installed tree it was built with held a src/lib/date.f that 4ba3dfeb does not (Tender dot ad221876; the tree was in use 12-10 09:40 to 12-11 01:55, since removed). tools/install.f lines 23-29 and SETTLE (about 220-226): when jj gives no id, an install copies the root's REVISION, so a copy of an installed tree whose files were changed installs under the old id; and installed trees are writable (src/lib/date.f -rw-r--r--), so a write after install leaves REVISION naming other files (a 12-03 cp through a linked bin/hb.map overwrote an installed hb.map). Acceptance: an installed tree's REVISION names exactly the files it holds, or the tree has none and says why; shown by a test that changes a file of an installed tree and installs a copy of it. Depends: none. Claim: unassigned.
