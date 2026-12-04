---
title: Say how an absolute require picks its root
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T16:27:53.676763+01:00"
---

Problem: docs/forth.md 'Source roots' says absolute paths bypass the search, but src/core/include.f ABS-OWNER (:1546) gives an absolute require the first of the current, engine or cwd root that contains the file, so a tree placed inside the Habu tree resolves its ../ requires from Habu's root. Acceptance: the section states the rule ABS-OWNER applies. Depends: none. Claim: unassigned.
