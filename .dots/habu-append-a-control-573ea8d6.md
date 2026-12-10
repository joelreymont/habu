---
title: Append a control record without copying fields forward
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:22.161027+01:00"
---

Problem: in the Zen load NORET holds 2,300 KB because each append copies the previous record's fields forward. Acceptance: an append writes only what changed; NORET owned resident on the Zen load falls, same output. Depends: none. Claim: unassigned.
