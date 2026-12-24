---
title: "Keep the vocabulary test's log out of the checkout"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T07:49:32.941719+01:00"
closed-at: "2026-12-24T07:51:33.916965+01:00"
---

Problem: src/lib/vocabulary-test.f:36 ARTIFACT$ writes build/vocabulary-run.txt (RUN :386-387 makes build/ and empties it; LOG :96 appends a line per child) into the working directory whatever TMPDIR says, so a run leaves an untracked file in the checkout (review of kqyuwttskvwl 2026-12-24). Nothing reads the file. Acceptance: a vocabulary run writes nothing under the checkout; each child's line still reaches the run's output. Depends: none. Claim: unassigned.
