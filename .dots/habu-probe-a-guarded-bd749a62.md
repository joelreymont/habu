---
title: "Probe a guarded column from a walk's object"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:21:29.963416+01:00"
---

Problem: a walk step that starts from the object end of a source whose object is a guarded spread compares CASE WHEN guard THEN o_ref END with the start, which no index on o_ref serves; the guard as a conjunct beside the bare column would. Acceptance: such a step writes the guard and the bare column and probes the index, answers unchanged, no Zen corpus statement reads more. Depends: none.
