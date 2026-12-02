---
title: "Run gate evaluations through SUBJECT:RUN"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:21:35.987356+01:00"
---

Problem: test/gate-common-lib.f GE-EVAL-FORK-CAPTURE (:321-359) is a second copy of src/lib/test/subject.f RUN (fork, dup2 the capture pipes, evaluate-closed a counted source, the growing capture loop), differing in that its child keeps the pipes' read ends open, skips REJECTION:BUFFER-OFF and dies with the raw throw code where RUN's child goes through ERROR:TOP-LEVEL. Acceptance: the gate's evaluations run through SUBJECT:RUN, the GE-EVAL-* fork words are deleted, and every gate test expects what it expected before or the difference is reported. Depends: none. Claim: unassigned.
