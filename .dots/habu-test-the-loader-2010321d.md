---
title: "Test the loader's remaining rejections and scopes"
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T16:53:28.699666+02:00"
---

Problem: five behaviours of the loader (src/core/include.f) have no test found for them. (1) `hb missing.f` exits 70 with E-MISSING-SOURCE and the path (RUN-PROGRAM, :2813); NAMED-MISSING (test/diag-position-test.f:3070) covers --load and the check only. (2) SOURCE-ROOT:ROOT! inside a SOURCE-ROOT:WITH body: the end of WITH restores the caller's root. (3) WITH-BYTES (:2849) and WITH-SUPPLIED (:2866) called by a word during a build are rejected by name. (4) A file whose top level says `provided` builds, and builds again linked from its object. (5) During a build, a word's `provided` and a word's `required` of a file already loaded are both rejected with E-SOURCE-ROOT naming the word and the path; test/file-objects.f:727 covers a word's `provided` only. No defect is known. Acceptance: each has a case that fails when the behaviour is removed, in test/diag-position-test.f, test/source-root-test.f or test/file-objects.f; the case for (4) shows that the second build linked the object. Depends: none. Claim: unassigned.
