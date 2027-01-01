---
title: Check a program by loading it with hb --check
status: closed
priority: 2
issue-type: task
created-at: "2026-12-09T00:27:54.813683+01:00"
closed-at: "2027-01-01T21:10:58.213736+01:00"
blocks:
  - habu-know-which-words-673d7530
---

Goal: hb --check [--json] FILE loads a program, runs no word that acts, and reports verified, rejected or stopped; tools/check.f becomes its caller and loses its own reading of source, its run stage, --verify-only and --all-errors. Why: the second front end disagrees with the load. Acceptance: each program in the parent dot gets the load's record, code and place from a file, a required file and stdin; a check of every consumer entry file stops nowhere today's check did not, and under strace changes no file, starts no process and opens no connection; its time on tender/tenderd.f is reported beside today's. Depends: the fact that a word acts. Claim: unassigned.

Facts for its brief (2026-12-20): bare `hb --check` on an engine-provided file answers E-SEALED-PACKAGE, rc 70 (src/lib/fsm.f), where check.f answers E-ENGINE-PROVIDED; bare `hb --check` has no deadline and runs every non-acting step to its end; on Linux it rejects a Windows-only file at ?TARGET with E-TARGET, rc 70 (src/lib/com.f).
