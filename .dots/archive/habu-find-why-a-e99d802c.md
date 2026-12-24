---
title: "Find why a root switch rewrites app-end.f's object"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T07:02:23.976968+01:00"
closed-at: "2026-12-24T07:25:26.331992+01:00"
---

Problem: in test/file-objects.f's combined sequence build, the parts-root switch (SEQ2, SEQ4) rewrites src/habu/app-end.f's object while the stale-root switch (SEQ3) does not; app-end.f loads after the program and none of its inputs changed, so the rewrite may be needless recompiling in the linker (fobj lane report 2026-12-24; the test's OUTSIDE leaves app-end.f out to pass). Acceptance: the cause found and fixed so a warm build rewrites no object whose inputs are unchanged, and OUTSIDE no longer exempts app-end.f; or the rewrite shown required by an input that changed, stated beside OUTSIDE. Depends: none. Claim: unassigned.
