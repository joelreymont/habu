---
title: "Delete the linker's header-store boundary rejection"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-18T21:52:26.082345+01:00"
closed-at: "2026-12-08T10:02:41.591197+01:00"
close-reason: no one shown to meet it
blocks:
  - habu-checked-src-reads-4f721c9b
---

Problem: src/habu/linker.f MARKED+ (:2446-2452, E-COMP-STATE at :2451) rejects a build's header store off a header boundary. A program file still stores into a header cell through a stepped pointer (`NULL-PTR DATA-VA + $2C48 +`), which habu-checked-src-reads-4f721c9b rejects. Acceptance: once no program file steps a pointer, the rejection and the code only it uses are gone, and the engine is a fixpoint. Depends: habu-checked-src-reads-4f721c9b. Claim: unassigned.
