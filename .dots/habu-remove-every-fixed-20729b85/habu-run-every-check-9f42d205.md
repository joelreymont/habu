---
title: Run every check lane on a task of its own
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.697069+01:00"
closed-at: "2026-12-04T15:46:32.057365+01:00"
---

Problem: tools/check-verify-core.f runs at most 12 lanes on 12 static tasks and lsp-references.f waves by REF-LANES. Acceptance: one task per lane, all at once; VERIFY-BATCH-WAVE-ADD ( -- ) and VERIFY-BATCH-WAVE-RUN ( ms -- ); a references request over more than 768 subjects answers as the serial path; VerifyLanes passes TLC. Depends: none. Claim: unassigned.
