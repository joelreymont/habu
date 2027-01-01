---
title: Accept a definition inside a structure body
status: closed
priority: 2
issue-type: task
created-at: "2026-12-21T00:50:35.192823+01:00"
closed-at: "2027-01-01T21:18:04.728001+01:00"
---

Problem: BEGIN-STRUCTURE QC : QCW ( -- ) ; ... and BEGIN-STRUCTURE QC variable QVV ... are rejected E-UNDEFINED at the name by tools/check.f --verify-only while the run accepts them; on master too (structure-body resolution lane, 2026-12-21). Acceptance: check.f accepts a definer keyword inside a structure body as the run does (the structure scanner hands a definer to the same handling top level gives it), with a test failing before. Depends: none. Claim: unassigned.
