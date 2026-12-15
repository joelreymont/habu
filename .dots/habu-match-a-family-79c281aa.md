---
title: "Match a family's cut roots to its member roots"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:38:29.117996+01:00"
---

Problem: the cast walks' family cut walks a family's arguments at the signs TFAM-SLOT-REACH answers (SCH-REACH over DECL-ROOTS-OR, which for a SUM-NAMED-PAYLOAD? family walks every field, src/core/type-family.f near :1894-1910), while MEMBERS-BUILD walks each variant's slice (SUMV-PAY-ROOT near :1633-1638, :4597-4600); if a field lies in no slice, the cut over-reaches, and a walk that meets the cut first could reach an argument at BOTH without ARG and hit a region atom where a walk that meets the members first would not, so the answer depends on visit order (found by the adversarial review of habu-spread-a-stored-7cf0bd4e's design; not reproduced). Acceptance: the two root sets are shown equal for every family shape from the code, or a program whose verdict depends on the mismatch is built and the two are made one set at the cause, with a test that fails on master; every other verdict unchanged on the 9351 programs; the nine suites pass. Depends: none.
