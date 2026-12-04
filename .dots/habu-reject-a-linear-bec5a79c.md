---
title: Reject a linear store through a closed pointer as a memory move
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T19:22:29.412465+01:00"
---

Problem: /tmp/carl-o2/o3.f (: S3 ( prbtok ^prbtok -- ) ! ;) is E-LINEAR-DROP at !, while the same store through an open pointee is E-LINEAR-MEMORY: the closed linear pointee takes no memory check, so the step's lost value reads as a drop. Acceptance: o3.f and its @ counterpart are E-LINEAR-MEMORY at the token, in a test. Depends: none. Claim: unassigned.
