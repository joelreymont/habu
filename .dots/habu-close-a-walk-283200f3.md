---
title: "Close a walk's descriptor when the next close fails"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:46:34.136316+01:00"
---

Problem: src/lib/fs-anchored.f: when a walk has opened its descriptor and closing the one before fails, A-SETTLE answers E-FS-IO and the opened descriptor is never closed, because A-CUR was already cleared (found by lane tx4a reading A-OPEN-AT and A-SETTLE). Acceptance: every descriptor a walk opens is closed on every outcome, shown by a test that makes the close fail and counts open descriptors. Depends: none. Claim: unassigned.
