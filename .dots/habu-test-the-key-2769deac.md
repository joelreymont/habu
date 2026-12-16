---
title: "Test the key an atomic write's sibling carries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T13:08:11.198332+01:00"
---

Problem: no test checks the key WRITE-RESERVE builds for FS:ATOMIC-WRITE-FILE, -WRITE-PRIVATE and -CREATE-PRIVATE (src/lib/fs-mutate.f, since 3b8714a3): if it hashed the prefix or the name as typed instead of FS:ATOMIC-TARGET's resolved last name, every test would pass while an owner following the header's rule would miss a killed write's leftovers. Acceptance: a test that keeps an atomic write's sibling alive (test/fs-atomic-faults.f's shim, or a body hook) and checks it begins with .tmp- and the SHA-256 hex of the destination's resolved last name, including through a final symlink, failing on a build that hashes the name as typed. Depends: none.
