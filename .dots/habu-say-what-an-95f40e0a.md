---
title: Say what an atomic write could not publish
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:27:29.112697+01:00"
---

Problem: FS:ATOMIC-WRITE-FILE's failed rename (src/lib/fs-mutate.f ATOMIC-PUBLISH) throws E-FS-IO with no text of its own, so a caller's message says only E-FS-IO's generic text, with no path and no system reason (Tender's build-end refusal showed it, 2026-12-10, where a directory stood at the file's path). Acceptance: the failure names the target path and the system's reason (such as Is a directory), and a test shows it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/atomic-text.
