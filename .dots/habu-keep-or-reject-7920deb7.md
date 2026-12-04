---
title: Keep or reject build-time DYNAMIC-BUFFER contents at a save
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:45:55.979772+01:00"
---

Problem: a save writes every DYNAMIC-BUFFER record released (src/core/dynamic-storage.f:6-10), while plain variables keep their values (docs/architecture.md:170), so top-level code that fills a buffer and counts it builds a program whose count says entries exist in an empty buffer (reproducer /tmp/jerry-kai/bph/rep.f: seam and count survive, buffer at 0, E-MEMORY-FAULT). The card's 'release before an image save' is not enforced. Acceptance: a program build never saves a count beside a silently emptied buffer: either the save rejects a buffer the program left reserved, at the place it was reserved, or the program's build-time buffer contents are saved; chosen from a census of which records are live at the save in the engine build and each consumer build. Depends: none. Claim: unassigned.
