---
title: Wait on any number of Windows pipes in one task
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.967076+01:00"
---

Problem: src/lib/aio/windows.f:71 SLOT-MAX 63 (MAXIMUM_WAIT_OBJECTS less the wake event) still caps the pipes one task waits on, though dot habu-wait-on-any-866b9482 closed. Acceptance: one task waits on any number of pipes; the Windows aio tests pass on pulsar with more than 64. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-winaio
