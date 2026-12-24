---
title: Grow a request body without holding two copies
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:51:27.197251+01:00"
closed-at: "2026-12-26T16:17:10.785056+01:00"
---

Problem: a request body grows through BUF (BODY-APPEND src/lib/net/http-arena.f:359, APPEND-SPAN-RAW src/lib/byte-buffer.f:146), which doubles by allocating anew and copying, so old and new storage stand together: up to 2.67 times a large body just past a step (carl /tmp/carl-jerry-1224c.md item 3). BUF is machinery being replaced by VEC:vector<u8> (docs/design.md 'Machinery being replaced'). Acceptance: the request body is held in a VEC:vector<u8> whose growth never holds old and new storage together for a large body; peak memory of a large body measured before and after. Depends: none. Claim: unassigned.
