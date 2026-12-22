---
title: Share one halt-aware wait list
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T16:27:20.053212+01:00"
closed-at: "2026-12-22T17:44:03.729642+01:00"
---

Problem: the waiter record and PARK, UNPARK, WOKEN and AWAIT's loop are copied word for word in src/lib/net/bearer.f and src/lib/net/web-session.f (halt-aware wait change, review 2026-12-22). Acceptance (norbert's ruling on the TLC request, 2026-12-22): one copy in bearer.f's private section, the list and its lock as arguments, taken by web-session.f with EXPORT as it takes others; the waiter record is the public opaque type BEARER:waiter (Joel 2026-12-22, interview: "BEARER:waiter (Recommended)"; a private type cannot be named from web-session.f), no other public word; db.f's AWAIT stays as it is (its waiter is granted first come, first served). Depends: none; folded into the halt-aware wait change (jb-haltwait). Claim: agent=jerry workspace=.jj-ws.noindex/jb-haltwait.
