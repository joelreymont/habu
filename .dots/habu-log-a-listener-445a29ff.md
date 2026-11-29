---
title: Log a listener that stops without a throw
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T06:42:45.893654+01:00"
---

Problem: src/lib/net/http.f's listener stops accepting with no log line when accept breaks (:855), when its accept poll ends cancelled or rejected (:924-925), or when its wake poll ends any way but ready (:896), so a server whose listener breaks goes quiet. Acceptance: each such stop writes one log line under http naming its cause before the listener leaves; a test makes one happen and sees the line. Depends: none. Claim: unassigned.
