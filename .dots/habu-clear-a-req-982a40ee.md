---
title: "Clear a request's route before its buffers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:33:39.598058+01:00"
---

Problem: SLOT-RESET (src/lib/net/http-arena.f) calls MAKE-ANSWER, which allocates and can throw, before it clears CONN-ROUTE-AT, CONN-STATUS, CONN-ID-U and the header and segment counts, so after a failed remake the access line SERVE-ONE writes names the request before it; and no enabled test reaches READ-FAULT's 500 with Connection: close (src/lib/net/http.f), since READ-FAULT-CASE in src/lib/net/http-test.f is off and calls deleted words. Acceptance: every cell of the request is cleared before anything that can throw; a test in which an allocation fails while a request is read shows the answer (500 and close, or the silent close when the answer buffers are missing) and an access line that names no other request; the disabled case is deleted. Depends: none. Claim: unassigned.
