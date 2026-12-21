---
title: "Keep a completed CURL:PERFORM result when a halt is pending"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T21:45:38.581880+01:00"
---

Problem: curl.f PERFORM (~:3949, PERFORM-HALTED?) throws away a transfer's completed result when a halt is pending after the transfer ended (found by lane jb-modeltake, which makes NEXT-TAKE and AWAIT take a fully arrived answer before a halt). Acceptance: decide whether PERFORM returns a completed result and leaves the halt to its caller's next pause, as the takes now do; then make it so, with a test, or record why not. Depends: habu-book-a-fully-8d5c32ad. Claim: unassigned.
