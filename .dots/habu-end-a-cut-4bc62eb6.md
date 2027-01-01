---
title: End a cut HTTP/1.0 answer as a broken one
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.921077+01:00"
---

Problem: an answer written in pieces with no Content-Length to an HTTP/1.0 client ends at the connection's close, so one its handler's throw cut short looks whole: 65,536 of 70,005 bytes, a clean end of file, status 200. nginx speaks HTTP/1.0 to an upstream unless told otherwise, and passes it on as complete. src/lib/net/http.f CUT. Acceptance: the client sees a reset, so it can tell; HTTP:WRITE's comment drops its warning. A new TCP4 word needs its name from Joel. Depends: none. Claim: unassigned.
