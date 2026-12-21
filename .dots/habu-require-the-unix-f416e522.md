---
title: "Require the unix socket's own directory to be owner-only"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:06:00.981561+01:00"
---

Problem: HTTP serves a socket placed directly in a sticky directory others can write, and keeps OWNED-LOCK and FOREIGN-LOCK (src/lib/net/http.f ~1194-1219) only to defend the lock file there; no caller does that (Zen's gate forbids it, tests use 0700) and FOREIGN-LOCK has no test (the unix route's Fable review, via tim). Lead's decision: cut it. Acceptance: SAFE-DIRS rejects group or other write on the socket's own directory, while group or other read and search still pass (Zen's RuntimeDirectory=zen at 0750, which clients reach through its group, tim 2026-12-21), keeping the sticky rule for its ancestors (/tmp); OWNED-LOCK, FOREIGN-LOCK and the sticky-directory-served case are deleted; the rejection names the directory and the fix. Depends: none. Claim: unassigned.
