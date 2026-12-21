---
title: Refuse a write open of a directory on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:13:46.979320+01:00"
---

Problem: on Windows OS-FILE:OPEN-ERRNO of a directory with O_WRONLY succeeds (a handle) where Linux answers EISDIR: OPEN-CORE diverges from its POSIX twin (found by lane jb-realpath writing its test). Acceptance: a write open of a directory fails EISDIR on Windows as on Linux; a test on both. Depends: none. Claim: unassigned.
