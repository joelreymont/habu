---
title: Properties for the HTTP grammar and framing
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.364233+01:00"
---

Problem: http-test checks chunk-size lines, Host values and content-length framing by hand-picked lines only (the chunk-size line accepted ';x' as the last chunk until ef8ff0c3). Acceptance: generated chunk-size lines, Host values (RFC 3986 3.2.2) and content-length framings with the smallest legal buffer, each answered as a grammar built in the test says. Depends: none.
