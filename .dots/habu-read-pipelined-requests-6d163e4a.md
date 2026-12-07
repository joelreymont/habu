---
title: Read pipelined requests without moving the window
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:43:29.250342+01:00"
---

Problem: src/lib/net/http.f READ-REQUEST moves what is left of a connection's input window to its start before every request (http-request.f COMPACT), so a window full of small pipelined requests costs window size squared over request size in copied bytes: about 13 GB for 1 MiB of 40-byte requests once HTTP:HEAD-CAP! allows such a window, for one megabyte sent. Acceptance: the bytes copied for a window of pipelined requests are at most a fixed multiple of the bytes received, whatever the head limit, and every request is answered as before. Depends: none. Claim: unassigned.
