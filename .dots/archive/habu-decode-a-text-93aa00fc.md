---
title: Decode a text in parts
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T13:58:37.117655+01:00"
closed-at: "2026-12-31T14:06:31.480680+01:00"
---

Problem: src/lib/encoding.f DECODE takes a text whole, so a text file, a mail body or a page in windows-1252, Shift-JIS or UTF-16 is held whole to be decoded, and a character cut by a buffer's end is an error (carl, for Zen's readers). Acceptance: a text given in parts cut anywhere decodes to the bytes DECODE makes of it whole, with the same rejection, in every encoding, holding at most the character a cut leaves. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-decpart.
