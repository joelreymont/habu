---
title: "Give a model call's reply buffers back as they empty"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T06:50:41.581859+01:00"
closed-at: "2027-01-01T06:51:26.675777+01:00"
---

Problem: while a streamed reply's text is read a model call holds about 180 KB more than while it waits, as an event that carries the whole response stands in libcurl's block (src/lib/net/curl.f), the chunk, the decoder's line and body (src/lib/net/event-stream.f) and the reply (src/lib/net/model.f) at once, each keeping the room its largest event took until the call settles. Acceptance: a field's value never passes through the decoder's line, each of these buffers gives back the room a large event took once it empties, an event of text allocates nothing in the decoder, and a stream reads no slower. Depends: none. Claim: unassigned.
