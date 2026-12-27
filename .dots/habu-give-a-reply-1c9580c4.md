---
title: "Give a reply's buffers back before the next request waits"
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T11:46:22.816087+01:00"
---

Problem: a chat keeps the finished reply's buffers while its next request waits for the model: MODEL's journal record buffer (16 KB for a reply of 4,000 bytes, 62 KB for 16,000), its response buffer (8, 32) and its content buffer (4, 16). NARROW-CHUNK (src/lib/net/model.f:4705) gives back only the chunk buffer. A second chat of one task holds 110,884, 158,573 and 260,242 bytes after replies of 2, 4,000 and 16,000 bytes, where the first holds 93 KB for each: /tmp/carl-wave/callbench/wait/hold-model.f (run by holdm.sh; it loads one helper of Zen's tests, an in-memory key store). Zen charges each waiting call for what it needs and is 37 to 75 KB over at the second wait. Acceptance: the second chat holds no more than the first plus its own request, whatever the reply's length; a call's speed as before. Depends: none. Claim: unassigned.
