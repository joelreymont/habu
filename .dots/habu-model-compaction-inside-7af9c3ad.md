---
title: "MODEL: compaction inside a chat request"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:55:56.520653+01:00"
---

Problem: OpenAI compacts inside an ordinary Responses request (context_management with a compact_threshold): a reply then holds a compaction item before its answer, and the item carries the earlier context, system text included, so the next request needs nothing before it. MODEL has no setter for it, and READ-TOOL refuses a reply holding a compaction item (E-RESPONSE). AGENT needs both to drop its own counting and /compact calls. Acceptance: a call can ask for compaction at an input-token threshold, which chat requests carry and count requests leave out; a tools reply or a content reply holding compaction items beside its answer is read, the items kept in its output. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/model-compact-at.
