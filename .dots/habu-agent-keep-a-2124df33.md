---
title: "AGENT: keep a long tool text's head and tail"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T09:40:19.260419+01:00"
---

Problem: AGENT's CAPPED keeps only a tool text's first TEXT-CAP bytes, so a long text loses its end, where a failed check's or run's error usually is. Codex (codex-rs utils/string truncate.rs) keeps head and tail, half each, with a note of what was cut between them. Acceptance: a tool text over TEXT-CAP keeps its head and its tail, each on a UTF-8 boundary, with a note between them saying how many bytes were cut; a test shows both ends kept. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-head-tail.
