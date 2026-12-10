---
title: "Export AGENT's TEXT-CAP"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T10:31:10.956447+01:00"
---

Problem: a tool that sizes its own text, such as Tender's builder's read, cannot name the most of a tool text AGENT keeps whole, since src/lib/net/agent.f keeps TEXT-CAP private, so the caller copies the number (review of Tender 2b8305d999ea, 2026-12-10). Acceptance: AGENT:TEXT-CAP is public with its comment; agent-test passes. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-cap.
