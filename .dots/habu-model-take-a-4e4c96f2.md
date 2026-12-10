---
title: "MODEL: take a commentary message beside a tool call"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:55:17.742790+01:00"
---

Problem: READ-TOOL in src/lib/net/model.f throws E-RESPONSE for any message in a reply to a request with tools, also when the reply holds a valid function call, while OpenAI documents messages of phase commentary as preambles before tool calls and gpt-6.1-terra sent one in a live fetcher build (2026-12-10), so such a reply ends an agent's run. Acceptance: a whole reply of commentary messages and one function call gives its call, and AGENT sends the messages back in order with the other output items. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/tool-message.
