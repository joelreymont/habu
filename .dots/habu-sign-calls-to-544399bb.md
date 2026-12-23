---
title: "Sign calls to a subscriber's webhook"
status: active
priority: 2
issue-type: task
created-at: "2026-12-23T21:09:17.377956+01:00"
---

Problem: ChatGPT takes a server's MCP events by webhook, each call signed as Standard Webhooks says and the address first proven with a signed challenge (https://developers.openai.com/plugins/build/mcp-events). Zen's src/server/callback.f makes such calls unsigned and only for itself, so Tender, which is to send events (Tender dot Tender-tell-chatgpt-when-173e367f), would have to write them again. Acceptance: src/lib/net/webhook.f, package WEBHOOK (name: Joel, 2026-12-23), verifies an address and delivers an event, signed, to public addresses only, and any server can use it. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-webhook.
