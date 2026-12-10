---
title: "Share the HTML encoding's text decoding with other readers"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:48:01.098715+01:00"
---

Problem: Zen's src/document/html.f keeps H-DECODES?, H-UNDECODED? and H-FALLBACK for read.f, eml.f and msg.f, copies of Habu html.f's private READ?, UNDECODED? and TENTATIVE's fallback, so one rule lives in two repositories (/tmp/stuart/html-habu/review-older.md item c). Acceptance: Habu's HTML package exports HTML:DECODE, which decodes bytes under a label as HTML:OPEN decodes a page that declares no encoding in itself, with tests; Zen then uses it (zen dot). Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/html-decode.
