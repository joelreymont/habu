---
title: "Document the memory order of Habu's atomic words"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T18:19:13.139283+01:00"
---

Problem: docs/forth.md names atomic@, atomic!, atomic-add and atomic-cas and their alignment, but never says what order they give a reader on another thread; Tender's runner had to guess whether a plain store before atomic-add is seen by a reader that atomic@s the count (2026-12-11), and test/code-dump-arm64.f shows LDAR, STLR and LDADDAL, so an order exists but is unstated. Acceptance: forth.md states, per atomic word and per target (arm64, x86-64), the order it gives, as the generated code shows it, and what a plain @ or ! beside it may be reordered with; forth-card.md points to it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-atomicdoc.
