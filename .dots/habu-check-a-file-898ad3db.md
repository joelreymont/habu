---
title: Check a file past a source-root move
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:04:38.169779+01:00"
---

Problem: Zen's server and job files (src/server/mcp.f, server.f, events.f, chat.f, credentials.f, view.f, src/jobs/worker.f, src/document/pdf-text.f) begin with `SOURCE-ROOT:ACTIVE-SOURCE drop drop SOURCE-ROOT:DIRNAME SOURCE-ROOT:DIRNAME SOURCE-ROOT:ROOT!` so their requires resolve from Zen's src. tools/check.f stops there with W-CHECK-STOPPED (src/core/checker.f CTL-ROOTS, tools/source-discovery.f SD-ROOT-MOVE?) and checks nothing after it in the file or any file that loads it, so no static check covers Zen's server. Acceptance: tools/check.f checks such a file whole, its requires resolved from the root the load sets; a root the check cannot know still stops it; no runtime check. Depends: none. Claim: unassigned.
