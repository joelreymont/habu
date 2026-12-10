---
title: Add LOCATE and WHERE to Habu
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:58.610902+01:00"
---

Problem: Joel 2026-12-10 ('we should have the same words' as SwiftForth's manual, relayed by norbert): about half of all worker calls go to finding and reading code by slices and searches; one LOCATE or WHERE replaces several. Acceptance: LOCATE <name> shows the word's source (its file, line numbers and definition, and the lines after it, as SwiftForth shows) and WHERE <name> lists every place the word is used, file:line each; both sit next to XREF, SEE and WORDS in src/habu/xref.f, work from the hb REPL and as a one-line command an agent runs (hb --load tools/locate.f -- NAME, and the same for WHERE), on any tree including a workspace's, built on the source index the language server keeps (tools/lsp-source-index.f). Depends: none. Claim: unassigned.
