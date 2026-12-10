---
title: Add LOCATE and WHERE to Habu
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:58.610902+01:00"
---

Problem: Joel 2026-12-10 ('we should have the same words' as SwiftForth's manual, relayed by norbert): about half of all worker calls go to finding and reading code by slices and searches; one LOCATE or WHERE replaces several. Acceptance: LOCATE <name> shows each definition's file, line numbers, the comment above it, the definition and the lines after it; WHERE <name> lists the definition and every line that uses the word, file:line:text each; both global words in hb's REPL and one-line commands (hb --load tools/locate.f -- NAME, tools/where.f); on any tree, the working directory's, reading its current files with the shared lexer (LINT-LEX), packages, sections and using tracked so a qualified name finds only its own; the engine's tree searched when the working tree defines the word nowhere; no record, image or map change; docs/architecture.md says source navigation reads source lexically and why. Depends: none. Claim: unassigned.
