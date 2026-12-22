---
title: Extract Habu words through one verified extractor
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.162244+01:00"
---

Problem: generated words come from LeanToHabu's #habu_word (55 words, 15 modules; checked by samples only) or from 42 modules' hand-written string renderers (unverified), and are pasted between LEAN GENERATED markers by hand. Acceptance: one extractor whose output is proved to mean its Lean definition against a Lean semantics of the Habu subset it emits, a tool that writes the regions, the check regenerate-and-compare; the subset covers what the renderers do; design by Fable (running, /tmp/jerry-bugs/design-verified-extraction.md). Depends: none. Claim: agent=jerry.
