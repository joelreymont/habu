---
title: Extract Habu words through one verified extractor
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.162244+01:00"
---

Problem: generated words come from LeanToHabu's #habu_word (55 words, 15 modules; checked by samples only) or from 42 modules' hand-written string renderers (unverified), and are pasted between LEAN GENERATED markers by hand. Acceptance: every generated region is printed only from a kernel-checked certificate (a program in a Lean model of the Habu subset, its Lean definition, a proof that running one equals the other), from the derived route (#habu_word, its 50 sites unchanged) or the adopted route (existing text, bytes unchanged); one Habu tool under tools/ checks (regenerate, axiom audit, byte compare) and rewrites the regions, run before an install; regions still printed from strings are a list in the tool that only shrinks; a generated conformance test checks the model's primitives on arm64, x86-64 and Wasm; one Lean toolchain (4.37). Names (the user, 2026-12-22): the certificate type Habu.Certified, the region command #habu_region, the reader command #habu_adopt, the tool tools/lean-regions.f; its rewrite flag's name is not yet approved. Depends: none. Claim: agent=jerry.
