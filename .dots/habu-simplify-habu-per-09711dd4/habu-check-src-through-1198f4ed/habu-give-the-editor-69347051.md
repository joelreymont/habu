---
title: Give the editor its facts from hb --check
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:27:54.910128+01:00"
blocks:
  - habu-check-a-program-5bab20a5
---

Goal: the language server's diagnostics, completion, references and file graph come from hb --check's lines, and tools/source-discovery.f, tools/check-verify-child.f and tools/check-verify-child-lib.f are deleted. Acceptance: the sibling dots' programs that find a load name their entry file; tools/lsp-test-lib.f's suite passes; nothing in tools requires src/habu/verify-source.f. Depends: hb --check. Claim: unassigned.
