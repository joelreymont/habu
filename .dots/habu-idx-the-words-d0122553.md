---
title: Index the words after a structure in index mode
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:52:11.429602+01:00"
---

Problem: in index mode (the LSP's SOURCE-INDEX-BUF-IN-SCOPE, tools/check-verify-child.f --index) TOP-DEFINER? (src/habu/verify-source.f:4582) is false for BEGIN-STRUCTURE, which TICK-NATIVE-DEFINER? (:2093) does not list, so the walk ends at the file's first structure and nothing after it is indexed: ': IXA ... ; BEGIN-STRUCTURE IXS CELL +FIELD IXS.A END-STRUCTURE : IXB ... ;' indexes IXA only, on master and installed (structure-body lane, 2026-12-21). Engine files with structures (src/lib/task.f, aio.f, src/habu/task-abi.f, src/core/structures.f) lose their later words. Acceptance: index mode walks a structure body (its fields indexed) and the words after it, as compose mode does; an LSP case locating a word defined after a structure, failing before. Depends: none. Claim: unassigned.
