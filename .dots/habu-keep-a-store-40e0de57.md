---
title: "Keep a store's width under a qualified name"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:44:51.493691+01:00"
---

Problem: a qualified call keeps its symbol but loses its intrinsic id (src/core/checker.f TOK-IDENTITY), also the ids that belong to the word under any name (ALIAS-CTL keeps them on an import). So with T2 a package that publicly exports BOOT:ptr-cell!, `: C4 ( u8 ^u8 -- ) T2:ptr-cell! ;` loads and would store 8 bytes through a byte pointer, where the bare import is rejected; a qualified `xt!` is rejected though the bare one is allowed. Only engine code can import the two, and none calls them qualified. Acceptance: a qualified call has the ids an alias keeps; the fixture that tests the bare import (test/fixtures/file-objects/build.f FACTS-IMPORT) tests the qualified one too. Depends: none. Claim: unassigned.
