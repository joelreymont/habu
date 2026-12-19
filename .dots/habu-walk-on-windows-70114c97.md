---
title: Walk `..` on Windows as Linux does
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T23:37:50.214363+01:00"
---

Every Windows path row (rows.f FULL-PATH,) and OS-FILE's >VERBATIM (windows.f:455) make a path full by collapsing its `..` by name against its base (rows.f COLLAPSE,, windows.f COLLAPSE) before anything is looked up. Linux walks each component first: `file/../x` is ENOTDIR and `missing/../x` is ENOENT on Linux (observed with x a 256-byte name, 2026-12-19), while Windows looks x up in the working directory. Inferred, not observed: `dlink/../x` is beside the link's target on Linux and beside the link on Windows. Acceptance: a `..` after a file, a missing folder or a link answers what Linux answers in every path row and OS-FILE word, with tests in os-file/windows-test.f on PULSAR.
