---
title: Refuse a suite run whose engine was not built from the checkout
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:41:49.872526+01:00"
---

Problem: test/run.f spawns whatever bin/hb the checkout holds and never checks it was built from that tree, so a stale engine reads as a test failure: a run of master@origin 8986464b's tests with bin/hb from f8dd3a4d failed signature-nesting's store-over-type case every time (/tmp/jb-signest), and was taken for a load-dependent failure. The engine embeds its source revision. Acceptance: test/run.f compares the engine's embedded source revision (or a build id of the tree's sources) with the checkout before it runs any suite and stops with a message naming both when they differ, unless told otherwise for a deliberate cross-engine run; a test shows the stop; every suite still runs with a matching engine. Depends: none.
