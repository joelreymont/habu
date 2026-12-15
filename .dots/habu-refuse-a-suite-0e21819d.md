---
title: Refuse a suite run whose engine was not built from the checkout
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:41:49.872526+01:00"
---

Problem: test/run.f spawns whatever bin/hb the checkout holds and never checks it was built from that tree, so a stale engine reads as a test failure: a run of master@origin 8986464b's tests with bin/hb from f8dd3a4d failed signature-nesting's store-over-type case every time (/tmp/jb-signest), and was taken for a load-dependent failure. The engine embeds its source revision. Acceptance (Joel 2026-12-15, interview: build the fingerprint): each engine build embeds a SHA-256 digest of the path and bytes of every source file it read, with the list of those paths; `hb --sources` prints the digest then one path per line; test/run.f, before any suite, runs `bin/hb --sources`, re-hashes those paths in the checkout and stops with a message naming the engine's digest and the checkout's when they differ (an uncommitted edit counts, a commit or rebase over identical files does not); `--any-engine` before the suite names skips the check for a deliberate cross-engine run; a test shows the stop and the skip; stage 3 = stage 4 still holds; every suite still runs with a matching engine. Depends: none.
