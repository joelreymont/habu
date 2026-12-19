---
title: "Build the store's standby"
status: open
priority: 4
issue-type: task
created-at: "2026-12-18T19:31:51.035570+01:00"
---

Problem: Joel chose a standby node that can take over, with the recovery point 'no acknowledged commit is lost when a node or its disk is' (Zen docs/nopg/store.md, Decisions); DB's COMMIT (src/lib/db.f) acknowledges once pages and root are synced on the one local disk, so losing that disk loses every commit. Moved from Zen's zen-build-the-native-949e9ead with the store (phil, 2026-12-18). Acceptance: a commit is acknowledged only once a standby on another node holds its pages and root durable, in commit order; the standby takes over under a newer generation so two primaries never acknowledge; what declares the primary gone is designed, with a TLA+ spec TLC checks (norbert); a test kills the primary or removes its disk after an acknowledged commit and the standby serves it. Before prod1 holds any data only in the native store, all of this must exist and run there. Depends: none. Later: Joel, 2026-12-19, asked how many machines hold prod1's store and which holds its standby: "one machine for now", "nonstandby for now". Design: maki tim/.out/lane/standby-design.md and standby-addendum.md. Claim: unassigned.
