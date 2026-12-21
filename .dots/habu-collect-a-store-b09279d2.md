---
title: "Collect a store's garbage off the writer turn"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T22:22:15.088774+01:00"
---

Problem: RECLAIM copies and verifies the live tree holding the writer (462 ms median, 1,467 ms max per reclaim) (carl). Design H2 in /tmp/carl-wcdz/design.md: a private walker over two roots visits only keys whose entry differs; the collector copies and verifies the snapshot with no turn, replays changes since into the shadow with no turn, then takes the turn only to replay the remainder, commit the shadow and publish the selector; LEAN GENERATED words change in lean-habu first. Acceptance: a reclaim holds the writer only for the writes made during its replay, measured; any coordinating machine has a spec checked by TLC. Depends: habu-group-commit-a-7454f93b. Claim: jerry.
