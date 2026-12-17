---
title: Count constants and loop limits tier 0 rebuilds in loops
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.276515+01:00"
---

Problem: HIDX-FOLD$ costs 18 instructions a byte over 4.35M bytes on the Zen load, of which the FNV prime rebuilt by mov/movk and the do-loop limit reloaded from the loop stack (2 loads) are repeated every byte (profile /tmp/jb-prof29/out top10.tsv). Acceptance: exact counts on the Zen load of the instructions tier 0 on arm64 spends rebuilding a wide literal or reloading a counted loop's limit or index inside a leaf loop that already holds it, per word for the top 60, measured as /tmp/jb-addrcnt measured addresses; the dot then states the change or is dropped. Depends: none.
