---
title: "Spawn a child in the caller's process group"
status: open
priority: 2
issue-type: task
created-at: "2026-11-17T07:23:10.690762+01:00"
---

Problem: kiba's login spawns its child in a group of its own, so Ctrl-C misses a child such as systemctl or journalctl run with the terminal, and a child that reads the terminal from a background group stops (SIGTTIN) while PROCESS:WAIT never returns (bob's /tmp/bob-habu-spawn-group.md and .f). Acceptance: kiba's login (sw-run.f RUN-STAGED) spawns through PROCESS:WITH-CALLER. Depends: none. Claim: unassigned.
