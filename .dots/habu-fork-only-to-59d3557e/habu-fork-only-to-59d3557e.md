---
title: Fork only to exec
status: open
priority: 1
issue-type: task
created-at: "2026-10-28T19:04:35.597440+02:00"
---

Goal: Habu forks only to exec (Joel; "Delete it", 2026-12-09). Problem: src/lib/fork-child.f is empty, and stays only because an engine whose own file list names it cannot build a tree without it. Acceptance: once an engine whose list lacks it is installed on every host, the file is gone. Depends: that install. Claim: unassigned.
