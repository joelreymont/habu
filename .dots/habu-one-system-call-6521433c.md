---
title: One system call per batch of page writes
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T19:28:22.965979+01:00"
---

Problem: the store writes each page with its own two system calls under Zen's writer (carl, /tmp/carl-jerry-json/README.md). Acceptance: a commit's pages go out in fewer calls (vectored or coalesced) with the same bytes and sync order; measured before and after. Depends: none. Claim: unassigned.
