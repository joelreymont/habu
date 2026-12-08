---
title: Design allocating a record with its pointer fields set
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.795709+01:00"
---

Problem: once storage that starts zero is rejected for a type without a zero value (lane 3), a record with an always-set ^t field cannot be allocated by ARENA or HEAP NAME-NEW (73 declarations in 23 files), unless every such field becomes nullable and is tested at every read. Acceptance: a design of a NAME-NEW that takes the record's value, checked against MAKE's width limits on the records concerned, its public words proposed to Joel. Depends: none.
