---
title: "Mark COMPILE-READS:MISS keep-call once hb knows it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:40:05.239766+01:00"
---

Problem: src/core/compile-reads.f MISS ends in a trailing `exit` so it stays a call (its header says each of FILE+, LFILE+, ENV+, NAMED+ and MISS stays a call so a program that records nothing may skip it); the declared marker keep-call replaces that idiom, but an engine without the keyword cannot build a tree whose engine source uses it. Acceptance: once the installed hb knows keep-call, MISS is marked keep-call with no trailing `exit`, its comment says so, and link-place passes. Depends: the install that carries keep-call.
