---
title: Ask a served store for many keys at once
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T20:08:40.035053+02:00"
---

Problem: a client attached to a served store asks for scattered rows one after another, each key's pages in trips of their own. With fetches of 64 KiB, Maki's first edit of a design with 2,100 parts still makes 259 round trips where 3,969 were, 0.54 s at 1 ms (Maki on prod1, its Zen on zen1): 161 in BYTES-RANGES, 51 in ROOTS-AT and 41 in BUILT-AT, each of which knows its keys before it asks. Acceptance: a caller that knows its keys asks for all of them at once, a few trips per tree level, the trips of that edit counted before and after at 1 ms, and no slower on a unix socket. A public word, if one is needed, goes to Joel first. Depends: none. Claim: unassigned.
