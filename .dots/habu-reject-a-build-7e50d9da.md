---
title: Reject a build whose top-level code runs MAIN
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:45:55.931348+01:00"
---

Problem: hb-build runs a source's top-level code once at build time (tools/hb-build.f:5-7) with cwd the Habu root, then names global MAIN the entry. A source whose top level also calls MAIN (dots tests/probe.f:99) runs the whole program at build time: it wrote a .dots into the installed tree, and the built program then starts with that run's state (a count saved, its DYNAMIC-BUFFER saved released: E-MEMORY-FAULT at 0, reproducer /tmp/jerry-kai/bph/rep.f). Nothing rejects it. Acceptance: under hb-build, a top-level token that runs the global entry is rejected at its place with the fix (define the entry only; hb --load runs it with a top-level call); hb --load is unchanged; no consumer build entry is rejected. Depends: none. Claim: unassigned.
