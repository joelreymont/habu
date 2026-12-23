---
title: "Let concurrent engine builds share hb's end file"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.234588+01:00"
---

Problem: hb's own end file has a fixed name, <out>/hb-build/<target>/end.f (tools/hb-build-core.f ENGINE-END! :343), so two hb builds of one tree in one out root that both replace an outdated end.f can stop each other with "changed while it was read". Acceptance: two concurrent engine builds in one out root both succeed, with no end file left behind without bound. Depends: none. Claim: unassigned.
