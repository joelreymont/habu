---
title: "Pin the help of a DEFTYPE with a bad base"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T23:18:47.653702+01:00"
---

Problem: test/deftype-suite.f has no case for two rejected bases, so their records can fall back to a STRUCTURE field's help unseen:

- `DEFTYPE path path`: "type cannot recursively name its owner", with help "name as the base one type declared before this declaration…".
- `DEFTYPE dtq a`: "unknown type", with the same help.

Acceptance: test/deftype-suite.f pins the message and the help of both, and passes.

Depends: none. Claim: unassigned.
