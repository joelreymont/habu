---
title: Move test/prop-test.f onto PROP
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.449014+01:00"
---

Problem: test/prop-test.f seeds from the clock (FRESH-SEED :54-55, used at :803), so the prop suite explores different inputs each run; its own LCG (:58-61) takes a bare mod, so 2 RND% alternates; its reducer only drops trailing tokens; its generator never draws unequal or dead if/else arms or non-empty loop bodies (only :386-391 reach those merges); it tests its own harness (:452-525, :753-793). Acceptance: the property runs under PROP:CHECK at a fixed seed with PROP's draws and reduction, its generator reaches unequal arms and loop bodies, and its own LCG, reducer and harness tests are gone. Depends: habu-reduce-failing-prop-1fce9b1c.
