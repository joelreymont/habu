---
title: An element access costs two calls and a frame
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.415900+01:00"
---

Problem: Maki (tim): every DYNAMIC-BUFFER or TYPED-BUFFER element access calls the child word, which calls ELEMENT with a locals frame (2.5 s of a 10.5 s viewer profile); a hand-inlined access runs 5x faster. Acceptance: an element access compiles to load, multiply and add with no call, on every target; warm builds equal cold. Depends: none.
