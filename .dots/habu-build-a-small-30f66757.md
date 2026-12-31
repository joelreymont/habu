---
title: Build a small program from a warm root faster
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T13:58:37.132705+01:00"
---

Problem: a build of a one-line program whose objects are all cached takes 1.47 G instructions, about 0.2 to 0.4 s, and the test suite makes several hundred builds: file-objects alone 115, wasm-device 85. By samples, 13 percent is the linker's place-table probe (src/habu/linker.f SLOT-OTHER?) and 12 percent hashes objects. Acceptance: the work a warm build repeats for objects that did not change is gone, with the output byte-identical; the instructions of that build are stated before and after. Depends: none. Claim: unassigned.
