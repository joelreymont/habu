---
title: Reduce failing property cases
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:01.710709+01:00"
---

Problem: src/lib/property.f has draws and a seed but no runner: each test writes its own loop, a failure prints no seed or case, and nothing reduces a failing case; DECIMAL (src/lib/decimal.f) has hand-picked cases only. Joel 2026-12-01: "we should have prop testing in habu. use it to test bignums", "bring PROP to Rust and other prop testing standards, with shrinking"; names PROP:CHECK, PROP:NOTE approved; seed: "use config structures and constants". Acceptance: PROP:CHECK ( ^PROP:config [ -- bool ] -- bool ) runs config count cases from config seed, reduces a failing case by deleting and lowering recorded draws, reports the case number, seed and NOTE text, and a config with the reported seed fails at case 1 with the same form; RND/RND% draw the same stream outside CHECK; decimal-test.f holds text, sum and same properties. Depends: none.
