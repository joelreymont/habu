---
title: "Read a VARIANT's R8 array in one word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T16:29:51.697407+01:00"
---

swai holds five private readers of the doubles in a VARIANT's one-dimensional VT_ARRAY|VT_R8 SAFEARRAY (swai dot SWAI-read-a-safearray-2977f63e). src/lib/com-variant.f gains one public word, beside ZERO-BASED? and the other VARIANT getters, that answers those doubles as a vector in a caller's allocator; callers keep their own type test (VT_ARRAY|VT_R8, ZERO-BASED?) and messages. Requested by swai (2026-12-20).
