---
title: An i64 reaches a u8 input through any word declared n
status: active
priority: 1
issue-type: task
created-at: "2026-11-10T13:32:12.588988+02:00"
---

Problem: a value fetched from a raw `variable` or `create` cell passes as any scalar, so it carries a wide value to a narrow input: `: U8C ( u8 -- ) . ;`, `: X ( n -- ) V ! ;`, `: Y ( -- ) V @ U8C ;`, `300 X Y` prints 300, and `: F ( -- bool ) V @ ;` loads. And `c,` takes `n` where `c!` takes `u8`, so `300 c,` from an `n` stores another byte without a word. Everywhere else `n` no longer reaches a narrower type.

Cause: RAW-OK? (src/core/checker.f) admits every plain scalar for the var a raw cell's `@` yields; `c,`'s row in src/habu/prims.f says PE-N.

Acceptance: a raw cell's `@` gives `n`, so U8C above is rejected at its call and a conversion passes; a byte fetched with `c@` from a raw buffer stays `u8`; `c,` takes what `c!` takes, and a literal that fits passes; each is a test through the load. The repositories it reaches are counted first (the lead decides by the count), and those changes reach programs in one install.

Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-rawfetch.
