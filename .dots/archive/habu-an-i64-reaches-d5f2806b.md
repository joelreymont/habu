---
title: An i64 reaches a u8 input through any word declared n
status: closed
priority: 1
issue-type: task
created-at: "2026-11-10T13:32:12.588988+02:00"
closed-at: "2027-01-02T12:22:04.451553+01:00"
---

Problem: a value fetched from a raw `variable` or `create` cell passes as any scalar, so it carries a wide value to a narrow input: `: U8C ( u8 -- ) . ;`, `: X ( n -- ) V ! ;`, `: Y ( -- ) V @ U8C ;`, `300 X Y` prints 300. And `c,` takes `n` where `c!` takes `u8`, so `300 c,` from an `n` stores another byte without a word.

Acceptance: a raw cell's `@` is rejected at a u8, char, u16, u32 or addr input, also after `constant` or a `does>` body carried it, and a conversion passes; a byte fetched with `c@` from a raw buffer stays `u8`; `c,` takes what `c!` takes, and a literal that fits passes; each is a test through the load. `@` into bool, i64 and a role stays as it is. Installed only once the consumers' places are fixed on their mains: Tender tenderd/questions.f:827, :944, :1489; Zen test/chain.f:911, src/engine/rdf.f:519, src/document/glyph-list.f:61; Maki src/storage.f:66.

Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-rawfetch.
