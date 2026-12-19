---
title: "Type host-threads' Windows thread calls"
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:08:00.995070+01:00"
---

Problem: on Windows at master (6df03b6b..266e95a7), every test that requires test/host-threads.f fails to load: host-threads.f:96 PIN's `QUERY-LIMITED 0 id OPEN-THREAD` is rejected with error[E-MISMATCH]: OPEN-THREAD takes u32 n u32; the stack holds n n n (OpenThread is declared ( u32 i32 u32 -- n ) at :61). Hit by src/lib/aio-test.f, src/lib/net/tcp4-test.f and src/lib/net/curl-test.f when hb.exe loads them on PULSAR (stuart's curl lane, 2026-12-19, log /tmp/stuart-curlwin/pulsar.log). host-threads.f last changed in 5a68223188b3, so a later checker change made the call fail. Acceptance: the cause found (the commit and whether the rule or the file is wrong), fixed there, and those three tests load on Windows.

Cause: commit 8b7a18c756cb ("Qualify the Habu test runner with explicit integer widths") stopped a computed `n` from passing into a `u32` input, as docs/forth-card.md:238-241 and docs/forth.md "Integer widening" (:1569-1572, table :1581) require. test/host-threads.f:96 passed PIN's local `id:n` into OpenThread's third `u32` input, so the checker is right and the file was wrong. Fixed in test/host-threads.f: PIN takes `( u32 -- ) {: id:u32 :}`, and PIN-BASE reads each id with `LE:U32@ >U32`; ADD-ID stores an id read with `LE:U32@` into its 8-byte slot with `LE:U64!`, so the slot's low 4 bytes hold the whole id. A windows-x86-64 build of a program requiring test/host-threads.f exits 70 with the E-MISMATCH at :96 before and 0 after; on PULSAR a cross-built hb.exe loads src/lib/net/tcp4-test.f and src/lib/net/curl-test.f past host-threads.f.
