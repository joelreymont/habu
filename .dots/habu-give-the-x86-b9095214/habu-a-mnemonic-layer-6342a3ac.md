---
title: A mnemonic layer for x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.149427+01:00"
---

Problem: x86-64 has no mnemonic layer: 3,099 src sites spell the sink (RAX RAX ASM-SINK ENC-TEST-RR), where arm64's mnem.f gives one word per mnemonic that encodes into A64ICODE's window. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: src/arch/x86-64/mnem.f gives one word per instruction form that encodes into X64CODE's sink; no src site outside the code layer names ASM-SINK; machine code bytes unchanged (byte-identical engine). Depends: none. Claim: unassigned.
