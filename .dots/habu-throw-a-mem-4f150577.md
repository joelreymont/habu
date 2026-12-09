---
title: Throw a memory fault for a jump from Habu code to no code
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:01:55.547309+01:00"
---

Problem: `TYPED-VARIABLE V [ -- ]  : R ( -- ) V @ execute ;  R` dies by SIGSEGV with a register dump (rc 139): crash.f's case 2 and linux-x86-64/boot.f's row 2 take a fetch (pc = fault address) as foreign code, though a load through a bad address in the same word throws E-MEMORY-FAULT. A check that skipped the word storing V then crashes instead of counting R as not run (/tmp/jerry-chk3/p/hole.f, hole2.f). Acceptance: on arm64 (Linux, macOS) and x86-64 Linux, a fetch fault whose return link lies in Habu code with DATA in place writes the E-MEMORY-FAULT record naming the word that jumped and throws 110, which a catch receives; a jump inside a foreign call, made by an FFI call site's branch or by the C code it called, still dumps and dies by the signal, as a fault in foreign code does; the record names the word that executed the address (R above, not `execute`); test/memory-fault.f's WILD-JUMP says so. Depends: none. Claim: unassigned.
