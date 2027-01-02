---
title: "Copy FFI calls and FFI:ERRNO into their callers again in a native build"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T17:23:29.160353+01:00"
closed-at: "2027-01-02T10:05:27.247381+01:00"
---

Problem: since Habu 33fe15c7 (errno-cell in a cross-build) CALLEE and FFI:ERRNO are laid as words instead of copied into callers (lean-habu --qualify-zen test/extract-aarch64-frame-transfer.py:158-159, and db.f's PREAD-EXACT loop shape changed); every native FFI call may be slower (Joel: no slowdown on the hot path). It holds the next install. Cause (RCA 2026-12-22): CALLEE by src/habu/t0.f:4945 COPY-WORD? refusing any DNAME-TARGET record in any build; ERRNO by its body now calling the kernel primitive errno-cell, which CALL-STEP+ (t0.f:4419-4426) never records as a step: laid it is 1.7 ns a read against 11.6 ns copied before, so it stays a call. Acceptance: lean-habu re-pins ERRNO's call and db.f's PREAD-EXACT loop shape against Habu master 3b425d96, then --qualify-zen passes. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-lhpin and /tmp/jerry-lhpin/lean-habu.
