---
title: "Copy FFI calls and FFI:ERRNO into their callers again in a native build"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T17:23:29.160353+01:00"
---

Problem: since Habu 33fe15c7 (errno-cell in a cross-build) CALLEE and FFI:ERRNO are laid as words instead of copied into callers (lean-habu --qualify-zen test/extract-aarch64-frame-transfer.py:158-159, and db.f's PREAD-EXACT loop shape changed); every native FFI call may be slower (Joel: no slowdown on the hot path). It holds the next install. Acceptance: cause found; a native build copies both as at a5ef2609 while 33fe15c7's cross-build behaviour stays; lean-habu's pins hold or are re-pinned for a change that is intended. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-ffilaid (root-cause hunt running).
