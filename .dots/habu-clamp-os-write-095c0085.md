---
title: "Clamp OS-WRITE's length to WriteFile's DWORD"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.844510+01:00"
---

OS-WRITE, (sys.f:138) passes rdx whole as WriteFile's count, so a span of 2^32 bytes or more writes its length mod 2^32. TERMINAL-OUT then gets 0 for a remaining 2^32 and throws E-FS-IO, so `type` of a string of 4 GiB or more fails. Fix: pass min(rdx, IO-MOST) from a scratch register, keeping rdx, which TERMINAL-OUT relies on. IO-MOST moves into sys.f so OS-WRITE and the rows share it.
