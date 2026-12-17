---
title: "Pass unification's resolved terms into the bind"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:10:07.582318+01:00"
---

Problem: U-TERMS (src/core/checker.f) resolves a and b just before calling U-BIND, which resolves them again (about 233k calls on the Zen load), and U-TYPE and U-VAR-TYPE run CALL-VAR? on the same pair before U-BIND does; after 4e4205f8-era change rpomlqqx (one resolution inside a bind) 47% of T-RES's calls still repeat the previous call's argument (/tmp/jb-prof27/out). Acceptance: a pair is resolved once from U-TERMS through U-BIND and CALL-VAR?, the answers passed; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
