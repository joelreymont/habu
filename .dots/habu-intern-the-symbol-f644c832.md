---
title: Intern the symbol CHECKER-PKG-SYM? just found
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.260260+01:00"
---

Problem: in 48946 cases on the Zen load CHECKER-RECORD-SYM interns a (pkg, vis, name) key CHECKER-PKG-SYM? looked up just before, hashing it again through HIDX-FOLD$ (two calls of about 172 instructions per lookup) (profile /tmp/jb-prof29/out hidx.txt, master e62ba273). Acceptance: the record step takes the slot or symbol the lookup found; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
