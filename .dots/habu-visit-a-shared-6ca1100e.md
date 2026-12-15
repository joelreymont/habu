---
title: Visit a shared quotation once in the cast walks and SITES
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T14:12:56.370412+01:00"
---

Problem: CAST-MAY-LINEAR* and CAST-INTRO* (src/core/checker.f) now read a held quotation's stored rows (d0527d37) but still walk shared quotation rows once per route, so their calls grow 2^n on a shared chain (t1, `0 QQ...QQ RV-SP2 drop`: CAST-MAY-LINEAR* 29657 / 115673 / 459737 calls at n = 12 / 14 / 16, /tmp/jb-shape2), and SITES stamps quotations but not params. A cast walk's answer is the or of its node test over every reachable (node, sign) state, so a visited set per walk on (quotation, sign), as CAST-SEEN already keeps for instances and families, loses nothing. Acceptance: the cast walks visit each (quotation, sign) once per walk and SITES each param once per walk; t1's cast-walk calls grow linearly, measured; every verdict and message unchanged on the 9351 programs; the Zen load not above master; the nine suites pass. Depends: habu-spread-a-stored-7cf0bd4e (it changes the cast walks).
