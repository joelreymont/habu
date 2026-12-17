---
title: Count ground param terms each instantiation copies
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:37:14.296974+01:00"
---

Problem: EFF-APPLY's E-INST-FROM instantiations spend 310.7M instructions on the Zen load; none is ground (every din and dout ends in a row var the call binds), but those holding params cost 1469 a call (95570 calls, 140.4M with row vars only besides) against 337 for rows alone (/tmp/jb-instground, master e62ba273). Acceptance: exact counts on the Zen load of param subterms an instantiation copies that hold no variable to freshen, the instructions spent copying them, and whether one instance per stored node and definition would be exact (PARAMFV, PARAMHID and every other write to or identity test on a param term after it is made); the dot then states the change or is dropped. Depends: none.
