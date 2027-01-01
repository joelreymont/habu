---
title: Let a check know every policy word
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.236502+01:00"
---

Problem: src/habu/check-run.f POLICY-WORDS lists by hand the engine words whose call may change which names or files a source may use. Three are missing, so a check answers 0 where the load stops or stops with another code when a skipped word of the program calls them: CHECK:MULTI-ERR-BEGIN (the load goes on past a rejection and exits 0, the check exits 70), CHECKER-OWNER:WRITE-WINDOW (check 0, load 1) and INTERPRETER:DEF-RESET (check 0, load 83). Nothing notices when a new word writes that state. Acceptance: the three are answered as the load answers them, and a new public word that writes the state is either known to the check without a list or fails a test. Depends: none. Claim: unassigned.
