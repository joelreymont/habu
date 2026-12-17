---
title: "Find why a look's DOM command goes unanswered"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T13:11:18.299571+01:00"
---

Problem: under 100 CPU burners (load 126-182) the clearance suite's TICKED case threw E-FS-TIMEOUT 'CHROME: DOM.getDocument: no reply within the time limit' from CLEARANCE's ROOT, through LOOK, FOUND?, SEEN? and BOX?, after 30 s of COMMAND-MS (late-fix run s100c, 12-17); an earlier STANDS run answered held over 26 s after its request where measured closes take under 3 s, which a look's command in flight at the deadline would explain. Acceptance: a reported, evidenced cause of the unanswered command and of whether a look in flight delays held past the limit. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/look-hunt.
