---
title: "Find a page's address once per visit in the Lean-generated reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:44:48.685539+01:00"
---

Problem: after KIND-AT loads its extent once, a page visit still derives the active handle in MAPPED (src/lib/db.f:658), called right after TREE?/BODY? by POINT-PAGE, BODY-PAGE and READ-PAGE; and BODY-PAGE's 'id BODY? id OWN? or' runs OWN? (two more derivations) when BODY? already holds. Tree page: 3 derivations per visit; mapped body page: 11 (14 at compact level); DESCEND 3 more per descent, FIND 2 per call (disassembly in /tmp/carl-kindfix on spark). POINT-PAGE, BODY-PAGE and READ-PAGE are Lean-generated: lean-habu's ReadFrame.lean (emitPointPage) and SealedRead.lean write their text and test/check-body-page.sh requires emitted == stock; KIND-AT, MAPPED and BODY-PAGE are pinned by hash (lean-habu test/pins/check-sealed-read.sh.tsv); Zen pins POINT-PAGE and BODY-PAGE (spec/native-frame-lifetime.py:275, spec/native-record-chunks.py:21). Acceptance: a page visit derives the handle's map once, made in the Lean emitters and regenerated (no hand edit), pins updated by their owners; instructions per Zen find call before and after. Depends: none. Claim: unassigned.
