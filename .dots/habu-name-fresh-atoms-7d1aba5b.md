---
title: Name fresh atoms past 26 in one effect
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:07:20.461464+01:00"
---

Problem: src/core/render.f names a fresh atom's identity by one letter after its name (ATOM-REND :206-213, RATOM-CHAR :154-155 answers ? past z and sets RQM) and keeps the atoms an effect meets in a fixed table (RATOM-CAP 64, RATOM-KEY :57-58; RATOM-ADD :163-164 sets RQM when it is full), so an effect holding more than 26 fresh identities (the ordinal is one sequence over every fresh identity in the effect, whatever its name), or more than 64, renders no facts text and its sig-less word is left unrecorded with W-EFFECT-NOT-RECORDED. The cap is Habu's own table and the letters' count. Acceptance: an effect names every fresh atom it holds, in a spelling the facts parser reads back; the table grows; RATOM-CAP goes; a test shows a sig-less word with 27 fresh identities recorded and its caller checked. Depends: none. Claim: unassigned.
