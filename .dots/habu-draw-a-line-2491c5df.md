---
title: Draw a line that mixes two scripts
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T12:25:11.951227+02:00"
---

Problem: FONT:RENDER throws where a text holds letters of two scripts (SCRIPT-CHECK, src/lib/font.f), so a part named with Latin and Cyrillic letters, as Ukrainian designers name them, cannot be drawn on a Maki sheet at all. Every browser and CAD program draws one. Acceptance: a text is drawn as one line whatever scripts it holds, each run of one script shaped by its own rules, the letters no script owns staying with the run before them, the pen carried on from run to run; its width is the sum of its runs'. Depends: none. Claim: unassigned.
