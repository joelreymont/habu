---
title: Take a knockout state inside a text object
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.293797+01:00"
---

Problem: gs with a state holding /TK true throws E-SYNTAX between BT and ET (src/lib/pdf-text.f, EXT-APPLY). PDF forbids setting it there, and viewers draw the page all the same, so the page is lost for a state most often equal to the one in force. Acceptance: such a page renders, the text object already open keeping the knockout it began with. Depends: none. Claim: unassigned.
