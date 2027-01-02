---
title: Say when a hidden formatting element comes back
status: open
priority: 3
issue-type: task
created-at: "2027-01-02T13:27:46.662872+01:00"
---

Problem: HTML-STREAM ends what stands behind a block's own marker, where the standard, as a cell or caption closes, clears its list only up to the LAST marker: that of an object, applet or marquee left unclosed inside. So <table><tr><td><b><object>t1</td></tr></table>t2 has t2 bold in a browser and not here, and <p><i>t1</p><table><tr><td><object>t2</td></tr></table>t3 has t3 italic here and not there; the header names it under WHERE THEY DIFFER. Markers that outlive their block would give these, but an element they hid comes back as the outer one closes (<object><p><b>x</p><table><tr><td><object></table>z</object>y: x bold, z not, y bold), which start and end events can say only by ending and starting each element at every level. Acceptance: an event or an answer says from where an element is hidden and from where it is back, its number in line with the page; the pages above read as in the standard, and FORMATTING in src/lib/html-stream-test.f has them. Needs a new public name. Depends: none. Claim: unassigned.
