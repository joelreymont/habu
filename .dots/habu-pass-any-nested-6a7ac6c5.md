---
title: Pass any nested table in one step
status: open
priority: 3
issue-type: task
created-at: "2027-01-02T10:00:55.232506+01:00"
---

Problem: HTML-STREAM:SEEK passes an element in one step only where nothing in it changes a formatting element that goes on round or behind it. Where one does, the phase SITE gives at the element's end is 4 more, which alone says that the element must be read through. So nested tables that each leave a formatting tag open cost the square of their depth: <table><b><tr><td>, <table><b><i><tr><td>, <table><b><tr><i><td>, <a><table><a><tr><td> and <dl><dd><b>x, each about four times the work at twice the depth (2,200 to 3,900 million instructions at 500 levels, where <table><tr><td> takes 12 million). All are misnested, so only a page made to be slow has them deep. Acceptance: a SEEK over each of these costs the same whatever stands in the table, and GROWTH in src/lib/html-stream-test.f has them. Depends: none. Claim: unassigned.
