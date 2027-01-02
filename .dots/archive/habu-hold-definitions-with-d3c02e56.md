---
title: Hold definitions with no fixed number
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.574578+01:00"
closed-at: "2027-01-02T07:31:44.378180+01:00"
---

Problem: the dictionary holds 131,072 records (src/habu/layout.f DICT-CAP) at the head of the code region; Tender's server reaches 130,135 and does not build on the next release. Acceptance: one load defines 200,000 words and finds the first, the 131,073rd and the last; no reader of the constant is left; starts, lookups and definitions are no slower. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-records.
