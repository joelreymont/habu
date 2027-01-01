---
title: Say that TYPED-VARIABLE-NODE defines a word
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.246908+01:00"
---

Problem: LBUF:TYPED-VARIABLE-NODE (src/core/layout-buffer.f:685) defines a word and its type does not say so, so hb --check knows it only through the hand-kept list POLICY-WORDS. Acceptance: its type says it defines a word, as the other defining words' types do, and its entry in the list is gone. Depends: none. Claim: unassigned.
