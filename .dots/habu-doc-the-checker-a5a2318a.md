---
title: "Document the checker's loader-spelling refusal"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T03:27:28.673910+01:00"
---

Problem: tools/check.f refuses a file that defines a word spelled like a loader word (required, …) and then uses it, with E-LOADER-FORM (src/habu/verify-source.f QUIET-USE and SHADOW-REJECT, deliberate: a rejection is safe, a missed load is not), but neither docs/forth-card.md section 3 nor docs/forth.md's discovery rules name the code or the rule, while forth.md says shadowing a built-in inside a package is legal; Tender met it on two fetchers' private REQUIRED words (2026-12-11). Acceptance: the card's section 3 table has a row for E-LOADER-FORM with its trigger and the fix (rename the word), and forth.md's discovery rules state the refusal beside the shadowing sentence; both match verify-source.f. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/loader-doc.
