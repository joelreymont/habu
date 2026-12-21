---
title: Free an abandoned CURL record after a loop failure
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T22:36:04.747082+01:00"
---

Problem: after FAIL-ALL, an owner that ends without collecting its DONE record marks it ABANDONED (OWNER-END, curl.f ~3063); only the dead loop's LEAVE-RUN would free it, so LOOP-STOP (~3150) then throws E-STATE on every call and LOOP-START stays rejected (code re-review of lane jb-modeltake, pre-existing; that lane now also keeps such a record's stream body). Acceptance: after a loop failure every record is freed by whoever ends last (owner or a later stop), LOOP-STOP and LOOP-START work again; a test through curl-test.f's CURL seam. Depends: habu-book-a-fully-8d5c32ad. Claim: unassigned.
