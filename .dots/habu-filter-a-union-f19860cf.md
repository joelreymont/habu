---
title: Filter a union whose every branch binds an outer variable without hashing it whole
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T04:08:57.203771+01:00"
---

Problem: after change rxqwmutq (filter a union by an outer binding inside it, maybe-bound branches only), a union joined on a variable every branch binds always is still hashed whole: Tender's BIDDING CONFIRMED-QUERY (tenderd/bidding.f:645-662) joins its LATER union on ?g (the 80k plan hashes all 160,262 written-by facts) and its met-by union on ?f (80,007 rows), so the read still grows with the base (15.6 ms at 20k items, 76 ms at 80k; /tmp/kzi/hunion/new/cklslow-scale.log, new-fmt.sql). Pushing the equality into every branch through LATERAL re-evaluates branches per outer row, which can lose on a large outer side, so the choice needs a rule the compiler can state. Acceptance: a stated rule for when an always-bound outer binding is pushed into a union's branches; CONFIRMED-QUERY flat from 20k to 80k items; answers unchanged; Habu tests on the SQL shape. Depends: rxqwmutq on master. Claim: unassigned.
