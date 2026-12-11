---
title: Read no more rows than master under the union shield
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:54:43.586228+01:00"
---

Problem: measured on the corpus fixture (/tmp/carl-u3m/m1.out, base = master's set, new = the union shield koopxols+qoywvtww), 20 statements read more rows or CPU than master with equal answers, e.g. LN1-2 rows 59,987 -> 33,785,213 (a 28,278 -> 30,918,078), SS-2..SS-8, NS-2..NS-8 (NS-6, NS-8 time out), R2-2, R2c-2, V5-2, SQ-8; MN-6, NG-6, NGS-8, NC-3 equal rows, CPU +40-60%. Acceptance: every such statement reads master's rows or fewer within master's CPU +10%, answers equal; the cause named at the words that write the fence. Depends: none. Claim: unassigned.
