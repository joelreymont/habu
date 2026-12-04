---
title: "Reuse a task's imported RS256 key"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:10:31.865530+01:00"
---

Problem: CRYPTO:RS256-VERIFY? (src/lib/crypto/evp.f:823, RS-VERIFY-RUN :599) imports the public key on every call (RS-PUBLIC-IMPORT 3.7 us), sets up its Montgomery context on first use (about 5 us) and frees it (RS-CLOSE 0.7 us): about 12.5 of its 25.5 us per bearer token on a Cortex-X925 core, where the RSA check itself takes 13 us. Acceptance: a check whose n and e equal the task's last imported key reuses that key; RS256-VERIFY? within 10% of a second DigestVerify on one key (about 13 us), answers unchanged. Depends: none. Claim: unassigned.
