---
title: Decode a key set once per round
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:10:31.913404+01:00"
---

Problem: BEARER's KEY (src/lib/net/bearer.f:467) walks the cached key set's JSON (SELECT? :342-350, 3.4 us) and base64url-decodes the chosen key's n and e (PICK? :332-333, 3.6 us) for every token, all under KEYS-LOCK, which 8 workers share; the set changes only with ROUND. Acceptance: each round's keys are checked and decoded once; a token's key is found and copied under the lock in under 1 us; answers unchanged. Depends: none. Claim: unassigned.
