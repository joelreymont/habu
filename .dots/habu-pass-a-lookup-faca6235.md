---
title: "Pass a lookup's split to the token's identity"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T21:14:09.684291+01:00"
---

Problem: after LIVE-BIND splits a token once (change kruplnvkpvxo), BIND-TOK -> BIND-FILL -> TOK-IDENTITY (src/core/checker.f) splits the same token again, 270,456 calls on the Zen load; passing the answer needs LIVE-BIND, WALK and CHECKER-BIND-WHY to return it to their callers. Acceptance: a bound token is split once from BIND-TOK through TOK-IDENTITY; the 9351 programs identical; the Zen load's instructions lower. Depends: habu-split-a-looked-e771e48f.
