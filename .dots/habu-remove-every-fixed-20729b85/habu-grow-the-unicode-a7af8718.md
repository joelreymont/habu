---
title: "Grow the Unicode and encoding generators' tables"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.697670+01:00"
closed-at: "2026-12-22T20:27:05.212072+01:00"
close-reason: Tables grow as read; generators byte-identical; verifiers pass
---

Problem: tools/unicode/*.f and tools/encoding/verify.f size their tables by fixed capacities (RANGE-, NAME-, PAIR-, EXCLUDED-, SINGLE-, CONTRACTION-, ELEMENT-, IMPLICIT-, MAPPING-, POOL-CAPACITY), so a new Unicode version stops them. Acceptance: no fixed capacity remains; every generator's output is byte-identical to today's. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-unicode
