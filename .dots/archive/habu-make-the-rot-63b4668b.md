---
title: Make the ROT step words public
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:49:37.554702+01:00"
closed-at: "2026-12-19T22:57:06.510602+01:00"
close-reason: "COM:RUNNING-TABLE, BIND-CONTEXT, RUNNING-MONIKERS, NEXT-MONIKER, MONIKER-NAME, RUNNING-OBJECT public; RUNNING over them; com-dispatch-test passes on PULSAR"
---

SWAI's port of connectExact walks the running object table itself, checking its guard before and after each native step, rejecting more than one match and releasing the walk's objects under permission (SWAI Com.fs:196-247); COM:RUNNING (src/lib/com-dispatch.f:282-287) does the whole walk in one word and swai may not declare ole32 imports (no TRUSTED:). Settled (stuart, 2026-12-19, long-term rule, design com-scope-design.md 4.3): the private steps at com-dispatch.f:170-235 become public COM:RUNNING-TABLE ( ^ARENA:arena -- unknown ) (was ROT), COM:BIND-CONTEXT ( ^ARENA:arena -- unknown ) (was BIND-CTX), COM:RUNNING-MONIKERS ( ^ARENA:arena unknown -- unknown ) (was MONIKERS), COM:NEXT-MONIKER ( ^ARENA:arena unknown -- unknown bool ), COM:MONIKER-NAME ( ^ARENA:arena unknown unknown ^VEC:vector<u8> -- bool ) (was NAME-INTO) and COM:RUNNING-OBJECT ( ^ARENA:arena unknown unknown -- unknown ) (was BIND-RUNNING, now making its own slot); COM:RUNNING is rewritten over them. Acceptance: the words, COM:RUNNING unchanged in effect, tests on PULSAR.
