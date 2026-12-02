---
title: Give Windows programs local time
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.901598+01:00"
closed-at: "2026-12-02T18:06:55.333303+01:00"
---

Problem: DATE:ZONE and DATE:LOCAL>EPOCH (src/lib/date-zone.f) read the IANA database's TZif files under TZDIR or /usr/share/zoneinfo, which Windows does not have, so on windows-x86-64 ZONE rejects every name. Acceptance: on windows-x86-64, ZONE and LOCAL>EPOCH answer as on Linux for Europe/Zurich, America/New_York and Australia/Lord_Howe across DST changes, far past and far future instants. Depends: none. Claim: unassigned.
