---
title: "Convert local time with a caller's offsets"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:42:54.259697+01:00"
---

zone lane (SWAI 2026-12-20): swai/src/timestamp/timestamp.f LOCAL>EPOCH copies DATE:LOCAL>EPOCH's rule only to apply .NET's truncated zone offsets. A DATE word that takes the offset function (or the zone's offset rule) lets swai drop the copy.
