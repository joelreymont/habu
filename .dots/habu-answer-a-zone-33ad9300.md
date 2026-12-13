---
title: "Answer a zone's country and a country's zones"
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T13:21:06.739004+01:00"
---

Problem: Tender writes a deadline with the offset its place keeps on its date, weighing the zones the tz database's zone.tab lists under the named zone's country (Tender dot Tender-write-a-deadline-8a7eecae). DATE (src/lib/date-zone.f) answers a zone's offsets but not which country zone.tab lists a zone under or which zones it lists under a country, so Tender read zone.tab itself at a fixed /usr/share/zoneinfo path while DATE:ZONE reads TZDIR (date-zone/posix.f:104-107): two tz trees can mix, and a missing file says nothing a person can act on. Acceptance: DATE:ZONE-COUNTRY ( ^ARENA:arena str -- str ) answers the ISO 3166 code zone.tab lists the named zone under, empty when it lists none; DATE:COUNTRY-ZONES ( ^ARENA:arena str -- ^VEC:vector<str> ) answers the zone names zone.tab lists under a code, in its order; both read zone.tab from the directory ZONE resolves, in every form date-zone has, and a missing or unreadable zone.tab throws with a reason that names the file and says to install the host's tz database or set TZDIR. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hzone2.
