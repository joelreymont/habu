---
title: "Give DATE a zone's standard offset"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:57:46.387388+01:00"
---

Problem: swai's TIMESTAMP must give each local offset as .NET does, B + trunc(o - B) to whole minutes where B is the zone's standard offset (TimeZoneInfo.Unix.cs v8.0.0 :110-115, :620-631; Africa/Monrovia 1971-06-01T12:00Z is 11:16:00-00:44 in .NET), but DATE answers only the offset in effect: date-zone/posix.f keeps the footer's std offset privately and drops each TZif type's isdst flag, and date-zone/windows.f sums ICU's ZONE_OFFSET and DST_OFFSET. Acceptance: DATE:STANDARD-OFFSET ( n ^zone -- n ) answers the standard offset in seconds in effect at instant n: on posix the last non-dst type's offset at or before n (the footer's std offset past the last transition), on Windows ICU's ZONE_OFFSET; tests pin a summer instant (America/New_York 2024-07-01T12:00Z is -18000) and Africa/Monrovia 1971 (-2670) on Linux and Windows; swai's TIMESTAMP then truncates on it. Depends: none. Claim: unassigned.
