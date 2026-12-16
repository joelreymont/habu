---
title: "Check a small JSON object's keys without heap storage"
status: active
priority: 2
issue-type: task
created-at: "2026-12-16T09:19:25.009261+01:00"
---

Problem: JSON:PARSE (src/lib/json/value.f:121) checks member names through WITH-KEYS; KEYS-OPEN (src/lib/json/read.f:1702) makes six heap vectors per parse, one a zeroed 514-cell class table, and FIRST-REPEAT (read.f:1957) runs the byte-class grouping on every object, even one of two keys. A 4-key 60-byte object parses in about 920 ns on spark; making and freeing the vectors is about a quarter of that and the grouping about a sixth. Zen's native join parses about 11 catalog records per row. Acceptance: a small object's repeat is found by comparing its decoded names directly and makes no grouping vector; the grouping stays for large objects, so no input costs quadratic time; E-MEMBER still names the repeat earliest in the text, escaped names included; parse time of small objects falls by the measured share. Depends: none. Claim: agent=jkeys workspace=.jj-ws.noindex/carl-jkeys.
