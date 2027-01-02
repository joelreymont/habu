---
title: Answer REGEX match positions and captures
status: closed
priority: 2
issue-type: task
created-at: "2026-12-11T09:06:11.082129+01:00"
closed-at: "2027-01-02T15:43:01.912845+01:00"
---

Problem: REGEX has only MATCH? and WHOLE? (src/lib/regex.f:1317, :1322), no match positions or captures, so porting awk's match()/substr() rules took about 300 lines of hand-written matchers (pulsar-prod d1d5324a, tools/local-watch-events.f; norbert 2026-12-11, /tmp/norbert-habu-gaps.md). Acceptance: REGEX answers where a match starts and ends in a string and each capture group's span (or none), with a test covering groups, alternation, an unmatched group and a match not at the start; the port's matchers can be replaced by it. Depends: none. Claim: unassigned.
