---
title: "Accept (?i:...) in REGEX patterns"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:40.098384+01:00"
closed-at: "2026-12-03T17:04:06.403516+01:00"
---

Problem: swai's configured field patterns match ignoring case (Rules.fs:783); REGEX:COMPILE rejects modifiers. Joel 2026-12-03: the ECMAScript 2025 modifier (?i:...) in the pattern, no new word. Acceptance: COMPILE accepts (?i:X) with ECMAScript's u-flag case folding inside it; tests cover a literal, a class and a range. Depends: none. Claim: unassigned.
