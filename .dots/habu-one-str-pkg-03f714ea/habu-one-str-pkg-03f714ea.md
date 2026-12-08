---
title: One STR package, a string as one value
status: open
priority: 2
issue-type: task
created-at: "2026-11-23T10:36:06.833602+01:00"
---

Problem: Joel 2026-11-23: remove the split-str marker; STR:DATA and STR:LEN inlined to tight code; no string buffers; no runtime checks (STR's LENGTH, OFFSET, COUNT throw E-STR-BOUNDS). Acceptance: no Habu file carries split-str; AGENTS.md minimum rule (2026-12-08): the marker stays for consumer files (tender 420, maki 117, zen 103, kiba 19); no Habu str bound as two locals; STR:DATA and STR:LEN emit no call. Depends: none. Claim: unassigned.
