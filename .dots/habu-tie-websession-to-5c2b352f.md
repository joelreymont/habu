---
title: Tie WebSession to a machine in web-session.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T11:52:10.500010+01:00"
---

Problem: src/lib/net/web-session.f is hand-written lock code with no FSM:DEFINE; spec/WebSession.tla's ~33 pc values are a hand transliteration with no generated table or ASSUME, so a drift between code and spec fails nothing (Fable review 2026-12-18; Joel 2026-12-10: 'make sure your are using FSMs in the habu library code'). Acceptance: a design turns web-session.f's session life into a named machine whose table the spec reads; then the lanes it names land. Depends: habu-cut-websession-s-57fda13d. Claim: unassigned.
