---
title: Grow the SB string builder's text on demand
status: active
priority: 2
issue-type: task
created-at: "2026-11-23T10:59:30.577142+01:00"
---

Problem: the SB builder (src/lib/string-option.f SB-RESET, SB-APPEND, SB-APPEND-C, SB$) is a task-local string buffer with a runtime capacity check (E-STR-CAPACITY); Joel 2026-11-19 'drop buffers', AGENTS.md no runtime checks. 8648 call sites (Habu 4378, Zen 1464, Tender 2259, Maki 547). Acceptance: AGENTS.md minimum rule (2026-12-08): the SB words keep their names and effects (call sites: Habu 4378, Zen 1464, Tender 2259, Maki 547); SB's text grows on demand, so no capacity check runs and E-STR-CAPACITY is never thrown. Depends: none. Design: /tmp/carl-sb/design.md. Claim: agent=carl workspace=.jj-ws.noindex/carl-sba (A1), carl-sbc (bench).
