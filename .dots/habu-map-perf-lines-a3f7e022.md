---
title: Map perf lines of the profiled hb only
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:55.545453+01:00"
---

Problem: tools/perf-map-core.f ignores perf script's dso column, so a profile of a built Habu program (also ET_EXEC at 0x401000) gets hb's word names, silently wrong; and E-ENGINE-PATH from ENGINE-ID:OWN-PATH (no /proc) escapes instead of the one rc 66 line. Acceptance: a line whose dso is not the hb whose map is read passes through unchanged; a missing own path gives the rc 66 line. Depends: none. Claim: unassigned.
