---
title: Measure WTF-8 text in UTF-16 units
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:06:28.131733+01:00"
---

COM text is WTF-8 (com.f:11, :322) but utf16.f's UNITS, OFFSET and COMPARE follow UTF-8 (a spelled surrogate ED A0 80 is three ill-formed bytes, 3 units), where the UTF-16 string it encodes has 1. Add WTF8-UNITS, WTF8-OFFSET and WTF8-COMPARE beside WTF8>LE (a spelled surrogate one unit, even before a low one). Reproducer and proposal: swai's /tmp/stuart-wtf8/habu-report.md. Requested by swai, 2026-12-20.
