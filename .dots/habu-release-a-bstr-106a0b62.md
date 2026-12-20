---
title: Release a BSTR when its copy cannot start
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T16:54:27.875733+01:00"
---

com.f's BSTR> leaks the BSTR it is handed if VEC:NEW throws before APPEND-BSTR's finally is in place (out of memory only). FAIL-BY reaches it too through COM:RAISE (rrrqrktz, "State COM failures on the throw"). Found by lane restate, 2026-12-20.
