---
title: Parse decimal text to binary32 in one rounding
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:11:41.597051+01:00"
---

swai's port of JsonElement.GetSingle needs decimal text rounded straight to IEEE binary32 (round to nearest even, overflow to infinity as .NET's Single.Parse), beside Habu's text-to-double parse; parsing to double then narrowing rounds twice. Requested by swai, 2026-12-20.
