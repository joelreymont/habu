---
title: Speed Zen corpus query 1627
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
blocks:
  - habu-read-a-value-34e919df
  - habu-order-a-union-2386f2d7
  - habu-read-two-optional-068d1038
  - habu-order-an-unbound-ee844f73
  - habu-walk-the-pairs-582ec1ee
  - habu-write-a-concat-a213a3bd
---

Problem: Zen corpus query 1627 (1627-1646 are one query) runs 2.6 times as long as the cheapest same-answer form written by hand (least of six alternating runs, 382 against 147 ms on a loaded machine). Its parts are the dots this one depends on, and one more: all 9,068 zen:when quads are scanned at three places for 1,054 facts, because the planner estimates the lookup dearer than the scan. Acceptance: 1627's answer unchanged and its time within a tenth of that hand form written without the outer type inside its facts sub-select, measured on a quiet machine; the zen:when estimate corrected where it is made, not fenced; no Zen corpus query slower. Depends: 34e919df, 2386f2d7, 068d1038, ee844f73, 582ec1ee, a213a3bd.
