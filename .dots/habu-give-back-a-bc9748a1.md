---
title: "Give back a nested OPTIONAL chain's live bytes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T03:11:55.642624+01:00"
---

Problem: c3824049 (Write a nested OPTIONAL chain as one level) raised emit-test's opt-nested-spread k=48 (wide store) compile peak from 458,752 to 720,896 bytes, all of it live at the peak (driver /tmp/carl-bnh/bc/driver.f; bisect 464f992f 458,752, c3824049 720,896). Acceptance: k=48 at or below 458,752 with c3824049's statements byte-identical; no peak up; no accepted maximum down. Depends: none.
