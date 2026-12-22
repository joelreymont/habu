---
title: Remove the fixed caps in REPL, property, scrape and PTY libraries
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.747416+01:00"
closed-at: "2026-12-22T20:38:04.172427+01:00"
---

Problem: src/lib/c2-memory.f:27 FRAME-CAP 32; src/lib/line-editor.f:33 LLINE-MAX 255 and :20 HIST 16; src/lib/scrape/run.f:125-126 TYPE-CAP, BUSY-CAP; src/lib/property.f:77 MAX-COUNT and :83 BUF-CAP; src/lib/pty-harness.f:29-30 WATCH-CAP, NEEDLE-CAP. Acceptance: none remains; each grows or holds its input; their tests pass. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-libs
