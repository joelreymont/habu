---
title: "Mask a task's secrets out of its log lines"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T01:37:24.143825+01:00"
---

Problem: src/lib/log.f writes every TEXT+ and JSON+ text as given, so a program holding a secret (Tender's fetcher builder holding a site's account) logs it wherever a page or path it logs echoes it, and LOG offers no way to keep it out. Acceptance: one public LOG word sets the calling task's mask, a word that appends a text masked to a vector; every TEXT+ and JSON+ text of that task passes through it before LOG escapes it, and none is set by default; a test shows a masked line and fails without the word. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/log-mask
