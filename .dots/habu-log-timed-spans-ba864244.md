---
title: Log timed spans for service metrics
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T16:59:24.377610+02:00"
---

Problem: Joel wants service metrics, such as how long a tender takes to process on average, across projects. Every Habu service writes free-text lines through src/lib/log.f, which prod1 collects into log-prod-001's Syslog table (Dotfiles prod1/README.md, Monitoring), so a duration or a rate can only be parsed out of prose. Goal: one structured form for a timed span, shared by every Habu service and emitted at its main boundaries, read by Log Analytics queries; the same lines can drive prod1's alerts. Acceptance: Tender, Zen and Maki on prod1 emit spans at their main boundaries (a tender processed, a Zen job's phases, a Maki conversion), and saved queries in log-prod-001 give each span's count, average and p95 duration. Depends: none. Claim: unassigned.
