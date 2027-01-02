---
title: "Write a check's uses as JSON"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:09.729493+01:00"
closed-at: "2027-01-02T07:39:13.687620+01:00"
---

Goal: hb --check --json names, for each use in the files the command line gives, the declaration it is bound to, so the language server can take its document check from it in place of tools/check-verify-child.f. Acceptance: its uses equal the verifier child's on library and tool files, each difference explained. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-uses.
