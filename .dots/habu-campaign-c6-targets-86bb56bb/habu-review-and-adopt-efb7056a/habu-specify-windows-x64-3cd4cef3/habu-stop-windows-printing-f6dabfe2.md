---
title: Stop Windows printing a blank line after . cr
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T19:10:33.989747+01:00"
---

Problem: a windows-x86-64 program printing `42 . cr` shows an extra blank line on pulsar's console, while `true .FLAG cr` does not (seen by the wp3 lane's probe). Acceptance: a Windows program writes the bytes its linux-x86-64 build writes for . and cr, to a console and to a file. Depends: none. Claim: unassigned.
