---
title: "Copy late code into a task's forked child"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:32:46.511140+01:00"
closed-at: "2027-01-02T07:44:33.408280+01:00"
---

Problem: a fork made on a task copies the code region up to the task's own CP and record count, which are those of its start (src/habu/habu1.f FORK, src/os/linux-x86-64/rows.f FORK-COPY,), so a child forked inside a word published after the task started jumps into missing code (110, 'a jump to an address holding no code'). The crash handlers scan by the same count (src/habu/crash.f LFAULT-OWNER, src/habu/crash-x64.f), so a fault in such a word is not named. Acceptance: a task that runs a word defined after it started forks a child that runs on in that word, on both machines; a fault there names the word; a damaged count register does not lengthen the scan. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-forkcopy.
