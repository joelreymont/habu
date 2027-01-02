---
title: Copy code published while a task forks
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T08:05:13.519518+01:00"
closed-at: "2027-01-02T08:26:55.879182+01:00"
---

Problem: a fork copies the code region before the clone freezes DATA (src/habu/habu1.f FORK, src/os/linux-x86-64/rows.f FORK,). Code main publishes in between is in the child's DATA and not in its code, so a child of a task that runs a word main has just made ends in a jump to an address holding no code. Acceptance: with a task forking in a loop while main defines words, every child runs the newest word, on arm64 and x86-64. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-forktail.
