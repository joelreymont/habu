---
title: "Write a check's JSON on standard output"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T18:58:40.252213+01:00"
closed-at: "2027-01-02T11:03:58.322682+01:00"
---

Problem: under hb --check --json the records and facts go to standard error, where a program's die text (DIE-TEXT in src/habu/habu1.f and src/habu/kernel-x64.f), the kernel's lines and the program's own writes to descriptor 2 stand among them; text with no line feed is glued to the next record. Acceptance: every line hb --check --json writes to standard output is one JSON object, whatever the program sets of REJECTION's form, descriptor and capture, for a program that dies with a text of two lines and for one that writes to descriptor 2; standard error holds only the program's text, a die's and the kernel's lines; a die that leaves program text unread writes W-CHECK-ENDED at the step; a check without the flag writes prose on standard error as before; an overlaid check ends with its starter on Linux. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-checkjson.
