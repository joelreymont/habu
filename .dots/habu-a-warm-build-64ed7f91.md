---
title: A warm build of an unchanged program costs 0.33 s
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.401431+01:00"
---

Problem: a warm build of a program that requires nothing costs 0.33 s CPU (39% linking the startup library files, 38% writing the stripped program); the file-objects suite entry runs about 186 of them. Acceptance: the warm floor's cause is named and cut; programs byte-identical to before. Depends: none.
