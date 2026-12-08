---
title: "Declare the linked dictionary record's layout once"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T13:49:26.989499+02:00"
closed-at: "2026-12-08T10:02:40.733784+01:00"
close-reason: no one shown to meet it
---

Problem: no one place says what each cell of a dictionary record holds, so a linked engine's records are laid by hand twice and mostly unchecked. src/habu/link-data.f PRIM-REC, (:264) and BUILD-REC, (:341) each write the six cells in order and decide separately which is a code address that start-up slides (CODE-CELL, :254), which a wordlist id and which a plain number. Only a build record's entry is checked: one that is no code of the image is E-LINK-RECORD-ENTRY (:309). The facts offset in bytes 32-39 is copied as it stands, so a wrong one is met only when the finished hb reads it and dies ("checker: facts text outside DATA", src/core/checker.f:3390). A new cell, or a changed one, must be found in both writers and in every reader. Acceptance: one declared record layout gives each cell's kind (code address, offset in DATA, wordlist id, record index or number), and both writers lay records from it; the link rejects a cell whose value its kind does not allow, naming the record and the cell; a test shows that rejection for a facts offset outside DATA; the engine's bytes are otherwise unchanged. Depends: none. Claim: unassigned.
