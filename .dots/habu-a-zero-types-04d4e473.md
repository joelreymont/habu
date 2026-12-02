---
title: A zero types cell makes global names compare exactly
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T11:32:07.501928+01:00"
---

Problem: src/habu/kernel-x64.f SAME-NAME, (:425-440) and src/habu/habu1.f SAME, (:3715-3720) compare a name exactly when the wordlist searched equals BOOT:TYPES-WL-CELL, else folded. The global wordlist's id is 0 (src/habu/boot-cells.f:11-12), and boot-cells.f:17-18 says the cell holds 0 'while the program has none': link-data.f ENGINE-CELLS (:397-402) writes it for engines only, so an image whose cell stays 0 and that searches the global wordlist finds a name only in its exact case. The x86-64 kernel test images hit this (fixed in bceb61f2 by giving them a types wid). Acceptance: no image, engine or program, runs a lookup while the cell equals a searchable wid (shown by reading every image kind's header writer and a mixed-case lookup run in each kind that searches), and boot-cells.f's comment says what the cell holds. Depends: none. Claim: unassigned.
