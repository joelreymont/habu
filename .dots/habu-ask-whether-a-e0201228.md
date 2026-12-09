---
title: Ask whether a walk end is bound without interning it
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T08:15:40.901911+01:00"
---

Problem: OUTER-ALWAYS (emit-arms.f near :469) looks the end up with VAR, which interns the variable and counts a read where only a question is asked; the repeated-BIND lane needed a second word (MET-GIVEN?) for GIVEN?'s meaning to avoid it. Acceptance: OUTER-ALWAYS looks up with FOUND-VAR and answers none for a variable not yet met; MET-GIVEN? is deleted and its caller uses GIVEN?; statements change only in variable numbering (each change explained); answers equal; no Zen corpus statement slower. Depends: the repeated-BIND lane (yrynxvvm) landed.
