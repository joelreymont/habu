---
title: Compile 250 patterns in an OPTIONAL in less
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.111995+01:00"
---

Problem: 250 joined patterns inside one OPTIONAL map 933,888 bytes to compile, so a few nested groups and FILTERs around them pass the 1 MiB src/lib/sparql/syntax.f promises: 250 nested groups around about 1,000 FILTERs map 1.1 to 1.26 MiB in five filter forms. Acceptance: the cause measured and removed; the OPTIONAL and the five forms within 1 MiB with room for what surrounds them, held by a heavy family; statements unchanged. Depends: none.
