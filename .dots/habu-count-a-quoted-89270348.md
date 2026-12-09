---
title: "Count a quoted literal's parted character once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:30:26.170943+01:00"
---

Problem: src/lib/sparql/runtime.sql's quoted-literal estimate (the `apart` column of IF quoted, near :902-910) counts a character whose cases differ from its own {c,lower,upper} (ſ, K, ς, ǅ) as 2 colours under i, where PostgreSQL's subcolorcvec gives its cases one colour until another character of the literal parts their block (fd31b81d fixed the same count for unquoted patterns). Each extra colour adds 48 bytes per state, so a q-flag literal near the 4 MiB bound may be rejected though PostgreSQL compiles it within it. Acceptance: a quoted literal's colour count equals PostgreSQL's for literals of parted characters alone, mixed with their cases' plain characters, and repeated; none below; a literal PostgreSQL compiles within the bound and master rejects is accepted. Depends: none.
