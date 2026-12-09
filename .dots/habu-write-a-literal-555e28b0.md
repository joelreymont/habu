---
title: "Write a literal's constant JSON once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:56:17.248727+01:00"
---

Problem: TERM-JSON (src/lib/sparql/emit-parameter.f) runs once per constant, and for each literal TERM-START (src/lib/sparql/store.f) escapes the constant prefix {"type":"literal","value": again, and each language tag gets a node and an escape of its own (tools/sparql-profile.f filt890, values3183: one per literal). Acceptance: the prefix is written as kept bytes, a language tag escaped once per plan; same SQL and parameters for every statement; no peak up and no accepted limit down. Depends: none.
