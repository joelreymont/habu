---
title: "Copy a prefixed IRI's text before keeping it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T21:13:05.000897+01:00"
---

Problem (from reading, unconfirmed): +TYPED? (src/lib/sparql/emit-binding.f:816-820) passes KNOWN-TEXT$ to +TEXT-ARG, whose TEXT-PARAMETER (emit-parameter.f:331) keeps the text uncopied; for a prefixed-name IRI that is IRI-NAME's slice of PLAN-KNOWN-TEXT (emit.f:635), which the next call resets. Hunt: /home/joel/carl-briefs/zen-load/kt.md. Acceptance: two prefixed-name IRI constants on a strings slot compile to two parameters with their own texts; a test fails without the fix. Depends: none.
