---
title: Name the revision of an engine git cannot name
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T12:06:11.755778+01:00"
---

Problem: neubau's installed hb (habu-trees/tree-7bmf2ui4, REVISION 89a5458d, installed 2026-12-15 11:45) prints '(unknown)' for --version while spark's build of the same commit prints it. tools/hb-build-core.f TAKE-REVISION (~392) asks git when the engine tree holds .git and exits without reading the tree's REVISION file when git answers nothing (jerry, 2026-12-15); neubau's Habu checkouts hold .git. Acceptance: the cause on neubau shown; a build whose git names no revision takes the tree's REVISION file, with a test that fails without it; neubau's hb reinstalled from a build that prints its commit. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hbrev.
