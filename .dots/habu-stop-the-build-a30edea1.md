---
title: Stop the build on an axiom naming no word
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T14:58:32.073210+01:00"
---

Problem: src/core/checker.f NORET-SYM-AXIOM accepts any symbol below BUILD-SYM-END, which shows only that the name was interned (KEYWORD-EFFECTS :14587), not that a word holds it; a stale axiom naming a deleted word (EFFECT ITEM after c2801dfa) silently did nothing and master went red. The words axioms name are defined after PRIMS-END (effect.f, OWNED-RECORDS). Acceptance: at the build's close, an axiom whose symbol got no record stops the build naming it; a probe axiom on a missing word stops a build. Depends: none.
