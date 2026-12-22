---
title: Build every object through one path
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T18:54:42.571393+01:00"
---

Problem: an engine build saves its pre-checker core as one kernel object (.hko: src/habu/kernel-format.f, tools/hb-build-core.f KERNEL-BUILD and ADOPT?, src/habu/link-kernel.f NATIVE:READ) and every later file as per-part objects (.hfo: src/habu/linker.f OBJECT$, READ-SEALED), with two formats, readers, names, reuse and failure rules. Joel 2026-12-22: "there's no distinction as far as i know. any damaged (not torn!) object file should be recompiled from source." "i don't like this split, we need to look into it" "this smells strongly! we should not have 2 separate paths here!" "fix this!" On "the core's emitted code should go through the same object writer, reader and reuse rule as everything else, with one format that carries machine code and its references": "this is the way!" Acceptance: one path writes, names, reads and reuses every object a build makes; a damaged object of any kind is recompiled from source; warm = cold. Depends: design /tmp/jerry-bugs/design-one-object-kind.md. Claim: agent=jerry workspace=.jj-ws.noindex/jb-onepath (step 1).
