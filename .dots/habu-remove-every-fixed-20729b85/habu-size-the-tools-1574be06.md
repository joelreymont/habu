---
title: "Size the tools' fixed buffers by what they hold"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.673654+01:00"
closed-at: "2026-12-22T20:32:37.649003+01:00"
---

Problem: fixed buffers in tools reject or cut their input: tools/zed-run-lib.f:23-25 CMD-CAP, DEST-CAP, SCRATCH-CAP; tools/tier0-profile.f:18 SRC-CAP; tools/lint/text.f:23 LINT-SLAB:MAX-BYTES and :131 LINT-SPLIT:SMAX; tools/hb-build-lib.f:475 HBB-TEXTS-CAP; tools/gate-json-assert-core.f:12 GJA-LINE-MAX; src/lib/program-id.f:16 VERSION-CAP; src/core/generated-declaration.f:34 SPAN-CAP. Acceptance: none of these caps remains; each holds what it is given; their tests pass. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-tools
