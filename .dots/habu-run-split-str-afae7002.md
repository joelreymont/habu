---
title: "Run split-str-deep's texts under the marker"
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:48:02.864537+01:00"
---

Problem: test/split-str-deep.f's texts run in src/lib/test/subject-child.f, an unmarked file, since SUBJECT:RUN spawns hb instead of forking a marked child, so a split walk that runs only under the marker (E-INST-MARKED / SPLIT-MARKED) is never reached; its labels '... nested 1024 deep splits' and '... 2048 entries splits' only show the texts load. Acceptance: the deep and wide texts run under the marker and the test fails when the marked split walk is broken. Depends: none. Claim: unassigned.
