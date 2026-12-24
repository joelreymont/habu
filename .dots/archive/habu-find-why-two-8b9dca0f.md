---
title: Find why two engine builds sharing an out root failed
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T07:26:32.832102+01:00"
closed-at: "2026-12-24T07:36:39.547672+01:00"
---

Problem: two engine cross-builds run at once from one candidate hb with one HABU_OUT and TMPDIR (`--engine --target macos-aarch64` and `--engine --target windows-x86-64`): the Windows one failed rc 70 with error[E-EXPORT-UNDEFINED]: cannot find word BOOT:block-note to export --> src/core/arena-pages.f:84:8, naming the root checkout /home/joel/Work/habu/src/core/arena-pages.f though the build ran in a workspace; the same Windows build alone right after (warm) succeeded (nowait lane 2026-12-24). src/lib/build-out.f says builds sharing an out root are safe (spec/OutRoot.tla). Acceptance: the cause found and fixed at its source, with a test that runs two builds of different targets at once into one out root; or shown not a Habu defect with evidence. Depends: none. Claim: unassigned.
