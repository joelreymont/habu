---
title: Drop the ms bound from every capture word (timer lane 3)
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T22:34:19.445591+02:00"
---

Problem: Joel 2026-12-22 (interview, chosen option): "No clock: tests and builds never end on a timer; a hang shows its WAIT line and gets fixed." Habu's tests and tools still run children under a millisecond bound: CMD:RUN-CAPTURE, RUN-OUTCOME, RUN-RC and RUN (src/lib/process-command.f:504-559), RUN-ARGV-CAPTURE and RUN-ARGV-CAPTURE-OUTCOME (src/lib/process-argv.f:126, :137), the PTY harness words (src/lib/pty-harness.f) and PROCESS:POLL-IN-OR-TIMEOUT (src/lib/process.f:360) take one; check.f has a 120 s default run deadline (CHK-DEADLINE-MS, tools/check-core.f:47, used at :914) the seed build a bound (SEED-BUILD-TIMEOUT-MS, tools/seed.f:17), and chain-run kills each generation's build after BUILD-MS, 300 s (tools/chain-run.f:31, :63; tools/chain-run-build.f:4's EXIT-STATUS:TIMEOUT). AGENTS.md minimum rule (2026-12-08): those words keep their ms parameter and POLL-IN-OR-TIMEOUT stays public, since about 70 consumer calls pass a bound (dots, kiba, maki, niwa, omabox, pulsar-prod). Related: habu-sibling-process-tests-6d0d453e. Acceptance: no Habu test, check.f default or build runs under a time bound; check.f keeps --deadline-ms; the LSP's check child keeps its bound. Verify: rg -n 'CHK-DEADLINE-MS|BUILD-TIMEOUT-MS|BUILD-MS' tools src prints nothing; hb --load src/lib/process-test.f, src/lib/process-command-test.f and test/check-signal-test.f each rc 0. Depends: none. Claim: unassigned.
