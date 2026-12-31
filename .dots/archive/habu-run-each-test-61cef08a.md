---
title: Run each test on objects its run already built
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T13:58:37.140515+01:00"
closed-at: "2026-12-31T14:15:51.914819+01:00"
---

Problem: about 20 test files give their builds a private HABU_OUT, so each first recompiles Habu's own 257 files: 1.2 to 2.4 s of CPU where a warm build takes 0.3 (test/aot-shifted-bytes.f makes 25 builds that way, 77 s alone), and about 20 suites start at once on the run's empty root. Joel 2026-12-30: rebuild and test should take a minute or less. Acceptance: only a test of the root itself has its own; the run's root is filled once; no check is dropped; the suite's CPU and wall time are stated before and after. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-warmroot.
