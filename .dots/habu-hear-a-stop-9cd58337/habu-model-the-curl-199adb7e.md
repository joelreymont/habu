---
title: "Model the CURL loop's stop latch in TLA+"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-12T21:26:08.497480+01:00"
closed-at: "2026-12-17T12:11:37.292534+01:00"
---

Problem: the stop design (/tmp/stuart/stop-design/design.md, adopted) adds a latch between CURL's loop task and the main thread (the loop polls the stop descriptor while the latch is clear, sets it and wakes the main thread; the main thread asks before each park, runs the hook, then clears and wakes the loop in a finally), and a take's fault while the request still waits in ModelCall.tla; Habu's AGENTS.md wants a TLC-checked spec for a machine that coordinates tasks. Acceptance: a new spec with configs and the design's three mutants (ask only after the park; wake before clear; no wake on re-arm), each meant to fail, its properties as the design states; ModelCall.tla gains the disjunct and spec/README.md says both; SANY parses all; the TLC ask for norbert written. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/stop-spec
