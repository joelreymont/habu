---
title: "Free the model test of the machine's speed"
status: active
priority: 1
issue-type: task
created-at: "2026-12-29T20:42:10.963199+01:00"
---

Problem: the suite model is red now and then on a busy machine, which holds up installs: checks of src/lib/net/model-test.f are decided by how long something takes, against test/AGENTS.md's rule on clocks: UNSENT-RECORD wants a resend's duration under 50 ms, cases of a held call count on a window that refills in one second, and two more places not found yet. Acceptance: every run passes with a tenth and a twentieth of a processor and with fourteen runs at once; each changed check still fails when what it guards is broken. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-keywait.
