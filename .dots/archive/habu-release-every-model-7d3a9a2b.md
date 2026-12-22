---
title: Release every model call gate in a finally
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:18:32.879729+01:00"
closed-at: "2026-12-22T18:24:08.884817+01:00"
close-reason: Every gated section in model.f releases its gate in finally; none can throw outside its catch, so no new test
---

Problem (gate-release lane, 2026-12-22): src/lib/net/model.f BEGIN-GATED (~4117), REQUIRE-GOING (~4131), END-CALL (~4140), STOP-GATED (~6918) and CANCEL (~6936) take a call's GATE and release it after a catch with no finally, so code after the catch that throws (an allocation) leaves the gate taken and every later waiter on that call hangs, as BEGIN-AGAIN did before 709ff7a1. Acceptance: every gated section in model.f releases its gate in a finally; a section shown able to throw after its catch gets a test that hangs before and passes after. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-gatefin.
