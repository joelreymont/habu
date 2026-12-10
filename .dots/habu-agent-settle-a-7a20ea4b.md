---
title: "AGENT: settle a halted call and answer how a run ended"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:35:22.940735+01:00"
---

Problem: a halt served while AGENT's call rests or holds leaves the call started, and AGENT:CLOSE then throws E-STATE and leaks the call's arena and gate (agent.f CALL-FREED; MODEL's header asks a task that may be halted to CANCEL and AWAIT each started call). RUN answers nothing, so a harness tells done, stopped and limited apart only by the report text. The comments on RUN, OPEN and MODEL:AWAIT say what is false since compaction landed. Acceptance: CLOSE after such a halt frees everything; RUN answers whether the run was done, stopped or limited; those comments say what the code does. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-settle.
