---
title: State the http stop and idle-call cases as outcomes
status: active
priority: 2
issue-type: task
created-at: "2026-12-03T20:42:28.225143+01:00"
---

Problem: src/lib/net/http-test.f:3196 asserts a 200 ms wall-clock margin from HTTP:STOP to the flood's end, and :4188 a 50 ms bound on a SUBMIT reaching a worker; one ~200 ms wait for a CPU fails either alone (Habu suite failure on phil-nonewide; per-thread schedstat probes showed 198 ms CPU waits; a 250 ms injected delay reproduces F450). Acceptance: both cases assert outcomes, not elapsed time: the stopped flood's second connection gets no answer bytes, and a submitted call runs while both kept connections are still open; each new assert fails on the fault it stands for. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-httpclk.
