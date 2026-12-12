---
title: Name the call chain of an uncaught throw
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T22:11:49.427261+01:00"
---

Problem: an uncaught throw's record (src/habu/interpreter.f THROWN-AT, THROWER, THROWER-NOTE) names only the word whose throw began it and the running top-level token; the engine keeps no call chain, so the words between are lost. A Tender test case that threw SCRAPE:E-STOPPED from a fetch two calls down printed only SCRAPE:STOPPED and the suite's top-level RUN (reproducer ~/stuart-runs/name-throw/one-throw.f on spark, output before.out:86-91 there); its lane misread it as an earlier case's throw, and two root-cause lanes chased that through 57 runs. Acceptance: an uncaught throw's record names the Habu words on the call chain from the throw up to the top-level token (arm64 keeps frame records, docs/debugging.md 'Cross-checking with external perf'; x86-64 too), with no cost to a throw that a catch answers beyond what the chain's capture needs, measured; a test shows a throw three words down named with its callers. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/call-chain
