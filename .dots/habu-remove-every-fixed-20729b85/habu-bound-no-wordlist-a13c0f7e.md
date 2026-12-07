---
title: Admit any wordlist id in the access policy
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T02:22:15.935261+01:00"
closed-at: "2026-12-07T18:34:34.359497+01:00"
---

Problem: the sealed access policy is a fixed 1 KB bitmap in hb's DATA (src/habu/layout.f:884-888, POLICY-WID-MAX 8192), and a wordlist id at or above 8192 is rejected once sealed (src/habu/interpreter.f:513; the arm64 check habu1.f:3702 and kernel-x64.f:2820 compare against the constant). A program that makes more than 8192 wordlists has every later package rejected, a limit Habu set itself. Acceptance: the policy admits any wordlist id a process can make, with no fixed bound and no cap die; vocabulary-test and the sealed-load tests pass. Depends: none. Claim: unassigned.
