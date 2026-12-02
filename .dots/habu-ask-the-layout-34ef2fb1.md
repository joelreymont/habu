---
title: Ask the layout, not the ABI, for low data
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:48:38.320270+01:00"
---

Problem: src/habu/t0-arm64.f:213-215 LOW-DATA? answers a memory-layout fact by testing CTARGET-ABI:AAPCS64-LINUX, so an arm64 target with another ABI (Windows) gets the wrong answer for its layout. Acceptance: LOW-DATA? asks the target's layout, and linux-aarch64 and macos-aarch64 engines and programs stay byte-identical. Depends: none. Claim: unassigned.
