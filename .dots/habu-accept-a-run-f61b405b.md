---
title: "Accept a run copy's hand that never reaches a stored copy"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:07:20.982811+01:00"
---

Problem: /tmp/jb-e4f/probes/v3.f, `: H [: RUN-KR ;] dup X0P ! KR @ swap execute ;`, reduced from model-safe d23/q02718 (with d23/q02770 the same pattern; /tmp/jb-hold/dumps), is rejected on master and with the run-charge fix: the run copy's hand reaches the stored copy. Acceptance: v3, q02718 and q02770 accepted, the cause fixed; nothing unsafe accepted (checker-soundness); the 9351 programs change verdict only toward the model, message differences shown true. Depends: habu-keep-a-run-7527b078.
