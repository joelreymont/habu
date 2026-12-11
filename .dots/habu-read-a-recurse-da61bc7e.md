---
title: Read a RECURSE hand through flows instead of binding blocks
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:32:31.684867+01:00"
---

Problem: LINK-HAND (src/core/checker.f:28531, `a b PAY TV!` at :28543) binds a returned RECURSE hand's block to the signature input's, so the record step (E-ADD-AS INPUT-FLOWS) gives the hand's input a flow to every output holding that block: /tmp/jerry-blocks2/h1.f's H records `flow 2 4 0 0` though input 2 never reaches output 4 (blocks design /tmp/jerry-bugs/blocks-design2-result.md F3). Acceptance: the hand's relation is read through flows; H's record has no 2->4 flow; every RECURSE escape probe in /tmp/jerry-blocks2 stays rejected at master's position; no program master accepts is rejected. Depends: none. Claim: unassigned.
