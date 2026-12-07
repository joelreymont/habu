---
title: "Leave no sibling beside a killed build's output"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T09:47:52.325902+01:00"
---

Problem: hb-build writes its -o output and other files outside the out root through a temporary sibling renamed over the target (tools/hb-build-lib.f:247, :328; src/habu/link-map.f:352; src/habu/link-data.f:750 when the path is outside the out root); a build killed by SIGKILL, an OOM kill or a power cut leaves that .tmp- sibling beside the user's file for good, and no later build looks there. Acceptance: a killed build leaves no file beside an output outside the out root, or a later build removes it, without removing a running build's. Depends: none. Claim: unassigned.
