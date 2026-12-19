---
title: Stop a build whose builder lays records the tree reads differently
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T23:00:31.026581+01:00"
---

Problem: the hb that runs a build writes the image's units trailers and copy steps in its own layout while the image's code, from the tree, reads the tree's; after a layout change (39c56f38) an engine built by an older hb faults at run time (E-MEMORY-FAULT in CALL-ENTRY or STARTS?) instead of the build stopping: stuart's windows-x86-64 hb.exe and his Linux stage-1 engines (/tmp/jb-winfault, /tmp/stuart-winfault). docs/bootstrap.md 'Staged hosts' requires a stage, but nothing checks it. Acceptance: a design (no format versions: hard cutover) for the build to notice that its builder's record layout differs from the tree's and stop with a message naming the stage to build, cross-builds included, without running the builder's own NDICT words on the tree's records; then the check, and a test that a build by a builder of the old layout stops. Depends: none. Claim: unassigned.
