---
title: Section the remaining OS-picking words as target words
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:59:21.175756+01:00"
---

Problem: docs/xcomp.md's rule (a word holding one system's own numbers or record layout is a target word) holds for the file libraries only; ~139 host words in other libraries pick by HB-TARGET-*? (os-socket/posix.f 21, process-tree.f 19, os-task/posix.f 8, os-process/posix.f 5, signal.f 4, others), so a cross-build's top level reading one silently gets the target's value; and the file libraries' path-syntax choices (fs.f JOIN-SEPARATOR, fs-anchored.f A-COMPONENT?/A-COMPONENT-OK, fs-mutate.f STAGE-CREATE) apply the target's rules to the build machine's names. Acceptance: each such word is a target word or provably the build machine's own, docs/xcomp.md's rule covers every library. Depends: the cross-build top-level stack (jb-xfs-int) landing. Claim: unassigned.
