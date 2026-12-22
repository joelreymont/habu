---
title: Walk any tree depth and take any store path
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.808690+01:00"
closed-at: "2026-12-22T20:27:44.551599+01:00"
close-reason: "REMOVE-TREE already walks by descriptors and removes a tree past PATH-CAP (fs-mutate test); DB's own 4096 path cap removed for the target's PATH-CAP"
---

Problem: src/lib/fs.f:341 bounds a walked tree's depth by PATH-CAP, so REMOVE-TREE cannot remove a tree made past PATH_MAX with openat; src/os/linux/target.f:17 PATH-CAP 4095 is Habu's own, rejecting paths the OS takes on Windows. Acceptance: any tree the OS made is walked and removed; a store path as long as the OS takes; fs and db tests pass. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-fs
