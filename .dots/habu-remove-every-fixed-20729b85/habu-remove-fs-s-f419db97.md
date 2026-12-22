---
title: "Remove FS's errno text, tree depth, store path and retry caps"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.808690+01:00"
---

Problem: src/lib/fs.f:51 TEXT-CAP 64 cuts FS:ERRNO$ (Windows texts run longer); src/lib/fs.f:341 bounds a walked tree's depth by PATH-CAP, so REMOVE-TREE cannot remove a tree made past PATH_MAX with openat; src/lib/db.f:169 PATH-CAP 4096 is Habu's own, rejecting paths the OS takes on Windows; src/lib/fs-mutate.f:48-49 ATOMIC-RETRIES and TMP-RETRIES 64 give up on random names. Acceptance: errno text whole; any tree the OS made is walked and removed; a store path as long as the OS takes; names tried until one is free; fs and db tests pass. Census: /tmp/jerry-bugs/caps-B.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-fs
