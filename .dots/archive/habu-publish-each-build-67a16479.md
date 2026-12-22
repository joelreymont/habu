---
title: Publish each build object when it is written
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.800111+01:00"
closed-at: "2026-12-22T21:23:09.325321+01:00"
close-reason: WRITE-OBJECT stages and publishes each object at once; the publish group and EXIT-PUBLISH are gone
---

Problem: the build's object publish group (src/habu/linker.f OBJ-GROUP/OBJ-OWNER :284-285, PUBLISH and RUN-STAGED :5706-5712, EXIT-PUBLISH :5789-5801) defers renames to the build's end only to batch syncs (commit c9d2ebafd24e); once PUBLISH-CACHED syncs nothing (dot habu-treat-a-damaged-72864d1e, change qspylxtp) the deferral serves nothing. Acceptance: WRITE-OBJECT stages and publishes each object at once as STAGED-WRITE does; the group words and EXIT-PUBLISH are gone; docs/architecture.md says objects appear when written. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-pubeach.
