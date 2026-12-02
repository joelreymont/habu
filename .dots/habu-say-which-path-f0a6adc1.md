---
title: Say which path a cleanup at exit could not remove
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:08:27.141494+01:00"
---

Problem: src/lib/fs-mutate.f EXIT-REPORT (:1209-1219) writes only `hb: cleanup at exit threw -2105`, the code, when CLEANUP-AT-EXIT's run fails; the path and the reason the removal's own rejection carries are lost, so the reader cannot tell which file or directory stayed (an unregistered entry under a CLEANUP-DIR+ directory gave ENOTEMPTY). Acceptance: a failed exit cleanup writes the rejection's text naming the path and its cause, shown by a test whose registered directory holds an unregistered file. Depends: none. Claim: unassigned.
