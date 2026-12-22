---
title: Zip a source without copying it to a temp file
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T18:11:49.439259+01:00"
---

Problem (norbert, 2026-12-22): src/lib/zip.f SNAPSHOT-OPEN (~44) copies each source into an unnamed temp file before archiving it (kevin's zz-search.f and xlsx.f: 0.8 MB/s on spark). Acceptance: the reason for the copy stated; a source archived without a copy where the format allows it (a data descriptor), output readable by the readers kevin's tools target. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-zipsnap (cause first).
