---
title: Follow the package a load leaves open
status: closed
priority: 2
issue-type: task
created-at: "2026-11-01T19:24:07.796863+02:00"
closed-at: "2026-12-08T10:02:41.663629+01:00"
close-reason: no one shown to meet it
---

Problem: the LSP's file graph misses a load after a `require` that leaves a package open. With y.f `package Y public : W ( -- ) parse-name drop ; parses: W 1 private`, an entry file of two lines, `require y.f` and `W \ require dep.f`, loads dep.f, because W, found in the open package Y, parses the `\`; but LSP-WORKSPACE:REACHING dep.f names neither the entry file nor a file it could not read, so a references request silently leaves it out. tools/source-discovery.f walks each file alone, from outside every package (RUN-SELECTED :1239), so it never learns that a load left Y open, and reads `\` as a comment. The walk is being replaced by the load itself, `hb --check` (docs/design.md "Machinery being replaced"), so it is not patched; this is a case for the replacement. Acceptance: the files a references request searches include every file whose load reaches the subject, the entry above among them, or the request names the file it could not follow; an LSP test holds the program. Depends: none. Claim: unassigned.
