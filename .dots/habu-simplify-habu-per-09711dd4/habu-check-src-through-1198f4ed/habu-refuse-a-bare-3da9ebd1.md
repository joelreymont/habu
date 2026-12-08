---
title: "Find a load behind a parsing word used before its parses: line"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-01T16:16:14.330579+02:00"
closed-at: "2026-12-08T10:02:41.675481+01:00"
close-reason: no one shown to meet it
---

Problem: the LSP's file graph misses a load when a global parsing word is used before its `parses:` line. An entry file of `package P : W ( -- ) ; ;package`, then `: W ( -- ) parse-name drop parse-name drop parse-name drop ;`, then `W create W \ require dep.f`, then `parses: W 3`, each on its own line, loads dep.f, because W takes `create`, `W` and `\`; but LSP-WORKSPACE:REACHING dep.f names neither the entry file nor a file it could not read. tools/source-discovery.f reads the early use as source, so `create W` counts as a second declaration and disables the global record, and SD-R-USE-OK? (:565) lets a bare use of a disabled global record through without the E-DISC-SHADOW it gives a package's. The walk is being replaced by the load itself, `hb --check` (docs/design.md "Machinery being replaced"), so it is not patched; this is a case for the replacement. Acceptance: the files a references request searches include the entry file, or the request names it as one it could not follow; an LSP test holds the program. Depends: none. Claim: unassigned.
