---
title: Find a load required under using
status: closed
priority: 2
issue-type: task
created-at: "2026-11-01T09:12:30.310430+02:00"
closed-at: "2026-12-08T10:02:41.651481+01:00"
close-reason: no one shown to meet it
---

Problem: the LSP's file graph misses a load hidden behind a parsing word that `using` brings in. With q.f `package Q public : W ( -- ) parse-name drop ; parses: W 1 ;package`, an entry file of four lines, `require q.f`, `using Q`, `W \ require dep.f` and `;using`, loads dep.f, because W parses the `\`; but LSP-WORKSPACE:REACHING dep.f names neither the entry file nor a file it could not read, and a references request silently leaves it out. The same lines inside `package P ... ;package` are missed too. tools/source-discovery.f matches a bare use against the open package and the globals (SD-R-KEY-MATCH? :388, SD-R-FIND :593), never against a `using` import, and reads `\` as a comment. The walk is being replaced by the load itself, `hb --check` (docs/design.md "Machinery being replaced"), so it is not patched; this is a case for the replacement. Acceptance: the files a references request searches include both entry files, or the request names the file it could not follow; an LSP test holds both programs. Depends: none. Claim: unassigned.
