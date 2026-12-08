---
title: "Resolve a bare parses: use by load order"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-01T15:11:22.034033+02:00"
closed-at: "2026-12-08T10:02:41.699576+01:00"
close-reason: no one shown to meet it
---

Problem: the LSP's file graph decides what a bare word means per file, not at the point of the load, so a file loaded twice is read one way. With d.f `package DEMO public : W ( -- ) parse-name drop ; parses: W 1 ;package`, a.f `W \ require dep.f` and an entry file of `: W ( -- ) ;`, `require d.f`, `include a.f`, `package DEMO`, `include a.f`, `;package`, one per line, the second include loads dep.f, because inside DEMO W parses the `\`; but LSP-WORKSPACE:REACHING dep.f names neither file and reports none it could not read. The entry file is missed too when a.f loads dep.f through a c.f. tools/source-discovery.f SD-R-USABLE? (:533) weighs the declarations of a name over the whole graph; where it can tell, it rejects sound source: `: W ( -- ) ; package P W require dep.f : W ( -- ) parse-name drop ; parses: W 1 ;package` is E-DISC-SHADOW. The walk is being replaced by the load itself, `hb --check` (docs/design.md "Machinery being replaced"), so it is not patched; this is a case for the replacement. Acceptance: a references request resolves each use as the engine does at that point of the load, so it misses none of these files; an LSP test holds the three programs. Depends: none. Claim: unassigned.
