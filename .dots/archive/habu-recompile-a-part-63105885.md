---
title: Recompile a part when an inserted earlier file lays its text
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:08:59.687025+01:00"
closed-at: "2026-12-22T19:35:37.169300+01:00"
close-reason: "A laid text's reference now has an EXTENTS entry (linker.f EXT-FILE), so the part compiles once an earlier file lays that text first; test/file-objects.f LAID-IN-CASE"
---

Problem (spelled-name lane, 2026-12-22): docs/architecture.md's dependency rule says a part depends on an earlier file laying a string its object lays, but a file newly inserted before it (test/file-objects.f case B2: pad.f becomes the build's first file and lays the facts text main.f's HI-TEXT lays) does not make it compile: main.f links its old object and two of the warm build's objects differ from the cold build's from PIECES on. A spelled-name match on pad.f's public SCRATCH and FIRST hid it until names matched only where lookup finds them. Acceptance: a warm build after inserting an earlier file that lays a part's laid text compiles that part, and its objects equal a cold build's; B2 passes as written with the spelled-name rule of habu-match-a-spelled-30603f6b. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-laidtext
