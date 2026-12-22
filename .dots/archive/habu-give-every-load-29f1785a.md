---
title: Give every load and part its own object
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T21:14:20.927958+01:00"
closed-at: "2026-12-22T21:23:43.152667+01:00"
close-reason: "OBJECT$ writes the source path's . and + twice; test/file-objects.f CLASH-CASE"
---

Problem: OBJECT$ (src/habu/linker.f:767-787) names a load's object <source path>.N and a part's +K, so a source named a.f.2 or a.f+1 shares the object of a.f's second load or second part; each fails the other's key and both recompile on every build (its own comment says so). Acceptance: no two (source, load, part) share an object path, by an encoding no source path can spell; a program that loads a.f twice and also a.f.2 builds warm with nothing recompiled, by a test that fails before. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-objname.
