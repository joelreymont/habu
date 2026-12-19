---
title: Let a caller gate each COM release
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:49:37.519827+01:00"
closed-at: "2026-12-19T22:58:50.080120+01:00"
close-reason: "COM:RELEASE-IF gates each interface, VARIANT and array release"
---

SWAI's COM scope port asks the native session guard before each release, as F#'s ComScope.Dispose does per object (SWAI Com.fs:97-104, :38-43); Habu releases every interface, VARIANT and SAFEARRAY cell an arena holds unconditionally (src/lib/com.f:194-203, com-variant.f:76-80). Settled (stuart, 2026-12-19, long-term rule, design /home/joel/Work/SolidWorksAI/.jj-ws.noindex/stuart-port/.out/design/com-scope-design.md 4.2): public COM:RELEASE-IF ( ^ARENA:arena ^x [ ^x -- bool ] -- ) ends the arena, asking the quotation before each release; false leaves that reference unreleased for good; task-local, restored on any exit; the gate lives in COM, not ARENA. Acceptance: the word, tested with a COM:OBJECT whose reference count is read, on PULSAR.
