---
title: "Remove the checker's package mirror once xref.f's provider runs"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T01:22:01.896567+02:00"
closed-at: "2026-12-08T10:02:42.418318+01:00"
close-reason: no one shown to meet it
---

Problem: after src/habu/xref.f INSTALL (:277-280) the checker's PKG-LIVE-XT is xref's LIVE (:254), which reads the engine's PKG-REC/PUB/PRI cells; xref.f:814-815 undefines CHECKER-PKG-BOOT-LIVE (checker.f:1829), the only caller of CHECKER-PKG-MIRROR (:1816). So nothing reads CHECKER-PACKAGE-MODE, -NAME or -U (checker.f:1761-1763) once hb runs: CK-REC-BIND (:13200), PKG-LIT-TOK (:20846) and CHECKER-RESOLVE:AUTHORITY (:1863) all go through PKG-LIVE-XT; CHECKER-PUBLIC/-PRIVATE (:12981, :12988) and CHECKER-END-PACKAGE (:12941) only write the mirror; the replay snapshot (:26243-26310) copies it out and back. Probe (dot habu-find-a-case-e8da9eb6): after a build inside a host package with PKG-RECOVER's resync (src/habu/interpreter.f:1038) removed the mirror reads mode 0 length 0 against 1 and 11 with it, and no later definition behaves differently. So the resyncs at src/habu/interpreter.f:1038 (PKG-RECOVER) and :1231 (PKG-CLEAR) and the mirror writes run for nothing after boot. Not known: whether CHECKER-RESYNC:MIRROR's SLOTS (src/core/checker.f:12324, using-slot names read back from wids) is read after a throw; what the boot window (checker.f loaded, xref.f not yet installed) needs from the mirror. Acceptance: each mirror read and write is shown live or dead with path:line; dead writes and resyncs go, and if the boot provider can read the engine cells as LIVE does, the mirror goes entirely; test/name-length-test.f:91, which reads CHECKER-PACKAGE-U directly, goes with it. habu2.f's resync drain (:9080) is machinery being replaced: a note in habu-move-the-interpreter-d35780fa, not a patch. Files: src/core/checker.f, src/habu/interpreter.f, src/habu/xref.f, test/name-length-test.f. Verify: bin/hb rebuilt, bin/hb --load test/run.f (full suite: shared checker behaviour). Depends: none. Ownership: jerry. Claim: unassigned.
