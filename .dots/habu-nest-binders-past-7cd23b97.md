---
title: Nest binders past 32 in one effect
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T16:13:03.768597+01:00"
---

Problem: src/core/checker.f BINDER-DEPTH-MAX (32, :8478) sizes fixed tables (BIND-DOMAINS :8487, src/core/render.f RBIND :316, src/core/check-walk.f GUEST-CAP :3908), so a signature nesting more binders is rejected (SIG-FORALL-DOMAIN, checker.f :9226-9228) and a sig-less word whose inferred effect nests more is left unrecorded with W-EFFECT-NOT-RECORDED (render.f RBIND-FULL, REC-REJECT-WHY, REC-REJECT-HELP): test/engine-suite.f RSF33 reaches 33 through 33 straight-line calls of `T-UN ( forall<p,[ a -- ]> -- a )`. test/diag-position-test.f TEST-NOT-RECORDED and tools/lsp-test-lib.f WIDENS trigger W-EFFECT-NOT-RECORDED with 33 binders, so they move to a trigger this change keeps: `defer V-T ( -- n ) : WIDE [: V-T ;] catch ;` (a stale cell, which no facts text can say). The cap is Habu's own table; Joel chose its removal on 2026-12-07 over his 2026-10-30 fixed limit. Acceptance: binders nest as deep as any effect may (EFFECT-DEPTH-MAX); RSF33's word records and its caller certifies; the BINDER-DEPTH-MAX reasons go. Depends: none. Claim: unassigned.
