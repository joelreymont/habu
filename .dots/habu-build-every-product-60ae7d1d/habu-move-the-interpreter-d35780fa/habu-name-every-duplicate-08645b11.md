---
title: Name every duplicate the engine rejects silently
status: closed
priority: 3
issue-type: task
created-at: "2026-10-03T21:18:22.276655+03:00"
closed-at: "2026-12-07T18:35:05.047532+01:00"
---

Duplicates the checker sees but no check names. A CAST: of a checker-only name exits 78 with nothing on stderr under --load and in every check.f form (REGISTER-CAST route). defer and TRUSTED: of a checker-only name exit 0. A does> child's duplicate is never rejected. The engine's wall should say 'duplicate definition: NAME at FILE:LINE' for all of them, as it does for a TYPED-VARIABLE or DEFER-LAYOUT-BUFFER duplicate of a STRUCTURE's generated name (printf 'STRUCTURE ckdprod FIELD x n ;STRUCTURE\nTYPED-VARIABLE CKDPROD:MAKE n\n': rc 78, 'FILE:2: duplicate definition: CKDPROD:MAKE'). It is an acceptance case of its parent, habu-move-the-interpreter-d35780fa: fix it in the code that stays, never in the machinery the parent replaces.
