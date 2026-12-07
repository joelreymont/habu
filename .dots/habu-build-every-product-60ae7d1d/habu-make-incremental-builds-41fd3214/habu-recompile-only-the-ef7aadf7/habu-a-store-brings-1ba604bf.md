---
title: A store brings a part in when the part never reached the stored cell
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T17:27:27.619363+02:00"
---

Problem: a file's object is rebuilt for a change it cannot see, because the linker follows a stored value by piece, not by cell. a.f: `package AA public variable V  defer H ( -- n )  : RV ( -- n ) V @ ; ;package`; g.f has `: G ( -- n ) 1 ;`; b.f requires both and runs `: F ( -- n ) G ;  : SET ( -- ) [: F ;] is AA:H ;  SET`; c.f requires a.f and b.f and has `AA:RV constant SEEN`. A change to G's body rewrites c.f's object, though c.f reads only V. In src/habu/linker.f the store is recorded and followed by PAIR+ (:2570), STORER+ (:2582), STORES+ (:2694) and WALK-STORERS (:1434). The result is right; only work is wasted. Decision: a store is followed by cell only once the language keeps a run's reach within the extent it names; until then the wider rule is needed. Acceptance: a part depends on a stored value only when its walk reached the cell it was stored in; in this program c.f's object is linked, not rebuilt, as a case of test/file-objects.f; warm equals cold. Depends: habu-refuse-an-unbounded-05e30f47. Claim: unassigned.
