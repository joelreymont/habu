---
title: "Pin no slot a pinned field's end already fixes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T13:00:10.478632+01:00"
---

Problem: src/core/type-family.f MEMBER-READS? (with ALIGN-MOVES?, commit 'Pin a field's own type only where it moves') pins a field's own type slot when an earlier field reads another width slot, though MEMBER-CELLS already pins that slot to one cell for a generic word, so the earlier fields end on a whole cell in every instance the word accepts: STRUCTURE s2<s,t> DERIVE addr FIELD a s FIELD d t, a generic word reading S2:D called at s2<n,str> is rejected (rc 70, 't ... is one cell; str is 2 cells') though D is at 8 in s2<n,str> and s2<n,u8>. MEMBER-AT, where s is closed at u8 and t open, still needs the pin. Acceptance: that call is accepted; MEMBER-AT's offsets stay right where s is narrower than a cell; the s2 case is a test. Depends: none. Claim: unassigned.
