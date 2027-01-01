---
title: "Cut the kernel object's framed form"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T06:40:31.535792+01:00"
---

Problem: KERNEL-OBJECT:WRITE (src/arch/arm64/kernel-object.f, src/arch/x86-64/kernel-object.f) frames the kernel object with a magic, a SHA-256 and the checker entries (src/habu/kernel-format.f SUM, CHECK-ENTRIES+, SEALED-AT) only for an installed hb whose build tool takes the kernel from it; the tree's own build reads the object a kernel part lays (KERNEL-OBJECT:LAY). Acceptance: WRITE, WRITE-OUT, SUM, CHECK-ENTRIES+, SEALED-AT and the format header's paragraph on them are gone, both machines' engines build cold and warm to the same bytes as before the cut apart from those words, and the installed hb builds the tree to its fixpoint. Depends: an installed hb on spark, neubau and pulsar whose tools/hb-build-core.f has KERNEL-PART. Claim: unassigned.
