---
title: Stop a build only for an object it truly cannot read
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.821875+01:00"
---

Problem: LINKER's UNREADABLE (src/habu/link-kernel.f:64-69) throws E-DAMAGED-OBJECT, but once a damaged object is a miss (change qspylxtp) it is thrown only for an object that cannot be opened, stat'ed or mapped for a reason other than damage, so its name and text say the wrong thing. Acceptance: such a failure states its real cause (the FS error or a code that names it); no thrower says damaged for an undamaged file. Depends: habu-treat-a-damaged-72864d1e; any new name approved by Joel. Claim: unassigned.
