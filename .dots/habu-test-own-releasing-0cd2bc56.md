---
title: Test OWN releasing a live interface it cannot hold
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T16:29:51.710002+01:00"
---

com.f's OWN releases a live interface at once when its arena cannot take the reference (OUT-SLOT throws), and nothing tests it: com-test.f:449 passes COM:NULL, com-object-test.f:137 takes the normal path. A com-test case owns a live COM:OBJECT into FULL-ARENA and expects E-LIMIT with the object's count back where it was. Found by the COM re-review (2026-12-20).
