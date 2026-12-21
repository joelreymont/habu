---
title: "Wake DB:AWAIT-COMMIT on Windows from the store directory's change notice"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:38:39.800818+01:00"
---

Problem: on Windows a WAKE-ON-COMMIT scope opens no notice and AWAIT-COMMIT answers only another task's writes in this process (AWAIT-MARK), so a commit by another process wakes nobody there. Settled approach (design /tmp/jerry-bugs/design-db-xwake-result.md 3.2 Windows): FindFirstChangeNotificationW on the store's directory (FILE_NOTIFY_CHANGE_FILE_NAME), a wait on that handle and the task's wake event (TASK:QUEUE) with the deadline, FindNextChangeNotification to re-arm, FindCloseChangeNotification at the end, halts served around the wait. Acceptance: on Windows a commit by another process wakes an AWAIT-COMMIT waiter with no timer; tests run on pulsar's Windows. Depends: habu-wake-db-commit-a6b8d086. Claim: unassigned.
