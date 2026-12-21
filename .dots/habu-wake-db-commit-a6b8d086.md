---
title: Wake DB commit waiters across processes, wait for the writer lock without a poll
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.397444+01:00"
---

Problem: DB:WAKE-ON-COMMIT wakes only this process's waiters (COMMIT-WAKE db.f), so Zen's worker polls every 250 ms to see other zend processes' commits; writers poll <root>.native-lock every 10 ms (AWAIT-LOCK, generated from lean-habu StableWriter.lean). carl, /tmp/carl-xwake/jerry-request.md. Settled design: /tmp/jerry-bugs/design-db-xwake-result.md (Fable): a lock-wait task blocking in the kernel's lock queue (changed in StableWriter.lean, regenerated); an inotify watch of the store directory held by WAKE-ON-COMMIT for a local store and a new word DB:AWAIT-COMMIT ( ^waker ms -- bool ) (name approved by Joel 2026-12-21, interview); specs DbLockClaim.tla and DbCommitNotice.tla checked by TLC through norbert; Windows as its own lane. Acceptance: a commit by any process wakes an AWAIT-COMMIT waiter with no timer; a waiting writer takes the lock at its release with no poll; specs pass TLC. Depends: none. Claim: jerry.
