---
title: Throw E-FULL for SQLite I/O errors on a full disk
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:03:31.347448+01:00"
closed-at: "2026-12-22T18:09:27.021360+01:00"
---

Problem (norbert, review of omabox, 2026-12-22, /tmp/norbert-shmsize.md): src/lib/sqlite.f CLASS (~101) maps only the primary code FULL to E-FULL; SQLite raises SQLITE_IOERR_SHMSIZE (4874) when the disk is full while it sizes a WAL database's -shm, so Habu throws E-SQL and a program that tells its user the disk is full on E-FULL says something else. Acceptance: an SQLite I/O error whose system errno is ENOSPC (the Windows disk-full errors on Windows) throws E-FULL; a test shows it for the -shm case. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-sqlfull.
