---
title: "Wait out a scanner's hold when removing on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:25:50.534358+01:00"
---

Problem: on PULSAR, REMOVE-TREE intermittently throws E-FS-IO -2105 'cannot remove <file>: Permission denied' on a file just written: OPEN-ENTRY's NtCreateFile for DELETE gets STATUS_SHARING_VIOLATION (0xC0000043), mapped to EACCES, although Habu opens every file with SHARE-ALL, so another process (Defender real-time scanning, MsSense, SearchIndexer or OneDrive run there; none identified) holds it without FILE_SHARE_DELETE. Once in 640 rounds it threw ENOTEMPTY instead, unexplained. 5 failures in 640 rounds of swai's tests-windows files (stuart's PULSAR hunt, 2026-12-19, reproducer /tmp/stuart-winfs/probe/seq.f, records in SWAI dot SWAI-find-why-model-e201da93). RENAME-HELD in src/lib/os-file/windows.f already waits out the same hold for renames. Settled (stuart, 2026-12-19, long-term rule): Habu's Windows removal waits a bounded time on a sharing violation, as RENAME-HELD does for renames; the ENOTEMPTY's cause is found and fixed in the same place. Acceptance: the cause of each failure fixed in os-file/windows.f, with tests, and seq.f's rounds on PULSAR free of both.

Landed (squlmsmw): the sharing-violation half — UNDER-ENTRY and PATH-ENTRY wait a hold out up to HELD-MS. Remaining: ENOTEMPTY's cause; the next experiment logs DISPOSE's NO-EX? fallbacks, LSTAT-AT? answers of false, and on ENOTEMPTY lists the folder with each name's open status and holders and retries rmdir at 1, 10 and 100 ms (candidates: plain disposition, a removed name still listed, a skipped name, an entry added after the listing).
