---
title: "Resolve a store's root directory once, not at every publication"
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T22:23:06.267765+01:00"
---

Problem: a transaction names its store's files by path: the lock, the selector, the pages and the root are each opened by path (about 11 path walks a commit), and PUBLISH-ROOT (db.f:2223) publishes the root with FS:ATOMIC-WRITE-PRIVATE-SYNCED, which runs realpath (fs-mutate.f:691) at every commit: ~7.4 KB of stack, 5 readlinkat (carl /tmp/carl-jerry-1226d.md). Because each open resolves the path again, a store directory replaced during a transaction by a link to another store's directory makes the commit replace that store's root without its lock; both then read E-CORRUPT (store root hunt, 2026-12-26). db.f states nothing about a store directory moved while open. Acceptance: a transaction opens its store's directory once, before the lock, and opens and publishes every file of the transaction (GC and creation included) against it; a commit resolves no path; the swap case commits into the directory whose lock it holds and the other store reads intact; db.f's header states what a moved or removed store directory does; generated words emitted from lean-habu; the publication word is FS:PUBLISH-AT ( fd str str -- ), the name Joel chose 2026-12-27 (interview); no other new public name without Joel. Depends: habu-name-the-store-521ad44d, habu-hold-a-store-e9cdd4df. Claim: unassigned.
