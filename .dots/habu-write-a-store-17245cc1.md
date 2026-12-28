---
title: "Write a store's dead room again"
status: active
priority: 1
issue-type: task
created-at: "2026-12-27T19:35:03.401634+01:00"
---

Problem: a store's pages file only grows; the collector copies the whole live store, holding the writer, and under steady writes it never ends: a store past its threshold grew from 34.2 to 45.3 GB in 19 minutes with no collection published, since ESTIMATE starts again whenever a commit moved the root (src/lib/db.f:3670-3692; /tmp/carl-writeperf/log/w5-a.txt). Zen's store must stay within 1.2 times its user data while in use (Joel, 2026-12-26), a slack of 144 MB in 6.77 GB, so a copy writes 47 bytes for each byte it wins. Design with rulings: /tmp/carl-mutable/design.md: a commit writes into room earlier commits freed, once no root, snapshot, lease or other process can reach it; free room is a record of the commit; the root is two slots written in turn. It replaces design H2 (the collector off the writer turn, /tmp/carl-wcdz/design.md); H1, H1b and H1c stand. Acceptance: after 200,000 single writes, a large landing and a mass retraction the file stays within 1.2 times the user data with no copy of the store; a write waits for no collection; reopening after every prefix of a commit's writes gives the last durable commit; the specs of the changed machines are checked by TLC (possible again once neubau is back). Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-ownmap.
