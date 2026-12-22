---
title: Match a spelled name only where lookup finds it
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:43:15.045956+01:00"
closed-at: "2026-12-22T19:24:02.456993+01:00"
---

Problem (object-cache RCA, /tmp/jerry-objkey-out/evidence.md, 2026-12-22): src/habu/linker.f NAME-PKG (~1114) keys every record outside a package's private wordlist 0, so HIT (~1169) marks a package's public word for any token of its name, in any file: base64.f's object depends on public AT, END, OPEN, WRITE... of DB, XML, net/tcp4 and Zen files it can never reach (docs/forth.md Packages: plain global lookup never finds a public word). Such parts recompile whenever any package adds or changes a public word of a common name, and 60% of the objects Zen's programs rewrite in each other's builds fail on it. A type written behind '^' or '&' was never spelled as its name, global types included. Acceptance: a part depends on a public word only where its lookup could find it (qualified, inside its package, or under a using open at the part or its loader), packaged type names included, never narrower; a warm build still links only what a cold build would; base64.f's object survives Zen's server, migrations and seed builds in turn. Depends: habu-recompile-a-part-63105885 (B2 fails without it). Claim: agent=jerry workspace=.jj-ws.noindex/jb-namescan
