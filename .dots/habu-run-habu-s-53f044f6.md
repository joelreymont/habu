---
title: "Run Habu's PostgreSQL tests on the host's one server"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:30:03.119727+01:00"
---

Problem: test/db/pg-cluster.f runs initdb and a private postgres for every run (INITDB-RUN :381, START :196, HBA! :391), as test/AGENTS.md:66-68 requires; pg-test.f, pg-pool-test.f, pg-rows-test.f, sparql-test.f, sparql/runtime-test.f, test/sparql/w3c-test.f, test/sparql/server.f, tools/sparql-profile.f and test/db/pg-kill-test.f run through it, so every agent's suite starts servers of its own. Joel 2026-12-10: "1 fucking pgsql server, not 1 per agent!!! NOW!!!" and "nobody fucking needs a separate server, this is just wrong". Acceptance: every test that needs PostgreSQL runs against the host's one server (zen-test on spark and neubau) in a database of its own that it drops, no test starts a server, test/AGENTS.md states the rule, and the suite's PostgreSQL rows pass on spark. Depends: none. Claim: unassigned.
