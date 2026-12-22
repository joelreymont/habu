---
title: "Assert a halted lookup's cleanup leaves the resolver, without a clock"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:55:37.265974+01:00"
closed-at: "2026-12-22T20:00:11.517094+01:00"
---

Problem (2026-12-22): src/lib/net/curl-test.f LOOKUP-CHILD (~6016) lost its only check that a halted task's CURL cleanup does not wait for the resolver's lookup (up to 30 s), a wall-clock assert removed under test/AGENTS.md's no-clock rule; a cleanup that joins the resolver would now pass. The case runs only where unprivileged namespaces work (neubau, weltbau; not spark). Acceptance: the case asserts, by state seen when the halted task has ended and never by elapsed time, that the resolver's lookup is still outstanding (so cleanup did not wait for it); the assert fails with cleanup made to wait and passes on master, run on neubau. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-curllookup
