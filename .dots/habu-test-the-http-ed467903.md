---
title: Test the HTTP body deadline without racing it
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:17:59.900551+01:00"
---

Problem: src/lib/net/http-test.f BODY-TIMEOUT-CASES serves with a 200 ms head and idle deadline and a 1000 ms body deadline and sends from the same loaded process, so a host that runs it late closes the connection before the head or the body comes: 'separate body deadline' and 'progressing body expires' failed in a whole suite run (F278-F280, load 48 on 20 cores). Acceptance: each case of BODY-TIMEOUT-CASES shows its rule from state the test sets or reads, never from its own sends beating a deadline; the file passes with its process stopped for seconds mid-case, and fails when the body shares the request's deadline or when progress renews it (dot habu-prove-a-progressing-87fd694a, closed with this). Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-httpbody.
