---
title: "Make pulsar run Habu's whole suite on x86-64"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:11:33.095474+01:00"
blocks:
  - habu-wait-for-an-3e95fb04
---

Problem: Habu's x86-64 engine qualifies only on pulsar (WSL2, x86-64), where test/run.f from a tarball of the tree leaves 6 suites red for host reasons (call-chain lane, 2026-12-15): pg and pg-share (no habu-test service in ~/.pg_service.conf, no PostgreSQL server), curl-http and scrape-run (libcurl-impersonate.so.4 absent), one-package (needs a jj checkout), wasm-device (bun 1.3.3). prod1 runs the x86-64 engine. Acceptance: on pulsar, from a jj workspace of Habu at master, test/run.f with the x86-64 candidate as bin/hb passes every suite; docs/bootstrap.md says how an x86-64 engine is qualified there. Depends: habu-wait-for-an-3e95fb04 (wasm-device's runtime race). Claim: unassigned.
