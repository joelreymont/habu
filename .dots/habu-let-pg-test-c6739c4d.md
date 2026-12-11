---
title: Let pg-test end the backend a lost cancel leaves
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T07:06:24.896215+01:00"
---

Problem: a Habu suite run on spark (12-11, install qualification of 852e1012) left backend 1980357 running select pg_sleep('infinity') in habu_test_45622541 with no client, started the moment its err log shows 'warn pg: no cancellation key received' (/tmp/kevin-hinst/habu-native-suite-upgg45jd/pool-1961661-126-err.log), just before CONNECT-WAITING's too-many-connections warning; likely src/lib/pg-test.f:897 or :1752. A case whose cancel is lost leaves an endless backend that holds its database past the run. Acceptance: the cause found and fixed so no pg-test case leaves a backend after it ends, with a test that fails before. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/kevin-hpgc.
