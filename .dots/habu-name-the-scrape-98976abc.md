---
title: "Name the scrape files' packages after the files"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:09:35.231035+01:00"
---

Problem: src/lib/scrape/run.f, address.f, url.f and their tests define package SCRAPE (tests SCRAPE-*-TEST), so test/one-package-test.f fails the suite on master (AGENTS.md: a file under src/ defines one package named after its base name). Acceptance: run.f defines RUN, address.f ADDRESS, url.f URL, each test its file's name; cross-file calls qualified or by using; one-package-test and the scrape suites pass; the full suite passes on the result. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/scrape-pkg.
