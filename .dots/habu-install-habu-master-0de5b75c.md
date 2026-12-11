---
title: Install Habu master on spark and neubau
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:14:02.226333+01:00"
---

Problem: the public hb, 3d035a69, lacks the process gate's wait for every killed member (37ea4dc6) and LOG:MASK! (8d932988), which Tender's builds and signed fetchers need to mask an account out of their log lines. Acceptance: Habu master's head, qualified by the convergence check and Habu's full suite, is spark's public hb (neubau's runs copy it by its REVISION). Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/hb-install2.
