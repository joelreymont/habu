---
title: Keep a table the notice slice reads in its scope
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T20:20:41.538918+01:00"
---

Problem: a Tender statement (the Discarded list's notice slice, /tmp/kzi/disc/notice-slice-42P01.txt, its text and Zen's log line) compiles to SQL PostgreSQL rejects: missing FROM-clause entry for table t68 (42P01); its shape: a UNION of two branches, each holding FILTER NOT EXISTS and NOT EXISTS reads nested inside GRAPH id:latest, one branch with FILTER NOT EXISTS { GRAPH id:latest { ?sf id:written-at ?nw } } on a variable bound outside. Acceptance: the cause named at its emit word; the statement compiles to SQL that runs and answers as the same statement written without the failing form; a test fails on master. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-t68b.
