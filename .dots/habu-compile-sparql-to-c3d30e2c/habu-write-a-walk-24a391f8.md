---
title: "Read a cols's subject once in a walk's node test"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:38:22.733958+01:00"
closed-at: "2026-12-02T18:58:47.218787+01:00"
---

Problem: on Zen's description, the node test of `BIND(<urn:zen:1614> AS ?s) ?s <sized:part-of>* ?o` probes knowledge.sparql_direct's subject 8 times, once per `cols` entry of its object (`EXISTS (… u.s = knowledge.sparql_id(x.k) AND u.o_ref IS NOT NULL)`, `… u.o_text IS NOT NULL`, …), about 5 KB of 14.7 KB, and the node CTE writes 8 matching branches: REDUNDANT-READS (src/lib/sparql/emit-walk.f) keeps every read whose tested columns lie within no other's. Acceptance: one probe and one branch per FROM item and subject column for a cols's entries, testing their object columns together, none of them where the cols is `notnull`; answers unchanged. Depends: none.
