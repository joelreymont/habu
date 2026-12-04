---
title: Fuse SPARQL union runs that meet alike
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.819719+01:00"
---

Problem: a union of sources of one FROM text is fused into one scan only under a constant subject, so GRAPH <urn:zen:history> { ?s ?pred ?o } scans quad once per source (Zen corpus query 2967: ten scans, 962 ms; one scan 118 ms). Acceptance: a run of branches of one FROM text that meet the rest of the query alike is one scan with a VALUES row per source; 2967's answer unchanged; no Zen corpus query slower. Depends: none. Claim: unassigned.
