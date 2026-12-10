---
title: "Hash a leaf rel's text once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.899203+01:00"
---

Problem: DIGEST (write.f ~:65) hashes 714 leaf rels on star60, 2.9-3.4% of its compile (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt), but they are 565 distinct rels holding 24 distinct texts (leafhash-report.txt): +STRICT-READ (emit-plan.f ~:1512) rehashes a binding's sql that +SLOT-NEED (emit-triple.f ~:321) hashed already (149 calls), and about 550 are separate rels with equal texts that NEW-SQL makes fresh in +SLOT and +CONSTANT. Acceptance: each distinct leaf text hashed once per plan, statements identical, no peak up. Depends: none.
