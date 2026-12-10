---
title: "Answer a type family's member questions once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:22.795339+01:00"
---

Problem: loading Zen's code makes 2,120,443 parameter terms, 1,649,315 of them only to answer a question (MEMBER+ through FIELD-MEMBERS, TFAM-SCH-LIN-N through PRODUCT-LIN-N), about 10% of load time, and EMIT-PLAN's 41,467 PARAM terms and 10,189 type variables size the largest tables; profile in /tmp/jerry-hbprof. Acceptance: each question costs work once per family instance and builds no throwaway terms; the Zen load's MK-PARAM count and PARAM and plane residency fall, every verdict unchanged. Depends: none. Claim: unassigned.
