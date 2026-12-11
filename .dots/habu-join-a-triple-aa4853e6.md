---
title: Join a triple beside unions from its bound end
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T01:13:18.655057+01:00"
---

Problem: in one plain group, a triple placed beside UNIONs is folded after them as a lateral probe run once per union row, where the same triple in a sub-SELECT is an uncorrelated derived table read once: RV2-u-f105-207 with its sub-SELECT written as a plain group (/home/joel/carl-briefs/zen-load/nest40/v/only2.rq, store /tmp/carl-uf9/nh-store.json, database uf10 on zen-test) runs past 15 s against 0.56 s (nest40 design, Evidence). Connected order (src/lib/sparql/emit-fold.f:92-106) and JOIN-LATERAL (emit-table.f:1402) choose the probe. Acceptance: only2.rq answers as fast as f105-207 does on master, same answer, and no corpus statement slower. Depends: none. Claim: unassigned.
