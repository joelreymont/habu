---
title: Say reject in every name
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T13:41:12.195649+01:00"
---

Problem: names, labels and comments across src, tools and test still say refuse where Habu rejects (rg -i 'refus' src tools test: 178 lines in 16 files); Joel: 'replace refusals with rejections'. Acceptance: no name, label or comment says refuse where Habu rejects, and no comment calls what REJECTION prints a packet (rg -i 'refus|packet' over src, tools and test). Depends: habu-campaign-c4-diagnostics-3b6de147. Claim: unassigned.
