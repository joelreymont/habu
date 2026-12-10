---
title: "Say what HTML:OPEN refuses when libxml2 runs out of memory"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:48:01.084685+01:00"
---

Problem: libxml2 out of memory during a parse returns no document and HTML:OPEN throws E-PARSE, whose text says the page is at one of libxml2's limits, so a caller reports the page unreadable; and html.f's header (THE TREE) names only title and style inside svg where libxml2 reads eight raw-text elements inside SVG or MathML as text (/tmp/stuart/html-habu/review-older.md items b and d). Acceptance: an out-of-memory parse raises HTML:E-MEMORY, shown by a test; the header states the SVG and MathML fact whole. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/html-oom.
