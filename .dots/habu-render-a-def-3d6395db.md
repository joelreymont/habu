---
title: "Render a definition's facts text when it is read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:05.219619+01:00"
---
Problem: CHECK-FACTS (src/core/check-hook.f:181) renders every definition's facts text, 2.79% of tenderd's cycles (FACTS-SAID-AT? 3.69% with its callers), and stores 91% of them (FACTS!), yet a plain load reads only about 1,300 texts (FACTS@, src/core/checker.f:4030: READ-IX, READ-PENDING, ER-PROBE, ER-READ); a build needs every text for its objects (FACTS! / HOLD-FACTS near :20025). Rendering a text when it is first read, or when a build saves it, removes most of the cost, but needs: what a record's facts slot holds until then; that a text rendered later equals the one rendered now (FACTS-TAGS reads NORET, PDECL and deferral tags that may change after the definition; AMENDED already renders again); where FACTS-DIE ('cannot say its effect') runs; and that a build renders every text it saves. Acceptance: texts rendered on first read or save, byte-identical to today's; warm equals cold; the three loads' cycles fall by most of CHECK-FACTS's share; every verdict and message unchanged on the 9351 checker programs; the nine suites pass. Depends: none.
