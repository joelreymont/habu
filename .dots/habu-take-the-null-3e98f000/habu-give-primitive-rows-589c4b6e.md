---
title: Give primitive rows a nullable answer and input
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.700662+01:00"
---

Problem: a primitive that may answer zero (xref-search-wl, scope-find, ptr-field and the 83 rows with a pointer, str or span output) cannot state a nullable<t> answer: no primitive-spec atom names the family. Acceptance: an atom for a nullable<a> output and input that the checker replays (a staged change, docs/bootstrap.md "Staged hosts"); no row changes yet; the chain check. Depends: Make nullable a built-in family.
