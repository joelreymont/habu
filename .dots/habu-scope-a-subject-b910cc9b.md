---
title: Scope a subject a carried follows column holds
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:41:49.723731+01:00"
---

Problem: after habu-leave-a-carried (zb1, Habu change zzrzsorq), in `?f <urn:subject> ?s . ?s a <urn:k> . ?s <urn:p> ?o` the t.d read of ?s still tests u.d although the earlier t.f row holds ?s at a column its `follows` lists with the kind carried there; KEYED-SUBJECT? (src/lib/sparql/emit-triple.f) counts a carried kind only on the subject column. Acceptance: where the store contract (src/lib/sparql/store.f, `carries` and `follows`) proves ?s in the statement's scope, the later read drops its scope test, with a test that fails before; else a test pins that it stays and the contract text says why; SQL otherwise identical; no peak up and no accepted limit down; no Zen corpus statement slower. Depends: zzrzsorq landed. Claim: unassigned.
