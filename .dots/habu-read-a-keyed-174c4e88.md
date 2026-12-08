---
title: Read a keyed = source as its IN does
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T16:06:44.331119+01:00"
---

Problem: on a keyed source with scope (emit-test TYPED-IN-STORE), FILTER(?w = "x") reads k.word_rows WHERE u.ok AND u.scope, where FILTER(?w IN ("x")) and the pattern form ?s <urn:word> "x" read WHERE u.ok: the scope rule in src/lib/sparql/emit-triple.f's header counts a keyed IN list, not a keyed = whose constant's key fits (KEY-FITS?). Acceptance: such an = reads its source as its one-member IN does, shown by an emit-test case on TYPED-IN-STORE that fails before the change. Depends: habu-narrow-a-filter-f23b9e5d.
