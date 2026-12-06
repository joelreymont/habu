---
title: "Reject a public word shadowing an image's private word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:39:21.944334+01:00"
---

Problem: in a session over a saved image (maki repl, the angle probe of 2026-12-06), a public word whose name an image-loaded private word of its package has, with another stack effect, is accepted, and later calls bind the private word: E-MISMATCH points at the call with the new word's effect as declared. In a source file the same definition is E-SHADOWED-ARITY (src/core/checker.f; test/shadowed-arity-test.f). Reproducer: /tmp/tim-van/hredef/e.in on spark through maki repl ('package SOLIDWORKS private package PART-MODEL using MFC-ARCHIVE public : LINKS ( n n -- n ) + ; : USE2 ( -- n ) 1 2 LINKS ;', LINKS private in Maki src/sw-reader.f:4965 as ( MFC-ARCHIVE:reader -- MFC-ARCHIVE:reader )); /tmp/tim-van/hredef/c.f is the source-file case that rejects. Acceptance: the definition in a session over an image is E-SHADOWED-ARITY at the defining word, as in a source file; a test holds it. Depends: none. Claim: unassigned.
