---
title: "Hold a KNOWN term's kind without parsing its JSON"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T19:19:10.735081+01:00"
closed-at: "2026-11-30T20:18:08.562664+01:00"
---

Problem: src/lib/sparql/emit.f HOLDS-KNOWN? runs JSON:PARSE on a KNOWN term's text on every call, reached from KINDS-COMPATIBLE? (TRIPLE-FITS?, MEETS?, pruning's CLASSES-COMPATIBLE?), and LITERAL-LISTED? walks the parsed value, which alone keeps store.f's HAS? and its JSON value require; the term's type and datatype were known when its text was written. Acceptance: emit.f calls no JSON:PARSE and reads no JSON:value; store.f's HAS? is deleted; every statement unchanged. Depends: none. Claim: unassigned.
