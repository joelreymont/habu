---
title: "Name an out-of-memory XPath and libxml2's internal stops"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:56:28.209472+01:00"
---

Problem: src/lib/html.f EVALUATE takes the NULL answer of an XPath evaluation that ran out of memory as a bad path and throws E-PATH, also inside HTML:OPEN's TREE-ENCODING on a page served with no label; and a parse libxml2 stops on XML_ERR_SYSTEM, XML_ERR_ARGUMENT or XML_ERR_INTERNAL_ERROR throws E-PARSE, whose text says the page hit a limit. Acceptance: an XPath evaluation out of memory throws HTML:E-MEMORY, shown by a test; E-PARSE's text is true of every stop that throws it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/xpath-oom.
