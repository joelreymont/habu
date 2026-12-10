---
title: Read HTML by structure with XPath
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:05:32.564667+01:00"
---

Problem: Habu has no HTML reader, so Tender's 46 fetchers that read HTML match its source text, and a second space in a tag dropped a tender from a generated fetcher (2026-12-10); Zen holds a binding of libxml2's HTML parser of its own (zen src/document/html.f). Acceptance: src/lib/html.f, package HTML, settles a page's encoding as Zen's does, parses it into a tree it owns, selects nodes by XPath and gives a node's text, attribute and markup, with html-test.f beside it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/html-lib.
