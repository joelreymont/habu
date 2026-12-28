---
title: Read a tag of many attributes in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-28T15:44:34.808335+01:00"
---

Problem: libxml2 walks an element's whole attribute list for each one it adds (xmlNewPropInternal, tree.c:1504), so HTML:OPEN (src/lib/html.f) takes time by the square of one tag's attributes: a page of a few MB that is one tag of 600,000 different names had not ended after 3 minutes, and no room or time limit of the page's reader stops a parse inside a tag. Acceptance: such a page is read in time in proportion to its bytes, or the parse adds a tag's attributes itself behind libxml2's start handler (html.f has one since the word that opens a page within a room); the same tree for every page, by the property test there; twice the attributes cost about twice the instructions, by a test. Depends: none. Claim: unassigned.
