---
title: "Fold a shown text's white space in HTML"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T12:54:08.640316+01:00"
---

Problem: a fetcher reading a title or name with HTML:ATTR$ gets it with its character references read, and no Habu word folds its white space as a page shows it: Tender's HTML-TEXT also reads references, so a decoded '&' before an entity name is read twice and a file's key changes (A&amp;copy.pdf gives A©.pdf). Acceptance: public HTML:FOLD ( str ^VEC:vector<u8> -- ) appends the text with each run of white space and no-break spaces as one space and its ends trimmed, reading no reference and dropping nothing else, folding exactly as Tender's HTML-TEXT does; its tests in Habu's HTML tests. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/html-fold.
