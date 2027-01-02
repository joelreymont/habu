---
title: Keep HTML formatting elements open across blocks
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:09.719560+01:00"
closed-at: "2027-01-02T07:49:04.204993+01:00"
---

Problem: src/lib/html-stream.f ends b, i, u, font and a link at a paragraph or a table, as libxml2's table says, and never opens them again, and an unclosed strong or b puts the next table cell or list item inside the one before, so Zen shows text without its mark, loses links and can put a value in the wrong cell. Acceptance: every text comes with the formatting elements the HTML standard's tree has over it, in the block it puts the text in; blocks stay as they are. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-htmlmarks.
