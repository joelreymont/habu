---
title: Find a PDF resource without comparing Resources
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T13:07:27.269339+01:00"
closed-at: "2027-01-01T13:30:56.252345+01:00"
---

Problem: OBJECT-CACHE and EXT-CACHE (src/lib/pdf-text.f:400, :317) look a name up by comparing the whole text of the scope's Resources, then the name, with every row cached so far, so N XObjects named in a direct Resources dictionary cost N squared comparisons of a text that grows with N. Reproducer: a page whose Resources hold /XObject << /X0 10 0 R ... /X3999 10 0 R >> directly and whose contents are /X0 Do ... /X3999 Do, 10 being an empty Form: a file of 95 KB takes 26 s, twice the names six times as long. Acceptance: the time for such a page grows with its names, two scopes with one name stay apart. Depends: none. Claim: unassigned.
