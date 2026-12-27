---
title: Check a page by words, not bytes
status: active
priority: 2
issue-type: task
created-at: "2026-12-27T05:31:09.500793+01:00"
---

Problem: CHECKSUM (src/lib/db.f:842) takes a page a byte at a time, each step waiting for the one before: some 24,000 instructions for 4 KB, at every write of a page and every first read (SEALED). It is half of what a small write of Zen costs on its branch smaller (new fact 53%, new text 52%; /tmp/carl-wave/report-append.md, Profile), and a cost of every cold query and import. Acceptance: a page is checked by words in lanes that do not wait for each other, at an eighth of the instructions or less; every single changed word and every pair of flipped bits tried is found; a page says which check it carries, so a store written before is read as it is; the page proofs hold. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-pagecheck.
