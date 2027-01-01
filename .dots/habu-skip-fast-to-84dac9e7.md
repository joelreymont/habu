---
title: "Skip fast to a text search's first byte"
status: active
priority: 2
issue-type: task
created-at: "2027-01-01T06:49:10.721229+01:00"
---

Problem: TWO-WAY (src/lib/string.f), under STR:CONTAINS?, FIND-SUB, COUNT-SUB and their kin, compares a window at every offset through three words and never skips by the needle's first byte: 89 instructions a byte passed, where a loop over bytes costs 6. Acceptance: passing text without the needle costs a few instructions a byte at most; every search answers as before, time stays linear in both texts for any needle, no storage. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-quickfind.
