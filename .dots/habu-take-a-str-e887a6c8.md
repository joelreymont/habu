---
title: "Take a string's first n characters"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:06:11.060763+01:00"
---

Problem: no word takes the first n characters of a string: UTF8:FIT (src/lib/utf8-scalar.f:291) caps at a byte count on a character boundary, and nothing in string.f, string-option.f, utf8-*.f or unicode.f cuts to n characters, so a port (pulsar-prod d1d5324a, tools/local-watch-events.f CHARS, with FIELD and LAST-AT) wrote its own (norbert 2026-12-11, /tmp/norbert-habu-gaps.md). Acceptance: a library word in the package that owns string text answers a string's first n characters (scalars), never splitting a character, n past the end answering the whole; the port's CHARS can be replaced by it; a test. Depends: none. Claim: unassigned.
