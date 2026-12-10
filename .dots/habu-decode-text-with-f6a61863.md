---
title: Decode text with bad bytes replaced
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:20:24.696566+01:00"
---

Problem: ENCODING (src/lib/encoding.f) throws on the first undecodable byte, so a program that reads web pages loses a whole page for one bad byte; HTML:OPEN-LOSSY (habu-read-html-by-27795380) needs the replacement the Encoding Standard gives. Acceptance: ENCODING:DECODE-LOSSY decodes every encoding the package has, writing U+FFFD and going on where the standard says, with the standard's cases for UTF-8, UTF-16, one legacy multibyte encoding and ISO-2022-JP; DECODE's answers are unchanged. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/html-lib.
