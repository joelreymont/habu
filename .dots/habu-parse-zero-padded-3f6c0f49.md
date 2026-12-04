---
title: "Parse zero-padded numbers in STR:>NUMBER?"
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T16:37:05.647988+02:00"
---

Problem: src/lib/string-option.f PARSE-POS and PARSE-NEG compare the digit count with I64-DIGITS before leading zeros are dropped, so STR:>NUMBER? answers NONE for twenty zeros, and JMESPath's lexer rejects the index [00000000000000000000]. Acceptance: a zero-padded number of any length within i64 parses, one past i64 stays NONE; string-test covers it. Depends: none. Claim: agent=otto-zero-padded workspace=.jj-ws.noindex/habu-parse-zero-padded-3f6c0f49.
