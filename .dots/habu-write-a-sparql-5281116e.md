---
title: Write a SPARQL string literal
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.637201+01:00"
---

Problem: kai puts a person's input into SPARQL it sends Zen's query (kai docs/core.md:216-217); src/lib/sparql.f parses SPARQL but writes no literal, so input could break out of a hand-quoted string. Request: dave for kai, /tmp/dave-habu-escape.md. Acceptance: a public SPARQL word appends a text as a SPARQL 1.1 STRING_LITERAL with ECHAR escapes that parses back to the same text through Habu's SPARQL parser for every byte string that is valid UTF-8; Joel 2026-12-01 named it SPARQL:LITERAL+ ( str ^VEC:vector<u8> -- ); text that is not UTF-8 is rejected. Depends: none.
