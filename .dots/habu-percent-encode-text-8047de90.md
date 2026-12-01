---
title: Percent-encode text keeping the bytes a caller picks
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.604857+01:00"
---

Problem: kai joins key parts with / after percent-encoding % and / in each part (kai docs/load.md:143-145); src/lib/uri.f has ENCODED-LEN and ENCODE-BYTE with a keep-quotation, privately, and QUERY-ENCODE escapes every non-unreserved byte. Request: dave for kai, /tmp/dave-habu-escape.md. Acceptance: a public URI word appends a text with every byte its quotation does not keep written as upper-case %XX; Joel 2026-12-01 named it URI:PERCENT-ENCODE+ ( str [ n -- bool ] ^VEC:vector<u8> -- ); QUERY-ENCODE becomes a call of it. Depends: none.
