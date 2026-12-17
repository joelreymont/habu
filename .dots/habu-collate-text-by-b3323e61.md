---
title: Collate text by the Unicode root collation
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T22:02:03.754680+01:00"
---

Problem: Habu has no collation, so native Zen can order text only by its UTF-8 bytes (upper case before lower, accented letters after z), where PostgreSQL ordered by ICU root (und-x-icu); Zen dot zen-order-find-by-a3688134's acceptance is FIND ordered as PostgreSQL did, and Tender's suppliers list is ordered by name (Zen 7827c8f5 held for it, 2026-12-17). Acceptance: a Habu library orders text by the Unicode Collation Algorithm with CLDR root collation data (the data ICU root uses), NFD through Habu's unicode.f, a compare word and a sort-key word; it passes the CLDR root conformance test file (CollationTest_CLDR_NON_IGNORABLE) for its Unicode version; documented. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hcoll.
