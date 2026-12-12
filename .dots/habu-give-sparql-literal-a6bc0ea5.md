---
title: Give SPARQL literal writing its own module
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T04:19:48.629800+01:00"
---

Problem: SPARQL:LITERAL+ (src/lib/sparql.f:29-33, LITERAL-LEN :148) is the one correct writer of a SPARQL string literal (it writes u/U after a backslash as \u0075/\u0055, since SPARQL 1.1 19.2 decodes \u before parsing), but it lives in the module that loads the whole SPARQL compiler (emit, parse, store, PG), so a SPARQL client such as Tender's tenderd, which loads none of it, writes literals with JSON:WRITE-STRING and a text holding \U or \u plus hex is refused or read as another text (Tender edits.f:976 ENTRY, api.f VALUES-ROW; probe in Tender review of oqvttznt). Acceptance: literal writing (LITERAL+, LITERAL-LEN, and TYPED-LITERAL+ if it needs nothing else) in a module of its own that requires no compiler module, sparql.f and every caller using it with no alias left; its tests moved with it. Depends: none. Claim: agent=kevin-hlit workspace=.jj-ws.noindex/kevin-hlit.
