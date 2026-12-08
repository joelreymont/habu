---
title: "Skip a dead parsing word's text in the checker"
status: open
priority: 3
issue-type: task
created-at: "2026-10-31T10:31:27.666829+02:00"
---

Problem: inside a quotation, the skip over dead code reads a parsing word's text as program text. `: G4 ( -- [ -- n ] ) [: 1 exit s" a ;] b" drop ;] ;` is E-UNDEFINED for `b"` at 1:40, because the `;]` in the string is taken as the quotation's end; it should be E-DEAD-CODE at `s"`, which the same code outside a quotation gives. Outside a quotation too each word of the text is looked up as a call: `exit s" a extw b"` is E-UNREQUIRED for an unrequired `extw`, and tools/lsp.f answers a definition for it. The names that dead code declares or selects are looked up as calls too: with two used packages that both publish `foo`, `: GO ( n -- n ) exit {: foo:n :} foo ;`, a dead `construct unv foo` and a dead `match unv foo of` are E-USING-AMBIGUOUS. The code is DEAD-CLOSE? and DEAD-TOK (src/core/checker.f). Acceptance: a dead parsing word (`s"`, `."`, `[char]`, `'`, `[']`, `postpone`, `is`) consumes its text exactly as it does in live code, so the program above is one E-DEAD-CODE at `s"`, and a closer inside the text of each of those words ends nothing; a dead `{:` group, `construct` and `match` read their names as live code does, so GO is one E-DEAD-CODE at `{:`; test/load-reject-diag-test.f holds the string case and one case where the word takes a name (`[char] ;]`). Depends: none. Claim: unassigned.
