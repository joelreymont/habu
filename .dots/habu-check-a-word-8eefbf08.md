---
title: "Check a word's parses: count against its body"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T14:34:27.408715+01:00"
---

Problem: a parses: W N declaration is taken on trust. tools/check.f and a check that skips W read on N tokens, while W's run reads what its body parses: with W's body reading one token and 'parses: W 10', the check passes a program whose next definition the load rejects (status 0 against 70). Acceptance: a parses: declaration whose count differs from the tokens its word's body reads, where the body's count is known statically, is rejected at the declaration; such a program gives the same status under tools/check.f --verify-only, hb --check and hb --load. Depends: none. Claim: unassigned.
