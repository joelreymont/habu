---
title: Check that a body left at a token keeps sound moved kinds
status: open
priority: 2
issue-type: task
created-at: "2026-12-05T20:52:08.559683+01:00"
---

Problem: src/core/check-walk.f:651 gives a definition whose check was left at a token (VERDICT-DEFERRED) MOVED kinds derived from its declared rows alone, though the walk never saw the rest of its body; a later token that drops or fetches a moved t could then admit a caller binding t to a wide type. Unknown whether such a body can be compiled and run. Acceptance: a reproducer shows a wide t admitted for such a body and its effect at run time, or the code path shows the load rejects or rechecks it; a fix or a code comment holds the answer. Depends: none. Claim: unassigned.
