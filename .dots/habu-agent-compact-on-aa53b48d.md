---
title: "AGENT: compact on the provider's side"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T08:44:16.630747+01:00"
---

Problem: AGENT compacts through /responses/compact, and that endpoint hands the developer message back inside the window, so the system text is sent and billed twice after each compaction; it also costs AGENT two extra calls and the counting and compacting states. The provider compacts inside an ordinary request instead (context_management with compact_threshold). Acceptance: AGENT's requests carry the provider's compaction at its long-context line and keep every item the replies return, as the measurement shows is right; the counting and compacting states, their calls and whatever of MODEL only they used are gone; the system text is sent once. Depends: habu-agent-measure-the-85c66b81. Claim: unassigned.
