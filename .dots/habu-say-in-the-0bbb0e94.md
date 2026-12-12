---
title: "Say in the card that s\" takes no escapes"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T21:19:44.084839+01:00"
---

Problem: docs/forth-card.md names s" but never says that it keeps its text as written, a backslash included, and that s\" reads escapes such as \n; Tender's fetcher builder gives the card to its coder, and the 12-12 adb build's fetcher wrote s" \nProfile\n" and put a literal backslash-n into every notice. Acceptance: the card says it in one line where it lists string literals, within the card's own limits and checks. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/card-esc
