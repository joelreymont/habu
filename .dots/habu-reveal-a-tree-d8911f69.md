---
title: Reveal a tree entry pressed while its view was hidden
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:39:30.943230+01:00"
---

Problem: src/lib/browser/page.js sceneTree skips reveal while line is 0 (`if (reveal >= 0 && line)`), so an entry the module asks to reveal while the view is not displayed is not scrolled into view once it is shown (pageline found it, 2026-12-11). Reproduce at a real entry point first (a reveal a Maki view sends while its tab is hidden); if none exists, close this. Acceptance: such a reveal scrolls its entry into view once shown, held by test/browser/app-peer.mjs. Depends: none. Claim: unassigned.
