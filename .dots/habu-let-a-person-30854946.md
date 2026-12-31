---
title: "Let a person widen the view's tree"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T09:58:48.207608+02:00"
---

Problem: the tree beside a view is 240 px wide for good (#side, src/lib/browser/view.html), and an entry gives up to 40% of it to its depth, so the names of an assembly inside an assembly end after a dozen letters and look alike: FW_EXP_1US..., FW_EXP_1USBC... of a customer's STEP file in Maki. Only the pointer held over a name shows the whole of it. Every CAD program lets its tree's edge be dragged. Acceptance: the tree's right edge is dragged with the pointer and moved by the arrow keys once focused, between a width that shows its shortest entries and two thirds of the frame; the canvas takes the rest and draws at its new size; the width a person chose holds for the page's later views and after a reload; the frame under 720 px keeps its overlay. Depends: none. Claim: unassigned.
