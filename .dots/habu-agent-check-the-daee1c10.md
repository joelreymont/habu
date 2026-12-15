---
title: "AGENT: check the turn machine with TLA+"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T12:07:17.664853+01:00"
---

Problem: an agent run is a machine (TURNING in src/lib/net/agent.f) with a worker agent running inside a lead's turn, one spend limit over both, replies the provider cuts and halts from another task, and no spec models it. A cut reply that cost nothing was asked again without end until a review found it by reading, which a spec with the spend in it would have shown (Joel, 2026-12-10: "make sure your are using FSMs in the habu library code and that you are checking them usign TLA. specs need to be tight of course"). Acceptance: every outcome of a turn, of a worker's run and of a halt is a line of a machine's table, with no catch or flag outside it deciding what comes next; a spec in spec/ holds only what those tables need, is tied to them by a Follows module kept equal by the test, and TLC shows that every run ends, that no request is sent once the spend is at the limit, that each reply is charged once, to its agent and to the lead's whole, and that a worker never outlives the turn that briefed it; taking out the rule on a free cut makes TLC fail; norbert has said yes to each run. Starts once a generated fetcher has been shown right live (Joel: "after the proof of concept shows that the general concept is working"). Depends: none. Claim: agent=stuart workspace=none (design on Fable with Tender-make-a-fetcher-acd131da).
