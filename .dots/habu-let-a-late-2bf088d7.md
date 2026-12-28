---
title: Let a late sign-in go on
status: open
priority: 2
issue-type: task
created-at: "2026-12-29T21:31:10.134161+02:00"
---

Problem: WEB-SESSION's cookie of one sign-in attempt lasts 600 s (src/lib/web-session.f:1177 or where it lies now), so a person who takes longer at the issuer, by a password reset or a call in between, comes back to the plain text 'no_sign_in: this browser started no sign-in of that state', with no way on: a dead page, though the state names the page they wanted. Seen by the review of Maki's view links (2026-12-29). Acceptance: the callback of an attempt that has lapsed answers a short page whose link goes to the state's own target, which starts the sign-in again; the target is checked as it is at a sign-in's start, so the page can send nobody to another origin; a callback with a forged or missing state is still 400. Depends: none. Claim: unassigned.
