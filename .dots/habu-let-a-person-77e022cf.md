---
title: Let a person sign in as another account
status: open
priority: 2
issue-type: task
created-at: "2026-12-29T22:09:52.567012+02:00"
---

Problem: a page behind WEB-SESSION (src/lib/net/web-session.f) cannot let a person change account: END drops the browser's session, and the next ADMIT-PAGE? sends it to the issuer with no prompt, which signs the same account in again without asking. Maki's page for a design that belongs to another account (src/service.f UNOWNED+) can therefore only tell the person to open a private window (Maki's signfold review, 2026-12-29). Acceptance: a page can offer a link that ends the session and starts a sign-in with prompt=select_account (OpenID Connect Core 3.1.2.1), back at the page it came from, its target checked as at any sign-in's start; Maki's page then offers it. A public name, if one is needed, goes to Joel first. Depends: none. Claim: unassigned.
