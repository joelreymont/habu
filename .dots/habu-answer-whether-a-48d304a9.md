---
title: Answer whether a package is defined without changing the search order
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T21:52:52.135374+01:00"
---

Problem: a program cannot ask whether a package of a given name is defined except by evaluating 'using NAME ;using' (unknown package: code 70), which changes the search order every task of a server shares; Tender's builder needs to refuse a fetcher named as a package its running server loads (Tender dot Tender-refuse-a-platform-54b98f90). Acceptance: a public word answers, for a name, whether a package of that name is defined, changing no search order and safe on any task; documented in docs/forth.md and the card's index where words of its kind are; a test. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hpkg.
