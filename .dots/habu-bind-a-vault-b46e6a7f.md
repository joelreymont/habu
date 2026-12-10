---
title: Bind a vault for each service
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T16:00:36.275441+01:00"
---

Problem: SECRET:AZURE-BIND keeps one vault and one service, "once, before any read", and a program that binds another store over it, as Tender binds its memory store at its start, can no longer reach the vault it came from: no public word answers the store bound before. Tender must write the platform accounts a person types into a vault of their own while its other secrets stay in a vault it may only read (Tender dot 957bd91c). Acceptance: a program reads and writes two vaults, each under its own service, as DIR-BIND allows several services; it can keep the bound store and use it after binding another; tests of both against the stand-in vault. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-vaults.
