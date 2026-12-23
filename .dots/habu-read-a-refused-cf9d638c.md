---
title: Read a refused vault key again
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T09:33:55.371287+01:00"
---

Problem: SECRET:AZURE-BIND keeps the first value it reads of an item until the process ends (src/lib/secret/azure.f), so once a provider refuses a key that was replaced in the vault, a call that rests on E-KEY sends the dead key again until a restart, while its line says the call goes on by itself. Acceptance: once the provider refused a key, the next send of any call reads the item from the vault again; other items and stores are untouched; a test replaces the value behind a stand-in vault and sees the resend served. A word SECRET exports for it needs Joel's name first. Depends: none. Claim: unassigned.
