---
title: Read a refused vault key again
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T09:33:55.371287+01:00"
closed-at: "2026-12-30T11:01:04.870214+01:00"
close-reason: "SECRET:AZURE-BIND asks its vault again for a value held five minutes: its test replaces one, fails the vault, misses it and writes it meanwhile."
---

Problem: SECRET:AZURE-BIND keeps the first value it reads of an item until the process ends (src/lib/secret/azure.f), so once a key is replaced in the vault, a call that rests on the old one sends or waits for ever until a restart, while its line says the call goes on by itself. Acceptance: a value replaced in the vault is served within minutes, without a restart; a vault that fails meanwhile leaves the held value served; a test replaces a value behind a stand-in vault and sees the new one served. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-json.
