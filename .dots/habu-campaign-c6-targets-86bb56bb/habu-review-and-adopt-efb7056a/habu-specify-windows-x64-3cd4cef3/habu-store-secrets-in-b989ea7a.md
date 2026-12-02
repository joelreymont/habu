---
title: Store secrets in Windows Credential Manager
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.238939+01:00"
closed-at: "2026-12-02T21:33:18.556393+01:00"
---

Problem: src/lib/secret.f:187-188 has no Windows backend, so zen's, tender's and niwa's native secret setting throws E-CONFIG on Windows. Acceptance: secret/windows.f binds the native store to CredReadW/CredWriteW/CredDeleteW (advapi32): a generic credential whose target is service/account and whose user name is the account, persisted for the local machine; READ answers an item only when its user name equals the account, WRITE and ERASE touch an existing item only then, else E-ACCESS; a write, read and erase round trip passes on pulsar. Depends: none. Claim: unassigned.
