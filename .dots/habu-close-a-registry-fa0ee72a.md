---
title: Close a registry key without throwing
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:17:37.490102+01:00"
---

registry.f:144 REGISTRY:CLOSE throws E-REGISTRY with a stated text when RegCloseKey fails, so a program closing a key in a cleanup (a ported .NET 'use', whose RegistryKey.Dispose ignores RegCloseKey's status: dotnet/runtime release/10.0 RegistryKey.cs:128-163, SafeRegistryHandle.cs:36-37, SafeHandle.cs:267) loses its body's failure text. Add a close that ignores the status and states no text, beside CLOSE. Reproducer and citations: swai's /tmp/stuart-regclose/habu-report.md. Requested by swai, 2026-12-20.
