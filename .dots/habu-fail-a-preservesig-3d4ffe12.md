---
title: Fail a PreserveSig COM call without a stderr line
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:45:09.849799+01:00"
---

COM:NEXT-MONIKER fails through COM:FAIL, which writes 'error com: HRESULT ...' to stderr. .NET's [PreserveSig] IEnumMoniker.Next answers the HRESULT and writes nothing, so SWAI's CONNECTION:EXACT walk prints a line F# does not when the walk fails (S2 review, 2026-12-20, note 6). Acceptance: a COM call whose failure the caller handles writes nothing to stderr; the failure still reaches the caller with its HRESULT.
