---
title: "Read a deleted registry key's value as absent"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:38:17.699492+01:00"
closed-at: "2026-12-19T22:40:09.324498+01:00"
close-reason: "STRING? answers absent for ERROR_KEY_DELETED (1018) like a missing value; EACH-SUBKEY keeps throwing; comments say so. Built for windows-x86-64; registry-test.exe passes on PULSAR. No live test of the race: no registry writes on PULSAR."
---

REGISTRY:STRING? (src/lib/registry.f:185-190) answers false for ERROR_FILE_NOT_FOUND but throws E-REGISTRY for ERROR_KEY_DELETED (1018), which RegQueryValueExW returns when the key was deleted after it was opened. A child gone before it opens already reads as absent (:119), so a key that vanishes during EACH-SUBKEY's walk reads differently by when it vanished; .NET's RegistryKey.GetValue answers null for every RegQueryValueEx failure but ERROR_MORE_DATA, so SWAI's Safety.fs vaultRoots skips such a child and the Habu port throws (safety review of SWAI ymlpuwwp, 2026-12-19). Settled (stuart, long-term rule): a value read of a deleted key answers absent, like a missing value; enumeration of a deleted key keeps throwing, as .NET's GetSubKeyNames does. Acceptance: STRING? and every other value read in registry.f answer absent for 1018, the comments say so, and on landing SWAI's swai/src/design/safety-native.f VAULT-ROOTS comment drops its clause about a subkey deleted after it opens. No registry write on PULSAR (Joel's rule), so no live test of the race.
