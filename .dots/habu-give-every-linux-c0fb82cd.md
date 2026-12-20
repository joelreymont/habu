---
title: Give every linux-aarch64 host the same bundled libcurl
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T00:02:26.811580+01:00"
---

Problem: ~/.local/opt/habu-bundle/linux-aarch64/libcurl.so.4 differs between spark (sha256 9a666821..., needs libssl.so.3) and neubau (c77e8b66..., needs libssl.so.4); an engine built on neubau carries neubau's libcurl and fails E-FFI-DLOPEN on spark, which has only libssl.so.3 (batch 59, 2026-12-21: Zen's suite 52/58 until rebuilt with spark's bundle). Acceptance: one linux-aarch64 bundle, byte-identical on every host that builds Habu (spark, neubau), whose libcurl loads on each (its libssl bundled with it or one every host has), made the way docs/bootstrap.md says the bundle is made; a check that fails when a host's bundle differs. Depends: none. Claim: unassigned.
