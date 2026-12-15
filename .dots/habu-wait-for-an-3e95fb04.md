---
title: Wait for an inflate in flight before a CLI step is quiet
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T09:11:33.053757+01:00"
---

Problem: src/lib/browser/host-cli.mjs quiet() waits only for rpc relays and one setImmediate, not for an inflate in flight (DecompressionStream), so under bun 1.3.3 on pulsar test/browser/app-test.f's freed case printed 'memory N' before the last 'text inflated' line (5 of 5 runs) and wasm-device failed with E-PROC-OUTPUT; bun 1.4.4 on spark happens to order them. Acceptance: quiet() answers only once every inflate the step started has ended, so the order holds on any runtime; a case that fails without the fix. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/quiet-inflate.
