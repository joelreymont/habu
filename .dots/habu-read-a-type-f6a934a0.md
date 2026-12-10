---
title: "Read a type token's control flag without a scan"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:27:45.440865+01:00"
---

Problem: src/core/checker.f STATED-FLAG calls TAG>CTL-FLAG, which for every type token parsed (a declared effect and the facts read-back included) scans 64 flag bits and compares up to 17 strings per bit: 21.2M of 412M added cycles (5.1%) on a 172-word stub. Acceptance: a token's flag is found without the scan, with the same answers on Habu's suites; a 172-word stub's load measured before and after. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/ctl-flag.
