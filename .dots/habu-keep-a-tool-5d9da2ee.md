---
title: "Keep a tool fault's record in MCP's reply"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T17:43:41.008253+01:00"
---

Problem: src/lib/net/mcp.f answers a tool body's throw -32603 with the code's text alone (:1766-1771, code ERROR:TEXT$), so a fault that carried a record loses it: Zen's base setup answered '-3505 E-FFI-DLOPEN: a library a FUNCTION: names could not be opened', while the record names the library and the loader's error (src/lib/ffi-abi.f:410, tested by ffi-test.f FFI-T-NO-LIB); finding a missing libzen-legacy-lexemes.so on spark took a root-cause hunt (Tender, 2026-12-17). Acceptance: the -32603 reply and the fault line of a throw that carried a record give the record's message and notes; a bare code keeps today's text; a test shows both. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/mcp-record.
