---
title: Find why the MCP test throws E-FS-CAPACITY intermittently
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:47:31.068879+01:00"
---

Problem: on master bee4895e, src/lib/net/mcp-test.f fails 2 of 3 runs (bin/hb --load test/run.f -- mcp) with error[E-FS-CAPACITY] (code -2106, 'a path or a file's bytes do not fit the room given for them') thrown out of MCP-TEST:MAIN (:2847), after the whoami call that follows tools/list and secret; the full-suite batch at e3996ac6 passed it; between them master gained b736fa09 'Read a raw header parameter' (src/lib/net/http-param.f) and checker changes. Logs: /tmp/jerry-qual/mcpchk-{1,2,3}.log and their pool err files. Acceptance: the throwing call and its cause found (a bisect between e3996ac6 and bee4895e if it helps) and fixed where it lies; the mcp test passes 20 runs in a row on spark; a test pinning the cause if it is a library defect. Depends: none.
