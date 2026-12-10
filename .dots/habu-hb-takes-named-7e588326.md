---
title: hb takes named source roots on its command line
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:13:29.493034+01:00"
---

Problem: a program that loads another tree's sources (Tender loads Zen's, its builder test reads ../habu/docs) can learn where that tree is only from an environment variable or a fixed sibling path: neither hb --load nor hb-build passes a program anything at load time, and hb-build's entry compiles in the builder's process (tools/hb-build-lib.f HBB-PARSE, HBB-LINK). Joel (2026-12-10): "use cli args instead of env vars, otherwise there's no visibility into what knobs are tweaked". Acceptance: hb takes --root NAME=DIR (repeatable) before --load or the program, a public word answers a named root at load time, and a program built with hb-build under such an hb sees the same roots while it compiles; tests show both. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/hb-roots.
