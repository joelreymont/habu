---
title: "Write a star of source unions in linear SQL"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.661632+01:00"
---

Problem: a star of n triples, each a source union joined by arms (src/lib/sparql/emit-arms.f DISTRIBUTE), restates at each union every column bound so far: tools/sparql-profile.f's star60 writes 1,890 `tK.vJ AS vJ` items (star30: 495), 60,601 bytes (22,247), and RELABEL (emit-table.f) rewrites 1,829 bindings (464); the peak is 393,216 (196,608). Acceptance: statement bytes, relabelled bindings and peak grow linearly in n (star30 against star60), and a star near the 16,384-character limit compiles within 1 MiB; answers equal; no Zen corpus statement slower. Depends: none.
