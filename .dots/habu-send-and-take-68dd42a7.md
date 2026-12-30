---
title: Send and take HTTP, curl and store bodies in pieces
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.786010+01:00"
---

Problem: a body travels only whole: server request bodies through HTTP:BODY$, responses built whole, HTTP:STATIC-ROOT holds the whole tree, curl/HTTPC upload bodies only whole (BORROW-PARTS! private), DB:PUT-BODY only whole (census /tmp/jerry-bugs/stream-census.md items 5-8, 13; kevin H1, H3-H5; tim: store body in pieces, HTTP answer from DB:BODY-RANGE; bob: a response from a file). Tender holds 3.9 N per document sent, Maki 113 MB for a 50 MB job file. Acceptance: each of those needs is met with no body held whole and no hot-path slowdown. Depends: none. Claim: unassigned (design /tmp/jerry-bugs/design-bodies-out.md).
