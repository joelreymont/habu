---
title: Find why KIND-AT costs a tenth of a store read
status: active
priority: 2
issue-type: task
created-at: "2026-12-21T07:29:15.329508+01:00"
---

Problem: DB:KIND-AT (src/lib/db.f:648-655) is about 11% of self instructions in Zen's find on an 8,000-item store, and the store's own words (LOWER, KIND-AT, BODY-PAGE, DESCEND, UINT@) are 45-80% of self time across Zen's query shapes (profile /tmp/carl-prof3/m on spark: perf/p-s8000d1536-*.data, server, server.map). Whether the cost is the extent-chain walk, the per-call scratch-cell reads (EXTENT?, EXTENT), the bounds checks or the number of calls per page read is unknown. Acceptance: the cause, shown by instruction-level samples of KIND-AT and a count of calls per page read, in a report; the fix is a second dot. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-kindat.
