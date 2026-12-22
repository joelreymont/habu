---
title: Make a frame only on the path that calls
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T20:16:27.503265+01:00"
closed-at: "2026-12-22T20:22:52.327226+01:00"
close-reason: "Fixed: a replay that calls on only some of its paths is no use on every path after an if (USE-AFTER?), so ADOPT makes its frame only on the no-handle arms"
---

Problem: since fc097e96, src/habu/t0.f LOWER-STEP (:4402) makes the frame before a replayed if (STEP-FIRST :4390-4396) when a later token counts as a use, and TOKEN-USES (:3326-3328) counts a copied word that holds a call only inside an arm as a call; so DB's ADOPT (src/lib/db.f) builds and pops a frame on its normal path, which calls nothing (its three calls, to NO-HANDLE, are on the no-handle arms), and lean-habu's frame-transfer extractor stops at the pop. Joel: no slowdown on the hot path. Acceptance: a call inside an arm does not make the frame on the path around it; ADOPT's normal path has no stp/ldp (code dump); t0-homes and code-dump-arm64 pass; the engine converges; lean-habu's extractor passes on ADOPT unchanged. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-adoptframe
