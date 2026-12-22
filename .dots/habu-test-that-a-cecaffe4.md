---
title: "Test that a failed spill leaks nothing; drop the hot cache's last text"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:13:08.074570+01:00"
---

Problem: the mapped spill (change wmlkuzrt, lean-habu xqtvwqnz) closes its descriptor and unmaps on every failure (BIND-SPILL, GROW-SPILL, DISCARD), but src/lib/db-serve-kill-test.f SPILL-MAIN (~269-277) and SPILL-CASE/SPILL-CASES (~648-662) check only E-STORE-FILE, a live writer and the kept store, so a leaked spill descriptor or mapping passes every test (review F1). lean-habu text still describes the dropped hot cache (review F2): RECORD-BATCH.md:91 'owned slot or spill that provided the frozen tree' -> 'spill page that provided the frozen tree'; OWNED-STAGE.md:23 'tagged bytes' -> 'the spill's pages'; ZEN-COVERAGE.md:13 'Private writer slot/spill failure composition'; TxUnwind.lean:20/24 Owned.hot is never read (-> structure Owned where spill : Bool, empty := <false>). Acceptance: after each rejected spill case, no /proc/self/fd link or /proc/self/maps entry names a deleted file in the store's directory (fails with a leak put back), and the lean-habu text and model match the spill. Depends: the mapped spill's landing (carl's Zen capture test runs against both workspaces until then). Claim: agent=jerry.
