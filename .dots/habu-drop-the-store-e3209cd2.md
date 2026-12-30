---
title: Drop the store a session holds in one step
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T09:10:07.186874+02:00"
---

Problem: a session cannot drop the served store it has open. A program that finds a store unfit (half imported, of a scratch run) reads it in one session, closes it and then drops it by name, and what it drops is whatever stands under that name by then. Shown in Maki by rv-importwhole (tim/.out/lane/rv-importwhole-report.md, point 3): importer A was held between its close and its drop while B imported whole and closed, and A then dropped B's good store. Maki's src/store.f RESTORE and tools/store-import.f DROPPED both have the gap; no order of the words DB has closes it. Acceptance: a session drops the store it holds, and no other session can have written or replaced it between the read and the drop, on a served store and on a directory; a drop of a store another session has open is an error of its own. The word is public: its name goes to Joel first. Depends: none. Claim: unassigned.
