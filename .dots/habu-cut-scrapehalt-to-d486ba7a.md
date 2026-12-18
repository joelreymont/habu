---
title: Cut ScrapeHalt to what its properties need
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:19.567996+01:00"
---

Problem: spec/ScrapeHalt.cfg runs two tasks with sessions, about 1.09M distinct states, though every property and mutant fails at one task (tasks meet only at the atomic lock and the list; the model's list walk is an index, not run.f's pointer walk); sessions double the states and the DETACH branch can fail no property; NoAttempt restates PaceGo's guard and claims more than run.f does (HALTED-BEFORE? then ATTEMPT is not atomic), as does the README's 'with no further attempt'; header citations of task.f and curl.f are stale; the README records no counts. Joel 2026-12-18: "no single run should take more than a few minutes. the bare minimum needed!"; Fable review the same day. Acceptance: Tasks = {t1}, sessions and NoAttempt cut, the pace mutant fails Stops, citations name words in src/lib/task.f and src/lib/net/curl.f, README section true with each cfg's distinct states; every cfg's TLC run ends within seconds. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/stuart-scrape.
