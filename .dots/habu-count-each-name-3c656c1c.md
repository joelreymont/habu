---
title: "Count each name a generates: definer reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:55.471965+01:00"
---

Problem: a definer with a stated generates: clause that itself reads several names with parse-name (twice, or in a loop) is counted as reading one name: FACTS-JOIN keeps PARSES|PARSES as PARSES, so MADE-FACTS (src/core/checker.f, after FACTS-AGAIN) turns it into one CTL-CREATES, and a caller's tail loses names. The old learned arm had the same gap. Acceptance: such a definer is rejected or counted by the names it reads; a one-name definer is unchanged. Depends: none. Claim: unassigned.
