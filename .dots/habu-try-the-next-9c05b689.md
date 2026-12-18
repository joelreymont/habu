---
title: Try the next name when a taken one vanishes
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T14:15:38.734027+01:00"
---

Problem: src/lib/fs-mutate.f MKDIR-CANDIDATE? probes a name mkdir answered EEXIST for and throws E-FS-IO when the entry is gone by then, so FS:MKTEMP-DIR-IN fails when a sibling renames or removes the name it collided on (Tender's pace seed: two first-time makers on one clock tick, the winner renaming its seed into place; Opus re-review of Tender tsyowvpt, 2026-12-18). OPEN-CANDIDATE already treats EEXIST as taken. Acceptance: an EEXIST from mkdir always tries the next name, TMP-RETRIES bounding the loop; no probe word is left unused; fs suites pass. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-mkdir.
