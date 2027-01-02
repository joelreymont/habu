---
title: "Design growing the engine's dictionary, code region, data offset and using stack"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:18.011808+01:00"
---

Problem: src/habu/layout.f REGION 35 MiB, src/arch/arm64/icode.f:24 AOT-SECTION-CAP 30 MiB (B/BL reach 128 MiB) and src/habu/layout.f USE-MAX 16 cap a program's code and open usings. Acceptance: a design (Fable) for engine images, builds and usings with none of these caps, warm = cold, cross targets included; then its lanes as children. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=none yet
Names (Joel 2026-12-23, interview): the code area's start and end are read by CODE:START and CODE:END, each answering an address; no public -CELL name for them.
