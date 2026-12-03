---
title: Let a by-value generic field sit in a vector
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:43:13.389906+01:00"
---

Problem: a generic structure that holds a type parameter by value (STRUCTURE grp<k,t> ... FIELD key k) cannot be the element of a VEC:vector in a generic word: every VEC word rejects it (src/core/checker.f STORED-TAKES? :4684 and PARAM-BIND-OK? :4921 refuse a layout whose width is open or that may be linear), while the same structure with FIELD key ^k is accepted. A signature cannot state that k holds no linear value. swai's SEQ allocates one key per element to get around it (SolidWorksAI swai/src/seq/seq.f :24-30). Acceptance: such a structure is accepted as a vector element wherever its parameters can hold no linear value, with no width stated by the program; one that may hold a linear value is rejected with a text that names the field and the fix; swai's SEQ holds its keys by value. Depends: none. Claim: unassigned.
