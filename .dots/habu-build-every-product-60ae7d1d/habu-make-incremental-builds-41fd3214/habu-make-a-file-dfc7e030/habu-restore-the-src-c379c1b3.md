---
title: "Restore the source root at a build's close"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T02:30:19.821276+01:00"
closed-at: "2026-12-07T02:35:16.745845+01:00"
---

Problem: a build's close (src/habu/linker.f SAVE :4998, RESTORE :5770) puts back hb's access-policy band, POLICY-REQUIRE-CELL included, but not the policy's root, POLICY-ROOT-BUF and POLICY-ROOT-U (src/core/include.f:250-251), which SOURCE-ROOT:POLICY-ROOT (:3095) sets. When hb has a root and a build's body calls VOCABULARY:SOURCE-ROOT!, CONFINE-AS (:825-830) confines hb to the build's root after the close. Acceptance: after a build whose body sets a root while hb has one, hb confines loads to its own root again; a test in test/linker.f shows it. Depends: none. Claim: unassigned.
