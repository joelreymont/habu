---
title: "Reject an address cell the build's body marks past here"
status: closed
priority: 3
issue-type: task
created-at: "2026-11-07T04:58:35.866635+02:00"
closed-at: "2026-12-08T10:02:40.936030+01:00"
close-reason: no one shown to meet it
---

Problem: an address-cell mark past here made by the build's body, not a file, is rejected in the next compiled file's DATA+ (src/habu/linker.f:2179), blaming that file; taken as that file's own row if the file lays over it; and kept by nothing when no file follows. Nothing in the tree's build bodies does this today. Acceptance: where the body's marks are seen (CLOSE :5751, or GOING :5118 before a file's load), a row at or above the open DP when the next file starts or the build ends is E-COMP-STATE naming the body; a case in test/fixtures/file-objects/build.f. Claim: unassigned.
