---
title: "A test's child capture hides a long rejection"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T11:41:21.356219+01:00"
---

Problem: src/lib/test/subject.f RUN (:63-70) captures a child's stdout and stderr into fixed buffers the caller sizes, and a child that writes more throws -2511, so a rejection longer than the buffer is lost: tools/source-discovery-test.f SDT-LOAD-CAP ($100, :379) turned a 453-byte E-MISSING-SOURCE record into -2511 with no text. process-env.f already has a growing capture (RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME, :379). Acceptance: a test that runs a child through SUBJECT sees the child's whole stdout and stderr whatever their length, and a failing child's rejection text reaches the test's red line. Depends: none. Claim: unassigned.
