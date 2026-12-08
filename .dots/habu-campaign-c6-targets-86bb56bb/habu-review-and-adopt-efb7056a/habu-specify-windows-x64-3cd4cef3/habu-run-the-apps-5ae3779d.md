---
title: "Run the apps' tests on Windows"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.888210+01:00"
closed-at: "2026-12-08T10:02:41.206930+01:00"
close-reason: "stale: no longer applies"
---

Problem: kiba, zen, tender, maki and niwa run their tests by loading app source into hb (hb --load), and Windows has no engine, so their tests can only run there built as windows-x86-64 programs; src/lib/test/subject.f has no Windows form (it runs a source in a fork child). Acceptance: each app's test files build for windows-x86-64 and pass on pulsar as on Linux. Depends: the Windows process, pipe and task lanes (design /tmp/jerry-kai/winrest-design.md lanes 5, 7, 9). Claim: unassigned.
