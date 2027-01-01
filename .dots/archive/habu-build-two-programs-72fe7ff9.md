---
title: Build two programs in one process
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T18:58:40.271356+01:00"
closed-at: "2027-01-01T21:53:12.462985+01:00"
---

Problem: in one process HB-BUILD-CORE:APP and then a cold HB-BUILD-CORE:REPL or engine build end with a false rejection, rc 70: E-MISMATCH ENC-LDP takes mut-view<a,b,c,d> at src/arch/arm64/mnem.f:76. Reproduce with an empty HABU_OUT and one script that calls both, each with a one-line MAIN and RTARGET:HOST-TARGET. It passes when the second build's objects are warm, and in the orders REPL then APP, REPL then REPL and APP then APP. The installed engine 3d18efcb8821 does the same. The cause is not known. Acceptance: the cause is named and cured where it is, and a test builds the two in that order in one process. Depends: none. Claim: unassigned.
