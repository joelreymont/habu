---
title: Eliminate a parameterised sum over an open payload type
status: closed
priority: 3
issue-type: task
created-at: "2026-10-03T21:50:03.239125+03:00"
closed-at: "2026-12-08T10:02:42.528941+01:00"
close-reason: no one shown to meet it
---

Problem: a generic word cannot MATCH a parameterised sum whose payload is a type variable. `package RRT ENUM rr<a> VARIANT ok FIELD v a ;VARIANT VARIANT bad ;VARIANT ;ENUM : K ( rr<a> -- n ) MATCH rr ok OF drop 0 ENDOF bad OF 1 ENDOF ;MATCH ; ;package` is E-MATCH-OPEN-ARGS (MD-OPEN-ARGS, src/core/checker.f:6453), while the same body over `rr<n>` certifies. So a word such as "is this option some" is written once for each payload type: src/lib/num-types-test.f:15-36 (BL-SOME? to AB-SOME?) and src/lib/num-arithmetic-test.f:24-34 repeat one option MATCH per role. Acceptance: K certifies and gives the right answer on two instantiations whose payloads differ in width (one cell and more), with the widths the checker counts equal to those the compiled code moves; a payload that may be linear is still never dropped or copied; a test holds these cases; the repeated words in the two files become one generic word each. Depends: none. Claim: unassigned.
