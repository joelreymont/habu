---
title: Answer whether n is a Unicode scalar in one place
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:59:24.089822+01:00"
---

Problem: UTF8:SCALAR? (src/lib/utf8-scalar.f:245) and UNICODE-CLASS:SCALAR? (src/lib/unicode/class.f:20) are the same test written twice (found by the Unicode package design). Acceptance: one definition, the other name defined by it, both public words kept; the utf8 and unicode suites pass. Depends: none. Claim: unassigned.
