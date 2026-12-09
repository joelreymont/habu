---
title: "Judge a raw cell at a declared literal"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T21:13:04.991427+01:00"
---

Problem: `variable F  F [: ( ^u16 -- ) 5 swap ! ;] execute` is accepted, though a raw cell's address may not meet a ^u16 input: the declared effect now binds the literal, and the raw cell's width is not judged at that bind. Acceptance: the reproducer rejected with the raw-cell rejection's text, as a test. Depends: none.
