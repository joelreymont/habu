---
title: "Keep a finally body's stated text past its cleanup's throws"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T16:45:29.072946+01:00"
---

Problem: when a finally body throws a code stated through REASON and its cleanup throws (stated or not) or catches a stated throw of its own, the body's code leaves finally but REASON:TEXT$ answers only its declared text: the cleanup's throws are newer (src/lib/reason.f CONTRACT). swai's SOLIDWORKS:WITH loses the body's failure text whenever closing documents fails (stuart). Acceptance: the body's stated text answers at the catch whatever the cleanup threw or caught, on arm64 and x86-64; reason.f's CONTRACT says so; tests show each case. Depends: none. Claim: jerry, lane jb-finally-text.
