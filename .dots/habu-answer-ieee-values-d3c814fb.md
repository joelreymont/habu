---
title: Answer IEEE values from FMATH for every input
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T07:07:19.051695+01:00"
---

Problem: FMATH throws E-DOMAIN (src/lib/fmath.f:138) on any nonfinite input and on inputs IEEE 754 and C Annex F answer with a value (NaN, an infinity, a signed zero or pi); SIN and COS reject arguments of magnitude 1647100 or more, a limit of their own argument reduction. A program ported from C, .NET or Zig gets a throw where its source answered: swai's STEP weld fit (step-weld-fit.f ATAN2 and TAN) and weld source (weld-source.f ATAN2) throw where .NET answers NaN. The throw is a default runtime check, which AGENTS.md rules out. Acceptance: every FMATH word answers what IEEE 754 and C Annex F give for every input, NaN and infinities included, SIN and COS over the whole double range, still correctly rounded where they are today; Maki's trim.f:2143 catch of FMATH:E-DOMAIN is replaced by its owner. Depends: none. Claim: unassigned.
