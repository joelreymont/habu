---
title: "Build a data-less ENUM's constructors and hash unchecked"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:10:23.752892+01:00"
---

Problem: src/core/sumtype.f TDECL-CTOR-BUILD builds each variant's constructor as a checked colon definition (about 420K instructions a name, 79% of the extra cost of script-data.f's 172-name ENUM), and TDGEN-HASH-BODY builds a MATCH arm per variant even when no variant carries data, where DERIVE eq uses the tag. Acceptance: a data-less variant's constructor is built the way a product's cast child is, without the checked colon path, and a data-less ENUM's hash folds its tag; the 172-name stub's cost a name, measured as for the hunt, falls; the suites that cover sum types and the Unicode tables pass. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/enum-fix.
